use std::sync::Arc;

#[cfg(target_os = "macos")]
fn perf_cpus() -> usize {
    static PERF: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *PERF.get_or_init(|| {
        extern "C" {
            fn sysctlbyname(
                name: *const std::ffi::c_char,
                oldp: *mut std::ffi::c_void,
                oldlenp: *mut usize,
                newp: *mut std::ffi::c_void,
                newlen: usize,
            ) -> i32;
        }
        let mut perf: u32 = 0;
        let mut len = std::mem::size_of::<u32>();
        let key = b"hw.perflevel0.physicalcpu\0";
        let ok = unsafe {
            sysctlbyname(
                key.as_ptr() as *const std::ffi::c_char,
                &mut perf as *mut u32 as *mut std::ffi::c_void,
                &mut len,
                std::ptr::null_mut(),
                0,
            )
        };
        if ok == 0 && perf > 0 {
            perf as usize
        } else {
            default_jobs()
        }
    })
}

#[cfg(not(target_os = "macos"))]
fn perf_cpus() -> usize {
    default_jobs()
}

fn default_jobs() -> usize {
    static AVAIL: std::sync::OnceLock<usize> = std::sync::OnceLock::new();
    *AVAIL.get_or_init(|| {
        std::thread::available_parallelism()
            .map(|n| n.get())
            .unwrap_or(1)
    })
}

fn explicit_jobs() -> Option<usize> {
    std::env::var("TYPURS_JOBS")
        .ok()
        .and_then(|v| v.parse::<usize>().ok())
}

fn jobs() -> usize {
    explicit_jobs().unwrap_or_else(default_jobs).clamp(1, 16)
}

fn jobs_for_batch(n: usize) -> usize {
    explicit_jobs()
        .unwrap_or_else(|| {
            let all = default_jobs();
            if n <= 256 { perf_cpus().min(all) } else { all }
        })
        .clamp(1, 16)
}

#[cfg(target_os = "macos")]
#[inline]
fn pin_pcore_qos() {
    extern "C" {
        fn pthread_set_qos_class_self_np(qos_class: u32, relative_priority: i32) -> i32;
    }
    // QOS_CLASS_USER_INTERACTIVE = 0x21 keeps latency-critical compiler threads at full turbo.
    unsafe {
        let _ = pthread_set_qos_class_self_np(0x21, 0);
    }
}

#[cfg(not(target_os = "macos"))]
#[inline]
fn pin_pcore_qos() {}

fn phase_trace_start() -> Option<std::time::Instant> {
    static START: std::sync::OnceLock<Option<std::time::Instant>> = std::sync::OnceLock::new();
    *START.get_or_init(|| {
        if std::env::var("TYPURS_TRACE_PHASES").as_deref() == Ok("1") {
            Some(std::time::Instant::now())
        } else {
            None
        }
    })
}

fn trace_span_threshold_ms() -> f64 {
    static THRESH: std::sync::OnceLock<f64> = std::sync::OnceLock::new();
    *THRESH.get_or_init(|| {
        std::env::var("TYPURS_TRACE_SPAN_MS")
            .ok()
            .and_then(|v| v.parse::<f64>().ok())
            .unwrap_or(1.5)
    })
}

pub fn parallelism() -> i64 {
    pin_pcore_qos();
    jobs() as i64
}

pub fn traceWorkers(count: i64) {
    if std::env::var("TYPURS_TRACE_JOBS").as_deref() == Ok("1") {
        if count == 0 {
            eprintln!("typurs: retrying serially");
        } else {
            eprintln!("typurs: merged {count} workers");
        }
    }
}

pub fn tracePhase(label: &str) {
    if let Some(start) = phase_trace_start() {
        static LAST_NS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let now_ns = start.elapsed().as_nanos() as u64;
        let prev_ns = LAST_NS.swap(now_ns, std::sync::atomic::Ordering::Relaxed);
        eprintln!(
            "[phase] {:7.2} ms (+{:6.2} ms) {label}",
            now_ns as f64 / 1e6,
            now_ns.saturating_sub(prev_ns) as f64 / 1e6
        );
    }
}

pub fn traceSpan<A>(label: &str, eff: impl Fn() -> A) -> A {
    let Some(start) = phase_trace_start() else {
        return eff();
    };
    let t0 = std::time::Instant::now();
    let offset0 = start.elapsed().as_secs_f64() * 1e3;
    let out = eff();
    let dur_ms = t0.elapsed().as_secs_f64() * 1e3;
    if dur_ms >= trace_span_threshold_ms() {
        eprintln!(
            "[span]  {:7.2}..{:7.2} ms ({:6.2} ms) {label}",
            offset0,
            offset0 + dur_ms,
            dur_ms
        );
    }
    out
}

pub fn delayEffect<A>(f: impl Fn() -> A) -> A {
    f()
}

mod par_pool {
    use std::any::Any;
    use std::cell::UnsafeCell;
    use std::collections::{BinaryHeap, HashMap, HashSet, VecDeque};
    use std::cmp::Reverse;
    use std::hash::{BuildHasherDefault, Hasher};
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Arc, Condvar, Mutex, OnceLock};

    #[derive(Default)]
    pub struct FastHasher(u64);

    impl Hasher for FastHasher {
        #[inline]
        fn finish(&self) -> u64 {
            self.0
        }

        #[inline]
        fn write(&mut self, mut bytes: &[u8]) {
            const K: u64 = 0x517cc1b727220a95;
            let mut h = self.0;
            while bytes.len() >= 8 {
                let chunk = u64::from_ne_bytes([
                    bytes[0], bytes[1], bytes[2], bytes[3], bytes[4], bytes[5], bytes[6], bytes[7],
                ]);
                h = (h.rotate_left(5) ^ chunk).wrapping_mul(K);
                bytes = &bytes[8..];
            }
            if bytes.len() >= 4 {
                let chunk = u32::from_ne_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]) as u64;
                h = (h.rotate_left(5) ^ chunk).wrapping_mul(K);
                bytes = &bytes[4..];
            }
            for &b in bytes {
                h = (h.rotate_left(5) ^ b as u64).wrapping_mul(K);
            }
            self.0 = h;
        }
    }

    pub type FastSet<T> = HashSet<T, BuildHasherDefault<FastHasher>>;
    pub type FastMap<K, V> = HashMap<K, V, BuildHasherDefault<FastHasher>>;

    const WORKER_STACK_BYTES: usize = 64 * 1024 * 1024;
    type PoolTask = Box<dyn FnOnce() + Send + 'static>;

    fn panic_message(payload: Box<dyn Any + Send>, default_msg: &str) -> String {
        payload
            .downcast_ref::<&str>()
            .map(|s| (*s).to_owned())
            .or_else(|| payload.downcast_ref::<String>().cloned())
            .unwrap_or_else(|| default_msg.to_owned())
    }

    struct GlobalPool {
        max_workers: usize,
        worker_depth: u8,
        spawned: AtomicUsize,
        spawn_lock: Mutex<usize>,
        queue: Mutex<VecDeque<PoolTask>>,
        cond: Condvar,
    }

    thread_local! {
        static IN_POOL: std::cell::Cell<u8> = const { std::cell::Cell::new(0) };
    }

    struct PoolDepthGuard(u8);
    impl PoolDepthGuard {
        #[inline]
        fn enter(depth: u8) -> Self {
            let prev = IN_POOL.with(|c| {
                let p = c.get();
                if depth > p {
                    c.set(depth);
                }
                p
            });
            Self(prev)
        }
    }
    impl Drop for PoolDepthGuard {
        #[inline]
        fn drop(&mut self) {
            let prev = self.0;
            IN_POOL.with(|c| c.set(prev));
        }
    }

    static GLOBAL_POOL: OnceLock<Arc<GlobalPool>> = OnceLock::new();
    static SUB_POOL: OnceLock<Arc<GlobalPool>> = OnceLock::new();
    static ACTIVE_WORKERS: AtomicUsize = AtomicUsize::new(0);
    thread_local! {
        static COUNTED_ACTIVE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    }

    struct ActiveGuard(bool);
    impl ActiveGuard {
        #[inline]
        fn enter() -> Self {
            let fresh = !COUNTED_ACTIVE.with(|c| c.replace(true));
            if fresh { ACTIVE_WORKERS.fetch_add(1, Ordering::Relaxed); }
            Self(fresh)
        }
    }
    impl Drop for ActiveGuard {
        #[inline]
        fn drop(&mut self) {
            if self.0 {
                ACTIVE_WORKERS.fetch_sub(1, Ordering::Relaxed);
                COUNTED_ACTIVE.with(|c| c.set(false));
            }
        }
    }

    fn global_pool() -> &'static Arc<GlobalPool> {
        GLOBAL_POOL.get_or_init(|| {
            super::pin_pcore_qos();
            let n = super::jobs().max(2);
            Arc::new(GlobalPool {
                max_workers: n,
                worker_depth: 1,
                spawned: AtomicUsize::new(0),
                spawn_lock: Mutex::new(0),
                queue: Mutex::new(VecDeque::with_capacity(n * 4 + 8)),
                cond: Condvar::new(),
            })
        })
    }

    fn sub_pool() -> &'static Arc<GlobalPool> {
        SUB_POOL.get_or_init(|| {
            let n = super::jobs().saturating_sub(1).max(2);
            Arc::new(GlobalPool {
                max_workers: n,
                worker_depth: 2,
                spawned: AtomicUsize::new(0),
                spawn_lock: Mutex::new(0),
                queue: Mutex::new(VecDeque::with_capacity(n * 4 + 8)),
                cond: Condvar::new(),
            })
        })
    }

    impl GlobalPool {
        fn ensure_workers(self: &Arc<Self>, needed: usize) {
            let target = needed.min(self.max_workers);
            if self.spawned.load(Ordering::Acquire) >= target {
                return;
            }
            let mut guard = self.spawn_lock.lock().unwrap();
            while *guard < target {
                let p = self.clone();
                let depth = self.worker_depth;
                std::thread::Builder::new()
                    .name(if depth <= 1 { "typurs-pool".into() } else { "typurs-sub".into() })
                    .stack_size(WORKER_STACK_BYTES)
                    .spawn(move || {
                        super::pin_pcore_qos();
                        IN_POOL.with(|c| c.set(depth));
                        loop {
                            let task = {
                                let mut q = p.queue.lock().unwrap();
                                while q.is_empty() {
                                    q = p.cond.wait(q).unwrap();
                                }
                                q.pop_front()
                            };
                            if let Some(t) = task {
                                let _ = std::panic::catch_unwind(std::panic::AssertUnwindSafe(t));
                            }
                        }
                    })
                    .expect("spawn typurs pool worker");
                *guard += 1;
                self.spawned.store(*guard, Ordering::Release);
            }
        }

        fn dispatch_helpers(self: &Arc<Self>, helpers: usize, make_task: impl Fn(usize) -> PoolTask) {
            if helpers == 0 {
                return;
            }
            self.ensure_workers(helpers);
            {
                let mut q = self.queue.lock().unwrap();
                for h in 0..helpers {
                    q.push_back(make_task(h));
                }
            }
            if helpers >= self.max_workers {
                self.cond.notify_all();
            } else {
                for _ in 0..helpers {
                    self.cond.notify_one();
                }
            }
        }
    }

    struct ReservedGuard;
    impl ReservedGuard {
        #[inline]
        fn enter() -> Self {
            COUNTED_ACTIVE.with(|c| c.set(true));
            Self
        }
    }
    impl Drop for ReservedGuard {
        #[inline]
        fn drop(&mut self) {
            COUNTED_ACTIVE.with(|c| c.set(false));
            ACTIVE_WORKERS.fetch_sub(1, Ordering::Relaxed);
        }
    }
    struct PauseActiveGuard(bool);
    impl PauseActiveGuard {
        #[inline]
        fn enter() -> Self {
            let active = COUNTED_ACTIVE.with(|c| c.replace(false));
            if active { ACTIVE_WORKERS.fetch_sub(1, Ordering::Relaxed); }
            Self(active)
        }
    }
    impl Drop for PauseActiveGuard {
        #[inline]
        fn drop(&mut self) {
            if self.0 {
                ACTIVE_WORKERS.fetch_add(1, Ordering::Relaxed);
                COUNTED_ACTIVE.with(|c| c.set(true));
            }
        }
    }
    #[inline]
    fn reserve_sub_helpers(max_need: usize) -> usize {
        if max_need == 0 { return 0; }
        let limit = super::jobs();
        let mut cur = ACTIVE_WORKERS.load(Ordering::Relaxed);
        loop {
            let take = limit.saturating_sub(cur).min(max_need);
            if take == 0 { return 0; }
            match ACTIVE_WORKERS.compare_exchange_weak(cur, cur + take, Ordering::AcqRel, Ordering::Relaxed) {
                Ok(_) => return take,
                Err(next) => cur = next,
            }
        }
    }

    struct SlotCell<T>(UnsafeCell<Option<T>>);
    unsafe impl<T: Send> Sync for SlotCell<T> {}

    struct HelperDone {
        active: Mutex<usize>,
        done: Condvar,
    }

    impl HelperDone {
        fn new(helpers: usize) -> Self {
            Self {
                active: Mutex::new(helpers),
                done: Condvar::new(),
            }
        }

        fn wait(&self) {
            let mut a = self.active.lock().unwrap();
            while *a > 0 {
                a = self.done.wait(a).unwrap();
            }
        }
    }

    struct HelperGuard(Arc<HelperDone>);
    impl Drop for HelperGuard {
        fn drop(&mut self) {
            let mut a = self.0.active.lock().unwrap();
            *a -= 1;
            if *a == 0 {
                self.0.done.notify_one();
            }
        }
    }

    struct Batch<A, B, F> {
        f: F,
        xs: Vec<A>,
        slots: Vec<SlotCell<B>>,
        next: AtomicUsize,
        panic_msg: Mutex<Option<String>>,
    }

    fn run_loop<A: Clone, B, F: Fn(A) -> B>(batch: &Batch<A, B, F>) {
        let n = batch.xs.len();
        loop {
            let i = batch.next.fetch_add(1, Ordering::Relaxed);
            if i >= n {
                break;
            }
            match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                (batch.f)(batch.xs[i].clone())
            })) {
                Ok(v) => unsafe {
                    *batch.slots[i].0.get() = Some(v);
                },
                Err(payload) => {
                    let mut g = batch.panic_msg.lock().unwrap();
                    if g.is_none() {
                        *g = Some(panic_message(payload, "worker panicked"));
                    }
                    batch.next.store(n, Ordering::Relaxed);
                    break;
                }
            }
        }
    }

    pub fn run<A, B, F>(max_workers: usize, f: F, xs: Vec<A>) -> Vec<B>
    where
        A: Clone + Send + Sync + 'static,
        B: Send + 'static,
        F: Fn(A) -> B + Send + Sync + 'static,
    {
        let n = xs.len();
        let cur_depth = IN_POOL.with(|c| c.get());
        if cur_depth >= 2 {
            return xs.into_iter().map(f).collect();
        }
        let pool = if cur_depth == 1 { sub_pool() } else { global_pool() };
        let max_helpers = max_workers.min(n).min(pool.max_workers + 1).saturating_sub(1);
        let (helpers, reserved_sub) = if cur_depth == 1 {
            let take = reserve_sub_helpers(max_helpers);
            if take == 0 { return xs.into_iter().map(f).collect(); }
            (take, true)
        } else { (max_helpers, false) };
        let _depth_guard = PoolDepthGuard::enter(pool.worker_depth);
        let slots: Vec<SlotCell<B>> = (0..n).map(|_| SlotCell(UnsafeCell::new(None))).collect();
        let done = Arc::new(HelperDone::new(helpers));
        let batch = Arc::new(Batch { f, xs, slots, next: AtomicUsize::new(0), panic_msg: Mutex::new(None) });
        pool.dispatch_helpers(helpers, |_| {
            let (b, d) = (batch.clone(), done.clone());
            Box::new(move || { let _g = HelperGuard(d); let _r = reserved_sub.then(ReservedGuard::enter); let _a = (!reserved_sub).then(ActiveGuard::enter); run_loop(&b); })
        });
        { let _a = (cur_depth == 0).then(ActiveGuard::enter); run_loop(&batch); }
        { let _p = PauseActiveGuard::enter(); done.wait(); }
        if let Some(msg) = batch.panic_msg.lock().unwrap().take() {
            panic!("{msg}");
        }
        batch
            .slots
            .iter()
            .map(|c| unsafe { (*c.0.get()).take().unwrap() })
            .collect()
    }

    const SEEN_SHARDS: usize = 64;

    #[inline]
    fn seen_shard_idx(s: &str) -> usize {
        let mut h = FastHasher::default();
        h.write(s.as_bytes());
        (h.finish() as usize) & (SEEN_SHARDS - 1)
    }

    struct ExploreInner<S, A, B> {
        deques: Vec<VecDeque<A>>,
        total_queued: usize,
        in_flight: usize,
        waiters: usize,
        results: Vec<B>,
        states: Vec<S>,
        aborted: bool,
        panic_msg: Option<String>,
    }

    impl<S, A, B> ExploreInner<S, A, B> {
        #[inline]
        fn pop_work(&mut self, wid: usize) -> Option<A> {
            if self.aborted || self.total_queued == 0 { return None; }
            if let Some(item) = self.deques[wid].pop_back() { self.total_queued -= 1; return Some(item); }
            let n = self.deques.len();
            for offset in 1..n {
                if let Some(item) = self.deques[(wid + offset) % n].pop_front() {
                    self.total_queued -= 1;
                    return Some(item);
                }
            }
            None
        }

        fn finish_worker(&mut self, used: bool, state: &mut Option<S>, local_results: &mut Vec<B>) {
            if used {
                if let Some(st) = state.take() { self.states.push(st); }
                self.results.append(local_results);
            }
        }

        fn record_panic(&mut self, payload: Box<dyn Any + Send>, default_msg: &str) {
            if self.panic_msg.is_none() { self.panic_msg = Some(panic_message(payload, default_msg)); }
            self.aborted = true;
        }
    }

    struct ExploreShared<S, A, B, FI, FK, FS, FN> {
        init: FI, key_of: FK, step: FS, next_of: FN,
        seen: Vec<Mutex<FastSet<String>>>,
        inner: Mutex<ExploreInner<S, A, B>>,
        cond: Condvar,
    }

    impl<S, A, B, FI, FK, FS, FN> ExploreShared<S, A, B, FI, FK, FS, FN> {
        #[inline]
        fn insert_seen(&self, k: String) -> bool { self.seen[seen_shard_idx(&k)].lock().unwrap().insert(k) }

        fn wait_for_work<'a>(&self, mut g: std::sync::MutexGuard<'a, ExploreInner<S, A, B>>, wid: usize) -> (Option<A>, std::sync::MutexGuard<'a, ExploreInner<S, A, B>>) {
            loop {
                if let Some(item) = g.pop_work(wid) { g.in_flight += 1; return (Some(item), g); }
                if g.aborted || g.in_flight == 0 { return (None, g); }
                g.waiters += 1;
                g = self.cond.wait(g).unwrap();
                g.waiters -= 1;
            }
        }
    }

    fn explore_loop<S: Clone, A: Clone, B: Clone, FI: Fn() -> S, FK: Fn(A) -> String, FS: Fn(S, A) -> B, FN: Fn(B) -> Vec<A>>(
        shared: &ExploreShared<S, A, B, FI, FK, FS, FN>, wid: usize,
    ) {
        let _depth_guard = PoolDepthGuard::enter(1);
        let mut state = match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| (shared.init)())) {
            Ok(s) => Some(s),
            Err(payload) => {
                shared.inner.lock().unwrap().record_panic(payload, "worker init panicked");
                shared.cond.notify_all();
                return;
            }
        };
        let mut local_results: Vec<B> = Vec::with_capacity(64);
        let mut used = false;
        let mut current = shared.wait_for_work(shared.inner.lock().unwrap(), wid).0;
        while let Some(item) = current {
            used = true;
            let st_clone = state.as_ref().unwrap().clone();
            let res = {
                let _active = ActiveGuard::enter();
                std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    let value = (shared.step)(st_clone, item);
                    let more = (shared.next_of)(value.clone());
                    let mut new_items = Vec::with_capacity(more.len());
                    for m in more {
                        if shared.insert_seen((shared.key_of)(m.clone())) { new_items.push(m); }
                    }
                    (value, new_items)
                }))
            };
            let (mut wake_all, mut wake_n) = (false, 0usize);
            current = {
                let mut g = shared.inner.lock().unwrap();
                g.in_flight -= 1;
                match res {
                    Ok((value, new_items)) => {
                        local_results.push(value);
                        let pushed = new_items.len();
                        if pushed > 0 { g.total_queued += pushed; g.deques[wid].extend(new_items); }
                        if g.aborted {
                            g.finish_worker(used, &mut state, &mut local_results);
                            None
                        } else if let Some(next_item) = g.pop_work(wid) {
                            g.in_flight += 1;
                            if pushed > 0 && g.waiters > 0 { wake_n = g.total_queued.max(pushed.saturating_sub(1)).min(g.waiters); }
                            Some(next_item)
                        } else if g.in_flight == 0 {
                            wake_all = g.waiters > 0;
                            g.finish_worker(used, &mut state, &mut local_results);
                            None
                        } else {
                            let (next_item, mut g) = shared.wait_for_work(g, wid);
                            if next_item.is_none() { g.finish_worker(used, &mut state, &mut local_results); }
                            next_item
                        }
                    }
                    Err(payload) => {
                        g.record_panic(payload, "worker panicked");
                        wake_all = true;
                        g.finish_worker(used, &mut state, &mut local_results);
                        None
                    }
                }
            };
            if wake_all { shared.cond.notify_all(); } else { for _ in 0..wake_n { shared.cond.notify_one(); } }
        }
    }

    pub fn in_pool() -> bool {
        IN_POOL.with(|c| c.get() > 0)
    }

    pub fn explore<S, A, B, FI, FK, FS, FN, FM>(
        max_workers: usize,
        init: FI,
        key_of: FK,
        step: FS,
        next_of: FN,
        merge_states: FM,
        seeds: Vec<A>,
        mut seen: FastSet<String>,
        seeded_already: bool,
    ) -> Vec<B>
    where
        S: Clone + Send + Sync + 'static,
        A: Clone + Send + Sync + 'static,
        B: Clone + Send + Sync + 'static,
        FI: Fn() -> S + Send + Sync + 'static,
        FK: Fn(A) -> String + Send + Sync + 'static,
        FS: Fn(S, A) -> B + Send + Sync + 'static,
        FN: Fn(B) -> Vec<A> + Send + Sync + 'static,
        FM: Fn(Vec<S>),
    {
        let cur_depth = IN_POOL.with(|c| c.get());
        let pool = global_pool();
        let _depth_guard = PoolDepthGuard::enter(pool.worker_depth);
        let workers = if cur_depth >= 1 { 1 } else { max_workers.min(pool.max_workers + 1) };
        let seed_len = seeds.len();
        let mut deques: Vec<VecDeque<A>> = (0..workers)
            .map(|_| VecDeque::with_capacity(64))
            .collect();
        let mut seen_shards: Vec<FastSet<String>> = (0..SEEN_SHARDS)
            .map(|_| FastSet::default())
            .collect();
        for k in seen {
            let idx = seen_shard_idx(&k);
            seen_shards[idx].insert(k);
        }
        let mut total_queued = 0usize;
        if seeded_already {
            for (i, item) in seeds.into_iter().enumerate() {
                deques[i % workers].push_back(item);
                total_queued += 1;
            }
        } else {
            let mut idx = 0usize;
            for item in seeds {
                let k = key_of(item.clone());
                let sh = seen_shard_idx(&k);
                if seen_shards[sh].insert(k) {
                    deques[idx % workers].push_back(item);
                    total_queued += 1;
                    idx += 1;
                }
            }
        }
        if total_queued == 0 {
            return Vec::new();
        }
        let helpers = workers.saturating_sub(1);
        let done = Arc::new(HelperDone::new(helpers));
        let shared = Arc::new(ExploreShared {
            init,
            key_of,
            step,
            next_of,
            seen: seen_shards.into_iter().map(Mutex::new).collect(),
            inner: Mutex::new(ExploreInner {
                deques,
                total_queued,
                in_flight: 0,
                waiters: 0,
                results: Vec::with_capacity(seed_len * 4 + 16),
                states: Vec::with_capacity(workers),
                aborted: false,
                panic_msg: None,
            }),
            cond: Condvar::new(),
        });
        pool.dispatch_helpers(helpers, |h| {
            let s = shared.clone();
            let d = done.clone();
            let wid = h + 1;
            Box::new(move || {
                let _g = HelperGuard(d);
                explore_loop(&s, wid);
            })
        });
        explore_loop(&shared, 0);
        done.wait();
        let (results, states, panic_msg) = {
            let mut g = shared.inner.lock().unwrap();
            (
                std::mem::take(&mut g.results),
                std::mem::take(&mut g.states),
                g.panic_msg.take(),
            )
        };
        if let Some(msg) = panic_msg {
            panic!("{msg}");
        }
        merge_states(states);
        results
    }

    const NODE_PRIO_BASE: i64 = 1_000_000_000;
    const SIDE_PRIO_BASE: i64 = 700_000_000;
    const LEAF_PRIO_BASE: i64 = 300_000_000;
    const MAX_PENDING_SIDE_OWNERS: usize = 32;
    #[inline]
    fn leaf_prio(p: i64) -> i64 {
        if p >= 80_000 { NODE_PRIO_BASE + (p / 2).clamp(0, 400_000_000) }
        else if p >= 25_000 { SIDE_PRIO_BASE + (p / 2).clamp(0, 200_000_000) }
        else { LEAF_PRIO_BASE + p.clamp(0, 99_999_999) }
    }

    #[derive(Clone, Copy, Eq, PartialEq, Ord, PartialOrd)]
    enum DagWork {
        Node(usize),
        Side(usize, usize),
    }

    struct SideTasksCell<T>(UnsafeCell<Option<Vec<SlotCell<T>>>>);
    unsafe impl<T: Send> Sync for SideTasksCell<T> {}

    struct SideSlotsCell<C>(UnsafeCell<Option<Vec<SlotCell<C>>>>);
    unsafe impl<C: Send> Sync for SideSlotsCell<C> {}

    struct DagForkInner {
        in_degree: Vec<usize>,
        ready_nodes: BinaryHeap<(i64, Reverse<usize>)>,
        ready_sides: BinaryHeap<(i64, Reverse<(usize, usize)>)>,
        pending_side_owners: usize,
        in_flight: usize,
        waiters: usize,
        aborted: bool,
        panic_msg: Option<String>,
    }

    impl DagForkInner {
        #[inline]
        fn pop_next(&mut self) -> Option<DagWork> {
            if self.aborted { return None; }
            let prefer_side = match (self.ready_sides.peek(), self.ready_nodes.peek()) {
                (Some(&(sp, _)), Some(&(np, _))) => self.pending_side_owners >= MAX_PENDING_SIDE_OWNERS || sp >= np,
                (Some(_), None) => true,
                _ => false,
            };
            if prefer_side {
                self.ready_sides.pop().map(|(_, Reverse((o, j)))| DagWork::Side(o, j))
            } else {
                self.ready_nodes.pop().map(|(_, Reverse(i))| DagWork::Node(i))
            }
        }

        fn record_panic(&mut self, payload: Box<dyn Any + Send>) {
            if self.panic_msg.is_none() { self.panic_msg = Some(panic_message(payload, "worker panicked")); }
            self.aborted = true;
        }
    }

    fn dag_wait_next(cond: &Condvar, mut g: std::sync::MutexGuard<'_, DagForkInner>) -> Option<DagWork> {
        loop {
            if let Some(work) = g.pop_next() { g.in_flight += 1; return Some(work); }
            if g.aborted || g.in_flight == 0 { return None; }
            g.waiters += 1;
            g = cond.wait(g).unwrap();
            g.waiters -= 1;
        }
    }

    struct DagForkShared<A, B, C, T, FR, FF, FW, FT, FM> {
        items: Vec<SlotCell<A>>, deps: Vec<Vec<usize>>, dependents: Vec<Vec<usize>>, priorities: Vec<i64>,
        run: FR, fork_of: FF, task_weight: FW, run_task: FT, merge_of: FM,
        slots: Vec<SlotCell<B>>, merged_slots: Vec<SlotCell<B>>,
        slot_readers: Vec<AtomicUsize>, remaining_sides: Vec<AtomicUsize>,
        side_tasks: Vec<SideTasksCell<T>>, side_slots: Vec<SideSlotsCell<C>>,
        inner: Mutex<DagForkInner>, cond: Condvar,
    }

    fn dag_fork_loop<A: Clone, B: Clone, C, T: Clone, FR: Fn(A, Vec<B>) -> B, FF: Fn(B) -> Vec<T>, FW: Fn(T) -> i64, FT: Fn(T) -> C, FM: Fn(B, Vec<C>) -> B>(
        shared: &DagForkShared<A, B, C, T, FR, FF, FW, FT, FM>,
    ) {
        let mut current = dag_wait_next(&shared.cond, shared.inner.lock().unwrap());
        while let Some(work) = current {
            let (mut wake_all, mut wake_n) = (false, 0usize);
            match work {
                DagWork::Node(idx) => {
                    let res = {
                        let _active = ActiveGuard::enter();
                        std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                            let ds = &shared.deps[idx];
                            let mut dep_vals = Vec::with_capacity(ds.len());
                            for &d in ds {
                                let val = unsafe { (*shared.slots[d].0.get()).as_ref().unwrap().clone() };
                                if shared.slot_readers[d].fetch_sub(1, Ordering::AcqRel) == 1 {
                                    unsafe { *shared.slots[d].0.get() = None; }
                                }
                                dep_vals.push(val);
                            }
                            let item = unsafe { (*shared.items[idx].0.get()).take().expect("parDagFork: duplicate node") };
                            let val = (shared.run)(item, dep_vals);
                            let side_arr = (shared.fork_of)(val.clone());
                            let side_weights: Vec<i64> = side_arr.iter().map(|t| (shared.task_weight)(t.clone())).collect();
                            let stripped = if side_arr.is_empty() { Some((shared.merge_of)(val.clone(), Vec::new())) } else { None };
                            (val, side_arr, side_weights, stripped)
                        }))
                    };
                    let ok = res.map(|(val, side_arr, side_weights, stripped)| {
                        let side_len = side_arr.len();
                        unsafe {
                            if let Some(merged) = stripped {
                                *shared.merged_slots[idx].0.get() = Some(merged);
                                if !shared.dependents[idx].is_empty() { *shared.slots[idx].0.get() = Some(val); }
                                shared.slot_readers[idx].fetch_sub(1, Ordering::AcqRel);
                            } else {
                                *shared.slots[idx].0.get() = Some(val);
                                *shared.side_tasks[idx].0.get() = Some(side_arr.into_iter().map(|t| SlotCell(UnsafeCell::new(Some(t)))).collect());
                                *shared.side_slots[idx].0.get() = Some((0..side_len).map(|_| SlotCell(UnsafeCell::new(None))).collect());
                                shared.remaining_sides[idx].store(side_len, Ordering::Release);
                            }
                        }
                        side_weights
                    });
                    current = {
                        let mut g = shared.inner.lock().unwrap();
                        g.in_flight -= 1;
                        match ok {
                            Ok(side_weights) => {
                                let mut pushed = side_weights.len();
                                for &u in &shared.dependents[idx] {
                                    g.in_degree[u] -= 1;
                                    if g.in_degree[u] == 0 {
                                        let prio = if shared.dependents[u].is_empty() { leaf_prio(shared.priorities[u]) } else { NODE_PRIO_BASE + shared.priorities[u] };
                                        g.ready_nodes.push((prio, Reverse(u)));
                                        pushed += 1;
                                    }
                                }
                                if g.aborted { None } else {
                                    if !side_weights.is_empty() { g.pending_side_owners += 1; }
                                    for (j, &w) in side_weights.iter().enumerate() {
                                        let sp = if w >= 250 { NODE_PRIO_BASE + w.saturating_mul(2048).clamp(0, 400_000_000) }
                                                 else { SIDE_PRIO_BASE + w.saturating_mul(128).clamp(0, 400_000_000) };
                                        g.ready_sides.push((sp, Reverse((idx, j))));
                                    }
                                    if let Some(next_work) = g.pop_next() {
                                        g.in_flight += 1;
                                        let extra = pushed.saturating_sub(1);
                                        if extra > 0 && g.waiters > 0 { wake_n = extra.min(g.waiters); }
                                        Some(next_work)
                                    } else if g.in_flight == 0 {
                                        wake_all = g.waiters > 0;
                                        None
                                    } else {
                                        dag_wait_next(&shared.cond, g)
                                    }
                                }
                            }
                            Err(payload) => { g.record_panic(payload); wake_all = true; None }
                        }
                    };
                }
                DagWork::Side(owner, task_idx) => {
                    let res = {
                        let _active = ActiveGuard::enter();
                        std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                            let task = unsafe { (*(*shared.side_tasks[owner].0.get()).as_ref().unwrap()[task_idx].0.get()).take().expect("parDagFork: duplicate side") };
                            if super::phase_trace_start().is_some() {
                                let label = format!("side:{owner}#{task_idx}");
                                super::traceSpan(&label, || (shared.run_task)(task.clone()))
                            } else { (shared.run_task)(task) }
                        }))
                    };
                    let mut finished_owner = false;
                    let ok = match res {
                        Ok(sval) => {
                            unsafe { *(*shared.side_slots[owner].0.get()).as_ref().unwrap()[task_idx].0.get() = Some(sval); }
                            if shared.remaining_sides[owner].fetch_sub(1, Ordering::AcqRel) == 1 {
                                finished_owner = true;
                                let _active = ActiveGuard::enter();
                                std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                                    let val = unsafe { (*shared.slots[owner].0.get()).as_ref().unwrap().clone() };
                                    let sslots = unsafe { *shared.side_tasks[owner].0.get() = None; (*shared.side_slots[owner].0.get()).take().unwrap() };
                                    let svals: Vec<C> = sslots.iter().map(|c| unsafe { (*c.0.get()).take().expect("parDagFork: missing side result") }).collect();
                                    unsafe { *shared.merged_slots[owner].0.get() = Some((shared.merge_of)(val, svals)); }
                                    if shared.slot_readers[owner].fetch_sub(1, Ordering::AcqRel) == 1 {
                                        unsafe { *shared.slots[owner].0.get() = None; }
                                    }
                                }))
                            } else { Ok(()) }
                        }
                        Err(payload) => Err(payload),
                    };
                    current = {
                        let mut g = shared.inner.lock().unwrap();
                        g.in_flight -= 1;
                        if finished_owner { g.pending_side_owners -= 1; }
                        match ok {
                            Ok(()) => {
                                if let Some(next_work) = g.pop_next() { g.in_flight += 1; Some(next_work) }
                                else if g.in_flight == 0 { wake_all = g.waiters > 0; None }
                                else { dag_wait_next(&shared.cond, g) }
                            }
                            Err(payload) => { g.record_panic(payload); wake_all = true; None }
                        }
                    };
                }
            }
            if wake_all { shared.cond.notify_all(); } else { for _ in 0..wake_n { shared.cond.notify_one(); } }
        }
    }

    pub fn dag_fork<A, B, C, T, FR, FF, FW, FT, FM>(
        max_workers: usize, items: Vec<A>, deps: Vec<Vec<usize>>, priorities: Vec<i64>,
        run: FR, fork_of: FF, task_weight: FW, run_task: FT, merge_of: FM,
    ) -> Vec<B>
    where
        A: Clone + Send + Sync + 'static, B: Clone + Send + Sync + 'static,
        C: Send + Sync + 'static, T: Clone + Send + Sync + 'static,
        FR: Fn(A, Vec<B>) -> B + Send + Sync + 'static, FF: Fn(B) -> Vec<T> + Send + Sync + 'static,
        FW: Fn(T) -> i64 + Send + Sync + 'static, FT: Fn(T) -> C + Send + Sync + 'static,
        FM: Fn(B, Vec<C>) -> B + Send + Sync + 'static,
    {
        let n = items.len();
        let mut in_degree = vec![0usize; n];
        let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); n];
        let mut ready_nodes = BinaryHeap::with_capacity(n);
        for i in 0..n {
            in_degree[i] = deps[i].len();
            for &d in &deps[i] { dependents[d].push(i); }
        }
        for i in 0..n {
            if in_degree[i] == 0 {
                let prio = if dependents[i].is_empty() { leaf_prio(priorities[i]) } else { NODE_PRIO_BASE + priorities[i] };
                ready_nodes.push((prio, Reverse(i)));
            }
        }
        let cur_depth = IN_POOL.with(|c| c.get());
        let (pool_opt, helpers, reserved_sub) = if max_workers <= 1 || cur_depth >= 2 {
            (None, 0, false)
        } else if cur_depth == 1 {
            let p = sub_pool();
            let take = reserve_sub_helpers(max_workers.min(p.max_workers + 1).saturating_sub(1));
            (if take > 0 { Some(p) } else { None }, take, take > 0)
        } else {
            let p = global_pool();
            let h = max_workers.min(p.max_workers + 1).saturating_sub(1);
            (if h > 0 { Some(p) } else { None }, h, false)
        };
        let _depth_guard = pool_opt.map(|p| PoolDepthGuard::enter(p.worker_depth));
        let shared = Arc::new(DagForkShared {
            items: items.into_iter().map(|x| SlotCell(UnsafeCell::new(Some(x)))).collect(),
            deps,
            slot_readers: (0..n).map(|i| AtomicUsize::new(dependents[i].len() + 1)).collect(),
            dependents, priorities, run, fork_of, task_weight, run_task, merge_of,
            slots: (0..n).map(|_| SlotCell(UnsafeCell::new(None))).collect(),
            merged_slots: (0..n).map(|_| SlotCell(UnsafeCell::new(None))).collect(),
            remaining_sides: (0..n).map(|_| AtomicUsize::new(0)).collect(),
            side_tasks: (0..n).map(|_| SideTasksCell(UnsafeCell::new(None))).collect(),
            side_slots: (0..n).map(|_| SideSlotsCell(UnsafeCell::new(None))).collect(),
            inner: Mutex::new(DagForkInner { in_degree, ready_nodes, ready_sides: BinaryHeap::new(), pending_side_owners: 0, in_flight: 0, waiters: 0, aborted: false, panic_msg: None }),
            cond: Condvar::new(),
        });
        let done = if let Some(pool) = pool_opt {
            let d = Arc::new(HelperDone::new(helpers));
            pool.dispatch_helpers(helpers, |_| {
                let (s, d) = (shared.clone(), d.clone());
                Box::new(move || { let _g = HelperGuard(d); let _res = reserved_sub.then(ReservedGuard::enter); dag_fork_loop(&s); })
            });
            Some(d)
        } else { None };
        dag_fork_loop(&shared);
        if let Some(d) = done { let _pause = PauseActiveGuard::enter(); d.wait(); }
        if let Some(msg) = shared.inner.lock().unwrap().panic_msg.take() { panic!("{msg}"); }
        (0..n).map(|i| unsafe {
            (*shared.merged_slots[i].0.get()).take().or_else(|| (*shared.slots[i].0.get()).take()).expect("parDagFork: graph had a cycle")
        }).collect()
    }

    struct PrefetchSlot<A> {
        res: Mutex<Option<Result<A, String>>>,
        cond: Condvar,
    }

    pub struct PrefetchState<A> {
        compute: Box<dyn Fn(String) -> A + Send + Sync + 'static>,
        map: Mutex<FastMap<String, Arc<PrefetchSlot<A>>>>,
        in_flight: Mutex<usize>,
        all_done: Condvar,
    }

    pub struct PrefetchDrainGuard<A>(pub Arc<PrefetchState<A>>);

    impl<A> Drop for PrefetchDrainGuard<A> {
        fn drop(&mut self) {
            let mut g = self.0.in_flight.lock().unwrap();
            while *g > 0 {
                g = self.0.all_done.wait(g).unwrap();
            }
            drop(g);
            self.0.map.lock().unwrap().clear();
        }
    }

    struct PrefetchWorkerGuard<A> {
        state: Arc<PrefetchState<A>>,
        slot: Arc<PrefetchSlot<A>>,
        finished: bool,
    }

    impl<A> Drop for PrefetchWorkerGuard<A> {
        fn drop(&mut self) {
            if !self.finished {
                let mut sg = self.slot.res.lock().unwrap();
                if sg.is_none() {
                    *sg = Some(Err("prefetch worker panicked".to_owned()));
                }
                drop(sg);
                self.slot.cond.notify_all();
            }
            let mut g = self.state.in_flight.lock().unwrap();
            *g -= 1;
            if *g == 0 {
                self.state.all_done.notify_one();
            }
        }
    }

    impl<A: Clone + Send + Sync + 'static> PrefetchState<A> {
        pub fn new(compute: impl Fn(String) -> A + Send + Sync + 'static) -> Arc<Self> {
            Arc::new(Self {
                compute: Box::new(compute),
                map: Mutex::new(FastMap::default()),
                in_flight: Mutex::new(0),
                all_done: Condvar::new(),
            })
        }

        pub fn submit(self: &Arc<Self>, key: String) {
            let max_workers = super::jobs();
            if max_workers <= 1 || IN_POOL.with(|c| c.get()) != 0 { return; }
            let slot = {
                let mut m = self.map.lock().unwrap();
                if m.contains_key(&key) { return; }
                let s = Arc::new(PrefetchSlot { res: Mutex::new(None), cond: Condvar::new() });
                m.insert(key.clone(), s.clone());
                s
            };
            *self.in_flight.lock().unwrap() += 1;
            let pool = global_pool();
            pool.ensure_workers(max_workers.saturating_sub(1).max(1));
            let st = self.clone();
            pool.queue.lock().unwrap().push_back(Box::new(move || {
                let mut guard = PrefetchWorkerGuard { state: st.clone(), slot: slot.clone(), finished: false };
                let val = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| (st.compute)(key)))
                    .map_err(|p| panic_message(p, "prefetch worker panicked"));
                *slot.res.lock().unwrap() = Some(val);
                slot.cond.notify_all();
                guard.finished = true;
            }));
            pool.cond.notify_one();
        }

        pub fn await_key(&self, key: String) -> A {
            if let Some(slot) = self.map.lock().unwrap().get(&key).cloned() {
                let mut sg = slot.res.lock().unwrap();
                while sg.is_none() { sg = slot.cond.wait(sg).unwrap(); }
                return match sg.as_ref().unwrap() { Ok(v) => v.clone(), Err(msg) => panic!("{msg}") };
            }
            let v = (self.compute)(key.clone());
            let slot = Arc::new(PrefetchSlot { res: Mutex::new(Some(Ok(v.clone()))), cond: Condvar::new() });
            self.map.lock().unwrap().entry(key).or_insert(slot);
            v
        }
    }
}

pub struct Prefetch<A>(Arc<par_pool::PrefetchState<A>>);

pub fn parTraverse<A: Clone + Send + Sync + 'static, B: Send + 'static>(
    f: impl Fn(A) -> B + Send + Sync + 'static, items: Vec<A>,
) -> Vec<B> {
    let n = items.len();
    if n == 0 { return Vec::new(); }
    let max_workers = jobs_for_batch(n);
    if n == 1 || max_workers <= 1 { return items.into_iter().map(f).collect(); }
    par_pool::run(max_workers, f, items)
}

pub fn parExplore<S, A, B>(
    init: impl Fn() -> S + Send + Sync + 'static,
    key_of: impl Fn(A) -> String + Send + Sync + 'static,
    step: impl Fn(S, A) -> B + Send + Sync + 'static,
    next_of: impl Fn(B) -> Vec<A> + Send + Sync + 'static,
    merge_states: impl Fn(Vec<S>),
    seeds: Vec<A>,
) -> Vec<B>
where
    S: Clone + Send + Sync + 'static, A: Clone + Send + Sync + 'static, B: Clone + Send + Sync + 'static,
{
    if seeds.is_empty() { return Vec::new(); }
    let max_workers = jobs_for_batch(seeds.len());
    let nested = par_pool::in_pool();
    // Explore tiny frontiers serially until 4 items queue up, then hand off to the pool.
    if max_workers <= 1 || nested || seeds.len() < 3 {
        let state = init();
        let cap = seeds.len() * 4 + 16;
        let mut seen = par_pool::FastSet::with_capacity_and_hasher(cap, Default::default());
        let mut queue = std::collections::VecDeque::with_capacity(cap);
        for item in seeds {
            if seen.insert(key_of(item.clone())) { queue.push_back(item); }
        }
        let mut results = Vec::with_capacity(queue.len() * 4 + 16);
        while let Some(item) = queue.pop_front() {
            let value = step(state.clone(), item);
            for m in next_of(value.clone()) {
                if seen.insert(key_of(m.clone())) { queue.push_back(m); }
            }
            results.push(value);
            if max_workers > 1 && !nested && queue.len() >= 4 {
                merge_states(vec![state]);
                let rest = par_pool::explore(max_workers, init, key_of, step, next_of, merge_states, queue.into_iter().collect(), seen, true);
                results.extend(rest);
                return results;
            }
        }
        merge_states(vec![state]);
        return results;
    }
    par_pool::explore(max_workers, init, key_of, step, next_of, merge_states, seeds, par_pool::FastSet::default(), false)
}

pub fn parDagForkImpl<A, B, C, T>(
    items: Vec<A>, deps: Vec<Vec<usize>>, priorities: Vec<i64>,
    run: impl Fn(A, Vec<B>) -> B + Send + Sync + 'static,
    fork_of: impl Fn(B) -> Vec<T> + Send + Sync + 'static,
    task_weight: impl Fn(T) -> i64 + Send + Sync + 'static,
    run_task: impl Fn(T) -> C + Send + Sync + 'static,
    merge_of: impl Fn(B, Vec<C>) -> B + Send + Sync + 'static,
) -> Vec<B>
where
    A: Clone + Send + Sync + 'static, B: Clone + Send + Sync + 'static,
    C: Send + Sync + 'static, T: Clone + Send + Sync + 'static,
{
    if items.is_empty() { return Vec::new(); }
    par_pool::dag_fork(jobs_for_batch(items.len()), items, deps, priorities, run, fork_of, task_weight, run_task, merge_of)
}

pub fn withPrefetch<A: Clone + Send + Sync + 'static, R>(
    compute: impl Fn(String) -> A + Send + Sync + 'static, body: impl Fn(Prefetch<A>) -> R,
) -> R {
    let state = par_pool::PrefetchState::new(compute);
    let _drain = par_pool::PrefetchDrainGuard(state.clone());
    body(Prefetch(state))
}

pub fn prefetchSubmit<A: Clone + Send + Sync + 'static>(pool: &Prefetch<A>, key: String) { pool.0.submit(key); }
pub fn prefetchAwait<A: Clone + Send + Sync + 'static>(pool: &Prefetch<A>, key: String) -> A { pool.0.await_key(key) }
