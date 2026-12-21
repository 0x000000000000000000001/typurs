use purust_core::{mk_array, Func1, Func2, PursString, Value};
use std::rc::Rc;

#[cfg(target_os = "macos")]
fn default_jobs() -> usize {
    // Prefer performance cores on Apple Silicon so critical-path compiler work
    // avoids efficiency cores and excess filesystem lock contention.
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
        return perf as usize;
    }
    std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(1)
}

#[cfg(not(target_os = "macos"))]
fn default_jobs() -> usize {
    std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(1)
}

fn jobs() -> usize {
    let available = default_jobs();
    std::env::var("TYPURS_JOBS")
        .ok()
        .and_then(|v| v.parse::<usize>().ok())
        .unwrap_or(available)
        .clamp(1, 16)
}

#[cfg(target_os = "macos")]
#[inline]
fn pin_pcore_qos() {
    extern "C" {
        fn pthread_set_qos_class_self_np(qos_class: u32, relative_priority: i32) -> i32;
    }
    // QOS_CLASS_USER_INTERACTIVE = 0x21 keeps latency-critical compiler threads on Apple Silicon P-cores.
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

pub fn Typurs_Parallel_tracePhase(label: PursString) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        if let Some(start) = phase_trace_start() {
            static LAST_NS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
            let now_ns = start.elapsed().as_nanos() as u64;
            let prev_ns = LAST_NS.swap(now_ns, std::sync::atomic::Ordering::Relaxed);
            eprintln!(
                "[phase] {:7.2} ms (+{:6.2} ms) {}",
                now_ns as f64 / 1e6,
                now_ns.saturating_sub(prev_ns) as f64 / 1e6,
                label.as_str()
            );
        }
        Value::Unit
    })))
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

pub fn Typurs_Parallel_traceSpan(label: PursString, eff: Value) -> Value {
    if phase_trace_start().is_none() {
        return eff;
    }
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let start = phase_trace_start().unwrap();
        let t0 = std::time::Instant::now();
        let offset0 = start.elapsed().as_secs_f64() * 1e3;
        let out = eff.clone().unwrap_func1()(Value::Unit);
        let dur_ms = t0.elapsed().as_secs_f64() * 1e3;
        if dur_ms >= trace_span_threshold_ms() {
            eprintln!(
                "[span]  {:7.2}..{:7.2} ms ({:6.2} ms) {}",
                offset0,
                offset0 + dur_ms,
                dur_ms,
                label.as_str()
            );
        }
        out
    })))
}

pub fn Typurs_Parallel_parallelism() -> Value {
    Value::Func1(Func1::Static(|_| Value::Int(jobs() as i64)))
}

pub fn Typurs_Parallel_traceWorkers(count: i64) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        if std::env::var("TYPURS_TRACE_JOBS").as_deref() == Ok("1") {
            if count == 0 {
                eprintln!("typurs: retrying serially");
            } else {
                eprintln!("typurs: merged {count} workers");
            }
        }
        Value::Unit
    })))
}

// Copy only data at the worker boundary. No Rc, runtime Value, AST or
// captured closure crosses threads. Field names and strings stay in
// purust's lossless code-unit representation throughout.
enum Owned {
    Flag(bool),
    Text(String),
    Array(Vec<Owned>),
    Record(Vec<(String, Owned)>),
}

impl Owned {
    fn detach(value: &Value) -> Option<Self> {
        match value.resolve() {
            Value::Bool(b) => Some(Self::Flag(*b)),
            Value::String(_) | Value::SharedString(_) => Some(Self::Text(value.unwrap_string())),
            v if v.is_array() => v
                .unwrap_array()
                .iter()
                .map(Self::detach)
                .collect::<Option<_>>()
                .map(Self::Array),
            v => v
                .any_record_fields()?
                .into_entries()
                .into_iter()
                .map(|(key, item)| Some((key, Self::detach(&item)?)))
                .collect::<Option<_>>()
                .map(Self::Record),
        }
    }

    fn local(self) -> Value {
        match self {
            Self::Flag(b) => Value::Bool(b),
            Self::Text(t) => Value::String(t),
            Self::Array(xs) => mk_array(xs.into_iter().map(Self::local).collect()),
            Self::Record(fields) => {
                Value::record_raw(fields.into_iter().map(|(k, v)| (k, v.local())))
            }
        }
    }
}

fn run_batches(apply: fn(Value) -> Value, items: &[Value]) -> Option<Vec<Owned>> {
    if items.len() > jobs() {
        return None;
    }
    std::thread::scope(|scope| {
        let mut threads = Vec::with_capacity(items.len());
        for item in items {
            let input = Owned::detach(item)?;
            let worker = std::thread::Builder::new()
                .name("typurs-check".into())
                .stack_size(128 << 20)
                .spawn_scoped(scope, move || {
                    let effect = apply(input.local());
                    Owned::detach(&effect.unwrap_func1()(Value::Unit))
                })
                .ok()?;
            threads.push(worker);
        }
        threads
            .into_iter()
            .map(|t| t.join().unwrap_or_else(|e| std::panic::resume_unwind(e)))
            .collect()
    })
}

pub fn Typurs_Parallel_tryParallel(f: Func1<Value, Value>, items: Value) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        // Only a capture-free function pointer is Send. A closure, an
        // unsupported field, or a failed spawn requests the serial traversal.
        let result = match f {
            Func1::Static(apply) => run_batches(apply, &items.unwrap_array()),
            Func1::Shared(_) => None,
        };
        mk_array(
            result
                .unwrap_or_default()
                .into_iter()
                .map(Owned::local)
                .collect(),
        )
    })))
}

mod par_pool {
    use purust_core::{mk_array, Func1, Func2, PursString, Value};
    use std::cell::UnsafeCell;
    use std::collections::{HashMap, HashSet, VecDeque};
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

    struct ActiveGuard;
    impl ActiveGuard {
        #[inline]
        fn enter() -> Self {
            ACTIVE_WORKERS.fetch_add(1, Ordering::Relaxed);
            Self
        }
    }
    impl Drop for ActiveGuard {
        #[inline]
        fn drop(&mut self) {
            ACTIVE_WORKERS.fetch_sub(1, Ordering::Relaxed);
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
    }

    struct SlotCell(UnsafeCell<Option<Value>>);
    unsafe impl Sync for SlotCell {}

    struct Batch {
        f: Func1<Value, Value>,
        xs: perceus_ptr::PerceusPtr<Vec<Value>>,
        slots: Vec<SlotCell>,
        next: AtomicUsize,
        active: Mutex<usize>,
        done: Condvar,
        panic_msg: Mutex<Option<String>>,
    }

    struct WorkerGuard(Arc<Batch>);
    impl Drop for WorkerGuard {
        fn drop(&mut self) {
            let mut a = self.0.active.lock().unwrap();
            *a -= 1;
            if *a == 0 {
                self.0.done.notify_one();
            }
        }
    }

    fn run_loop(batch: &Batch) {
        let n = batch.xs.len();
        loop {
            let i = batch.next.fetch_add(1, Ordering::Relaxed);
            if i >= n {
                break;
            }
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let eff = batch.f.invoke(batch.xs[i].clone());
                eff.unwrap_func1()(Value::Unit)
            }));
            match res {
                Ok(v) => unsafe {
                    *batch.slots[i].0.get() = Some(v);
                },
                Err(payload) => {
                    let msg = payload
                        .downcast_ref::<&str>()
                        .map(|s| (*s).to_owned())
                        .or_else(|| payload.downcast_ref::<String>().cloned())
                        .unwrap_or_else(|| "worker panicked".to_owned());
                    let mut g = batch.panic_msg.lock().unwrap();
                    if g.is_none() {
                        *g = Some(msg);
                    }
                    batch.next.store(n, Ordering::Relaxed);
                    break;
                }
            }
        }
    }

    pub fn run(max_workers: usize, f: Func1<Value, Value>, xs: perceus_ptr::PerceusPtr<Vec<Value>>) -> Vec<Value> {
        let n = xs.len();
        let cur_depth = IN_POOL.with(|c| c.get());
        if cur_depth >= 2 {
            let mut out = Vec::with_capacity(n);
            for item in xs.iter() {
                let eff = f.invoke(item.clone());
                out.push(eff.unwrap_func1()(Value::Unit));
            }
            return out;
        }
        let idle_budget = if cur_depth == 1 {
            let active = ACTIVE_WORKERS.load(Ordering::Relaxed);
            let idle = super::jobs().saturating_sub(active);
            // Allow sub-pool helpers for large CPU-bound sub-tasks (n >= 4)
            // even while outer workers are busy, preventing a large file parse or
            // cyclic SCC from creating a long tail once outer workers finish.
            let min_sub = if n >= 6 { 6 } else if n >= 4 { 3 } else { 0 };
            let budget = idle.max(min_sub);
            if budget == 0 {
                let mut out = Vec::with_capacity(n);
                for item in xs.iter() {
                    let eff = f.invoke(item.clone());
                    out.push(eff.unwrap_func1()(Value::Unit));
                }
                return out;
            }
            budget + 1
        } else {
            usize::MAX
        };
        let pool = if cur_depth == 1 { sub_pool() } else { global_pool() };
        let track_sub_active = cur_depth == 1;
        let _depth_guard = PoolDepthGuard::enter(pool.worker_depth);
        let workers = max_workers.min(n).min(idle_budget).min(pool.max_workers + 1);
        let helpers = workers.saturating_sub(1);
        if helpers > 0 {
            pool.ensure_workers(helpers);
        }
        let slots: Vec<SlotCell> = (0..n).map(|_| SlotCell(UnsafeCell::new(None))).collect();
        let batch = Arc::new(Batch {
            f,
            xs,
            slots,
            next: AtomicUsize::new(0),
            active: Mutex::new(helpers),
            done: Condvar::new(),
            panic_msg: Mutex::new(None),
        });
        if helpers > 0 {
            {
                let mut q = pool.queue.lock().unwrap();
                for _ in 0..helpers {
                    let b = batch.clone();
                    q.push_back(Box::new(move || {
                        let _g = WorkerGuard(b.clone());
                        let _active = if track_sub_active {
                            Some(ActiveGuard::enter())
                        } else {
                            None
                        };
                        run_loop(&b);
                    }));
                }
            }
            if helpers >= pool.max_workers {
                pool.cond.notify_all();
            } else {
                for _ in 0..helpers {
                    pool.cond.notify_one();
                }
            }
        }
        run_loop(&batch);
        {
            let mut a = batch.active.lock().unwrap();
            while *a > 0 {
                a = batch.done.wait(a).unwrap();
            }
        }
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
    fn seen_shard_idx(s: &PursString) -> usize {
        let mut h = FastHasher::default();
        h.write(s.as_str().as_bytes());
        (h.finish() as usize) & (SEEN_SHARDS - 1)
    }

    struct ExploreInner {
        deques: Vec<VecDeque<Value>>,
        total_queued: usize,
        in_flight: usize,
        waiters: usize,
        results: Vec<Value>,
        states: Vec<Value>,
        aborted: bool,
        panic_msg: Option<String>,
    }

    impl ExploreInner {
        #[inline]
        fn pop_work(&mut self, wid: usize) -> Option<Value> {
            if self.aborted || self.total_queued == 0 {
                return None;
            }
            if let Some(item) = self.deques[wid].pop_back() {
                self.total_queued -= 1;
                return Some(item);
            }
            let n = self.deques.len();
            for offset in 1..n {
                let idx = (wid + offset) % n;
                if let Some(item) = self.deques[idx].pop_front() {
                    self.total_queued -= 1;
                    return Some(item);
                }
            }
            None
        }
    }

    struct ExploreShared {
        init: Value,
        key_of: Func1<Value, PursString>,
        step: Func2<Value, Value, Value>,
        next_of: Func1<Value, Value>,
        seen: Vec<Mutex<FastSet<PursString>>>,
        inner: Mutex<ExploreInner>,
        cond: Condvar,
        active_helpers: Mutex<usize>,
        helpers_done: Condvar,
    }

    impl ExploreShared {
        #[inline]
        fn insert_seen(&self, k: PursString) -> bool {
            let idx = seen_shard_idx(&k);
            self.seen[idx].lock().unwrap().insert(k)
        }
    }

    struct ExploreGuard(Arc<ExploreShared>);
    impl Drop for ExploreGuard {
        fn drop(&mut self) {
            let mut a = self.0.active_helpers.lock().unwrap();
            *a -= 1;
            if *a == 0 {
                self.0.helpers_done.notify_one();
            }
        }
    }

    fn explore_loop(shared: &ExploreShared, wid: usize) {
        let _depth_guard = PoolDepthGuard::enter(1);
        let mut state = match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            shared.init.unwrap_func1()(Value::Unit)
        })) {
            Ok(s) => Some(s),
            Err(payload) => {
                let msg = payload
                    .downcast_ref::<&str>()
                    .map(|s| (*s).to_owned())
                    .or_else(|| payload.downcast_ref::<String>().cloned())
                    .unwrap_or_else(|| "worker init panicked".to_owned());
                {
                    let mut g = shared.inner.lock().unwrap();
                    if g.panic_msg.is_none() {
                        g.panic_msg = Some(msg);
                    }
                    g.aborted = true;
                }
                shared.cond.notify_all();
                return;
            }
        };
        let mut local_results: Vec<Value> = Vec::with_capacity(64);
        let mut used = false;
        let mut current = {
            let mut g = shared.inner.lock().unwrap();
            loop {
                if let Some(item) = g.pop_work(wid) {
                    g.in_flight += 1;
                    break Some(item);
                }
                if g.aborted || g.in_flight == 0 {
                    break None;
                }
                g.waiters += 1;
                g = shared.cond.wait(g).unwrap();
                g.waiters -= 1;
            }
        };
        while let Some(item) = current {
            used = true;
            let st_clone = state.as_ref().unwrap().clone();
            let res = {
                let _active = ActiveGuard::enter();
                std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    let eff = shared.step.invoke(st_clone, item);
                    let value = eff.unwrap_func1()(Value::Unit);
                    let more = shared.next_of.invoke(value.clone()).unwrap_array();
                    let mut new_items = Vec::with_capacity(more.len());
                    for m in more.iter() {
                        let k = shared.key_of.invoke(m.clone());
                        if shared.insert_seen(k) {
                            new_items.push(m.clone());
                        }
                    }
                    (value, new_items)
                }))
            };
            let mut wake_all = false;
            let mut wake_n = 0usize;
            current = {
                let mut g = shared.inner.lock().unwrap();
                g.in_flight -= 1;
                match res {
                    Ok((value, new_items)) => {
                        local_results.push(value);
                        let pushed = new_items.len();
                        if pushed > 0 {
                            g.total_queued += pushed;
                            g.deques[wid].extend(new_items);
                        }
                        if g.aborted {
                            if used {
                                if let Some(st) = state.take() {
                                    g.states.push(st);
                                }
                                g.results.append(&mut local_results);
                            }
                            None
                        } else if let Some(next_item) = g.pop_work(wid) {
                            g.in_flight += 1;
                            if pushed > 0 && g.waiters > 0 {
                                let avail = g.total_queued.max(pushed.saturating_sub(1));
                                wake_n = avail.min(g.waiters);
                            }
                            Some(next_item)
                        } else if g.in_flight == 0 {
                            wake_all = g.waiters > 0;
                            if used {
                                if let Some(st) = state.take() {
                                    g.states.push(st);
                                }
                                g.results.append(&mut local_results);
                            }
                            None
                        } else {
                            loop {
                                g.waiters += 1;
                                g = shared.cond.wait(g).unwrap();
                                g.waiters -= 1;
                                if let Some(next_item) = g.pop_work(wid) {
                                    g.in_flight += 1;
                                    break Some(next_item);
                                }
                                if g.aborted || g.in_flight == 0 {
                                    if used {
                                        if let Some(st) = state.take() {
                                            g.states.push(st);
                                        }
                                        g.results.append(&mut local_results);
                                    }
                                    break None;
                                }
                            }
                        }
                    }
                    Err(payload) => {
                        let msg = payload
                            .downcast_ref::<&str>()
                            .map(|s| (*s).to_owned())
                            .or_else(|| payload.downcast_ref::<String>().cloned())
                            .unwrap_or_else(|| "worker panicked".to_owned());
                        if g.panic_msg.is_none() {
                            g.panic_msg = Some(msg);
                        }
                        g.aborted = true;
                        wake_all = true;
                        if used {
                            if let Some(st) = state.take() {
                                g.states.push(st);
                            }
                            g.results.append(&mut local_results);
                        }
                        None
                    }
                }
            };
            if wake_all {
                shared.cond.notify_all();
            } else if wake_n > 0 {
                for _ in 0..wake_n {
                    shared.cond.notify_one();
                }
            }
        }
    }

    pub fn explore(
        max_workers: usize,
        init: Value,
        key_of: Func1<Value, PursString>,
        step: Func2<Value, Value, Value>,
        next_of: Func1<Value, Value>,
        merge_states: Func1<Value, Value>,
        seeds: perceus_ptr::PerceusPtr<Vec<Value>>,
        mut seen: FastSet<PursString>,
        seeded_already: bool,
    ) -> Vec<Value> {
        let pool = global_pool();
        let _depth_guard = PoolDepthGuard::enter(pool.worker_depth);
        let workers = max_workers.min(pool.max_workers + 1);
        let mut deques: Vec<VecDeque<Value>> = (0..workers)
            .map(|_| VecDeque::with_capacity(64))
            .collect();
        let mut total_queued = 0usize;
        if seeded_already {
            for (i, item) in seeds.iter().enumerate() {
                deques[i % workers].push_back(item.clone());
                total_queued += 1;
            }
        } else {
            let mut idx = 0usize;
            for item in seeds.iter() {
                let k = key_of.invoke(item.clone());
                if seen.insert(k) {
                    deques[idx % workers].push_back(item.clone());
                    total_queued += 1;
                    idx += 1;
                }
            }
        }
        if total_queued == 0 {
            return Vec::new();
        }
        let helpers = workers.saturating_sub(1);
        if helpers > 0 {
            pool.ensure_workers(helpers);
        }
        let mut seen_shards: Vec<FastSet<PursString>> = (0..SEEN_SHARDS)
            .map(|_| FastSet::default())
            .collect();
        for k in seen.into_iter() {
            let idx = seen_shard_idx(&k);
            seen_shards[idx].insert(k);
        }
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
                results: Vec::with_capacity(seeds.len() * 4 + 16),
                states: Vec::with_capacity(workers),
                aborted: false,
                panic_msg: None,
            }),
            cond: Condvar::new(),
            active_helpers: Mutex::new(helpers),
            helpers_done: Condvar::new(),
        });
        if helpers > 0 {
            {
                let mut q = pool.queue.lock().unwrap();
                for h in 0..helpers {
                    let s = shared.clone();
                    let wid = h + 1;
                    q.push_back(Box::new(move || {
                        let _g = ExploreGuard(s.clone());
                        explore_loop(&s, wid);
                    }));
                }
            }
            if helpers >= pool.max_workers {
                pool.cond.notify_all();
            } else {
                for _ in 0..helpers {
                    pool.cond.notify_one();
                }
            }
        }
        explore_loop(&shared, 0);
        {
            let mut a = shared.active_helpers.lock().unwrap();
            while *a > 0 {
                a = shared.helpers_done.wait(a).unwrap();
            }
        }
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
        let merge_eff = merge_states.invoke(mk_array(states));
        let _ = merge_eff.unwrap_func1()(Value::Unit);
        results
    }

    struct DagInner {
        in_degree: Vec<usize>,
        ready: std::collections::BinaryHeap<(i64, std::cmp::Reverse<usize>)>,
        in_flight: usize,
        waiters: usize,
        aborted: bool,
        panic_msg: Option<String>,
    }

    struct DagShared {
        items: perceus_ptr::PerceusPtr<Vec<Value>>,
        deps: Vec<Vec<usize>>,
        dependents: Vec<Vec<usize>>,
        priorities: Vec<i64>,
        run: Func2<Value, Value, Value>,
        slots: Vec<SlotCell>,
        inner: Mutex<DagInner>,
        cond: Condvar,
        active_helpers: Mutex<usize>,
        helpers_done: Condvar,
    }

    struct DagGuard(Arc<DagShared>);
    impl Drop for DagGuard {
        fn drop(&mut self) {
            let mut a = self.0.active_helpers.lock().unwrap();
            *a -= 1;
            if *a == 0 {
                self.0.helpers_done.notify_one();
            }
        }
    }

    fn dag_loop(shared: &DagShared) {
        let mut current = {
            let mut g = shared.inner.lock().unwrap();
            loop {
                if let Some((_, std::cmp::Reverse(idx))) =
                    if g.aborted { None } else { g.ready.pop() }
                {
                    g.in_flight += 1;
                    break Some(idx);
                }
                if g.aborted || g.in_flight == 0 {
                    break None;
                }
                g.waiters += 1;
                g = shared.cond.wait(g).unwrap();
                g.waiters -= 1;
            }
        };
        while let Some(idx) = current {
            let res = {
                let _active = ActiveGuard::enter();
                std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                    let ds = &shared.deps[idx];
                    let mut dep_vals = Vec::with_capacity(ds.len());
                    for &d in ds {
                        // Safe: d completed before in_degree[idx] reached 0 under shared.inner.
                        let val = unsafe { (*shared.slots[d].0.get()).as_ref().unwrap().clone() };
                        dep_vals.push(val);
                    }
                    let eff = shared.run.invoke(shared.items[idx].clone(), mk_array(dep_vals));
                    eff.unwrap_func1()(Value::Unit)
                }))
            };
            let ok = match res {
                Ok(val) => {
                    unsafe {
                        *shared.slots[idx].0.get() = Some(val);
                    }
                    Ok(())
                }
                Err(payload) => Err(payload),
            };
            let mut wake_all = false;
            let mut wake_n = 0usize;
            current = {
                let mut g = shared.inner.lock().unwrap();
                g.in_flight -= 1;
                match ok {
                    Ok(()) => {
                        let mut pushed = 0usize;
                        for &u in &shared.dependents[idx] {
                            g.in_degree[u] -= 1;
                            if g.in_degree[u] == 0 {
                                g.ready.push((shared.priorities[u], std::cmp::Reverse(u)));
                                pushed += 1;
                            }
                        }
                        if g.aborted {
                            None
                        } else if let Some((_, std::cmp::Reverse(next_idx))) = g.ready.pop() {
                            g.in_flight += 1;
                            let extra = pushed.saturating_sub(1);
                            if extra > 0 && g.waiters > 0 {
                                wake_n = extra.min(g.waiters);
                            }
                            Some(next_idx)
                        } else if g.in_flight == 0 {
                            wake_all = g.waiters > 0;
                            None
                        } else {
                            loop {
                                g.waiters += 1;
                                g = shared.cond.wait(g).unwrap();
                                g.waiters -= 1;
                                if let Some((_, std::cmp::Reverse(next_idx))) =
                                    if g.aborted { None } else { g.ready.pop() }
                                {
                                    g.in_flight += 1;
                                    break Some(next_idx);
                                }
                                if g.aborted || g.in_flight == 0 {
                                    break None;
                                }
                            }
                        }
                    }
                    Err(payload) => {
                        let msg = payload
                            .downcast_ref::<&str>()
                            .map(|s| (*s).to_owned())
                            .or_else(|| payload.downcast_ref::<String>().cloned())
                            .unwrap_or_else(|| "worker panicked".to_owned());
                        if g.panic_msg.is_none() {
                            g.panic_msg = Some(msg);
                        }
                        g.aborted = true;
                        wake_all = true;
                        None
                    }
                }
            };
            if wake_all {
                shared.cond.notify_all();
            } else if wake_n > 0 {
                for _ in 0..wake_n {
                    shared.cond.notify_one();
                }
            }
        }
    }

    pub fn dag(
        max_workers: usize,
        items: perceus_ptr::PerceusPtr<Vec<Value>>,
        deps: Vec<Vec<usize>>,
        priorities: Vec<i64>,
        run: Func2<Value, Value, Value>,
    ) -> Vec<Value> {
        let n = items.len();
        let mut in_degree = vec![0usize; n];
        let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); n];
        let mut ready = std::collections::BinaryHeap::with_capacity(n);
        for i in 0..n {
            in_degree[i] = deps[i].len();
            if in_degree[i] == 0 {
                ready.push((priorities[i], std::cmp::Reverse(i)));
            }
            for &d in &deps[i] {
                dependents[d].push(i);
            }
        }
        let cur_depth = IN_POOL.with(|c| c.get());
        if cur_depth >= 2 {
            let mut slots: Vec<Option<Value>> = vec![None; n];
            while let Some((_, std::cmp::Reverse(i))) = ready.pop() {
                let mut dep_vals = Vec::with_capacity(deps[i].len());
                for &d in &deps[i] {
                    dep_vals.push(slots[d].as_ref().unwrap().clone());
                }
                let eff = run.invoke(items[i].clone(), mk_array(dep_vals));
                slots[i] = Some(eff.unwrap_func1()(Value::Unit));
                for &u in &dependents[i] {
                    in_degree[u] -= 1;
                    if in_degree[u] == 0 {
                        ready.push((priorities[u], std::cmp::Reverse(u)));
                    }
                }
            }
            return slots
                .into_iter()
                .map(|s| s.expect("parDag: graph had a cycle"))
                .collect();
        }
        let idle_budget = if cur_depth == 1 {
            let active = ACTIVE_WORKERS.load(Ordering::Relaxed);
            let idle = super::jobs().saturating_sub(active);
            let min_sub = if n >= 6 { 6 } else if n >= 4 { 3 } else { 0 };
            let budget = idle.max(min_sub);
            if budget == 0 {
                let mut slots: Vec<Option<Value>> = vec![None; n];
                while let Some((_, std::cmp::Reverse(i))) = ready.pop() {
                    let mut dep_vals = Vec::with_capacity(deps[i].len());
                    for &d in &deps[i] {
                        dep_vals.push(slots[d].as_ref().unwrap().clone());
                    }
                    let eff = run.invoke(items[i].clone(), mk_array(dep_vals));
                    slots[i] = Some(eff.unwrap_func1()(Value::Unit));
                    for &u in &dependents[i] {
                        in_degree[u] -= 1;
                        if in_degree[u] == 0 {
                            ready.push((priorities[u], std::cmp::Reverse(u)));
                        }
                    }
                }
                return slots
                    .into_iter()
                    .map(|s| s.expect("parDag: graph had a cycle"))
                    .collect();
            }
            budget + 1
        } else {
            usize::MAX
        };
        let pool = if cur_depth == 1 { sub_pool() } else { global_pool() };
        let _depth_guard = PoolDepthGuard::enter(pool.worker_depth);
        let workers = max_workers.min(n).min(idle_budget).min(pool.max_workers + 1);
        let helpers = workers.saturating_sub(1);
        if helpers > 0 {
            pool.ensure_workers(helpers);
        }
        let slots: Vec<SlotCell> = (0..n).map(|_| SlotCell(UnsafeCell::new(None))).collect();
        let shared = Arc::new(DagShared {
            items,
            deps,
            dependents,
            priorities,
            run,
            slots,
            inner: Mutex::new(DagInner {
                in_degree,
                ready,
                in_flight: 0,
                waiters: 0,
                aborted: false,
                panic_msg: None,
            }),
            cond: Condvar::new(),
            active_helpers: Mutex::new(helpers),
            helpers_done: Condvar::new(),
        });
        if helpers > 0 {
            {
                let mut q = pool.queue.lock().unwrap();
                for _ in 0..helpers {
                    let s = shared.clone();
                    q.push_back(Box::new(move || {
                        let _g = DagGuard(s.clone());
                        dag_loop(&s);
                    }));
                }
            }
            if helpers >= pool.max_workers {
                pool.cond.notify_all();
            } else {
                for _ in 0..helpers {
                    pool.cond.notify_one();
                }
            }
        }
        dag_loop(&shared);
        {
            let mut a = shared.active_helpers.lock().unwrap();
            while *a > 0 {
                a = shared.helpers_done.wait(a).unwrap();
            }
        }
        if let Some(msg) = shared.inner.lock().unwrap().panic_msg.take() {
            panic!("{msg}");
        }
        shared
            .slots
            .iter()
            .map(|c| unsafe { (*c.0.get()).take().expect("parDag: graph had a cycle") })
            .collect()
    }

    const NODE_PRIO_BASE: i64 = 1_000_000_000;

    #[derive(Clone, Copy, Eq, PartialEq, Ord, PartialOrd)]
    enum DagWork {
        Node(usize),
        Side(usize, usize),
    }

    struct SideTasksCell(UnsafeCell<Option<perceus_ptr::PerceusPtr<Vec<Value>>>>);
    unsafe impl Sync for SideTasksCell {}

    struct SideSlotsCell(UnsafeCell<Option<Vec<SlotCell>>>);
    unsafe impl Sync for SideSlotsCell {}

    struct DagForkInner {
        in_degree: Vec<usize>,
        ready: std::collections::BinaryHeap<(i64, std::cmp::Reverse<DagWork>)>,
        in_flight: usize,
        waiters: usize,
        aborted: bool,
        panic_msg: Option<String>,
    }

    struct DagForkShared {
        items: perceus_ptr::PerceusPtr<Vec<Value>>,
        deps: Vec<Vec<usize>>,
        dependents: Vec<Vec<usize>>,
        priorities: Vec<i64>,
        run: Func2<Value, Value, Value>,
        fork_of: Func1<Value, Value>,
        merge_of: Func2<Value, Value, Value>,
        slots: Vec<SlotCell>,
        side_tasks: Vec<SideTasksCell>,
        side_slots: Vec<SideSlotsCell>,
        inner: Mutex<DagForkInner>,
        cond: Condvar,
        active_helpers: Mutex<usize>,
        helpers_done: Condvar,
    }

    struct DagForkGuard(Arc<DagForkShared>);
    impl Drop for DagForkGuard {
        fn drop(&mut self) {
            let mut a = self.0.active_helpers.lock().unwrap();
            *a -= 1;
            if *a == 0 {
                self.0.helpers_done.notify_one();
            }
        }
    }

    fn dag_fork_loop(shared: &DagForkShared) {
        let mut current = {
            let mut g = shared.inner.lock().unwrap();
            loop {
                if let Some((_, std::cmp::Reverse(work))) =
                    if g.aborted { None } else { g.ready.pop() }
                {
                    g.in_flight += 1;
                    break Some(work);
                }
                if g.aborted || g.in_flight == 0 {
                    break None;
                }
                g.waiters += 1;
                g = shared.cond.wait(g).unwrap();
                g.waiters -= 1;
            }
        };
        while let Some(work) = current {
            let mut wake_all = false;
            let mut wake_n = 0usize;
            match work {
                DagWork::Node(idx) => {
                    let res = {
                        let _active = ActiveGuard::enter();
                        std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                            let ds = &shared.deps[idx];
                            let mut dep_vals = Vec::with_capacity(ds.len());
                            for &d in ds {
                                let val = unsafe { (*shared.slots[d].0.get()).as_ref().unwrap().clone() };
                                dep_vals.push(val);
                            }
                            let eff = shared.run.invoke(shared.items[idx].clone(), mk_array(dep_vals));
                            let val = eff.unwrap_func1()(Value::Unit);
                            let side_arr = shared.fork_of.invoke(val.clone()).unwrap_array();
                            (val, side_arr)
                        }))
                    };
                    let ok = match res {
                        Ok((val, side_arr)) => {
                            let side_len = side_arr.len();
                            unsafe {
                                *shared.slots[idx].0.get() = Some(val);
                                if side_len > 0 {
                                    *shared.side_tasks[idx].0.get() = Some(side_arr);
                                    let cells: Vec<SlotCell> =
                                        (0..side_len).map(|_| SlotCell(UnsafeCell::new(None))).collect();
                                    *shared.side_slots[idx].0.get() = Some(cells);
                                }
                            }
                            Ok(side_len)
                        }
                        Err(payload) => Err(payload),
                    };
                    current = {
                        let mut g = shared.inner.lock().unwrap();
                        g.in_flight -= 1;
                        match ok {
                            Ok(side_len) => {
                                let mut pushed_deps = 0usize;
                                for &u in &shared.dependents[idx] {
                                    g.in_degree[u] -= 1;
                                    if g.in_degree[u] == 0 {
                                        g.ready.push((
                                            NODE_PRIO_BASE + shared.priorities[u],
                                            std::cmp::Reverse(DagWork::Node(u)),
                                        ));
                                        pushed_deps += 1;
                                    }
                                }
                                if g.aborted {
                                    None
                                } else if pushed_deps == 0 && side_len > 0 {
                                    // Sink with side tasks: stay warm on heaviest chunk 0 and
                                    // expose chunks 1..side_len to idle workers immediately.
                                    for j in 1..side_len {
                                        g.ready.push((
                                            shared.priorities[idx].saturating_sub(j as i64),
                                            std::cmp::Reverse(DagWork::Side(idx, j)),
                                        ));
                                    }
                                    let extra = side_len - 1;
                                    if extra > 0 && g.waiters > 0 {
                                        wake_n = extra.min(g.waiters);
                                    }
                                    g.in_flight += 1;
                                    Some(DagWork::Side(idx, 0))
                                } else {
                                    for j in 0..side_len {
                                        g.ready.push((
                                            shared.priorities[idx].saturating_sub(j as i64),
                                            std::cmp::Reverse(DagWork::Side(idx, j)),
                                        ));
                                    }
                                    let total_pushed = pushed_deps + side_len;
                                    if let Some((_, std::cmp::Reverse(next_work))) = g.ready.pop() {
                                        g.in_flight += 1;
                                        let extra = total_pushed.saturating_sub(1);
                                        if extra > 0 && g.waiters > 0 {
                                            wake_n = extra.min(g.waiters);
                                        }
                                        Some(next_work)
                                    } else if g.in_flight == 0 {
                                        wake_all = g.waiters > 0;
                                        None
                                    } else {
                                        loop {
                                            g.waiters += 1;
                                            g = shared.cond.wait(g).unwrap();
                                            g.waiters -= 1;
                                            if let Some((_, std::cmp::Reverse(next_work))) =
                                                if g.aborted { None } else { g.ready.pop() }
                                            {
                                                g.in_flight += 1;
                                                break Some(next_work);
                                            }
                                            if g.aborted || g.in_flight == 0 {
                                                break None;
                                            }
                                        }
                                    }
                                }
                            }
                            Err(payload) => {
                                let msg = payload
                                    .downcast_ref::<&str>()
                                    .map(|s| (*s).to_owned())
                                    .or_else(|| payload.downcast_ref::<String>().cloned())
                                    .unwrap_or_else(|| "worker panicked".to_owned());
                                if g.panic_msg.is_none() {
                                    g.panic_msg = Some(msg);
                                }
                                g.aborted = true;
                                wake_all = true;
                                None
                            }
                        }
                    };
                }
                DagWork::Side(owner, task_idx) => {
                    let res = {
                        let _active = ActiveGuard::enter();
                        std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                            let eff = unsafe {
                                (&(*shared.side_tasks[owner].0.get()).as_ref().unwrap()[task_idx]).clone()
                            };
                            if let Some(start) = super::phase_trace_start() {
                                let t0 = std::time::Instant::now();
                                let off0 = start.elapsed().as_secs_f64() * 1e3;
                                let out = eff.unwrap_func1()(Value::Unit);
                                let dur = t0.elapsed().as_secs_f64() * 1e3;
                                if dur >= super::trace_span_threshold_ms() {
                                    eprintln!(
                                        "[span]  {:7.2}..{:7.2} ms ({:6.2} ms) side:{owner}#{task_idx}",
                                        off0,
                                        off0 + dur,
                                        dur
                                    );
                                }
                                out
                            } else {
                                eff.unwrap_func1()(Value::Unit)
                            }
                        }))
                    };
                    let ok = match res {
                        Ok(sval) => {
                            unsafe {
                                let cell = &(*shared.side_slots[owner].0.get()).as_ref().unwrap()[task_idx];
                                *cell.0.get() = Some(sval);
                            }
                            Ok(())
                        }
                        Err(payload) => Err(payload),
                    };
                    current = {
                        let mut g = shared.inner.lock().unwrap();
                        g.in_flight -= 1;
                        match ok {
                            Ok(()) => {
                                if g.aborted {
                                    None
                                } else if let Some((_, std::cmp::Reverse(next_work))) = g.ready.pop() {
                                    g.in_flight += 1;
                                    Some(next_work)
                                } else if g.in_flight == 0 {
                                    wake_all = g.waiters > 0;
                                    None
                                } else {
                                    loop {
                                        g.waiters += 1;
                                        g = shared.cond.wait(g).unwrap();
                                        g.waiters -= 1;
                                        if let Some((_, std::cmp::Reverse(next_work))) =
                                            if g.aborted { None } else { g.ready.pop() }
                                        {
                                            g.in_flight += 1;
                                            break Some(next_work);
                                        }
                                        if g.aborted || g.in_flight == 0 {
                                            break None;
                                        }
                                    }
                                }
                            }
                            Err(payload) => {
                                let msg = payload
                                    .downcast_ref::<&str>()
                                    .map(|s| (*s).to_owned())
                                    .or_else(|| payload.downcast_ref::<String>().cloned())
                                    .unwrap_or_else(|| "worker panicked".to_owned());
                                if g.panic_msg.is_none() {
                                    g.panic_msg = Some(msg);
                                }
                                g.aborted = true;
                                wake_all = true;
                                None
                            }
                        }
                    };
                }
            }
            if wake_all {
                shared.cond.notify_all();
            } else if wake_n > 0 {
                for _ in 0..wake_n {
                    shared.cond.notify_one();
                }
            }
        }
    }

    pub fn dag_fork_serial(
        items: &perceus_ptr::PerceusPtr<Vec<Value>>,
        deps: &[Vec<usize>],
        dependents: &[Vec<usize>],
        priorities: &[i64],
        run: &Func2<Value, Value, Value>,
        fork_of: &Func1<Value, Value>,
        merge_of: &Func2<Value, Value, Value>,
    ) -> Vec<Value> {
        let n = items.len();
        let mut in_degree = vec![0usize; n];
        let mut ready = std::collections::BinaryHeap::with_capacity(n);
        for i in 0..n {
            in_degree[i] = deps[i].len();
            if in_degree[i] == 0 {
                ready.push((priorities[i], std::cmp::Reverse(i)));
            }
        }
        let mut slots: Vec<Option<Value>> = vec![None; n];
        let mut side_all: Vec<Option<Vec<Value>>> = vec![None; n];
        while let Some((_, std::cmp::Reverse(i))) = ready.pop() {
            let mut dep_vals = Vec::with_capacity(deps[i].len());
            for &d in &deps[i] {
                dep_vals.push(slots[d].as_ref().unwrap().clone());
            }
            let eff = run.invoke(items[i].clone(), mk_array(dep_vals));
            let val = eff.unwrap_func1()(Value::Unit);
            let side_arr = fork_of.invoke(val.clone()).unwrap_array();
            if !side_arr.is_empty() {
                let mut svals = Vec::with_capacity(side_arr.len());
                for task in side_arr.iter() {
                    svals.push(task.clone().unwrap_func1()(Value::Unit));
                }
                side_all[i] = Some(svals);
            }
            slots[i] = Some(val);
            for &u in &dependents[i] {
                in_degree[u] -= 1;
                if in_degree[u] == 0 {
                    ready.push((priorities[u], std::cmp::Reverse(u)));
                }
            }
        }
        let mut out = Vec::with_capacity(n);
        for i in 0..n {
            let mut val = slots[i].take().expect("parDagFork: graph had a cycle");
            if let Some(svals) = side_all[i].take() {
                val = merge_of.invoke(val, mk_array(svals));
            }
            out.push(val);
        }
        out
    }

    pub fn dag_fork(
        max_workers: usize,
        items: perceus_ptr::PerceusPtr<Vec<Value>>,
        deps: Vec<Vec<usize>>,
        priorities: Vec<i64>,
        run: Func2<Value, Value, Value>,
        fork_of: Func1<Value, Value>,
        merge_of: Func2<Value, Value, Value>,
    ) -> Vec<Value> {
        let n = items.len();
        let mut in_degree = vec![0usize; n];
        let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); n];
        let mut ready = std::collections::BinaryHeap::with_capacity(n);
        for i in 0..n {
            in_degree[i] = deps[i].len();
            if in_degree[i] == 0 {
                ready.push((NODE_PRIO_BASE + priorities[i], std::cmp::Reverse(DagWork::Node(i))));
            }
            for &d in &deps[i] {
                dependents[d].push(i);
            }
        }
        let cur_depth = IN_POOL.with(|c| c.get());
        if cur_depth >= 2 {
            return dag_fork_serial(&items, &deps, &dependents, &priorities, &run, &fork_of, &merge_of);
        }
        let idle_budget = if cur_depth == 1 {
            let active = ACTIVE_WORKERS.load(Ordering::Relaxed);
            let idle = super::jobs().saturating_sub(active);
            let min_sub = if n >= 6 { 6 } else if n >= 4 { 3 } else { 0 };
            let budget = idle.max(min_sub);
            if budget == 0 {
                return dag_fork_serial(&items, &deps, &dependents, &priorities, &run, &fork_of, &merge_of);
            }
            budget + 1
        } else {
            usize::MAX
        };
        let pool = if cur_depth == 1 { sub_pool() } else { global_pool() };
        let _depth_guard = PoolDepthGuard::enter(pool.worker_depth);
        let workers = max_workers.min(idle_budget).min(pool.max_workers + 1);
        let helpers = workers.saturating_sub(1);
        if helpers > 0 {
            pool.ensure_workers(helpers);
        }
        let slots: Vec<SlotCell> = (0..n).map(|_| SlotCell(UnsafeCell::new(None))).collect();
        let side_tasks: Vec<SideTasksCell> = (0..n).map(|_| SideTasksCell(UnsafeCell::new(None))).collect();
        let side_slots: Vec<SideSlotsCell> = (0..n).map(|_| SideSlotsCell(UnsafeCell::new(None))).collect();
        let shared = Arc::new(DagForkShared {
            items,
            deps,
            dependents,
            priorities,
            run,
            fork_of,
            merge_of,
            slots,
            side_tasks,
            side_slots,
            inner: Mutex::new(DagForkInner {
                in_degree,
                ready,
                in_flight: 0,
                waiters: 0,
                aborted: false,
                panic_msg: None,
            }),
            cond: Condvar::new(),
            active_helpers: Mutex::new(helpers),
            helpers_done: Condvar::new(),
        });
        if helpers > 0 {
            {
                let mut q = pool.queue.lock().unwrap();
                for _ in 0..helpers {
                    let s = shared.clone();
                    q.push_back(Box::new(move || {
                        let _g = DagForkGuard(s.clone());
                        dag_fork_loop(&s);
                    }));
                }
            }
            if helpers >= pool.max_workers {
                pool.cond.notify_all();
            } else {
                for _ in 0..helpers {
                    pool.cond.notify_one();
                }
            }
        }
        dag_fork_loop(&shared);
        {
            let mut a = shared.active_helpers.lock().unwrap();
            while *a > 0 {
                a = shared.helpers_done.wait(a).unwrap();
            }
        }
        if let Some(msg) = shared.inner.lock().unwrap().panic_msg.take() {
            panic!("{msg}");
        }
        let mut out = Vec::with_capacity(n);
        for i in 0..n {
            let mut val = unsafe { (*shared.slots[i].0.get()).take().expect("parDagFork: graph had a cycle") };
            if let Some(sslots) = unsafe { (*shared.side_slots[i].0.get()).take() } {
                let svals: Vec<Value> = sslots
                    .iter()
                    .map(|c| unsafe { (*c.0.get()).take().expect("parDagFork: missing side result") })
                    .collect();
                val = shared.merge_of.invoke(val, mk_array(svals));
            }
            out.push(val);
        }
        out
    }

    pub fn both(eff_a: Value, eff_b: Value) -> (Value, Value) {
        let cur_depth = IN_POOL.with(|c| c.get());
        if cur_depth >= 2 || super::jobs() <= 1 {
            let a = eff_a.unwrap_func1()(Value::Unit);
            let b = eff_b.unwrap_func1()(Value::Unit);
            return (a, b);
        }
        let next_depth = cur_depth + 1;
        std::thread::scope(|scope| {
            let handle = std::thread::Builder::new()
                .name("typurs-fork".into())
                .stack_size(WORKER_STACK_BYTES)
                .spawn_scoped(scope, move || {
                    super::pin_pcore_qos();
                    let _depth_guard = PoolDepthGuard::enter(next_depth);
                    eff_b.unwrap_func1()(Value::Unit)
                })
                .expect("spawn typurs fork worker");
            let a_res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                eff_a.unwrap_func1()(Value::Unit)
            }));
            let b_res = handle.join();
            let a = a_res.unwrap_or_else(|e| std::panic::resume_unwind(e));
            let b = b_res.unwrap_or_else(|e| std::panic::resume_unwind(e));
            (a, b)
        })
    }

    struct PrefetchSlot {
        res: Mutex<Option<Result<Value, String>>>,
        cond: Condvar,
    }

    pub struct PrefetchState {
        compute: Func1<PursString, Value>,
        map: Mutex<FastMap<PursString, Arc<PrefetchSlot>>>,
        in_flight: Mutex<usize>,
        all_done: Condvar,
    }

    pub struct PrefetchHandle(pub Arc<PrefetchState>);

    pub struct PrefetchDrainGuard(pub Arc<PrefetchState>);

    impl Drop for PrefetchDrainGuard {
        fn drop(&mut self) {
            let mut g = self.0.in_flight.lock().unwrap();
            while *g > 0 {
                g = self.0.all_done.wait(g).unwrap();
            }
            drop(g);
            self.0.map.lock().unwrap().clear();
        }
    }

    struct PrefetchWorkerGuard {
        state: Arc<PrefetchState>,
        slot: Arc<PrefetchSlot>,
        finished: bool,
    }

    impl Drop for PrefetchWorkerGuard {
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

    impl PrefetchState {
        pub fn new(compute: Func1<PursString, Value>) -> Arc<Self> {
            Arc::new(Self {
                compute,
                map: Mutex::new(FastMap::default()),
                in_flight: Mutex::new(0),
                all_done: Condvar::new(),
            })
        }

        pub fn submit(self: &Arc<Self>, key: PursString) {
            let max_workers = super::jobs();
            if max_workers <= 1 || IN_POOL.with(|c| c.get()) != 0 {
                return;
            }
            let slot = {
                let mut m = self.map.lock().unwrap();
                if m.contains_key(&key) {
                    return;
                }
                let s = Arc::new(PrefetchSlot {
                    res: Mutex::new(None),
                    cond: Condvar::new(),
                });
                m.insert(key.clone(), s.clone());
                s
            };
            {
                let mut inflight = self.in_flight.lock().unwrap();
                *inflight += 1;
            }
            let pool = global_pool();
            pool.ensure_workers(max_workers.saturating_sub(1).max(1));
            let st = self.clone();
            {
                let mut q = pool.queue.lock().unwrap();
                q.push_back(Box::new(move || {
                    let mut guard = PrefetchWorkerGuard {
                        state: st.clone(),
                        slot: slot.clone(),
                        finished: false,
                    };
                    let out = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                        st.compute.invoke(key)
                    }));
                    let val = match out {
                        Ok(v) => Ok(v),
                        Err(payload) => {
                            let msg = payload
                                .downcast_ref::<&str>()
                                .map(|s| (*s).to_owned())
                                .or_else(|| payload.downcast_ref::<String>().cloned())
                                .unwrap_or_else(|| "prefetch worker panicked".to_owned());
                            Err(msg)
                        }
                    };
                    {
                        let mut sg = slot.res.lock().unwrap();
                        *sg = Some(val);
                    }
                    slot.cond.notify_all();
                    guard.finished = true;
                }));
            }
            pool.cond.notify_one();
        }

        pub fn await_key(&self, key: PursString) -> Value {
            let maybe_slot = self.map.lock().unwrap().get(&key).cloned();
            if let Some(slot) = maybe_slot {
                let mut sg = slot.res.lock().unwrap();
                while sg.is_none() {
                    sg = slot.cond.wait(sg).unwrap();
                }
                match sg.as_ref().unwrap() {
                    Ok(v) => return v.clone(),
                    Err(msg) => panic!("{msg}"),
                }
            }
            let v = self.compute.invoke(key.clone());
            let slot = Arc::new(PrefetchSlot {
                res: Mutex::new(Some(Ok(v.clone()))),
                cond: Condvar::new(),
            });
            self.map.lock().unwrap().entry(key).or_insert(slot);
            v
        }
    }
}

pub fn Typurs_Parallel_parExplore(
    init: Value,
    key_of: Func1<Value, PursString>,
    step: Func2<Value, Value, Value>,
    next_of: Func1<Value, Value>,
    merge_states: Func1<Value, Value>,
    seeds: Value,
) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let arr = seeds.unwrap_array();
        if arr.is_empty() {
            return mk_array(Vec::new());
        }
        let max_workers = jobs();
        if max_workers <= 1 {
            let state = init.unwrap_func1()(Value::Unit);
            let mut seen = par_pool::FastSet::with_capacity_and_hasher(arr.len() * 4 + 16, Default::default());
            let mut queue = std::collections::VecDeque::with_capacity(arr.len() * 4 + 16);
            for item in arr.iter() {
                let k = key_of.invoke(item.clone());
                if seen.insert(k) {
                    queue.push_back(item.clone());
                }
            }
            let mut results = Vec::with_capacity(queue.len() * 4 + 16);
            while let Some(item) = queue.pop_front() {
                let eff = step.invoke(state.clone(), item);
                let value = eff.unwrap_func1()(Value::Unit);
                let more = next_of.invoke(value.clone()).unwrap_array();
                for m in more.iter() {
                    let k = key_of.invoke(m.clone());
                    if seen.insert(k) {
                        queue.push_back(m.clone());
                    }
                }
                results.push(value);
            }
            let merge_eff = merge_states.invoke(mk_array(vec![state]));
            let _ = merge_eff.unwrap_func1()(Value::Unit);
            return mk_array(results);
        }
        // Avoid spawning the global worker pool for tiny graphs (< 8 queued
        // nodes). Explore serially until the frontier reaches 8 items, then
        // hand the remaining queue off to the parallel pool if needed.
        if arr.len() < 8 {
            let state = init.unwrap_func1()(Value::Unit);
            let mut seen = par_pool::FastSet::with_capacity_and_hasher(arr.len() * 4 + 16, Default::default());
            let mut queue = std::collections::VecDeque::with_capacity(arr.len() * 4 + 16);
            for item in arr.iter() {
                let k = key_of.invoke(item.clone());
                if seen.insert(k) {
                    queue.push_back(item.clone());
                }
            }
            let mut results = Vec::with_capacity(queue.len() * 4 + 16);
            while let Some(item) = queue.pop_front() {
                let eff = step.invoke(state.clone(), item);
                let value = eff.unwrap_func1()(Value::Unit);
                let more = next_of.invoke(value.clone()).unwrap_array();
                for m in more.iter() {
                    let k = key_of.invoke(m.clone());
                    if seen.insert(k) {
                        queue.push_back(m.clone());
                    }
                }
                results.push(value);
                if queue.len() >= 8 {
                    let merge_eff = merge_states.invoke(mk_array(vec![state]));
                    let _ = merge_eff.unwrap_func1()(Value::Unit);
                    let remaining: Vec<Value> = queue.into_iter().collect();
                    let rest = par_pool::explore(
                        max_workers,
                        init.clone(),
                        key_of.clone(),
                        step.clone(),
                        next_of.clone(),
                        merge_states.clone(),
                        perceus_ptr::PerceusPtr::new(remaining),
                        seen,
                        true,
                    );
                    let mut final_results = results;
                    final_results.extend(rest);
                    return mk_array(final_results);
                }
            }
            let merge_eff = merge_states.invoke(mk_array(vec![state]));
            let _ = merge_eff.unwrap_func1()(Value::Unit);
            return mk_array(results);
        }
        mk_array(par_pool::explore(
            max_workers,
            init.clone(),
            key_of.clone(),
            step.clone(),
            next_of.clone(),
            merge_states.clone(),
            arr,
            par_pool::FastSet::default(),
            false,
        ))
    })))
}

pub fn Typurs_Parallel_delayEffect(f: Func1<(), Value>) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| f.invoke(()))))
}

pub fn Typurs_Parallel_parTraverse(f: Func1<Value, Value>, items: Value) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let arr = items.unwrap_array();
        let n = arr.len();
        if n == 0 {
            return mk_array(Vec::new());
        }
        let max_workers = jobs();
        if n == 1 || max_workers <= 1 {
            let mut out = Vec::with_capacity(n);
            for item in arr.iter() {
                let eff = f.invoke(item.clone());
                out.push(eff.unwrap_func1()(Value::Unit));
            }
            return mk_array(out);
        }
        mk_array(par_pool::run(max_workers, f.clone(), arr))
    })))
}

pub fn Typurs_Parallel_parBothImpl(
    mk: Func2<Value, Value, Value>,
    eff_a: Value,
    eff_b: Value,
) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let (a, b) = par_pool::both(eff_a.clone(), eff_b.clone());
        mk.invoke(a, b)
    })))
}

fn extract_ints(v: &Value) -> Vec<i64> {
    let len = v.array_len();
    let mut out = Vec::with_capacity(len);
    for i in 0..len {
        if let Some(elem) = v.array_get_opt(i as i64) {
            out.push(elem.unwrap_int());
        }
    }
    out
}

pub fn Typurs_Parallel_parDag(
    items: Value,
    deps_val: Value,
    priorities_val: Value,
    run: Func2<Value, Value, Value>,
) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let arr = items.unwrap_array();
        let n = arr.len();
        if n == 0 {
            return mk_array(Vec::new());
        }
        let deps_outer = deps_val.unwrap_array();
        let mut deps: Vec<Vec<usize>> = Vec::with_capacity(n);
        for i in 0..n {
            let ints = extract_ints(&deps_outer[i]);
            deps.push(ints.into_iter().map(|d| d as usize).collect());
        }
        let priorities = extract_ints(&priorities_val);
        let max_workers = jobs();
        if n == 1 || max_workers <= 1 {
            let mut in_degree = vec![0usize; n];
            let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); n];
            let mut ready = std::collections::VecDeque::with_capacity(n);
            for i in 0..n {
                in_degree[i] = deps[i].len();
                if in_degree[i] == 0 {
                    ready.push_back(i);
                }
                for &d in &deps[i] {
                    dependents[d].push(i);
                }
            }
            let mut slots: Vec<Option<Value>> = vec![None; n];
            while let Some(i) = ready.pop_front() {
                let mut dep_vals = Vec::with_capacity(deps[i].len());
                for &d in &deps[i] {
                    dep_vals.push(slots[d].as_ref().unwrap().clone());
                }
                let eff = run.invoke(arr[i].clone(), mk_array(dep_vals));
                slots[i] = Some(eff.unwrap_func1()(Value::Unit));
                for &u in &dependents[i] {
                    in_degree[u] -= 1;
                    if in_degree[u] == 0 {
                        ready.push_back(u);
                    }
                }
            }
            return mk_array(
                slots
                    .into_iter()
                    .map(|s| s.expect("parDag: graph had a cycle"))
                    .collect(),
            );
        }
        mk_array(par_pool::dag(max_workers, arr, deps, priorities, run.clone()))
    })))
}

pub fn Typurs_Parallel_parDagFork(
    items: Value,
    deps_val: Value,
    priorities_val: Value,
    run: Func2<Value, Value, Value>,
    fork_of: Func1<Value, Value>,
    merge_of: Func2<Value, Value, Value>,
) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let arr = items.unwrap_array();
        let n = arr.len();
        if n == 0 {
            return mk_array(Vec::new());
        }
        let deps_outer = deps_val.unwrap_array();
        let mut deps: Vec<Vec<usize>> = Vec::with_capacity(n);
        for i in 0..n {
            let ints = extract_ints(&deps_outer[i]);
            deps.push(ints.into_iter().map(|d| d as usize).collect());
        }
        let priorities = extract_ints(&priorities_val);
        let max_workers = jobs();
        if max_workers <= 1 {
            let mut dependents: Vec<Vec<usize>> = vec![Vec::new(); n];
            for i in 0..n {
                for &d in &deps[i] {
                    dependents[d].push(i);
                }
            }
            return mk_array(par_pool::dag_fork_serial(
                &arr,
                &deps,
                &dependents,
                &priorities,
                &run,
                &fork_of,
                &merge_of,
            ));
        }
        mk_array(par_pool::dag_fork(
            max_workers,
            arr,
            deps,
            priorities,
            run.clone(),
            fork_of.clone(),
            merge_of.clone(),
        ))
    })))
}

pub fn Typurs_Parallel_withPrefetch(
    compute: Func1<PursString, Value>,
    body: Func1<Value, Value>,
) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let state = par_pool::PrefetchState::new(compute.clone());
        let _drain = par_pool::PrefetchDrainGuard(state.clone());
        let handle = Value::Class(Rc::new(par_pool::PrefetchHandle(state)));
        let eff = body.invoke(handle);
        eff.unwrap_func1()(Value::Unit)
    })))
}

pub fn Typurs_Parallel_prefetchSubmit(pool: Value, key: PursString) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let handle = pool.unwrap_class::<par_pool::PrefetchHandle>();
        handle.0.submit(key.clone());
        Value::Unit
    })))
}

pub fn Typurs_Parallel_prefetchAwait(pool: Value, key: PursString) -> Value {
    Value::Func1(Func1::Shared(Rc::new(move |_| {
        let handle = pool.unwrap_class::<par_pool::PrefetchHandle>();
        handle.0.await_key(key.clone())
    })))
}
