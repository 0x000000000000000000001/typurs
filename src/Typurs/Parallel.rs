use purust_core::{mk_array, Func1, Func2, PursString, Value};
use std::rc::Rc;

fn jobs() -> usize {
    let available = std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(1);
    std::env::var("TYPURS_JOBS")
        .ok()
        .and_then(|v| v.parse::<usize>().ok())
        .unwrap_or(available)
        .clamp(1, 16)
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
    use std::collections::{HashSet, VecDeque};
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Arc, Condvar, Mutex, OnceLock};

    const WORKER_STACK_BYTES: usize = 64 * 1024 * 1024;
    type PoolTask = Box<dyn FnOnce() + Send + 'static>;

    struct GlobalPool {
        workers: usize,
        queue: Mutex<VecDeque<PoolTask>>,
        cond: Condvar,
    }

    static GLOBAL_POOL: OnceLock<Arc<GlobalPool>> = OnceLock::new();

    fn global_pool() -> &'static Arc<GlobalPool> {
        GLOBAL_POOL.get_or_init(|| {
            let n = std::thread::available_parallelism()
                .map(|p| p.get().clamp(2, 16))
                .unwrap_or(2);
            let pool = Arc::new(GlobalPool {
                workers: n,
                queue: Mutex::new(VecDeque::with_capacity(n * 4 + 8)),
                cond: Condvar::new(),
            });
            for _ in 0..n {
                let p = pool.clone();
                std::thread::Builder::new()
                    .name("typurs-pool".into())
                    .stack_size(WORKER_STACK_BYTES)
                    .spawn(move || loop {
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
                    })
                    .expect("spawn typurs pool worker");
            }
            pool
        })
    }

    struct SlotCell(UnsafeCell<Option<Value>>);
    unsafe impl Sync for SlotCell {}

    struct Batch {
        f: Func1<Value, Value>,
        xs: Arc<Vec<Value>>,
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

    pub fn run(max_workers: usize, f: Func1<Value, Value>, xs: Arc<Vec<Value>>) -> Vec<Value> {
        let n = xs.len();
        let pool = global_pool();
        let workers = max_workers.min(n).min(pool.workers + 1);
        let helpers = workers.saturating_sub(1);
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
            let mut q = pool.queue.lock().unwrap();
            for _ in 0..helpers {
                let b = batch.clone();
                q.push_back(Box::new(move || {
                    let _g = WorkerGuard(b.clone());
                    run_loop(&b);
                }));
            }
            pool.cond.notify_all();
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

    struct ExploreInner {
        queue: VecDeque<Value>,
        seen: HashSet<PursString>,
        in_flight: usize,
        results: Vec<Value>,
        states: Vec<Value>,
        aborted: bool,
        panic_msg: Option<String>,
    }

    struct ExploreShared {
        init: Value,
        key_of: Func1<Value, PursString>,
        step: Func2<Value, Value, Value>,
        next_of: Func1<Value, Value>,
        inner: Mutex<ExploreInner>,
        cond: Condvar,
        active_helpers: Mutex<usize>,
        helpers_done: Condvar,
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

    fn explore_loop(shared: &ExploreShared) {
        let state = match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            shared.init.unwrap_func1()(Value::Unit)
        })) {
            Ok(s) => s,
            Err(payload) => {
                let msg = payload
                    .downcast_ref::<&str>()
                    .map(|s| (*s).to_owned())
                    .or_else(|| payload.downcast_ref::<String>().cloned())
                    .unwrap_or_else(|| "worker init panicked".to_owned());
                let mut g = shared.inner.lock().unwrap();
                if g.panic_msg.is_none() {
                    g.panic_msg = Some(msg);
                }
                g.aborted = true;
                shared.cond.notify_all();
                return;
            }
        };
        let mut used = false;
        loop {
            let item = {
                let mut g = shared.inner.lock().unwrap();
                while !g.aborted && g.queue.is_empty() && g.in_flight > 0 {
                    g = shared.cond.wait(g).unwrap();
                }
                if g.aborted || g.queue.is_empty() {
                    if used {
                        g.states.push(state);
                    }
                    break;
                }
                g.in_flight += 1;
                g.queue.pop_front().unwrap()
            };
            used = true;
            let res = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
                let eff = shared.step.invoke(state.clone(), item);
                let value = eff.unwrap_func1()(Value::Unit);
                let more = shared.next_of.invoke(value.clone()).unwrap_array();
                let mut pairs = Vec::with_capacity(more.len());
                for m in more.iter() {
                    let k = shared.key_of.invoke(m.clone());
                    pairs.push((k, m.clone()));
                }
                (value, pairs)
            }));
            let mut g = shared.inner.lock().unwrap();
            g.in_flight -= 1;
            match res {
                Ok((value, pairs)) => {
                    g.results.push(value);
                    let mut pushed = 0usize;
                    for (k, m) in pairs {
                        if g.seen.insert(k) {
                            g.queue.push_back(m);
                            pushed += 1;
                        }
                    }
                    if pushed > 0 || (g.queue.is_empty() && g.in_flight == 0) {
                        shared.cond.notify_all();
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
                    shared.cond.notify_all();
                    if used {
                        g.states.push(state);
                    }
                    break;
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
        seeds: Arc<Vec<Value>>,
        mut seen: HashSet<PursString>,
        seeded_already: bool,
    ) -> Vec<Value> {
        let mut queue = VecDeque::with_capacity(seeds.len() * 4 + 16);
        if seeded_already {
            for item in seeds.iter() {
                queue.push_back(item.clone());
            }
        } else {
            for item in seeds.iter() {
                let k = key_of.invoke(item.clone());
                if seen.insert(k) {
                    queue.push_back(item.clone());
                }
            }
        }
        if queue.is_empty() {
            return Vec::new();
        }
        let pool = global_pool();
        let workers = max_workers.min(pool.workers + 1);
        let helpers = workers.saturating_sub(1);
        let shared = Arc::new(ExploreShared {
            init,
            key_of,
            step,
            next_of,
            inner: Mutex::new(ExploreInner {
                queue,
                seen,
                in_flight: 0,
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
            let mut q = pool.queue.lock().unwrap();
            for _ in 0..helpers {
                let s = shared.clone();
                q.push_back(Box::new(move || {
                    let _g = ExploreGuard(s.clone());
                    explore_loop(&s);
                }));
            }
            pool.cond.notify_all();
        }
        explore_loop(&shared);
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
            let mut seen = std::collections::HashSet::with_capacity(arr.len() * 4 + 16);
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
            let mut seen = std::collections::HashSet::with_capacity(arr.len() * 4 + 16);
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
                        std::sync::Arc::new(remaining),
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
            std::collections::HashSet::new(),
            false,
        ))
    })))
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
