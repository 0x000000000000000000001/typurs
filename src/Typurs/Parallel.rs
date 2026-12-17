use purust_core::{mk_array, Func1, Value};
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

// Resolution is a pure function of two immutable roots. A Weak keeps the
// allocation address unique without keeping the map or the AST alive.
// Rc::get_mut cannot reuse an allocation while a weak key points to it.
// Each worker owns its entries. No pointers leave this thread.
mod resolutions {
    use purust_core::Func2;
    use std::cell::RefCell;
    use std::rc::{Rc, Weak};
    use Purs_Data_Map_Internal::Map;
    use Purs_Typurs_Syntax::Type;

    type Resolve = fn(Rc<Map>, Rc<Type>) -> Rc<Type>;
    const CAPACITY: usize = 8;
    struct Entry {
        defs: Weak<Map>,
        input: Weak<Type>,
        compute: Resolve,
        result: Rc<Type>,
    }

    thread_local! {
        static RECENT: RefCell<Vec<Entry>> = const { RefCell::new(Vec::new()) };
        static ENABLED: bool = std::env::var("TYPURS_RESOLUTION_CACHE").as_deref() != Ok("0");
    }

    pub fn clear() {
        RECENT.with(|entries| entries.borrow_mut().clear());
    }

    pub fn resolve(
        defs: Rc<Map>,
        input: Rc<Type>,
        compute: Func2<Rc<Map>, Rc<Type>, Rc<Type>>,
    ) -> Rc<Type> {
        // A closure might capture a different scope on each call.
        let resolve = match compute {
            Func2::Static(f) if ENABLED.with(|yes| *yes) => f,
            other => return other.invoke(defs, input),
        };
        let found = RECENT.with(|entries| {
            let mut entries = entries.borrow_mut();
            let index = entries.iter().position(|entry| {
                entry.input.as_ptr() == Rc::as_ptr(&input)
                    && entry.defs.as_ptr() == Rc::as_ptr(&defs)
                    && std::ptr::fn_addr_eq(entry.compute, resolve)
            })?;
            entries[..=index].rotate_right(1);
            Some(entries[0].result.clone())
        });
        if let Some(value) = found {
            return value;
        }

        // Resolution can re-enter this function. Do not retain a borrow
        // across the call, or publish a partially resolved type.
        let scope = Rc::downgrade(&defs);
        let node = Rc::downgrade(&input);
        let result = resolve(defs, input);
        if scope.strong_count() > 0 && node.strong_count() > 0 {
            RECENT.with(|entries| {
                let mut entries = entries.borrow_mut();
                if entries.len() == CAPACITY {
                    entries.pop();
                }
                entries.insert(
                    0,
                    Entry {
                        defs: scope,
                        input: node,
                        compute: resolve,
                        result: result.clone(),
                    },
                );
            });
        }
        result
    }
}

pub fn Typurs_Parallel_clearResolutions() -> Value {
    Value::Func1(Func1::Static(|_| {
        resolutions::clear();
        Value::Unit
    }))
}

pub fn Typurs_Parallel_reuseResolution(
    defs: Rc<Purs_Data_Map_Internal::Map>,
    input: Rc<Purs_Typurs_Syntax::Type>,
    compute: purust_core::Func2<
        Rc<Purs_Data_Map_Internal::Map>,
        Rc<Purs_Typurs_Syntax::Type>,
        Rc<Purs_Typurs_Syntax::Type>,
    >,
) -> Rc<Purs_Typurs_Syntax::Type> {
    resolutions::resolve(defs, input, compute)
}
