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
