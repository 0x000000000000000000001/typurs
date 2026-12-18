use purust_core::{Func1, Func2, Func3, Func5, PursString, Value};

#[derive(Default)]
struct FxHasher(u64);

impl std::hash::Hasher for FxHasher {
    #[inline]
    fn finish(&self) -> u64 {
        self.0
    }

    #[inline]
    fn write(&mut self, bytes: &[u8]) {
        for &b in bytes {
            self.0 = (self.0.rotate_left(5) ^ (b as u64)).wrapping_mul(0x517cc1b727220a95);
        }
    }

    #[inline]
    fn write_usize(&mut self, i: usize) {
        self.0 = (self.0.rotate_left(5) ^ (i as u64)).wrapping_mul(0x517cc1b727220a95);
    }
}

type FastMap<K, V> =
    std::collections::HashMap<K, V, std::hash::BuildHasherDefault<FxHasher>>;

// Resolution is a pure function of two immutable roots. Holding strong handles
// inside a bounded per-thread cache guarantees both allocations keep their
// addresses and cannot be mutated in place while cached. Bumping the epoch
// invalidates every worker thread's cache cleanly at compilation boundaries.
mod resolutions {
    use super::FastMap;
    use purust_core::Func2;
    use std::cell::RefCell;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Resolve = fn(
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    ) -> std::rc::Rc<Purs_Typurs_Syntax::Type>;

    type Key = (usize, usize, usize);
    const MAX_ENTRIES: usize = 8192;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        _input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        result: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Entry>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Cache> = RefCell::new(Cache {
            epoch: 0,
            map: FastMap::default(),
        });
        static ENABLED: bool = std::env::var("TYPURS_RESOLUTION_CACHE").as_deref() != Ok("0");
    }

    pub fn enabled() -> bool {
        ENABLED.with(|yes| *yes)
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            cache.map.clear();
            cache.epoch = next;
        });
    }

    pub fn resolve(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        compute: Func2<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
        >,
    ) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
        // A closure might capture a different scope on each call.
        let resolve: Resolve = match compute {
            Func2::Static(f) if enabled() => f,
            other => return other.invoke(defs, input),
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let input_ptr = (&*input) as *const Purs_Typurs_Syntax::Type as usize;
        let key = (defs_ptr, input_ptr, resolve as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let cache = cell.borrow();
            if cache.epoch != cur_epoch {
                return None;
            }
            cache.map.get(&key).map(|entry| entry.result.clone())
        });
        if let Some(value) = found {
            return value;
        }

        // Resolution can re-enter this function. Do not retain a borrow
        // across the call, or publish a partially resolved type.
        let defs_keep = defs.clone();
        let input_keep = input.clone();
        let result = resolve(defs, input);
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_ENTRIES {
                cache.map.retain(|&(d, _, _), _| d == defs_ptr);
                if cache.map.len() >= 6144 {
                    cache.map.clear();
                }
            }
            cache.map.insert(
                key,
                Entry {
                    _defs: defs_keep,
                    _input: input_keep,
                    result: result.clone(),
                },
            );
        });
        result
    }
}

pub fn Typurs_Memo_clearResolutions() -> Value {
    Value::Func1(Func1::Static(|_| {
        resolutions::clear();
        expansions::clear();
        relations::clear();
        comparisons::clear();
        Value::Unit
    }))
}

pub fn Typurs_Memo_reuseResolution(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    compute: Func2<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >,
) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
    resolutions::resolve(defs, input, compute)
}

mod comparisons {
    use super::{ComparisonInput, FastMap};
    use purust_core::{Func2, Func3};
    use std::cell::{Cell, RefCell};
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, usize, usize, usize);
    const MAX_BUCKETS: usize = 1024;
    const MAX_BUCKET_LEN: usize = 16;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        _subject: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        input: std::rc::Rc<ComparisonInput>,
        value: bool,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Cache> = RefCell::new(Cache {
            epoch: 0,
            map: FastMap::default(),
        });
        static VERIFIED: Cell<usize> = const { Cell::new(0) };
        static VERIFY: bool = std::env::var("TYPURS_VERIFY_COMPARISONS").as_deref() == Ok("1");
        static VERIFYING: Cell<bool> = const { Cell::new(false) };
    }

    pub fn should_verify() -> bool {
        VERIFY.with(|flag| *flag) && !VERIFYING.with(|active| active.get())
    }

    pub fn record_verified() {
        VERIFIED.with(|n| n.set(n.get() + 1));
    }

    pub fn with_verifying<R>(f: impl FnOnce() -> R) -> R {
        VERIFYING.with(|active| active.set(true));
        let res = f();
        VERIFYING.with(|active| active.set(false));
        res
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            cache.map.clear();
            cache.epoch = next;
        });
        let count = VERIFIED.with(|n| n.replace(0));
        if count > 0 {
            eprintln!("typurs: verified {count} cached comparisons");
        }
    }

    pub fn check(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        subject: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        input: std::rc::Rc<ComparisonInput>,
        same: Func2<std::rc::Rc<ComparisonInput>, std::rc::Rc<ComparisonInput>, bool>,
        compare: Func3<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<ComparisonInput>,
            bool,
        >,
    ) -> bool {
        // Captured environments are not part of the key. Both callbacks
        // must be static. The key comparator only inspects syntax.
        let (Func2::Static(equal), Func3::Static(run)) = (&same, &compare) else {
            return compare.invoke(defs, subject, input);
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let subject_ptr = (&*subject) as *const Purs_Typurs_Syntax::Type as usize;
        let key = (defs_ptr, subject_ptr, *run as usize, *equal as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let cache = cell.borrow();
            if cache.epoch != cur_epoch {
                return None;
            }
            let bucket = cache.map.get(&key)?;
            for entry in bucket.iter().rev() {
                if equal(entry.input.clone(), input.clone()) {
                    return Some(entry.value);
                }
            }
            None
        });
        if let Some(value) = found {
            if should_verify() {
                record_verified();
                assert_eq!(
                    value,
                    with_verifying(|| run(defs, subject, input)),
                    "Inconsistent conditional comparison"
                );
            }
            return value;
        }

        // Resolution can re-enter this function. Do not retain a borrow
        // or publish any result until the full comparison returns.
        let defs_keep = defs.clone();
        let subject_keep = subject.clone();
        let value = run(defs, subject, input.clone());
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                cache.map.retain(|&(d, _, _, _), _| d == defs_ptr);
                if cache.map.len() >= 768 {
                    cache.map.clear();
                }
            }
            let bucket = cache.map.entry(key).or_default();
            if bucket.len() >= MAX_BUCKET_LEN {
                bucket.remove(0);
            }
            bucket.push(Entry {
                _defs: defs_keep,
                _subject: subject_keep,
                input,
                value,
            });
        });
        value
    }
}

pub fn Typurs_Memo_reuseComparison(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    subject: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    input: std::rc::Rc<ComparisonInput>,
    same: Func2<std::rc::Rc<ComparisonInput>, std::rc::Rc<ComparisonInput>, bool>,
    compare: Func3<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<ComparisonInput>,
        bool,
    >,
) -> bool {
    if resolutions::enabled() {
        comparisons::check(defs, subject, input, same, compare)
    } else {
        compare.invoke(defs, subject, input)
    }
}

mod expansions {
    use super::{ComparisonInput, FastMap, FxHasher};
    use purust_core::{Func2, PursString};
    use std::cell::RefCell;
    use std::hash::{Hash, Hasher};
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, u64, usize, usize);
    const MAX_BUCKETS: usize = 2048;
    const MAX_BUCKET_LEN: usize = 16;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        input: std::rc::Rc<ComparisonInput>,
        result: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Cache> = RefCell::new(Cache {
            epoch: 0,
            map: FastMap::default(),
        });
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            cache.map.clear();
            cache.epoch = next;
        });
    }

    pub fn expand(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        tag: PursString,
        input: std::rc::Rc<ComparisonInput>,
        same: Func2<std::rc::Rc<ComparisonInput>, std::rc::Rc<ComparisonInput>, bool>,
        compute: Func2<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            std::rc::Rc<ComparisonInput>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
        >,
    ) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
        let (Func2::Static(equal), Func2::Static(run)) = (&same, &compute) else {
            return compute.invoke(defs, input);
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let mut h = FxHasher::default();
        tag.hash(&mut h);
        let key = (defs_ptr, h.finish(), *run as usize, *equal as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let cache = cell.borrow();
            if cache.epoch != cur_epoch {
                return None;
            }
            let bucket = cache.map.get(&key)?;
            for entry in bucket.iter().rev() {
                if equal(entry.input.clone(), input.clone()) {
                    return Some(entry.result.clone());
                }
            }
            None
        });
        if let Some(result) = found {
            return result;
        }

        let defs_keep = defs.clone();
        let result = run(defs, input.clone());
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                cache.map.retain(|&(d, _, _, _), _| d == defs_ptr);
                if cache.map.len() >= 1536 {
                    cache.map.clear();
                }
            }
            let bucket = cache.map.entry(key).or_default();
            if bucket.len() >= MAX_BUCKET_LEN {
                bucket.remove(0);
            }
            bucket.push(Entry {
                _defs: defs_keep,
                input,
                result: result.clone(),
            });
        });
        result
    }
}

pub fn Typurs_Memo_reuseExpansion(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    tag: PursString,
    input: std::rc::Rc<ComparisonInput>,
    same: Func2<std::rc::Rc<ComparisonInput>, std::rc::Rc<ComparisonInput>, bool>,
    compute: Func2<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<ComparisonInput>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >,
) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
    if resolutions::enabled() {
        expansions::expand(defs, tag, input, same, compute)
    } else {
        compute.invoke(defs, input)
    }
}

mod relations {
    use super::{comparisons, FastMap};
    use purust_core::{Func2, Func5};
    use std::cell::RefCell;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Resolver = Func2<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >;

    type Key = (usize, usize, usize, usize, usize, usize);
    const MAX_ENTRIES: usize = 8192;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        _src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        _dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        value: bool,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Entry>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Cache> = RefCell::new(Cache {
            epoch: 0,
            map: FastMap::default(),
        });
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            cache.map.clear();
            cache.epoch = next;
        });
    }

    pub fn check(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        flags: i64,
        src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        resolve: Resolver,
        compute: Func5<
            Resolver,
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            i64,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            bool,
        >,
    ) -> bool {
        let (Func2::Static(res_fn), Func5::Static(run_fn)) = (&resolve, &compute) else {
            return compute.invoke(resolve, defs, flags, src, dst);
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let src_ptr = (&*src) as *const Purs_Typurs_Syntax::Type as usize;
        let dst_ptr = (&*dst) as *const Purs_Typurs_Syntax::Type as usize;
        let key = (
            defs_ptr,
            flags as usize,
            src_ptr,
            dst_ptr,
            *res_fn as usize,
            *run_fn as usize,
        );
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let cache = cell.borrow();
            if cache.epoch != cur_epoch {
                return None;
            }
            cache.map.get(&key).map(|entry| entry.value)
        });
        if let Some(value) = found {
            if comparisons::should_verify() {
                comparisons::record_verified();
                assert_eq!(
                    value,
                    comparisons::with_verifying(|| run_fn(resolve, defs, flags, src, dst)),
                    "Inconsistent cached structural relation"
                );
            }
            return value;
        }

        let defs_keep = defs.clone();
        let src_keep = src.clone();
        let dst_keep = dst.clone();
        let value = run_fn(resolve, defs, flags, src, dst);
        RECENT.with(|cell| {
            let mut cache = cell.borrow_mut();
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_ENTRIES {
                cache.map.retain(|&(d, _, _, _, _, _), _| d == defs_ptr);
                if cache.map.len() >= 6144 {
                    cache.map.clear();
                }
            }
            cache.map.insert(
                key,
                Entry {
                    _defs: defs_keep,
                    _src: src_keep,
                    _dst: dst_keep,
                    value,
                },
            );
        });
        value
    }
}

pub fn Typurs_Memo_reuseRelation(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    flags: i64,
    src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    resolve: Func2<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >,
    compute: Func5<
        Func2<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
        >,
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        i64,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        bool,
    >,
) -> bool {
    if resolutions::enabled() {
        relations::check(defs, flags, src, dst, resolve, compute)
    } else {
        compute.invoke(resolve, defs, flags, src, dst)
    }
}
