use std::any::Any;
use std::hash::{Hash, Hasher};
use std::ops::Deref;
use std::rc::Rc;

#[derive(Default)]
struct FxHasher(u64);
impl Hasher for FxHasher {
    #[inline] fn finish(&self) -> u64 { self.0 }
    #[inline] fn write(&mut self, mut bytes: &[u8]) {
        const K: u64 = 0x517cc1b727220a95;
        let mut h = self.0;
        while bytes.len() >= 8 {
            let chunk = u64::from_ne_bytes([bytes[0], bytes[1], bytes[2], bytes[3], bytes[4], bytes[5], bytes[6], bytes[7]]);
            h = (h.rotate_left(5) ^ chunk).wrapping_mul(K);
            bytes = &bytes[8..];
        }
        if bytes.len() >= 4 {
            let chunk = u32::from_ne_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]) as u64;
            h = (h.rotate_left(5) ^ chunk).wrapping_mul(K);
            bytes = &bytes[4..];
        }
        for &b in bytes { h = (h.rotate_left(5) ^ (b as u64)).wrapping_mul(K); }
        self.0 = h;
    }
    #[inline] fn write_usize(&mut self, i: usize) { self.0 = (self.0.rotate_left(5) ^ (i as u64)).wrapping_mul(0x517cc1b727220a95); }
}

type FastMap<K, V> = std::collections::HashMap<K, V, std::hash::BuildHasherDefault<FxHasher>>;
type DynRc = Rc<Box<dyn Any + 'static>>;
struct BoxedMarker;
struct InlineVTable { type_id: std::any::TypeId, is_boxed: bool, clone_fn: unsafe fn(*const u8, *mut u8), drop_fn: unsafe fn(*mut u8) }

// Stores any T: Clone + 'static up to WORDS * 8 bytes (align <= 8) inline with
// zero heap allocation; falls back to Rc<Box<dyn Any>> only for larger types.
struct InlineAny<const WORDS: usize> { buf: std::mem::MaybeUninit<[u64; WORDS]>, vtable: &'static InlineVTable }
unsafe impl<const WORDS: usize> Send for InlineAny<WORDS> {}
unsafe impl<const WORDS: usize> Sync for InlineAny<WORDS> {}

impl<const WORDS: usize> InlineAny<WORDS> {
    #[inline(always)] fn new<T: Clone + 'static>(val: T) -> Self {
        unsafe fn clone_t<U: Clone>(s: *const u8, d: *mut u8) { std::ptr::write(d as *mut U, (&*(s as *const U)).clone()); }
        unsafe fn drop_t<U>(p: *mut u8) { std::ptr::drop_in_place(p as *mut U); }
        let mut buf = std::mem::MaybeUninit::<[u64; WORDS]>::uninit();
        if std::mem::size_of::<T>() <= WORDS * 8 && std::mem::align_of::<T>() <= 8 {
            let vtable = const { &InlineVTable { type_id: std::any::TypeId::of::<T>(), is_boxed: false, clone_fn: clone_t::<T>, drop_fn: drop_t::<T> } };
            unsafe { std::ptr::write(buf.as_mut_ptr() as *mut T, val); }
            Self { buf, vtable }
        } else {
            let vtable = const { &InlineVTable { type_id: std::any::TypeId::of::<BoxedMarker>(), is_boxed: true, clone_fn: clone_t::<DynRc>, drop_fn: drop_t::<DynRc> } };
            unsafe { std::ptr::write(buf.as_mut_ptr() as *mut DynRc, Rc::new(Box::new(val))); }
            Self { buf, vtable }
        }
    }
    #[inline(always)] fn is_inline(&self) -> bool { !self.vtable.is_boxed }
    #[inline(always)] fn downcast_ref<T: 'static>(&self) -> Option<&T> {
        if self.vtable.type_id == std::any::TypeId::of::<T>() { Some(unsafe { &*(self.buf.as_ptr() as *const T) }) }
        else if self.vtable.is_boxed { unsafe { (**(&*(self.buf.as_ptr() as *const DynRc))).downcast_ref::<T>() } }
        else { None }
    }
}
impl<const WORDS: usize> Clone for InlineAny<WORDS> {
    #[inline(always)] fn clone(&self) -> Self { let mut out = std::mem::MaybeUninit::<[u64; WORDS]>::uninit(); unsafe { (self.vtable.clone_fn)(self.buf.as_ptr() as *const u8, out.as_mut_ptr() as *mut u8); } Self { buf: out, vtable: self.vtable } }
}
impl<const WORDS: usize> Drop for InlineAny<WORDS> {
    #[inline(always)] fn drop(&mut self) { unsafe { (self.vtable.drop_fn)(self.buf.as_mut_ptr() as *mut u8); } }
}

type DynVal = InlineAny<3>;
#[inline(always)] fn deref_addr<T: Deref>(p: &T) -> usize { (&**p) as *const T::Target as *const () as usize }
#[derive(Clone)] struct Stored { addr: usize, val: InlineAny<1> }
#[inline(always)] fn clear_map<K, V>(m: &mut FastMap<K, V>) { if !m.is_empty() { if m.capacity() >= 16384 { *m = FastMap::default(); } else { m.clear(); } } }
impl Stored {
    #[inline(always)] fn new<T: Deref + Clone + 'static>(p: T) -> Self { Self { addr: deref_addr(&p), val: InlineAny::new(p) } }
    #[inline(always)] fn get<T: Clone + 'static>(&self) -> T { self.val.downcast_ref::<T>().expect("memo type match").clone() }
    #[inline(always)] fn get_ref<T: 'static>(&self) -> &T { self.val.downcast_ref::<T>().expect("memo type match") }
    #[inline(always)] fn matches<T: Deref + 'static>(&self, target: &T, eq_fn: &impl Fn(&T, &T) -> bool) -> bool { self.addr == deref_addr(target) || self.val.downcast_ref::<T>().is_some_and(|e| eq_fn(e, target)) }
}

#[inline(always)] fn hash_str_bytes(s: &str) -> u64 {
    const K: u64 = 0x517cc1b727220a95;
    let b = s.as_bytes();
    let n = b.len();
    if n == 0 { return 0; }
    let mut h = n as u64;
    if n <= 8 {
        let w = if n >= 4 {
            let lo = u32::from_ne_bytes([b[0], b[1], b[2], b[3]]) as u64;
            let hi = u32::from_ne_bytes([b[n - 4], b[n - 3], b[n - 2], b[n - 1]]) as u64;
            lo | (hi << 32)
        } else {
            (b[0] as u64) | ((b[n >> 1] as u64) << 8) | ((b[n - 1] as u64) << 16)
        };
        return (h.rotate_left(5) ^ w).wrapping_mul(K);
    }
    if n <= 16 {
        let w0 = u64::from_ne_bytes([b[0], b[1], b[2], b[3], b[4], b[5], b[6], b[7]]);
        let w1 = u64::from_ne_bytes([b[n - 8], b[n - 7], b[n - 6], b[n - 5], b[n - 4], b[n - 3], b[n - 2], b[n - 1]]);
        h = (h.rotate_left(5) ^ w0).wrapping_mul(K);
        return (h.rotate_left(5) ^ w1).wrapping_mul(K);
    }
    let mut rest = b;
    while rest.len() >= 8 {
        let w = u64::from_ne_bytes([rest[0], rest[1], rest[2], rest[3], rest[4], rest[5], rest[6], rest[7]]);
        h = (h.rotate_left(5) ^ w).wrapping_mul(K);
        rest = &rest[8..];
    }
    if !rest.is_empty() {
        let w = u64::from_ne_bytes([b[n - 8], b[n - 7], b[n - 6], b[n - 5], b[n - 4], b[n - 3], b[n - 2], b[n - 1]]);
        h = (h.rotate_left(5) ^ w).wrapping_mul(K);
    }
    h
}
#[inline] fn hash_str_slice(xs: &[String]) -> u64 {
    if xs.is_empty() { return 0; }
    let mut h = FxHasher::default();
    xs.len().hash(&mut h);
    for s in xs { s.hash(&mut h); }
    h.finish()
}
fn disjoint_path(path: &[String], obs: &context_obs::Obs) -> bool {
    let Some(touched) = obs.touched_slice() else { return true; };
    if touched.is_empty() || path.is_empty() { return true; }
    let (blo, bhi) = (obs.bloom, obs.bloom_hi);
    for s in path {
        let h = hash_str_bytes(s);
        if (blo & (1u64 << (h & 63))) != 0 && (bhi & (1u64 << ((h >> 6) & 63))) != 0
            && touched.iter().any(|(th, t)| *th == h && t.as_ref() == s.as_str()) { return false; }
    }
    true
}
trait PromotedEntry {
    fn is_promoted(&self) -> bool;
    fn clear_promoted(&self);
    fn same_entry_key(&self, other: &Self) -> bool;
}
fn push_x3<K: Eq + Hash, V: PromotedEntry>(map: &mut FastMap<K, [Option<V>; 3]>, key: K, val: V, max_buckets: usize) {
    if let Some(b) = map.get_mut(&key) {
        for slot in b.iter_mut() { if slot.as_ref().is_some_and(|e| e.same_entry_key(&val)) { *slot = Some(val); return; } }
        for slot in b.iter_mut() { if slot.is_none() { *slot = Some(val); return; } }
        b[0] = b[1].take(); b[1] = b[2].take(); b[2] = Some(val);
        return;
    }
    if map.len() >= max_buckets {
        map.retain(|_, b| b.iter().flatten().any(|e| e.is_promoted()));
        if map.len() >= (max_buckets * 3) / 4 {
            let mut keep = false;
            map.retain(|_, b| { keep = !keep; if keep { for e in b.iter().flatten() { e.clear_promoted(); } } keep });
        }
    }
    map.insert(key, [Some(val), None, None]);
}
fn push_x2<K: Eq + Hash, V>(map: &mut FastMap<K, [Option<V>; 2]>, key: K, val: V, max_buckets: usize) {
    if let Some(b) = map.get_mut(&key) {
        if b[1].is_none() { b[1] = Some(val); } else { b[0] = b[1].take(); b[1] = Some(val); }
        return;
    }
    if map.len() >= max_buckets { let mut keep = false; map.retain(|_, _| { keep = !keep; keep }); }
    map.insert(key, [Some(val), None]);
}
fn push_bounded_x<K: Eq + Hash, V>(map: &mut FastMap<K, Vec<V>>, key: K, val: V, max_buckets: usize, max_bucket_len: usize) {
    if let Some(bucket) = map.get_mut(&key) {
        if bucket.len() >= max_bucket_len { bucket.remove(0); }
        bucket.push(val);
        return;
    }
    if map.len() >= max_buckets { let mut keep = false; map.retain(|_, _| { keep = !keep; keep }); }
    map.insert(key, vec![val]);
}
fn push_bounded<K: Eq + Hash, V>(map: &mut FastMap<K, Vec<V>>, key: K, val: V, max_buckets: usize, clear_threshold: usize, max_bucket_len: usize, keep_key: impl Fn(&K) -> bool) {
    if map.len() >= max_buckets && !map.contains_key(&key) {
        map.retain(|k, _| keep_key(k));
        if map.len() >= clear_threshold { let mut keep = false; map.retain(|_, _| { keep = !keep; keep }); }
    }
    let bucket = map.entry(key).or_default();
    if bucket.len() >= max_bucket_len { bucket.remove(0); }
    bucket.push(val);
}
fn insert_bounded<K: Eq + Hash, V>(map: &mut FastMap<K, V>, key: K, val: V, max_entries: usize, clear_threshold: usize, keep_key: impl Fn(&K) -> bool) {
    if map.len() >= max_entries && !map.contains_key(&key) {
        map.retain(|k, _| keep_key(k));
        if map.len() >= clear_threshold { let mut keep = false; map.retain(|_, _| { keep = !keep; keep }); }
    }
    map.insert(key, val);
}

mod memo_stats {
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::OnceLock;
    static ENABLED: OnceLock<bool> = OnceLock::new();
    pub static RES_HIT: AtomicUsize = AtomicUsize::new(0); pub static RES_XHIT: AtomicUsize = AtomicUsize::new(0); pub static RES_SXHIT: AtomicUsize = AtomicUsize::new(0); pub static RES_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static MRES_HIT: AtomicUsize = AtomicUsize::new(0); pub static MRES_XHIT: AtomicUsize = AtomicUsize::new(0); pub static MRES_SXHIT: AtomicUsize = AtomicUsize::new(0); pub static MRES_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static EXP_HIT: AtomicUsize = AtomicUsize::new(0); pub static EXP_XHIT: AtomicUsize = AtomicUsize::new(0); pub static EXP_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static REL_HIT: AtomicUsize = AtomicUsize::new(0); pub static REL_XHIT: AtomicUsize = AtomicUsize::new(0); pub static REL_SXHIT: AtomicUsize = AtomicUsize::new(0); pub static REL_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static SREL_HIT: AtomicUsize = AtomicUsize::new(0); pub static SREL_XHIT: AtomicUsize = AtomicUsize::new(0); pub static SREL_SXHIT: AtomicUsize = AtomicUsize::new(0); pub static SREL_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static STEP_HIT: AtomicUsize = AtomicUsize::new(0); pub static STEP_XHIT: AtomicUsize = AtomicUsize::new(0); pub static STEP_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static CMP_HIT: AtomicUsize = AtomicUsize::new(0); pub static CMP_MISS: AtomicUsize = AtomicUsize::new(0);
    #[inline(always)] pub fn enabled() -> bool { *ENABLED.get_or_init(|| std::env::var("TYPURS_TRACE_MEMO").as_deref() == Ok("1")) }
    #[inline(always)] pub fn inc(c: &AtomicUsize) { if enabled() { c.fetch_add(1, Ordering::Relaxed); } }
    pub fn report() {
        if !enabled() { return; }
        let sw = |a: &AtomicUsize| a.swap(0, Ordering::Relaxed);
        for (name, h, xh, sxh, m) in [
            ("resolutions", sw(&RES_HIT), sw(&RES_XHIT), sw(&RES_SXHIT), sw(&RES_MISS)),
            ("member_res", sw(&MRES_HIT), sw(&MRES_XHIT), sw(&MRES_SXHIT), sw(&MRES_MISS)),
            ("expansions", sw(&EXP_HIT), sw(&EXP_XHIT), 0, sw(&EXP_MISS)),
            ("relations", sw(&REL_HIT), sw(&REL_XHIT), sw(&REL_SXHIT), sw(&REL_MISS)),
            ("scoped_rel", sw(&SREL_HIT), sw(&SREL_XHIT), sw(&SREL_SXHIT), sw(&SREL_MISS)),
            ("steps", sw(&STEP_HIT), sw(&STEP_XHIT), 0, sw(&STEP_MISS)),
            ("comparisons", sw(&CMP_HIT), 0, 0, sw(&CMP_MISS)),
        ] {
            let tot = h + xh + sxh + m;
            if tot > 0 { eprintln!("[memo] {:12} hits={:7} xhits={:7} sxhits={:6} miss={:7} ({:5.1}%)", name, h, xh, sxh, m, ((h + xh + sxh) as f64) * 100.0 / (tot as f64)); }
        }
    }
}

mod context_obs {
    use super::Stored;
    use std::sync::Arc;

    const MAX_TOUCHED: usize = 128;
    const MAX_DEF_DEPS: usize = 32;
    const INTERN_MASK: usize = 8191;
    pub const MAX_DEPTH_SHIFT: u8 = 24;
    pub type DefDep = (u64, Arc<str>, Option<Stored>);

    #[derive(Clone)]
    pub struct SharedObs {
        pub hit_path: bool, pub near_limit: bool, pub depth_shift: u8, pub bloom: u64, pub bloom_hi: u64,
        pub touched: Option<Arc<Vec<(u64, Arc<str>)>>>,
        pub def_bloom_lo: u64, pub def_bloom_hi: u64,
        pub def_deps: Option<Arc<Vec<DefDep>>>,
    }
    impl SharedObs {
        pub fn try_from_obs(obs: &Obs) -> Option<Self> {
            if obs.def_overflow { return None; }
            if obs.def_deps.as_ref().is_some_and(|v| v.len() > 24) || obs.touched.as_ref().is_some_and(|v| v.len() > 24) { return None; }
            if let Some(rc) = &obs.def_deps {
                for (_, _, dv) in rc.iter() { if let Some(d) = dv { if !d.val.is_inline() { return None; } } }
            }
            Some(Self { hit_path: obs.hit_path, near_limit: obs.near_limit, depth_shift: obs.depth_shift, bloom: obs.bloom, bloom_hi: obs.bloom_hi, touched: obs.touched.as_ref().filter(|v| !v.is_empty()).map(Arc::clone), def_bloom_lo: obs.def_bloom_lo, def_bloom_hi: obs.def_bloom_hi, def_deps: obs.def_deps.as_ref().filter(|v| !v.is_empty()).map(Arc::clone) })
        }
        #[inline] pub fn to_obs(&self, defs_ptr: usize) -> Obs {
            Obs { hit_path: self.hit_path, near_limit: self.near_limit, depth_shift: self.depth_shift, bloom: self.bloom, bloom_hi: self.bloom_hi, touched: self.touched.as_ref().map(Arc::clone), def_overflow: false, def_origin: defs_ptr, def_bloom_lo: self.def_bloom_lo, def_bloom_hi: self.def_bloom_hi, def_deps: self.def_deps.as_ref().map(Arc::clone) }
        }
        #[inline] pub fn can_reuse_at(&self, added_shift: usize) -> Option<u8> {
            if self.hit_path || self.near_limit || added_shift > MAX_DEPTH_SHIFT as usize { return None; }
            let add = added_shift as u8;
            if self.depth_shift.saturating_add(add) <= MAX_DEPTH_SHIFT { Some(add) } else { None }
        }
        pub fn disjoint_path(&self, path: &[String]) -> bool {
            let Some(touched) = self.touched.as_deref() else { return true; };
            if touched.is_empty() || path.is_empty() { return true; }
            for s in path {
                let h = super::hash_str_bytes(s);
                if (self.bloom & (1u64 << (h & 63))) != 0 && (self.bloom_hi & (1u64 << ((h >> 6) & 63))) != 0 && touched.iter().any(|(th, t)| *th == h && t.as_ref() == s.as_str()) { return false; }
            }
            true
        }
        pub fn validate_defs<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static>(&self, cur_epoch: usize, defs_ptr: usize, defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool) -> bool {
            let Some(arc) = &self.def_deps else { return true; };
            validate_def_slice(cur_epoch, defs_ptr, arc, defs, mm, mp, sd)
        }
    }

    #[derive(Clone, Default)]
    pub struct Obs { pub hit_path: bool, pub near_limit: bool, pub depth_shift: u8, pub bloom: u64, pub bloom_hi: u64, touched: Option<Arc<Vec<(u64, Arc<str>)>>>, pub def_overflow: bool, pub def_origin: usize, pub def_bloom_lo: u64, pub def_bloom_hi: u64, pub def_deps: Option<Arc<Vec<DefDep>>> }

    impl Obs {
        #[inline] pub fn is_context_free(&self) -> bool { !self.hit_path && !self.near_limit }
        #[inline] pub fn is_trivial(&self) -> bool { !self.hit_path && !self.near_limit && self.depth_shift == 0 && self.touched_is_empty() && !self.def_overflow && self.def_deps.is_none() }
        #[inline] pub fn touched_slice(&self) -> Option<&[(u64, Arc<str>)]> { self.touched.as_deref().map(|v| v.as_slice()) }
        #[inline] pub fn touched_is_empty(&self) -> bool { self.touched.as_ref().map_or(true, |v| v.is_empty()) }
        #[inline] pub fn clear_touched(&mut self) { self.bloom = 0; self.bloom_hi = 0; self.touched = None; }
        #[inline] pub fn mark_def_overflow(&mut self) { self.def_overflow = true; self.def_origin = 0; self.def_bloom_lo = 0; self.def_bloom_hi = 0; self.def_deps = None; }
        #[inline] fn has_def(&self, h: u64, b0: u64, b1: u64, name: &str) -> bool {
            if (self.def_bloom_lo & b0) == 0 || (self.def_bloom_hi & b1) == 0 { return false; }
            let Some(rc) = &self.def_deps else { return false; };
            let mut i = rc.len();
            while i > 0 { i -= 1; let (th, tn, _) = &rc[i]; if *th == h && tn.as_ref() == name { return true; } }
            false
        }
        #[inline] fn push_def_interned(&mut self, h: u64, b0: u64, b1: u64, origin: usize, name: &Arc<str>, val: Option<&Stored>) {
            if self.def_overflow { return; }
            if let Some(rc) = &self.def_deps {
                if (self.def_bloom_lo & b0) != 0 && (self.def_bloom_hi & b1) != 0 {
                    let mut i = rc.len();
                    while i > 0 { i -= 1; let (th, tn, _) = &rc[i]; if *th == h && (Arc::ptr_eq(tn, name) || tn.as_ref() == name.as_ref()) { return; } }
                }
                if rc.len() >= MAX_DEF_DEPS { self.mark_def_overflow(); return; }
                if self.def_origin != origin { self.def_origin = 0; }
            } else { self.def_origin = origin; }
            self.def_bloom_lo |= b0; self.def_bloom_hi |= b1;
            Arc::make_mut(self.def_deps.get_or_insert_with(|| Arc::new(Vec::with_capacity(4)))).push((h, Arc::clone(name), val.cloned()));
        }
        #[inline] fn ensure_unique_cap<T: Clone>(rc: &mut Arc<Vec<T>>, extra: usize, cap_limit: usize) -> &mut Vec<T> {
            if Arc::strong_count(rc) > 1 {
                let old = rc.as_slice();
                let mut v = Vec::with_capacity((old.len() + extra).max(8).min(cap_limit));
                v.extend_from_slice(old);
                *rc = Arc::new(v);
            }
            Arc::get_mut(rc).unwrap()
        }
        fn merge_defs_from(&mut self, other: &Obs, retag_origin: Option<usize>) {
            if self.def_overflow { return; }
            if other.def_overflow { self.mark_def_overflow(); return; }
            let Some(orc) = &other.def_deps else { return; };
            if orc.is_empty() { return; }
            let o_orig = retag_origin.unwrap_or(other.def_origin);
            match &self.def_deps {
                None => { self.def_bloom_lo = other.def_bloom_lo; self.def_bloom_hi = other.def_bloom_hi; self.def_origin = o_orig; self.def_deps = Some(Arc::clone(orc)); return; }
                Some(src) if src.is_empty() => { self.def_bloom_lo = other.def_bloom_lo; self.def_bloom_hi = other.def_bloom_hi; self.def_origin = o_orig; self.def_deps = Some(Arc::clone(orc)); return; }
                Some(src) if Arc::ptr_eq(src, orc) => { if self.def_origin != o_orig { self.def_origin = 0; } return; }
                Some(src) if (self.def_bloom_lo & other.def_bloom_lo) == 0 || (self.def_bloom_hi & other.def_bloom_hi) == 0 => {
                    if src.len() + orc.len() > MAX_DEF_DEPS { self.mark_def_overflow(); return; }
                    self.def_bloom_lo |= other.def_bloom_lo; self.def_bloom_hi |= other.def_bloom_hi;
                    if self.def_origin != o_orig { self.def_origin = 0; }
                    Self::ensure_unique_cap(self.def_deps.as_mut().unwrap(), orc.len(), MAX_DEF_DEPS).extend_from_slice(orc); return;
                }
                _ => {}
            }
            if self.def_origin != o_orig { self.def_origin = 0; }
            let (orig_lo, orig_hi, orig_len) = (self.def_bloom_lo, self.def_bloom_hi, self.def_deps.as_ref().unwrap().len());
            let mut cur_len = orig_len;
            let mut dst_made = false;
            for (h, name, val) in orc.iter() {
                let (b0, b1) = (1u64 << (*h & 63), 1u64 << ((*h >> 6) & 63));
                if (orig_lo & b0) != 0 && (orig_hi & b1) != 0 {
                    let slice = &self.def_deps.as_ref().unwrap()[..orig_len];
                    let (mut dup, mut i) = (false, orig_len);
                    while i > 0 { i -= 1; let (th, tn, _) = &slice[i]; if *th == *h && (Arc::ptr_eq(tn, name) || tn.as_ref() == name.as_ref()) { dup = true; break; } }
                    if dup { continue; }
                }
                if cur_len >= MAX_DEF_DEPS { self.mark_def_overflow(); return; }
                self.def_bloom_lo |= b0; self.def_bloom_hi |= b1;
                let dst = if !dst_made { dst_made = true; Self::ensure_unique_cap(self.def_deps.as_mut().unwrap(), orc.len(), MAX_DEF_DEPS) } else { Arc::get_mut(self.def_deps.as_mut().unwrap()).unwrap() };
                dst.push((*h, Arc::clone(name), val.clone()));
                cur_len += 1;
            }
        }
        #[inline] fn push_touched_interned(&mut self, h: u64, name: &Arc<str>) {
            if self.hit_path || self.near_limit { return; }
            let (b0, b1) = (1u64 << (h & 63), 1u64 << ((h >> 6) & 63));
            if let Some(rc) = &self.touched {
                if (self.bloom & b0) != 0 && (self.bloom_hi & b1) != 0 {
                    let mut i = rc.len();
                    while i > 0 { i -= 1; let (th, t) = &rc[i]; if *th == h && (Arc::ptr_eq(t, name) || t.as_ref() == name.as_ref()) { return; } }
                }
                if rc.len() >= MAX_TOUCHED { self.hit_path = true; self.clear_touched(); return; }
            }
            self.bloom |= b0; self.bloom_hi |= b1;
            Self::ensure_unique_cap(self.touched.get_or_insert_with(|| Arc::new(Vec::with_capacity(4))), 1, MAX_TOUCHED).push((h, Arc::clone(name)));
        }
        #[inline] fn merge_from(&mut self, other: &Obs) { self.merge_from_shifted_retag(other, 0, None); }
        fn merge_from_shifted_retag(&mut self, other: &Obs, added_shift: u8, retag_origin: Option<usize>) {
            self.merge_defs_from(other, retag_origin);
            if other.hit_path { self.hit_path = true; }
            if other.near_limit { self.near_limit = true; }
            let total_shift = other.depth_shift.saturating_add(added_shift);
            if total_shift > MAX_DEPTH_SHIFT { self.near_limit = true; } else if total_shift > self.depth_shift { self.depth_shift = total_shift; }
            if self.hit_path || self.near_limit { self.clear_touched(); return; }
            let Some(other_rc) = &other.touched else { return; };
            if other_rc.is_empty() { return; }
            match &self.touched {
                None => { self.bloom = other.bloom; self.bloom_hi = other.bloom_hi; self.touched = Some(Arc::clone(other_rc)); return; }
                Some(self_rc) if self_rc.is_empty() => { self.bloom = other.bloom; self.bloom_hi = other.bloom_hi; self.touched = Some(Arc::clone(other_rc)); return; }
                Some(self_rc) if Arc::ptr_eq(self_rc, other_rc) => { return; }
                Some(self_rc) if (self.bloom & other.bloom) == 0 || (self.bloom_hi & other.bloom_hi) == 0 => {
                    if self_rc.len() + other_rc.len() > MAX_TOUCHED { self.hit_path = true; self.clear_touched(); return; }
                    self.bloom |= other.bloom; self.bloom_hi |= other.bloom_hi;
                    Self::ensure_unique_cap(self.touched.as_mut().unwrap(), other_rc.len(), MAX_TOUCHED).extend_from_slice(other_rc); return;
                }
                _ => {}
            }
            let (orig_lo, orig_hi, orig_len) = (self.bloom, self.bloom_hi, self.touched.as_ref().unwrap().len());
            let mut cur_len = orig_len;
            let mut dst_made = false;
            for (h, name) in other_rc.iter() {
                let (b0, b1) = (1u64 << (*h & 63), 1u64 << ((*h >> 6) & 63));
                if (orig_lo & b0) != 0 && (orig_hi & b1) != 0 {
                    let slice = &self.touched.as_ref().unwrap()[..orig_len];
                    let (mut dup, mut i) = (false, orig_len);
                    while i > 0 { i -= 1; let (th, t) = &slice[i]; if *th == *h && (Arc::ptr_eq(t, name) || t.as_ref() == name.as_ref()) { dup = true; break; } }
                    if dup { continue; }
                }
                if cur_len >= MAX_TOUCHED { self.hit_path = true; self.clear_touched(); return; }
                self.bloom |= b0; self.bloom_hi |= b1;
                let dst = if !dst_made { dst_made = true; Self::ensure_unique_cap(self.touched.as_mut().unwrap(), other_rc.len(), MAX_TOUCHED) } else { Arc::get_mut(self.touched.as_mut().unwrap()).unwrap() };
                dst.push((*h, Arc::clone(name)));
                cur_len += 1;
            }
        }
    }

    #[inline(always)] fn lookup_dc_slot<'a>(dc: &'a super::memo_store::DefLookupCache, cur_epoch: usize, cur_pub_gen: u32, defs_ptr: usize, h: u64, name: &str) -> Option<&'a super::memo_store::DefCacheSlot> {
        if dc.epoch != cur_epoch { return None; }
        let sl = dc.slots.as_deref()?[super::memo_store::DefLookupCache::slot_idx(defs_ptr, h)].as_ref()?;
        if sl.defs_ptr != defs_ptr { return None; }
        if let super::memo_store::DefPayload::Absent(pg) = sl.payload { if pg != 0 && pg != cur_pub_gen { return None; } }
        (sl.name.as_ref() == name).then_some(sl)
    }
    fn check_def_slice<const ALLOW_CLEAR: bool, D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static, S: AsRef<str>>(
        cur_epoch: usize, defs_ptr: usize, deps: &[(u64, S, Option<Stored>)], defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool,
    ) -> Option<u32> {
        let cur_pub_gen = super::dag_defs::pub_gen();
        let (mut miss_mask, mut clear_mask) = (0u32, 0u32);
        let cached_ok = super::memo_store::with_tls(|tls| {
            let dc = tls.def_cache.borrow();
            if dc.epoch != cur_epoch || dc.slots.is_none() { miss_mask = if deps.len() >= 32 { u32::MAX } else { (1u32 << deps.len()) - 1 }; return true; }
            for (i, (h, name_s, mb_val)) in deps.iter().enumerate() {
                match (mb_val.as_ref(), lookup_dc_slot(&dc, cur_epoch, cur_pub_gen, defs_ptr, *h, name_s.as_ref())) {
                    (None, Some(sl)) => if sl.def_val().is_some() { return false; },
                    (Some(sv), Some(sl)) => match sl.def_val() {
                        None => if ALLOW_CLEAR { clear_mask |= 1u32 << i; } else { return false; }
                        Some(actual) if actual.addr == sv.addr => {}
                        Some(actual) => if !sd(actual.get_ref::<V>(), sv.get_ref::<V>()) { return false; }
                    }
                    (_, None) => { miss_mask |= 1u32 << i; }
                }
            }
            true
        });
        if !cached_ok { return None; }
        while miss_mask != 0 {
            let i = miss_mask.trailing_zeros() as usize; miss_mask &= miss_mask - 1;
            let (h, name_s, mb_val) = &deps[i]; let name = name_s.as_ref();
            match mb_val.as_ref() {
                None => if !mm(defs, name) { return None; },
                Some(sv) => if !mp(defs, name, sv.get_ref::<V>()) {
                    let cur_pg = super::dag_defs::pub_gen();
                    if ALLOW_CLEAR && super::memo_store::with_tls(|tls| lookup_dc_slot(&tls.def_cache.borrow(), cur_epoch, cur_pg, defs_ptr, *h, name).is_some_and(|sl| sl.def_val().is_none())) {
                        clear_mask |= 1u32 << i;
                    } else { return None; }
                }
            }
        }
        Some(clear_mask)
    }
    fn validate_def_slice<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static, S: AsRef<str>>(cur_epoch: usize, defs_ptr: usize, deps: &[(u64, S, Option<Stored>)], defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool) -> bool {
        check_def_slice::<false, D, V, S>(cur_epoch, defs_ptr, deps, defs, mm, mp, sd).is_some()
    }
    pub fn reconcile_defs<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static>(cur_epoch: usize, obs: &mut Obs, defs_ptr: usize, defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool) -> bool {
        if obs.def_overflow { return false; }
        let Some(deps) = obs.def_deps.as_deref() else { return true; };
        if obs.def_origin == defs_ptr { return true; }
        let Some(mut clear_mask) = check_def_slice::<true, D, V, Arc<str>>(cur_epoch, defs_ptr, deps, defs, mm, mp, sd) else { obs.mark_def_overflow(); return false; };
        if clear_mask != 0 {
            let vec = Arc::make_mut(obs.def_deps.as_mut().unwrap());
            while clear_mask != 0 { let i = clear_mask.trailing_zeros() as usize; clear_mask &= clear_mask - 1; vec[i].2 = None; }
        }
        obs.def_origin = defs_ptr; true
    }

    pub fn validate_defs<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static>(cur_epoch: usize, defs_ptr: usize, obs: &Obs, defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool) -> bool {
        !obs.def_overflow && obs.def_deps.as_ref().map_or(true, |rc| validate_def_slice(cur_epoch, defs_ptr, rc, defs, mm, mp, sd))
    }
    #[inline] pub fn clone_obs_for_x(obs: &Obs) -> Obs { let mut out = obs.clone(); out.def_origin = 0; out }
    #[inline] pub fn intern_str(table: &mut Option<Box<[Option<(u64, Arc<str>)>]>>, h: u64, name: &str) -> Arc<str> {
        let slots = table.get_or_insert_with(|| vec![None; INTERN_MASK + 1].into_boxed_slice());
        let idx = (h as usize) & INTERN_MASK;
        if let Some((sh, rc)) = &slots[idx] { if *sh == h && rc.as_ref() == name { return Arc::clone(rc); } }
        let rc: Arc<str> = Arc::from(name); slots[idx] = Some((h, Arc::clone(&rc))); rc
    }
    #[inline] pub fn record_def_cached(ctx: &mut Ctx, defs_ptr: usize, h: u64, rc_name: &Arc<str>, val: Option<&Stored>) {
        let (b0, b1) = (1u64 << (h & 63), 1u64 << ((h >> 6) & 63));
        if let Some(top) = ctx.obs.last_mut() { if !top.def_overflow { top.push_def_interned(h, b0, b1, defs_ptr, rc_name, val); } }
        if let Some(rtop) = ctx.res_obs.last_mut() { if !rtop.def_overflow { rtop.push_def_interned(h, b0, b1, defs_ptr, rc_name, val); } }
    }
    #[inline] pub fn record_def(defs_ptr: usize, name: &str, val: Option<Stored>) {
        super::memo_store::with_tls(|tls| {
            if (tls.obs_flags.get() & 1) == 0 { return; }
            let mut ctx = tls.ctx.borrow_mut();
            let (need_o, need_r) = (ctx.obs.last().is_some_and(|t| !t.def_overflow), ctx.res_obs.last().is_some_and(|t| !t.def_overflow));
            if !need_o && !need_r { return; }
            let h = super::hash_str_bytes(name);
            let (b0, b1) = (1u64 << (h & 63), 1u64 << ((h >> 6) & 63));
            let (push_o, push_r) = (need_o && !ctx.obs.last().unwrap().has_def(h, b0, b1, name), need_r && !ctx.res_obs.last().unwrap().has_def(h, b0, b1, name));
            if !push_o && !push_r { return; }
            let rc_name = if let Ok(mut dc) = tls.def_cache.try_borrow_mut() { intern_str(&mut dc.str_intern, h, name) } else { Arc::from(name) };
            if push_o { ctx.obs.last_mut().unwrap().push_def_interned(h, b0, b1, defs_ptr, &rc_name, val.as_ref()); }
            if push_r { ctx.res_obs.last_mut().unwrap().push_def_interned(h, b0, b1, defs_ptr, &rc_name, val.as_ref()); }
            tls.obs_flags.set(ctx.flags());
        });
    }
    pub type AssumedCache = super::FastMap<(usize, usize, u64, u64), (super::Stored, super::Stored, Vec<String>, bool, usize, usize)>;
    pub struct Ctx { pub obs: Vec<Obs>, pub res_obs: Vec<Obs>, pub assumed: Vec<(usize, usize)>, pub assumed_cache: Option<AssumedCache> }
    impl Ctx {
        pub const fn new() -> Self { Self { obs: Vec::new(), res_obs: Vec::new(), assumed: Vec::new(), assumed_cache: None } }
        #[inline(always)] pub fn flags(&self) -> u8 { if self.obs.is_empty() && self.res_obs.is_empty() { 0 } else if self.obs.last().is_some_and(|t| !t.def_overflow) || self.res_obs.last().is_some_and(|t| !t.def_overflow) { 3 } else { 2 } }
    }
    pub struct ResFrame { active: bool }
    impl ResFrame { #[inline] pub fn push() -> Self { super::memo_store::with_ctx(push_res_ctx); Self { active: true } } #[inline] pub fn arm() -> Self { Self { active: true } } #[inline] pub fn disarm(&mut self) { self.active = false; } #[inline] pub fn finish(mut self) -> Obs { self.active = false; super::memo_store::with_ctx(finish_res_ctx) } }
    impl Drop for ResFrame { fn drop(&mut self) { if self.active { super::memo_store::with_ctx(|ctx| { let _ = finish_res_ctx(ctx); }); } } }
    pub struct Frame { active: bool }
    impl Frame { #[inline] pub fn arm() -> Self { Self { active: true } } #[inline] pub fn disarm(&mut self) { self.active = false; } #[inline] pub fn push() -> Self { super::memo_store::with_ctx(push_obs_ctx); Self { active: true } } #[inline] pub fn finish(mut self) -> Obs { self.active = false; super::memo_store::with_ctx(finish_obs_ctx) } }
    impl Drop for Frame { fn drop(&mut self) { if self.active { super::memo_store::with_ctx(|ctx| { let _ = finish_obs_ctx(ctx); }); } } }
    pub struct BothFrame { active: bool, propagate_assumed: bool, cur_depth: usize }
    impl BothFrame { #[inline] pub fn disarm(&mut self) { self.active = false; } #[inline] pub fn push(propagate_assumed: bool, cur_depth: usize) -> Self { super::memo_store::with_ctx(push_both_ctx); Self { active: true, propagate_assumed, cur_depth } } #[inline] pub fn finish(mut self) -> (Obs, bool, usize, usize) { self.active = false; let (p, d) = (self.propagate_assumed, self.cur_depth); super::memo_store::with_ctx(|ctx| finish_both_ctx(ctx, p, d)) } }
    impl Drop for BothFrame { fn drop(&mut self) { if self.active { let (p, d) = (self.propagate_assumed, self.cur_depth); super::memo_store::with_ctx(|ctx| { let _ = finish_both_ctx(ctx, p, d); }); } } }
    #[inline] pub fn mark_assumed_at(depth: usize) { super::memo_store::with_ctx(|ctx| { if let Some(top) = ctx.assumed.last_mut() { if depth < top.0 { top.0 = depth; } if depth > top.1 { top.1 = depth; } } }); }
    #[inline] pub fn mark_assumed_any() { super::memo_store::with_ctx(|ctx| { if let Some(top) = ctx.assumed.last_mut() { top.0 = 0; top.1 = usize::MAX; } }); }
    #[inline] pub fn record_alias(name: &str, hit: bool) {
        super::memo_store::with_tls(|tls| {
            if tls.obs_flags.get() == 0 { return; }
            let mut ctx = tls.ctx.borrow_mut();
            let (need_o, need_r) = (ctx.obs.last().is_some_and(|t| !t.hit_path && !t.near_limit), ctx.res_obs.last().is_some_and(|t| !t.hit_path && !t.near_limit));
            if hit && need_o { let top = ctx.obs.last_mut().unwrap(); top.hit_path = true; top.clear_touched(); }
            let push_o = !hit && need_o;
            if !push_o && !need_r { tls.obs_flags.set(ctx.flags()); return; }
            let h = super::hash_str_bytes(name);
            let arc = if let Ok(mut dc) = tls.def_cache.try_borrow_mut() { intern_str(&mut dc.str_intern, h, name) } else { Arc::from(name) };
            if push_o { ctx.obs.last_mut().unwrap().push_touched_interned(h, &arc); }
            if need_r { ctx.res_obs.last_mut().unwrap().push_touched_interned(h, &arc); }
            tls.obs_flags.set(ctx.flags());
        });
    }
    #[inline] pub fn record_near_limit() { super::memo_store::with_ctx(|ctx| { if let Some(t) = ctx.obs.last_mut() { t.near_limit = true; t.clear_touched(); } if let Some(t) = ctx.res_obs.last_mut() { t.near_limit = true; t.clear_touched(); } }); }
    #[inline] pub fn can_reuse_at(obs: &Obs, added_shift: usize) -> Option<u8> { if !obs.is_context_free() || added_shift > MAX_DEPTH_SHIFT as usize { None } else { let a = added_shift as u8; (obs.depth_shift.saturating_add(a) <= MAX_DEPTH_SHIFT).then_some(a) } }

    #[inline] pub fn can_reuse_direct(obs: &Obs, added_shift: usize) -> Option<u8> {
        if obs.near_limit || added_shift > MAX_DEPTH_SHIFT as usize { return None; }
        let add = added_shift as u8;
        if obs.depth_shift.saturating_add(add) <= MAX_DEPTH_SHIFT { Some(add) } else { None }
    }
    #[inline] pub fn propagate_shifted_ctx_retag(ctx: &mut Ctx, obs: &Obs, added_shift: u8, retag_origin: Option<usize>) {
        if (ctx.obs.is_empty() && ctx.res_obs.is_empty()) || (added_shift == 0 && obs.is_trivial()) { return; }
        if let Some(top) = ctx.obs.last_mut() { if !(top.def_overflow && top.hit_path && top.near_limit) { top.merge_from_shifted_retag(obs, added_shift, retag_origin); } }
        if let Some(rtop) = ctx.res_obs.last_mut() { rtop.merge_from_shifted_retag(obs, added_shift, retag_origin); }
    }
    #[inline] pub fn propagate_shifted_ctx(ctx: &mut Ctx, obs: &Obs, added_shift: u8) { propagate_shifted_ctx_retag(ctx, obs, added_shift, None); }
    #[inline] pub fn push_both_ctx(ctx: &mut Ctx) { ctx.assumed.push((usize::MAX, 0)); ctx.obs.push(Obs::default()); }
    #[inline] pub fn finish_both_ctx(ctx: &mut Ctx, propagate_assumed: bool, cur_depth: usize) -> (Obs, bool, usize, usize) {
        let obs = ctx.obs.pop().unwrap_or_default();
        if let Some(parent) = ctx.obs.last_mut() { parent.merge_from(&obs); }
        let (min_d, max_d) = ctx.assumed.pop().unwrap_or((usize::MAX, 0));
        let external = min_d < cur_depth;
        if external && propagate_assumed {
            if let Some(parent) = ctx.assumed.last_mut() { if min_d < parent.0 { parent.0 = min_d; } if max_d > parent.1 { parent.1 = max_d; } }
        }
        if let Some(ac) = ctx.assumed_cache.as_mut() {
            if ctx.assumed.is_empty() { ac.clear(); } else if !ac.is_empty() && max_d >= cur_depth { ac.retain(|_, v| v.5 < cur_depth); }
        }
        (obs, external, min_d, max_d)
    }
    #[inline] pub fn push_res_ctx(ctx: &mut Ctx) { ctx.obs.push(Obs { hit_path: true, near_limit: true, def_overflow: true, ..Obs::default() }); ctx.res_obs.push(Obs::default()); }
    #[inline] pub fn finish_res_ctx(ctx: &mut Ctx) -> Obs {
        let _ = ctx.obs.pop();
        let robs = ctx.res_obs.pop().unwrap_or_default();
        if let Some(parent) = ctx.obs.last_mut() { parent.merge_from(&robs); }
        if let Some(rparent) = ctx.res_obs.last_mut() { rparent.merge_from(&robs); }
        robs
    }
    #[inline] pub fn push_obs_ctx(ctx: &mut Ctx) { ctx.obs.push(Obs::default()); }
    #[inline] pub fn finish_obs_ctx(ctx: &mut Ctx) -> Obs {
        let obs = ctx.obs.pop().unwrap_or_default();
        if let Some(parent) = ctx.obs.last_mut() { parent.merge_from(&obs); }
        obs
    }
    #[inline] pub fn propagate_shifted_retag(obs: &Obs, added_shift: u8, retag_origin: Option<usize>) {
        if added_shift == 0 && obs.is_trivial() { return; }
        super::memo_store::with_ctx(|ctx| propagate_shifted_ctx_retag(ctx, obs, added_shift, retag_origin));
    }
    #[inline] pub fn propagate_shifted(obs: &Obs, added_shift: u8) { propagate_shifted_retag(obs, added_shift, None); }
    #[inline] pub fn propagate(obs: &Obs) { propagate_shifted_retag(obs, 0, None); }
    pub fn clear() {
        super::memo_store::with_ctx(|ctx| {
            ctx.obs.clear(); ctx.res_obs.clear(); ctx.assumed.clear();
            if let Some(ac) = ctx.assumed_cache.as_mut() { ac.clear(); }
        });
    }
}

mod dag_defs {
    use super::{hash_str_bytes, memo_store, FastMap, Stored};
    use std::ops::Deref;
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use std::sync::{Arc, OnceLock, RwLock};

    const SHARDS: usize = 64;
    pub struct DagDefs {
        shards: Box<[RwLock<FastMap<String, Stored>>]>,
        by_owner: RwLock<FastMap<String, Vec<(String, Stored)>>>,
        has_global: AtomicBool,
    }
    impl DagDefs {
        fn new() -> Self {
            Self {
                shards: (0..SHARDS).map(|_| RwLock::new(FastMap::default())).collect::<Vec<_>>().into_boxed_slice(),
                by_owner: RwLock::new(FastMap::default()),
                has_global: AtomicBool::new(false),
            }
        }
        fn clear_all(&self) {
            for lock in self.shards.iter() { if let Ok(mut g) = lock.write() { *g = FastMap::default(); } }
            if let Ok(mut g) = self.by_owner.write() { *g = FastMap::default(); }
            self.has_global.store(false, Ordering::Relaxed);
        }
    }
    static DAG_ACTIVE: AtomicBool = AtomicBool::new(false);
    static DAG_GEN: AtomicUsize = AtomicUsize::new(0);
    static DAG_PUB_GEN: AtomicUsize = AtomicUsize::new(1);
    static ACTIVE: OnceLock<RwLock<Option<Arc<DagDefs>>>> = OnceLock::new();
    #[inline] fn active_lock() -> &'static RwLock<Option<Arc<DagDefs>>> { ACTIVE.get_or_init(|| RwLock::new(None)) }
    #[inline(always)] pub fn is_active() -> bool { DAG_ACTIVE.load(Ordering::Relaxed) }
    #[inline(always)] pub fn pub_gen() -> u32 { (DAG_PUB_GEN.load(Ordering::Acquire) as u32) | 1 }
    #[inline(always)] fn bump_pub_gen() { DAG_PUB_GEN.fetch_add(2, Ordering::Release); }
    #[inline] fn with_current<R>(f: impl FnOnce(&DagDefs) -> R) -> Option<R> {
        if !DAG_ACTIVE.load(Ordering::Acquire) { return None; }
        let gen = DAG_GEN.load(Ordering::Acquire);
        memo_store::with_tls(|tls| {
            if tls.dag_gen.get() != gen {
                let cur = active_lock().read().ok().and_then(|g| g.clone());
                *tls.dag_ref.borrow_mut() = cur;
                tls.dag_gen.set(gen);
            }
            tls.dag_ref.borrow().as_deref().map(f)
        })
    }
    pub fn with_scope<R>(body: impl Fn() -> R) -> R {
        struct Guard { prev: Option<Arc<DagDefs>>, cur: Arc<DagDefs> }
        impl Drop for Guard {
            fn drop(&mut self) {
                self.cur.clear_all();
                let has_prev = self.prev.is_some();
                if let Ok(mut g) = active_lock().write() { *g = self.prev.take(); }
                DAG_GEN.fetch_add(1, Ordering::Release);
                bump_pub_gen();
                DAG_ACTIVE.store(has_prev, Ordering::Release);
                memo_store::with_tls(|tls| { tls.dag_gen.set(0); *tls.dag_ref.borrow_mut() = None; });
            }
        }
        let cur = Arc::new(DagDefs::new());
        let prev = active_lock().write().ok().and_then(|mut g| g.replace(Arc::clone(&cur)));
        DAG_GEN.fetch_add(1, Ordering::Release);
        bump_pub_gen();
        DAG_ACTIVE.store(true, Ordering::Release);
        memo_store::with_tls(|tls| { tls.dag_gen.set(0); *tls.dag_ref.borrow_mut() = None; });
        let _guard = Guard { prev, cur };
        body()
    }
    pub fn publish<A: Clone, V: Deref + Clone + 'static>(get_key: impl Fn(A) -> String, get_val: impl Fn(A) -> V, items: Vec<A>) {
        if items.is_empty() { return; }
        let _ = with_current(|d| {
            let mut owner_batch: Vec<(String, String, Stored)> = Vec::new();
            let mut by_shard: [Vec<(String, Stored)>; SHARDS] = std::array::from_fn(|_| Vec::new());
            let mut saw_global = false;
            for item in items {
                let k = get_key(item.clone());
                if k.starts_with("#global#") { saw_global = true; }
                let sv = Stored::new(get_val(item));
                if let Some(after_hash) = k.rfind('#').map(|i| i + 1) {
                    for (rel, _) in k[after_hash..].match_indices('.') {
                        let dot = after_hash + rel;
                        owner_batch.push((k[..dot].to_owned(), k[dot + 1..].to_owned(), sv.clone()));
                    }
                }
                let h = hash_str_bytes(&k);
                by_shard[((h ^ (h >> 16)) as usize) & (SHARDS - 1)].push((k, sv));
            }
            for (i, batch) in by_shard.into_iter().enumerate() {
                if !batch.is_empty() { if let Ok(mut g) = d.shards[i].write() { for (k, v) in batch { g.insert(k, v); } } }
            }
            if saw_global { d.has_global.store(true, Ordering::Release); }
            if !owner_batch.is_empty() {
                if let Ok(mut g) = d.by_owner.write() {
                    for (owner, rest, sv) in owner_batch {
                        let list = g.entry(owner).or_default();
                        if let Some(slot) = list.iter_mut().find(|(r, _)| *r == rest) { slot.1 = sv; } else { list.push((rest, sv)); }
                    }
                }
            }
            bump_pub_gen();
        });
    }
    #[inline] pub fn lookup<V: Clone + 'static>(key: &str) -> Option<V> {
        let b = key.as_bytes();
        if b.is_empty() || (b[0] != b'#' && !key.starts_with("@base##")) { return None; }
        let is_global = key.starts_with("#global#");
        with_current(|d| {
            if is_global && !d.has_global.load(Ordering::Acquire) { return None; }
            let h = hash_str_bytes(key);
            let idx = ((h ^ (h >> 16)) as usize) & (SHARDS - 1);
            d.shards[idx].read().ok().and_then(|g| g.get(key).map(|s| s.get::<V>()))
        }).flatten()
    }
    pub fn members<V: Clone + 'static, R>(mk: impl Fn(String, V) -> R, owner: &str) -> Vec<R> {
        let b = owner.as_bytes();
        if b.is_empty() || (b[0] != b'#' && !owner.starts_with("@base##")) { return Vec::new(); }
        with_current(|d| d.by_owner.read().ok().and_then(|g| g.get(owner).map(|list| list.iter().map(|(r, s)| mk(r.clone(), s.get::<V>())).collect()))).flatten().unwrap_or_default()
    }
}

mod memo_store {
    use super::{clear_map, context_obs, deref_addr, hash_str_bytes, push_x2, DynVal, FastMap, InlineAny, InlineVTable, PromotedEntry, Stored};
    use std::cell::{Cell, RefCell};
    use std::ops::Deref;
    use std::rc::Rc;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Arc, OnceLock, RwLock};
    pub struct SharedMapKeyObs { pub epoch: usize, pub slots: [FastMap<String, Vec<MapKeyObsEntry>>; 8] }
    static SHARED_MKO: OnceLock<RwLock<SharedMapKeyObs>> = OnceLock::new();
    #[inline] pub fn shared_mko() -> &'static RwLock<SharedMapKeyObs> { SHARED_MKO.get_or_init(|| RwLock::new(SharedMapKeyObs { epoch: 0, slots: Default::default() })) }

    pub const SHARD_N: usize = 256;
    pub struct SharedResEntry { pub input: Stored, pub obs: context_obs::SharedObs, pub result: Stored }
    pub struct SharedMemResEntry { pub name: Arc<str>, pub input: Stored, pub obs: context_obs::SharedObs, pub result: Stored }
    pub struct SharedRelEntry { pub src: Stored, pub dst: Stored, pub obs: context_obs::SharedObs, pub cond_depth: usize, pub depth: usize, pub value: bool }
    #[derive(Default)]
    pub struct SharedShard {
        pub epoch: usize,
        pub x_res: FastMap<u64, [Option<Arc<SharedResEntry>>; 2]>,
        pub x_mres: FastMap<(u64, usize), [Option<Arc<SharedMemResEntry>>; 2]>,
        pub x_rel: FastMap<(usize, u64), [Option<Arc<SharedRelEntry>>; 2]>,
    }
    static SHARED_X: OnceLock<Box<[RwLock<SharedShard>]>> = OnceLock::new();
    #[inline] pub fn shared_x() -> &'static [RwLock<SharedShard>] { SHARED_X.get_or_init(|| (0..SHARD_N).map(|_| RwLock::new(SharedShard::default())).collect::<Vec<_>>().into_boxed_slice()) }
    #[inline(always)] pub fn shard_idx(h: u64) -> usize { ((h ^ (h >> 16)) as usize) & (SHARD_N - 1) }
    #[inline] fn with_shard_mut(cur_epoch: usize, h: u64, f: impl FnOnce(&mut SharedShard)) {
        if let Ok(mut g) = shared_x()[shard_idx(h)].try_write() { if g.epoch != cur_epoch { g.epoch = cur_epoch; g.x_res.clear(); g.x_mres.clear(); g.x_rel.clear(); } f(&mut g); }
    }
    #[inline] pub fn shared_x_put_res(cur_epoch: usize, h: u64, entry: SharedResEntry) { with_shard_mut(cur_epoch, h, |g| push_x2(&mut g.x_res, h, Arc::new(entry), 128)); }
    #[inline] pub fn shared_x_put_mres(cur_epoch: usize, nh: u64, site_u: usize, entry: SharedMemResEntry) { with_shard_mut(cur_epoch, nh, |g| push_x2(&mut g.x_mres, (nh, site_u), Arc::new(entry), 128)); }
    #[inline] pub fn shared_x_put_rel(cur_epoch: usize, mode_bits: usize, nh: u64, entry: SharedRelEntry) { with_shard_mut(cur_epoch, nh, |g| push_x2(&mut g.x_rel, (mode_bits, nh), Arc::new(entry), 256)); }

    pub static EPOCH: AtomicUsize = AtomicUsize::new(0);

    pub struct ResPayload { pub input: Stored, pub obs: context_obs::Obs, pub result: Stored, pub reconciled: bool, pub promoted: std::sync::atomic::AtomicBool }
    impl ResPayload {
        #[inline] pub fn for_input<T: Deref + Clone + 'static>(self: Rc<Self>, input: &T, ptr: usize) -> Rc<Self> {
            if self.input.addr == ptr { self } else { Rc::new(Self { input: Stored::new(input.clone()), obs: self.obs.clone(), result: self.result.clone(), reconciled: self.reconciled, promoted: std::sync::atomic::AtomicBool::new(true) }) }
        }
    }
    impl PromotedEntry for Rc<ResPayload> { #[inline(always)] fn is_promoted(&self) -> bool { self.promoted.load(Ordering::Relaxed) } #[inline(always)] fn clear_promoted(&self) { self.promoted.store(false, Ordering::Relaxed); } #[inline(always)] fn same_entry_key(&self, o: &Self) -> bool { self.input.addr == o.input.addr } }
    pub struct MemResPayload { pub name: Box<str>, pub input: Stored, pub obs: context_obs::Obs, pub result: Stored, pub reconciled: bool, pub promoted: std::sync::atomic::AtomicBool }
    impl MemResPayload { #[inline] pub fn for_input<T: Deref + Clone + 'static>(self: Rc<Self>, input: &T, ptr: usize) -> Rc<Self> { if self.input.addr == ptr { self } else { Rc::new(Self { name: self.name.clone(), input: Stored::new(input.clone()), obs: self.obs.clone(), result: self.result.clone(), reconciled: self.reconciled, promoted: std::sync::atomic::AtomicBool::new(true) }) } } }
    impl PromotedEntry for Rc<MemResPayload> { #[inline(always)] fn is_promoted(&self) -> bool { self.promoted.load(Ordering::Relaxed) } #[inline(always)] fn clear_promoted(&self) { self.promoted.store(false, Ordering::Relaxed); } #[inline(always)] fn same_entry_key(&self, o: &Self) -> bool { self.input.addr == o.input.addr && self.name == o.name } }
    pub struct RelPayload { pub src: Stored, pub dst: Stored, pub obs: context_obs::Obs, pub cond_depth: usize, pub depth: usize, pub value: bool, pub reconciled: bool, pub promoted: std::sync::atomic::AtomicBool }
    impl RelPayload { #[inline] pub fn for_pair<T: Deref + Clone + 'static>(self: Rc<Self>, src: &T, sp: usize, dst: &T, dp: usize) -> Rc<Self> { if self.src.addr == sp && self.dst.addr == dp { self } else { Rc::new(Self { src: Stored::new(src.clone()), dst: Stored::new(dst.clone()), obs: self.obs.clone(), cond_depth: self.cond_depth, depth: self.depth, value: self.value, reconciled: self.reconciled, promoted: std::sync::atomic::AtomicBool::new(true) }) } } }
    impl PromotedEntry for Rc<RelPayload> { #[inline(always)] fn is_promoted(&self) -> bool { self.promoted.load(Ordering::Relaxed) } #[inline(always)] fn clear_promoted(&self) { self.promoted.store(false, Ordering::Relaxed); } #[inline(always)] fn same_entry_key(&self, o: &Self) -> bool { self.src.addr == o.src.addr && self.dst.addr == o.dst.addr } }
    pub struct ResPtrEntry { pub defs_ptr: usize, pub input_ptr: usize, pub payload: Rc<ResPayload> }
    pub struct MemResPtrEntry { pub defs_ptr: usize, pub name_h: u64, pub site_u: u32, pub input_tag: u32, pub payload: Rc<MemResPayload> }
    pub struct RelFastEntry { pub defs_ptr: usize, pub pair_tag: u64, pub mode_bits: u32, pub payload: Rc<RelPayload> }
    #[inline(always)] pub fn rel_pair_tag(sp: usize, dp: usize) -> u64 { (sp as u64).rotate_left(17) ^ (dp as u64) }
    pub struct TypeValEntry { pub _input: Stored, pub value: DynVal }
    pub struct CmpEntry { pub subject: Stored, pub matching: bool, pub depth: i64, pub path: Vec<String>, pub ty: Stored, pub obs: context_obs::Obs, pub value: bool }
    pub struct ExpEntry { pub matching: bool, pub depth: i64, pub path: Vec<String>, pub ty: Stored, pub obs: context_obs::Obs, pub result: Stored }
    pub struct StepEntry { pub input: Stored, pub depth: usize, pub path: Vec<String>, pub obs: context_obs::Obs, pub result: Stored }
    pub struct RelEntry { pub _src: Stored, pub _dst: Stored, pub obs: context_obs::Obs, pub value: bool }
    pub struct ScopedEntry { pub src: Stored, pub dst: Stored, pub path: Vec<String>, pub obs: context_obs::Obs, pub value: bool }
    pub struct MapKeyObsEntry { pub ptrs: Vec<(usize, Stored)>, pub value: DynVal }
    pub enum DefPayload { Absent(u32), Present(Stored, Option<InlineAny<1>>) }
    pub struct DefCacheSlot { pub defs_ptr: usize, pub name: Arc<str>, pub payload: DefPayload }
    impl DefCacheSlot { #[inline(always)] pub fn def_val(&self) -> Option<&Stored> { match &self.payload { DefPayload::Present(sv, _) => Some(sv), DefPayload::Absent(_) => None } } }
    const _: () = assert!(std::mem::size_of::<Option<DefCacheSlot>>() == 64);
    #[derive(Default)]
    pub struct DefLookupCache { pub epoch: usize, pub live_defs: Vec<(usize, Stored)>, pub slots: Option<Box<[Option<DefCacheSlot>]>>, pub dirty: Vec<u16>, pub str_intern: Option<Box<[Option<(u64, Arc<str>)>]>> }
    impl DefLookupCache {
        pub const fn new() -> Self { Self { epoch: 0, live_defs: Vec::new(), slots: None, dirty: Vec::new(), str_intern: None } }
        pub fn clear(&mut self) { self.live_defs.clear(); self.dirty.clear(); self.slots = None; self.str_intern = None; }
        pub fn clear_in_place(&mut self) { self.live_defs.clear(); if let Some(s) = &mut self.slots { for &i in &self.dirty { s[i as usize] = None; } } self.dirty.clear(); }
        #[inline] pub fn slot_idx(defs_ptr: usize, h: u64) -> usize { ((defs_ptr >> 4).wrapping_mul(0x9e37_79b9) ^ (h as usize)) & 16383 }
    }

    pub const RES_PTR_MASK: usize = 8191;
    pub const MRES_PTR_MASK: usize = 2047;
    pub const REL_FAST_MASK: usize = 16383;
    pub const TYPE_META_MASK: usize = 32767;
    pub const FLAG_HAS_HASH: u32 = 1u32 << 31;
    #[inline(always)] pub fn res_ptr_idx(defs_ptr: usize, input_ptr: usize) -> usize { ((defs_ptr >> 4) ^ ((input_ptr >> 4).wrapping_mul(0x9e37_79b9))) & RES_PTR_MASK }
    #[inline(always)] pub fn mres_ptr_idx(defs_ptr: usize, input_ptr: usize, name_h: u64, site_u: usize) -> usize { ((defs_ptr >> 4) ^ ((input_ptr >> 4).wrapping_mul(0x9e37_79b9)) ^ (name_h as usize) ^ site_u.wrapping_mul(0x517c_c1b7)) & MRES_PTR_MASK }
    #[inline(always)] pub fn rel_fast_idx(defs_ptr: usize, mode_bits: usize, src_ptr: usize, dst_ptr: usize) -> usize { ((defs_ptr >> 4) ^ mode_bits.wrapping_mul(0x517c_c1b7) ^ ((src_ptr >> 4).wrapping_mul(0x9e37_79b9)) ^ ((dst_ptr >> 4).wrapping_mul(0xbf58_476d))) & REL_FAST_MASK }
    #[inline(always)] pub fn ptr_slot_idx(ptr: usize, mask: usize) -> usize { ((ptr >> 4).wrapping_mul(0x9e37_79b9)) & mask }

    #[derive(Clone, Copy)]
    pub struct TypeMetaSlot { pub addr: usize, pub raw: u64, pub step_hash: i32, pub known: u32, pub values: u32 }
    const _: () = assert!(std::mem::size_of::<TypeMetaSlot>() == 32);
    pub struct TypeMetaCache { pub epoch: usize, pub vtable: Option<&'static InlineVTable>, pub slots: Option<Box<[TypeMetaSlot]>>, pub dirty: Vec<u16> }
    impl TypeMetaCache {
        pub const fn new() -> Self { Self { epoch: 0, vtable: None, slots: None, dirty: Vec::new() } }
        pub fn clear(&mut self, next_epoch: usize) {
            if let (Some(vt), Some(slots)) = (self.vtable, self.slots.as_mut()) {
                for &i in &self.dirty { let sl = &mut slots[i as usize]; if sl.addr != 0 { sl.addr = 0; unsafe { (vt.drop_fn)(&mut sl.raw as *mut u64 as *mut u8); } } }
            }
            self.dirty.clear(); self.slots = None; self.vtable = None; self.epoch = next_epoch;
        }
        pub fn trim_if_full(&mut self) {
            if self.dirty.len() < 12288 { return; }
            if let (Some(vt), Some(slots)) = (self.vtable, self.slots.as_mut()) {
                for &i in &self.dirty { let sl = &mut slots[i as usize]; if sl.addr != 0 { sl.addr = 0; unsafe { (vt.drop_fn)(&mut sl.raw as *mut u64 as *mut u8); } } }
            }
            self.dirty.clear();
        }
        #[inline] fn ensure_slot<T: Deref + Clone + 'static>(&mut self, cur_epoch: usize, idx: usize) -> Option<(&mut TypeMetaSlot, &mut Vec<u16>)> {
            if std::mem::size_of::<T>() > 8 || std::mem::align_of::<T>() > 8 { return None; }
            if self.epoch != cur_epoch { self.clear(cur_epoch); }
            let tid = std::any::TypeId::of::<T>();
            if let Some(vt) = self.vtable { if vt.type_id != tid { return None; } } else {
                unsafe fn clone_t<U: Clone>(s: *const u8, d: *mut u8) { std::ptr::write(d as *mut U, (&*(s as *const U)).clone()); }
                unsafe fn drop_t<U>(p: *mut u8) { std::ptr::drop_in_place(p as *mut U); }
                self.vtable = Some(const { &InlineVTable { type_id: std::any::TypeId::of::<T>(), is_boxed: false, clone_fn: clone_t::<T>, drop_fn: drop_t::<T> } });
            }
            let slots = self.slots.get_or_insert_with(|| vec![TypeMetaSlot { addr: 0, raw: 0, step_hash: 0, known: 0, values: 0 }; TYPE_META_MASK + 1].into_boxed_slice());
            Some((&mut slots[idx], &mut self.dirty))
        }
        #[inline] pub fn set_flag<T: Deref + Clone + 'static>(&mut self, cur_epoch: usize, ty: &T, bit: u32, val: bool) {
            let ptr = deref_addr(ty);
            let idx = ptr_slot_idx(ptr, TYPE_META_MASK);
            let Some((sl, dirty)) = self.ensure_slot::<T>(cur_epoch, idx) else { return; };
            if sl.addr == ptr { sl.known |= bit; if val { sl.values |= bit; } else { sl.values &= !bit; } return; }
            if sl.addr != 0 { unsafe { std::ptr::drop_in_place(&mut sl.raw as *mut u64 as *mut T); } } else { dirty.push(idx as u16); }
            unsafe { std::ptr::write(&mut sl.raw as *mut u64 as *mut T, ty.clone()); }
            sl.addr = ptr; sl.known = bit; sl.values = if val { bit } else { 0 };
        }
        #[inline] pub fn set_hash<T: Deref + Clone + 'static>(&mut self, cur_epoch: usize, ty: &T, h32: i32) {
            let ptr = deref_addr(ty);
            let idx = ptr_slot_idx(ptr, TYPE_META_MASK);
            let Some((sl, dirty)) = self.ensure_slot::<T>(cur_epoch, idx) else { return; };
            if sl.addr == ptr { sl.step_hash = h32; sl.known |= FLAG_HAS_HASH; return; }
            if sl.addr != 0 { unsafe { std::ptr::drop_in_place(&mut sl.raw as *mut u64 as *mut T); } } else { dirty.push(idx as u16); }
            unsafe { std::ptr::write(&mut sl.raw as *mut u64 as *mut T, ty.clone()); }
            sl.addr = ptr; sl.step_hash = h32; sl.known = FLAG_HAS_HASH; sl.values = 0;
        }
    }
    impl Drop for TypeMetaCache { fn drop(&mut self) { self.clear(0); } }

    #[derive(Default)]
    pub struct ThreadMemo {
        pub epoch: usize,
        pub mko_extra_mask: u8,
        pub live_defs: Vec<(usize, Stored)>,
        pub res_ptr: Option<Box<[Option<ResPtrEntry>]>>, pub res_ptr_dirty: Vec<u16>,
        pub mres_ptr: Option<Box<[Option<MemResPtrEntry>]>>, pub mres_ptr_dirty: Vec<u16>,
        pub rel_fast: Option<Box<[Option<RelFastEntry>]>>, pub rel_fast_dirty: Vec<u16>,
        pub resolutions: FastMap<(usize, u64), Vec<Rc<ResPayload>>>,
        pub x_resolutions: FastMap<u64, [Option<Rc<ResPayload>>; 3]>,
        pub member_resolutions: FastMap<(usize, u64, usize), Vec<Rc<MemResPayload>>>,
        pub x_member_resolutions: FastMap<(u64, usize), [Option<Rc<MemResPayload>>; 3]>,
        pub type_values: FastMap<(usize, usize), TypeValEntry>,
        pub map_key_obs: [FastMap<String, Vec<MapKeyObsEntry>>; 8],
        pub comparisons: FastMap<(usize, u64, u64, usize), Vec<CmpEntry>>,
        pub expansions: FastMap<(usize, u64), Vec<ExpEntry>>,
        pub x_expansions: FastMap<u64, Vec<ExpEntry>>,
        pub steps: FastMap<(usize, bool, u64, usize), Vec<StepEntry>>,
        pub x_steps: FastMap<(bool, u64, usize), Vec<StepEntry>>,
        pub x_relations: FastMap<(usize, u64), [Option<Rc<RelPayload>>; 3]>,
        pub rel_map: FastMap<(usize, usize, usize, usize), RelEntry>,
        pub rel_ctx_free: FastMap<(usize, usize, usize, usize), Rc<RelPayload>>,
        pub rel_named_ctx: FastMap<(usize, usize, u64), Vec<Rc<RelPayload>>>,
        pub scoped_map: FastMap<(usize, usize, u64, u64), Vec<ScopedEntry>>,
    }

    impl ThreadMemo {
        #[inline] pub fn sync_epoch(&mut self, cur_epoch: usize) { if self.epoch != cur_epoch { self.clear_all(); self.shrink_all(); self.epoch = cur_epoch; } }
        #[inline] pub fn keep_defs<D: Deref + Clone + 'static>(&mut self, defs_ptr: usize, defs: &D) {
            if self.live_defs.last().is_some_and(|(p, _)| *p == defs_ptr) { return; }
            if self.live_defs.iter().rev().any(|(p, _)| *p == defs_ptr) { return; }
            self.live_defs.push((defs_ptr, Stored::new(defs.clone())));
        }
        #[inline] pub fn put_res_ptr(&mut self, idx: usize, entry: ResPtrEntry) { let s = self.res_ptr.get_or_insert_with(|| (0..=RES_PTR_MASK).map(|_| None).collect::<Vec<_>>().into_boxed_slice()); if s[idx].is_none() { self.res_ptr_dirty.push(idx as u16); } s[idx] = Some(entry); }
        #[inline] pub fn put_mres_ptr(&mut self, idx: usize, entry: MemResPtrEntry) { let s = self.mres_ptr.get_or_insert_with(|| (0..=MRES_PTR_MASK).map(|_| None).collect::<Vec<_>>().into_boxed_slice()); if s[idx].is_none() { self.mres_ptr_dirty.push(idx as u16); } s[idx] = Some(entry); }
        #[inline] pub fn put_rel_fast(&mut self, idx: usize, entry: RelFastEntry) { let s = self.rel_fast.get_or_insert_with(|| (0..=REL_FAST_MASK).map(|_| None).collect::<Vec<_>>().into_boxed_slice()); if s[idx].is_none() { self.rel_fast_dirty.push(idx as u16); } s[idx] = Some(entry); }
        pub fn trim_per_defs(&mut self) {
            if !self.live_defs.is_empty() { self.live_defs.clear(); }
            if !self.res_ptr_dirty.is_empty() { if let Some(s) = &mut self.res_ptr { for &i in &self.res_ptr_dirty { s[i as usize] = None; } } self.res_ptr_dirty.clear(); }
            if !self.mres_ptr_dirty.is_empty() { if let Some(s) = &mut self.mres_ptr { for &i in &self.mres_ptr_dirty { s[i as usize] = None; } } self.mres_ptr_dirty.clear(); }
            if !self.rel_fast_dirty.is_empty() { if let Some(s) = &mut self.rel_fast { for &i in &self.rel_fast_dirty { s[i as usize] = None; } } self.rel_fast_dirty.clear(); }
            clear_map(&mut self.resolutions); clear_map(&mut self.member_resolutions); clear_map(&mut self.comparisons);
            clear_map(&mut self.expansions); clear_map(&mut self.steps);
            clear_map(&mut self.rel_map); clear_map(&mut self.rel_ctx_free); clear_map(&mut self.rel_named_ctx); clear_map(&mut self.scoped_map); clear_map(&mut self.map_key_obs[0]);
            let mut mask = self.mko_extra_mask;
            if mask != 0 {
                self.mko_extra_mask = 0;
                while mask != 0 {
                    let s = mask.trailing_zeros() as usize; mask &= mask - 1;
                    for b in self.map_key_obs[s].values_mut() { for e in b.iter_mut() { e.ptrs.truncate(1); } }
                }
            }
        }
        fn clear_all(&mut self) {
            self.trim_per_defs();
            self.res_ptr = None; self.mres_ptr = None; self.rel_fast = None; self.res_ptr_dirty.clear(); self.mres_ptr_dirty.clear(); self.rel_fast_dirty.clear();
            self.x_resolutions.clear(); self.x_member_resolutions.clear();
            self.type_values.clear();
            for map in &mut self.map_key_obs { map.clear(); }
            self.x_expansions.clear(); self.x_steps.clear(); self.x_relations.clear();
        }
        fn shrink_all(&mut self) {
            self.live_defs.shrink_to_fit();
            self.resolutions.shrink_to_fit(); self.x_resolutions.shrink_to_fit();
            self.member_resolutions.shrink_to_fit(); self.x_member_resolutions.shrink_to_fit();
            self.type_values.shrink_to_fit();
            for map in &mut self.map_key_obs { map.shrink_to_fit(); }
            self.comparisons.shrink_to_fit(); self.expansions.shrink_to_fit(); self.x_expansions.shrink_to_fit();
            self.steps.shrink_to_fit(); self.x_steps.shrink_to_fit();
            self.x_relations.shrink_to_fit();
            self.rel_map.shrink_to_fit(); self.rel_ctx_free.shrink_to_fit(); self.rel_named_ctx.shrink_to_fit(); self.scoped_map.shrink_to_fit();
        }
    }

    pub struct ScopedFrame { pub map: FastMap<usize, (Stored, DynVal)> }
    pub struct TlsState { pub obs_flags: Cell<u8>, pub has_overlay: Cell<bool>, pub dag_gen: Cell<usize>, pub dag_ref: RefCell<Option<Arc<super::dag_defs::DagDefs>>>, pub memo: RefCell<Option<Box<ThreadMemo>>>, pub overlay: RefCell<Option<Rc<ThreadMemo>>>, pub snap_pool: RefCell<Option<ThreadMemo>>, pub ctx: RefCell<context_obs::Ctx>, pub type_meta: RefCell<TypeMetaCache>, pub def_cache: RefCell<DefLookupCache>, pub scoped_stack: RefCell<Vec<ScopedFrame>>, pub scoped_pool: RefCell<Vec<ScopedFrame>> }
    struct TlsDropGuard(*mut TlsState);
    impl Drop for TlsDropGuard { fn drop(&mut self) { if !self.0.is_null() { let _ = TLS_PTR.try_with(|c| c.set(std::ptr::null_mut())); unsafe { drop(Box::from_raw(self.0)); } } } }
    thread_local! {
        static TLS_PTR: Cell<*mut TlsState> = const { Cell::new(std::ptr::null_mut()) };
        static TLS_DROP: Cell<TlsDropGuard> = const { Cell::new(TlsDropGuard(std::ptr::null_mut())) };
    }
    #[cold] #[inline(never)] fn init_tls_ptr() -> *mut TlsState {
        let p = Box::into_raw(Box::new(TlsState { obs_flags: Cell::new(0), has_overlay: Cell::new(false), dag_gen: Cell::new(0), dag_ref: RefCell::new(None), memo: RefCell::new(None), overlay: RefCell::new(None), snap_pool: RefCell::new(None), ctx: RefCell::new(context_obs::Ctx::new()), type_meta: RefCell::new(TypeMetaCache::new()), def_cache: RefCell::new(DefLookupCache::new()), scoped_stack: RefCell::new(Vec::new()), scoped_pool: RefCell::new(Vec::new()) }));
        let _ = TLS_PTR.try_with(|c| c.set(p)); let _ = TLS_DROP.try_with(|g| g.set(TlsDropGuard(p))); p
    }
    #[inline(always)] pub fn with_tls<R>(f: impl FnOnce(&TlsState) -> R) -> R { let p = TLS_PTR.with(|c| c.get()); f(unsafe { &*(if p.is_null() { init_tls_ptr() } else { p }) }) }
    pub struct OverlayGuard { prev: Option<Rc<ThreadMemo>> }
    impl OverlayGuard { #[inline] pub fn enter(snap: Rc<ThreadMemo>) -> Self { Self { prev: with_tls(|tls| { tls.has_overlay.set(true); tls.overlay.borrow_mut().replace(snap) }) } } }
    impl Drop for OverlayGuard { #[inline] fn drop(&mut self) { let prev = self.prev.take(); with_tls(|tls| { tls.has_overlay.set(prev.is_some()); *tls.overlay.borrow_mut() = prev; }); } }

    pub fn recycle_snapshot(mut s: ThreadMemo) {
        let _ = TLS_PTR.try_with(|c| {
            let p = c.get();
            if p.is_null() { return; }
            let tls = unsafe { &*p };
            if s.epoch == cur_epoch() {
                if let Ok(mut pool) = tls.snap_pool.try_borrow_mut() {
                    if pool.is_none() { s.trim_per_defs(); *pool = Some(s); }
                }
            }
        });
    }

    pub fn take_snapshot() -> Option<Rc<ThreadMemo>> {
        let cur_epoch = cur_epoch();
        with_tls(|tls| {
            let mut borrow = tls.memo.borrow_mut();
            let m = borrow.as_deref_mut()?;
            if m.epoch != cur_epoch { return None; }
            let mut s = tls.snap_pool.borrow_mut().take().unwrap_or_default();
            if s.epoch != m.epoch { s.clear_all(); s.shrink_all(); s.epoch = m.epoch; }
            std::mem::swap(&mut s.live_defs, &mut m.live_defs);
            std::mem::swap(&mut s.res_ptr, &mut m.res_ptr); std::mem::swap(&mut s.res_ptr_dirty, &mut m.res_ptr_dirty);
            std::mem::swap(&mut s.mres_ptr, &mut m.mres_ptr); std::mem::swap(&mut s.mres_ptr_dirty, &mut m.mres_ptr_dirty);
            std::mem::swap(&mut s.rel_fast, &mut m.rel_fast); std::mem::swap(&mut s.rel_fast_dirty, &mut m.rel_fast_dirty);
            std::mem::swap(&mut s.resolutions, &mut m.resolutions); std::mem::swap(&mut s.member_resolutions, &mut m.member_resolutions);
            std::mem::swap(&mut s.comparisons, &mut m.comparisons); std::mem::swap(&mut s.expansions, &mut m.expansions); std::mem::swap(&mut s.steps, &mut m.steps);
            std::mem::swap(&mut s.rel_map, &mut m.rel_map); std::mem::swap(&mut s.rel_ctx_free, &mut m.rel_ctx_free); std::mem::swap(&mut s.rel_named_ctx, &mut m.rel_named_ctx); std::mem::swap(&mut s.scoped_map, &mut m.scoped_map);
            Some(Rc::new(s))
        })
    }

    #[inline(always)] pub fn cur_epoch() -> usize { EPOCH.load(Ordering::Relaxed) }
    #[inline(always)] pub fn with_ctx<R>(f: impl FnOnce(&mut context_obs::Ctx) -> R) -> R { with_tls(|tls| { let mut ctx = tls.ctx.borrow_mut(); let out = f(&mut ctx); tls.obs_flags.set(ctx.flags()); out }) }
    #[inline(always)] pub fn with_active_ctx(f: impl FnOnce(&mut context_obs::Ctx)) { with_tls(|tls| { if tls.obs_flags.get() == 0 { return; } let mut ctx = tls.ctx.borrow_mut(); f(&mut ctx); tls.obs_flags.set(ctx.flags()); }); }
    #[inline(always)] pub fn with_active_def_ctx(f: impl FnOnce(&mut context_obs::Ctx)) { with_tls(|tls| { if (tls.obs_flags.get() & 1) == 0 { return; } let mut ctx = tls.ctx.borrow_mut(); f(&mut ctx); tls.obs_flags.set(ctx.flags()); }); }

    #[inline]
    pub fn def_cache_get_probe<P: Clone + 'static>(cur_epoch: usize, defs_ptr: usize, h: u64, idx: usize, name: &str, record: bool, miss: P, none: P) -> P {
        with_tls(|tls| {
            let dc = tls.def_cache.borrow();
            if dc.epoch != cur_epoch { return miss; }
            let Some(slot) = dc.slots.as_deref().and_then(|s| s[idx].as_ref()) else { return miss; };
            if slot.defs_ptr != defs_ptr { return miss; }
            let (out, dv) = match &slot.payload {
                DefPayload::Absent(pg) => {
                    if *pg != 0 && *pg != super::dag_defs::pub_gen() { return miss; }
                    if slot.name.as_ref() != name { return miss; }
                    (none, None)
                }
                DefPayload::Present(sv, pv_opt) => {
                    if slot.name.as_ref() != name { return miss; }
                    let Some(p) = pv_opt.as_ref().and_then(|pv| pv.downcast_ref::<P>()) else { return miss; };
                    (p.clone(), Some(sv))
                }
            };
            if record && (tls.obs_flags.get() & 1) != 0 {
                let mut ctx = tls.ctx.borrow_mut();
                context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, dv);
                tls.obs_flags.set(ctx.flags());
            }
            out
        })
    }

    #[inline]
    pub fn def_cache_get_member(cur_epoch: usize, defs_ptr: usize, h: u64, idx: usize, name: &str) -> i64 {
        with_tls(|tls| {
            let dc = tls.def_cache.borrow();
            if dc.epoch != cur_epoch { return -1; }
            let Some(slot) = dc.slots.as_deref().and_then(|s| s[idx].as_ref()) else { return -1; };
            if slot.defs_ptr != defs_ptr { return -1; }
            if let DefPayload::Absent(pg) = slot.payload { if pg != 0 && pg != super::dag_defs::pub_gen() { return -1; } }
            if slot.name.as_ref() != name { return -1; }
            let dv = slot.def_val();
            if (tls.obs_flags.get() & 1) != 0 {
                let mut ctx = tls.ctx.borrow_mut();
                context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, dv);
                tls.obs_flags.set(ctx.flags());
            }
            if dv.is_some() { 1 } else { 0 }
        })
    }

    #[inline]
    pub fn def_cache_record<D: Deref + Clone + 'static, P: Clone + 'static>(cur_epoch: usize, defs: &D, name: &str, val: Option<Stored>, probe_out: Option<&P>, record_obs: bool) {
        let (defs_ptr, h) = (deref_addr(defs), hash_str_bytes(name));
        let idx = DefLookupCache::slot_idx(defs_ptr, h);
        let pub_gen = if val.is_none() && super::dag_defs::is_active() && (name.starts_with('#') || name.starts_with("@base##")) {
            super::dag_defs::pub_gen()
        } else { 0 };
        with_tls(|tls| {
            let active = record_obs && (tls.obs_flags.get() & 1) != 0;
            let mut dc_b = tls.def_cache.borrow_mut();
            let dc = &mut *dc_b;
            if dc.epoch != cur_epoch { dc.clear(); dc.epoch = cur_epoch; }
            if !dc.live_defs.last().is_some_and(|(p, _)| *p == defs_ptr) && !dc.live_defs.iter().rev().any(|(p, _)| *p == defs_ptr) {
                if dc.live_defs.len() >= 2048 { dc.clear_in_place(); }
                dc.live_defs.push((defs_ptr, Stored::new(defs.clone())));
            }
            let slots = dc.slots.get_or_insert_with(|| (0..16384).map(|_| None).collect::<Vec<_>>().into_boxed_slice());
            if let Some(slot) = &mut slots[idx] {
                if slot.defs_ptr == defs_ptr && slot.name.as_ref() == name {
                    match val {
                        Some(sv) => match &mut slot.payload {
                            DefPayload::Present(cur_sv, cur_pv) => {
                                *cur_sv = sv;
                                if cur_pv.is_none() { if let Some(po) = probe_out { *cur_pv = Some(InlineAny::<1>::new(po.clone())); } }
                            }
                            DefPayload::Absent(_) => {
                                slot.payload = DefPayload::Present(sv, probe_out.map(|po| InlineAny::<1>::new(po.clone())));
                            }
                        },
                        None => { slot.payload = DefPayload::Absent(pub_gen); }
                    }
                    if active { let mut ctx = tls.ctx.borrow_mut(); context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, slot.def_val()); tls.obs_flags.set(ctx.flags()); }
                    return;
                }
            }
            let rc_name = context_obs::intern_str(&mut dc.str_intern, h, name);
            if active { let mut ctx = tls.ctx.borrow_mut(); context_obs::record_def_cached(&mut ctx, defs_ptr, h, &rc_name, val.as_ref()); tls.obs_flags.set(ctx.flags()); }
            if slots[idx].is_none() { dc.dirty.push(idx as u16); }
            let payload = match val {
                Some(sv) => DefPayload::Present(sv, probe_out.map(|p| InlineAny::<1>::new(p.clone()))),
                None => DefPayload::Absent(pub_gen),
            };
            slots[idx] = Some(DefCacheSlot { defs_ptr, name: rc_name, payload });
        });
    }

    #[inline]
    pub fn def_cache_observe_hit(cur_epoch: usize, defs_ptr: usize, h: u64, idx: usize, name: &str) -> bool {
        with_tls(|tls| {
            if (tls.obs_flags.get() & 1) == 0 { return true; }
            let dc = tls.def_cache.borrow();
            if dc.epoch != cur_epoch { return false; }
            let Some(slot) = dc.slots.as_deref().and_then(|s| s[idx].as_ref()) else { return false; };
            if slot.defs_ptr != defs_ptr { return false; }
            if let DefPayload::Absent(pg) = slot.payload { if pg != 0 && pg != super::dag_defs::pub_gen() { return false; } }
            if slot.name.as_ref() != name { return false; }
            let mut ctx = tls.ctx.borrow_mut();
            context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, slot.def_val());
            tls.obs_flags.set(ctx.flags());
            true
        })
    }

    #[inline(always)]
    pub fn peek_step_hash_tls(tls: &TlsState, cur_epoch: usize, ptr: usize) -> Option<u64> {
        let idx = ptr_slot_idx(ptr, TYPE_META_MASK);
        let tm = tls.type_meta.borrow();
        if tm.epoch != cur_epoch { return None; }
        let sl = &tm.slots.as_deref()?[idx];
        if sl.addr == ptr && (sl.known & FLAG_HAS_HASH) != 0 { Some((sl.step_hash as i64) as u64) } else { None }
    }
    #[inline(always)]
    pub fn peek_step_hash_pair_tls(tls: &TlsState, cur_epoch: usize, p1: usize, p2: usize) -> (Option<u64>, Option<u64>) {
        let tm = tls.type_meta.borrow();
        if tm.epoch != cur_epoch { return (None, None); }
        let Some(slots) = tm.slots.as_deref() else { return (None, None); };
        let s1 = &slots[ptr_slot_idx(p1, TYPE_META_MASK)];
        let s2 = &slots[ptr_slot_idx(p2, TYPE_META_MASK)];
        let h1 = if s1.addr == p1 && (s1.known & FLAG_HAS_HASH) != 0 { Some((s1.step_hash as i64) as u64) } else { None };
        let h2 = if s2.addr == p2 && (s2.known & FLAG_HAS_HASH) != 0 { Some((s2.step_hash as i64) as u64) } else { None };
        (h1, h2)
    }

    #[inline] pub fn store_step_hash_tls<T: Deref + Clone + 'static>(tls: &TlsState, cur_epoch: usize, ty: &T, h32: i32) {
        tls.type_meta.borrow_mut().set_hash(cur_epoch, ty, h32);
    }
    #[inline] pub fn store_step_hash_pair_tls<T: Deref + Clone + 'static>(tls: &TlsState, cur_epoch: usize, t1: Option<(&T, i32)>, t2: Option<(&T, i32)>) {
        let mut tm = tls.type_meta.borrow_mut();
        if let Some((t, h)) = t1 { tm.set_hash(cur_epoch, t, h); }
        if let Some((t, h)) = t2 { tm.set_hash(cur_epoch, t, h); }
    }
    #[inline] pub fn store_step_hash<T: Deref + Clone + 'static>(cur_epoch: usize, ty: &T, h32: i32) { with_tls(|tls| store_step_hash_tls(tls, cur_epoch, ty, h32)); }

    #[inline(always)] pub fn read_tls_or_overlay_pub<R>(tls: &TlsState, cur_epoch: usize, f: impl FnMut(&ThreadMemo) -> Option<R>) -> Option<R> { read_tls_or_overlay(tls, cur_epoch, f) }
    #[inline(always)] fn read_tls_or_overlay<R>(tls: &TlsState, cur_epoch: usize, mut f: impl FnMut(&ThreadMemo) -> Option<R>) -> Option<R> {
        let stale = match tls.memo.borrow().as_deref() {
            Some(m) if m.epoch == cur_epoch => { if let Some(res) = f(m) { return Some(res); } false }
            Some(_) => true, None => false,
        };
        if stale { *tls.memo.borrow_mut() = None; }
        if !tls.has_overlay.get() { return None; }
        tls.overlay.borrow().as_deref().filter(|s| s.epoch == cur_epoch).and_then(f)
    }
    #[inline(always)] pub fn with_read<R>(cur_epoch: usize, f: impl FnMut(&ThreadMemo) -> Option<R>) -> Option<R> { with_tls(|tls| read_tls_or_overlay(tls, cur_epoch, f)) }

    #[inline(always)] pub fn with_read_and_ctx<R>(cur_epoch: usize, mut lookup: impl FnMut(&ThreadMemo, &mut context_obs::Ctx) -> Option<R>) -> Option<R> {
        with_tls(|tls| { let mut ctx = tls.ctx.borrow_mut(); let out = read_tls_or_overlay(tls, cur_epoch, |m| lookup(m, &mut ctx)); tls.obs_flags.set(ctx.flags()); out })
    }
    #[inline(always)] pub fn with_lookup_and_ctx<R>(cur_epoch: usize, mut lookup: impl FnMut(&ThreadMemo, &mut context_obs::Ctx) -> Option<R>, on_miss: impl FnOnce(&mut context_obs::Ctx)) -> Option<R> {
        with_tls(|tls| {
            let mut ctx = tls.ctx.borrow_mut();
            if let Some(res) = read_tls_or_overlay(tls, cur_epoch, |m| lookup(m, &mut ctx)) { tls.obs_flags.set(ctx.flags()); return Some(res); }
            on_miss(&mut ctx);
            tls.obs_flags.set(ctx.flags());
            None
        })
    }
    #[inline(always)] pub fn with_mut<R>(cur_epoch: usize, f: impl FnOnce(&mut ThreadMemo) -> R) -> R {
        with_tls(|tls| { let mut b = tls.memo.borrow_mut(); let m = b.get_or_insert_with(|| Box::new(ThreadMemo::default())); m.sync_epoch(cur_epoch); f(m) })
    }
    #[inline(always)] pub fn with_mut_and_ctx<R>(cur_epoch: usize, f: impl FnOnce(&mut ThreadMemo, &mut context_obs::Ctx) -> R) -> R {
        with_tls(|tls| { let mut b = tls.memo.borrow_mut(); let m = b.get_or_insert_with(|| Box::new(ThreadMemo::default())); m.sync_epoch(cur_epoch); let mut ctx = tls.ctx.borrow_mut(); let out = f(m, &mut ctx); tls.obs_flags.set(ctx.flags()); out })
    }
    #[inline] pub fn cached_step_hash<T: Deref + Clone + 'static>(cur_epoch: usize, ty: &T, hash_ty: &impl Fn(&T) -> i64) -> u64 {
        let ptr = deref_addr(ty);
        if let Some(h) = with_tls(|tls| peek_step_hash_tls(tls, cur_epoch, ptr)) { return h; }
        let h32 = hash_ty(ty) as i32;
        store_step_hash(cur_epoch, ty, h32);
        (h32 as i64) as u64
    }
    pub fn trim_file() {
        with_tls(|tls| {
            if !super::dag_defs::is_active() && tls.dag_gen.get() != 0 { tls.dag_gen.set(0); *tls.dag_ref.borrow_mut() = None; }
            {
                let mut dc = tls.def_cache.borrow_mut();
                if dc.live_defs.len() >= 32 || dc.dirty.len() >= 8192 { dc.clear_in_place(); }
            }
            tls.type_meta.borrow_mut().trim_if_full();
            if !tls.has_overlay.get() {
                if let Some(m) = tls.memo.borrow_mut().as_deref_mut() {
                    if m.live_defs.len() >= 32 || m.res_ptr_dirty.len() >= 4096 || m.rel_fast_dirty.len() >= 8192 || m.resolutions.len() >= 4096 || m.rel_ctx_free.len() >= 8192 {
                        m.trim_per_defs();
                    }
                }
            }
        });
    }
    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        if let Some(lock) = SHARED_MKO.get() { if let Ok(mut g) = lock.write() { g.epoch = next; for m in &mut g.slots { m.clear(); m.shrink_to_fit(); } } }
        if let Some(shards) = SHARED_X.get() {
            for lock in shards.iter() {
                if let Ok(mut g) = lock.write() { g.epoch = next; g.x_res.clear(); g.x_res.shrink_to_fit(); g.x_mres.clear(); g.x_mres.shrink_to_fit(); g.x_rel.clear(); g.x_rel.shrink_to_fit(); }
            }
        }
        with_tls(|tls| {
            tls.has_overlay.set(false);
            tls.dag_gen.set(0); *tls.dag_ref.borrow_mut() = None;
            *tls.overlay.borrow_mut() = None;
            *tls.snap_pool.borrow_mut() = None;
            { let mut dc = tls.def_cache.borrow_mut(); dc.clear(); dc.epoch = next; }
            tls.type_meta.borrow_mut().clear(next);
            if let Some(m) = tls.memo.borrow_mut().as_deref_mut() { m.clear_all(); m.shrink_all(); m.epoch = next; }
        });
    }
}

mod verify {
    use std::cell::Cell;
    use std::sync::OnceLock;
    static VERIFY_ENV: OnceLock<bool> = OnceLock::new();
    thread_local! { static VERIFIED: Cell<usize> = const { Cell::new(0) }; static VERIFYING: Cell<bool> = const { Cell::new(false) }; }
    #[inline(always)] pub fn should_verify() -> bool { *VERIFY_ENV.get_or_init(|| std::env::var("TYPURS_VERIFY_COMPARISONS").as_deref() == Ok("1")) && !VERIFYING.with(|a| a.get()) }
    pub fn record() { VERIFIED.with(|n| n.set(n.get() + 1)); }
    pub fn with_verifying<R>(f: impl FnOnce() -> R) -> R { VERIFYING.with(|a| a.set(true)); let r = f(); VERIFYING.with(|a| a.set(false)); r }
    pub fn report() { let c = VERIFIED.with(|n| n.replace(0)); if c > 0 { eprintln!("typurs: verified {c} cached comparisons"); } }
}

mod scoped_type_memo {
    use super::memo_store::{with_tls, ScopedFrame};
    use super::{deref_addr, DynVal, FastMap, Stored};
    use std::ops::Deref;
    const MAX_ENTRIES: usize = 16384;
    struct PopGuard;
    impl Drop for PopGuard {
        fn drop(&mut self) {
            with_tls(|tls| {
                if let Some(mut frame) = tls.scoped_stack.borrow_mut().pop() {
                    if !frame.map.is_empty() { frame.map.clear(); }
                    if frame.map.capacity() <= 4096 {
                        let mut pool = tls.scoped_pool.borrow_mut();
                        if pool.len() < 4 { pool.push(frame); }
                    }
                }
            });
        }
    }
    pub fn with_scope<R>(body: impl Fn() -> R) -> R {
        with_tls(|tls| {
            let frame = tls.scoped_pool.borrow_mut().pop().unwrap_or_else(|| ScopedFrame { map: FastMap::default() });
            tls.scoped_stack.borrow_mut().push(frame);
        });
        let _guard = PopGuard;
        body()
    }
    pub fn get<S, T: Deref + Clone + 'static, R: Clone + 'static>(ctx: S, input: &T, compute: impl Fn(S, T) -> R) -> R {
        let input_ptr = deref_addr(input);
        let state = with_tls(|tls| tls.scoped_stack.borrow().last().map(|frame| frame.map.get(&input_ptr).map(|(_, v)| v.downcast_ref::<R>().expect("scoped memo type").clone())));
        let Some(hit_opt) = state else { return compute(ctx, input.clone()); };
        if let Some(value) = hit_opt { return value; }
        let input_keep = Stored::new(input.clone());
        let value = compute(ctx, input.clone());
        let boxed = DynVal::new(value.clone());
        with_tls(|tls| {
            let mut stack = tls.scoped_stack.borrow_mut();
            if let Some(frame) = stack.last_mut() {
                if frame.map.len() < MAX_ENTRIES { frame.map.insert(input_ptr, (input_keep, boxed)); }
            }
        });
        value
    }
}

static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();

#[inline(always)]
fn cache_enabled() -> bool {
    *ENABLED.get_or_init(|| std::env::var("TYPURS_RESOLUTION_CACHE").as_deref() != Ok("0"))
}

#[inline] fn combine_pair_hash(hs: u64, hd: u64) -> u64 { let mut h = FxHasher::default(); hs.hash(&mut h); 0x9e37_79b9_7f4a_7c15u64.hash(&mut h); hd.hash(&mut h); h.finish() }
#[inline] fn pair_hash<T: Deref + Clone + 'static>(cur_epoch: usize, src: &T, dst: &T, hash_ty: &impl Fn(&T) -> i64) -> u64 {
    let (sp, dp) = (deref_addr(src), deref_addr(dst));
    let (hs0, hd0) = memo_store::with_tls(|tls| memo_store::peek_step_hash_pair_tls(tls, cur_epoch, sp, dp));
    let (hs, hd) = (hs0.unwrap_or_else(|| ((hash_ty(src) as i32) as i64) as u64), hd0.unwrap_or_else(|| ((hash_ty(dst) as i32) as i64) as u64));
    if hs0.is_none() || hd0.is_none() { memo_store::with_tls(|tls| memo_store::store_step_hash_pair_tls(tls, cur_epoch, hs0.is_none().then_some((src, hs as i32)), hd0.is_none().then_some((dst, hd as i32)))); }
    combine_pair_hash(hs, hd)
}

pub struct MemoSnapshot(Option<Rc<memo_store::ThreadMemo>>);
impl Drop for MemoSnapshot {
    fn drop(&mut self) {
        if let Some(rc) = self.0.take() {
            if let Ok(s) = Rc::try_unwrap(rc) { memo_store::recycle_snapshot(s); }
        }
    }
}

#[inline(always)] pub fn sameTypeRef<T: Deref>(a: &T, b: &T) -> bool { deref_addr(a) == deref_addr(b) }
#[inline(always)] pub fn sameDefRef<T: Deref>(a: &T, b: &T) -> bool { deref_addr(a) == deref_addr(b) }
#[inline(always)] pub fn typePtrHash<T: Deref>(ty: &T) -> i64 { let p = deref_addr(ty); ((p ^ (p >> 32)) as i32) as i64 }
#[inline(always)] pub fn hashStr(s: &str) -> i64 { let v = hash_str_bytes(s); ((v ^ (v >> 32)) as i32) as i64 }
#[inline(always)] pub fn markAssumed(flag: bool) -> bool { if flag { context_obs::mark_assumed_any(); } flag }
#[inline(always)] pub fn markAssumedAt(depth: i64, flag: bool) -> bool { if flag { context_obs::mark_assumed_at(depth.max(0) as usize); } flag }
#[inline(always)] pub fn markAliasCheck(name: &str, hit: bool) -> bool { context_obs::record_alias(name, hit); hit }
#[inline(always)] pub fn markNearLimit(flag: bool) -> bool { if flag { context_obs::record_near_limit(); } flag }
#[inline(always)] pub fn markDefMissing<D: Deref + Clone + 'static, A>(defs: &D, name: &str, out: A) -> A { if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, None, None, true); } else { context_obs::record_def(deref_addr(defs), name, None); } out }
#[inline(always)] pub fn markDefFoundWith<D: Deref + Clone + 'static, V: Deref + Clone + 'static, A>(defs: &D, name: &str, val: V, out: A) -> A { let sv = Stored::new(val); if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, Some(sv), None, true); } else { context_obs::record_def(deref_addr(defs), name, Some(sv)); } out }
#[inline(always)] pub fn markDefFoundProbe<D: Deref + Clone + 'static, V: Deref + Clone + 'static, P: Clone + 'static, M>(defs: &D, name: &str, val: V, probe: P, out: M) -> M { let sv = Stored::new(val); if cache_enabled() { memo_store::def_cache_record::<D, P>(memo_store::cur_epoch(), defs, name, Some(sv), Some(&probe), true); } else { context_obs::record_def(deref_addr(defs), name, Some(sv)); } out }
#[inline(always)] pub fn markDefPeekMissing<D: Deref + Clone + 'static, M>(defs: &D, name: &str, out: M) -> M { if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, None, None, false); } out }
#[inline(always)] pub fn markDefPeekFoundProbe<D: Deref + Clone + 'static, V: Deref + Clone + 'static, P: Clone + 'static, M>(defs: &D, name: &str, val: V, probe: P, out: M) -> M { if cache_enabled() { memo_store::def_cache_record::<D, P>(memo_store::cur_epoch(), defs, name, Some(Stored::new(val)), Some(&probe), false); } out }
#[inline(always)] pub fn markDefPeekMissingBool<D: Deref + Clone + 'static>(defs: &D, name: &str) -> bool { if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, None, None, false); } true }
#[inline(always)] pub fn markDefPeekFoundBool<D: Deref + Clone + 'static, V: Deref + Clone + 'static>(defs: &D, name: &str, val: V) -> bool { if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, Some(Stored::new(val)), None, false); } false }
pub fn withDagDefs<A>(eff: impl Fn() -> A) -> A { dag_defs::with_scope(eff) }
pub fn publishDagDefsImpl<A: Clone, V: Deref + Clone + 'static>(get_key: impl Fn(A) -> String, get_val: impl Fn(A) -> V, items: Vec<A>) { dag_defs::publish(get_key, get_val, items); }
#[inline] pub fn lookupDagDefImpl<V: Clone + 'static, R>(nothing: R, just: impl Fn(V) -> R, key: &str) -> R { match dag_defs::lookup::<V>(key) { Some(v) => just(v), None => nothing } }
pub fn lookupDagMembersImpl<V: Clone + 'static, R>(mk: impl Fn(String, V) -> R, owner: &str) -> Vec<R> { dag_defs::members(mk, owner) }
#[inline(always)] pub fn isObservingDefs(_tag: i64) -> bool { memo_store::with_tls(|tls| (tls.obs_flags.get() & 1) != 0) }
#[inline] pub fn lookupDefProbe<P: Clone + 'static, D: Deref + Clone + 'static>(miss: P, none: P, defs: &D, name: &str) -> P {
    if !cache_enabled() { return miss; }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    memo_store::def_cache_get_probe::<P>(cur_epoch, defs_ptr, h, idx, name, true, miss, none)
}
#[inline] pub fn observeDefKeyHit<D: Deref + Clone + 'static>(defs: &D, name: &str) -> bool {
    if !cache_enabled() { return false; }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    memo_store::def_cache_observe_hit(cur_epoch, defs_ptr, h, idx, name)
}
#[inline] pub fn lookupDefPeekProbe<P: Clone + 'static, D: Deref + Clone + 'static>(miss: P, none: P, defs: &D, name: &str) -> P {
    if !cache_enabled() { return miss; }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    memo_store::def_cache_get_probe::<P>(cur_epoch, defs_ptr, h, idx, name, false, miss, none)
}
#[inline] pub fn memberDefProbe<D: Deref + Clone + 'static>(defs: &D, name: &str) -> i64 {
    if !cache_enabled() { return -1; }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    memo_store::def_cache_get_member(cur_epoch, defs_ptr, h, idx, name)
}
pub fn clearResolutions() { memo_store::clear(); verify::report(); context_obs::clear(); }
pub fn trimFileMemo() { memo_store::trim_file(); }
pub fn reportVerified() { verify::report(); memo_stats::report(); }
pub fn captureMemoSnapshot(_tag: i64) -> MemoSnapshot { if !cache_enabled() { return MemoSnapshot(None); } MemoSnapshot(memo_store::take_snapshot()) }
pub fn withMemoSnapshot<R>(snap: &MemoSnapshot, body: impl Fn() -> R) -> R {
    let out = if let Some(rc) = &snap.0 { let _guard = memo_store::OverlayGuard::enter(rc.clone()); body() } else { body() };
    memo_store::trim_file(); out
}
pub fn withFileMemo<R>(body: impl Fn() -> R) -> R { let out = body(); memo_store::trim_file(); out }
pub fn withTypeMemo<R>(body: impl Fn() -> R) -> R { scoped_type_memo::with_scope(body) }
pub fn memoTypeInScope<S, T: Deref + Clone + 'static, R: Clone + 'static>(ctx: S, input: &T, compute: impl Fn(S, T) -> R) -> R {
    scoped_type_memo::get(ctx, input, compute)
}
#[inline] pub fn reuseTypeFlag<T: Deref + Clone + 'static>(site: i64, input: &T, compute: impl Fn(T) -> bool) -> bool {
    let s = site as usize;
    if !cache_enabled() || s >= 31 { return compute(input.clone()); }
    let (ptr, bit, cur_epoch) = (deref_addr(input), 1u32 << s, memo_store::cur_epoch());
    let idx = memo_store::ptr_slot_idx(ptr, memo_store::TYPE_META_MASK);
    if let Some(v) = memo_store::with_tls(|tls| {
        let tm = tls.type_meta.borrow();
        if tm.epoch != cur_epoch { return None; }
        let sl = &tm.slots.as_deref()?[idx];
        if sl.addr == ptr && (sl.known & bit) != 0 { Some((sl.values & bit) != 0) } else { None }
    }) { return v; }
    let value = compute(input.clone());
    memo_store::with_tls(|tls| tls.type_meta.borrow_mut().set_flag(cur_epoch, input, bit, value));
    value
}
pub fn reuseTypeValue<T: Deref + Clone + 'static, R: Clone + 'static>(input: &T, compute: impl Fn(T) -> R) -> R { reuseTypeValueAt(0, input, compute) }
pub fn reuseTypeValueAt<T: Deref + Clone + 'static, R: Clone + 'static>(site: i64, input: &T, compute: impl Fn(T) -> R) -> R {
    if !cache_enabled() { return compute(input.clone()); }
    let (key, cur_epoch) = ((site as usize, deref_addr(input)), memo_store::cur_epoch());
    if let Some(v) = memo_store::with_read(cur_epoch, |m| m.type_values.get(&key).map(|e| e.value.downcast_ref::<R>().expect("type value memo").clone())) { return v; }
    let (input_keep, value) = (Stored::new(input.clone()), compute(input.clone()));
    let boxed = DynVal::new(value.clone());
    memo_store::with_mut(cur_epoch, |m| {
        if m.type_values.len() >= 8192 { let mut keep = false; m.type_values.retain(|_, _| { keep = !keep; keep }); }
        m.type_values.insert(key, memo_store::TypeValEntry { _input: input_keep, value: boxed });
    });
    value
}
fn mko_insert(map: &mut FastMap<String, Vec<memo_store::MapKeyObsEntry>>, name: &str, base_ptr: Option<usize>, defs_ptr: usize, defs_keep: Stored, mk_boxed: impl FnOnce() -> DynVal, max_keys: usize, max_ptrs: usize, max_bucket: usize) -> bool {
    if let Some(bucket) = map.get_mut(name) {
        if let Some(bp) = base_ptr {
            if let Some(e) = bucket.iter_mut().rev().find(|e| e.ptrs[0].0 == bp) {
                if max_ptrs <= 1 { return false; }
                if e.ptrs.len() >= max_ptrs { e.ptrs.swap_remove(1); }
                e.ptrs.push((defs_ptr, defs_keep));
                return true;
            }
        }
        if bucket.len() >= max_bucket { bucket.remove(0); }
        bucket.push(memo_store::MapKeyObsEntry { ptrs: vec![(defs_ptr, defs_keep)], value: mk_boxed() });
        return false;
    }
    if map.len() >= max_keys { let mut keep = false; map.retain(|_, _| { keep = !keep; keep }); }
    map.insert(name.to_owned(), vec![memo_store::MapKeyObsEntry { ptrs: vec![(defs_ptr, defs_keep)], value: mk_boxed() }]);
    false
}
pub fn reuseMapKeyObserved<D: Deref + Clone + 'static, R: Clone + 'static>(
    site: i64, defs: &D, name: &str, same_deps: impl Fn(&D, &D, R) -> bool, compute: impl Fn(D, &str) -> R,
) -> R {
    if !cache_enabled() { return compute(defs.clone(), name); }
    let (defs_ptr, slot_idx, cur_epoch) = (deref_addr(defs), (site as usize) % 8, memo_store::cur_epoch());
    if let Some(v) = memo_store::with_read(cur_epoch, |m| {
        m.map_key_obs[slot_idx].get(name)?.iter().rev()
            .find(|e| e.ptrs.iter().rev().any(|(p, _)| *p == defs_ptr))
            .map(|e| e.value.downcast_ref::<R>().expect("map key memo").clone())
    }) { return v; }
    let (use_shared, slot_bit) = (slot_idx >= 1, 1u8 << slot_idx);
    let attach = |bp: usize, val: &R| {
        let defs_keep = Stored::new(defs.clone());
        memo_store::with_mut(cur_epoch, |m| { if mko_insert(&mut m.map_key_obs[slot_idx], name, Some(bp), defs_ptr, defs_keep, || DynVal::new(val.clone()), 1024, 8, 2) { m.mko_extra_mask |= slot_bit; } });
    };
    if use_shared {
        let (mut local_cands, mut n_local): ([Option<(usize, D, R)>; 2], usize) = ([None, None], 0);
        memo_store::with_read(cur_epoch, |m| {
            if let Some(bucket) = m.map_key_obs[slot_idx].get(name) { for e in bucket.iter().rev() { if n_local < 2 { local_cands[n_local] = Some((e.ptrs[0].0, e.ptrs[0].1.get::<D>(), e.value.downcast_ref::<R>().expect("map key memo").clone())); n_local += 1; } } }
            None::<()>
        });
        for (base_ptr, prev_defs, cached_val) in local_cands[..n_local].iter().flatten() { if same_deps(prev_defs, defs, cached_val.clone()) { attach(*base_ptr, cached_val); return cached_val.clone(); } }
        let (mut shared_cands, mut n_shared, mut shared_hit): ([Option<(usize, D, R)>; 2], usize, Option<(usize, R)>) = ([None, None], 0, None);
        if let Ok(g) = memo_store::shared_mko().try_read() {
            if g.epoch == cur_epoch {
                if let Some(bucket) = g.slots[slot_idx].get(name) {
                    for e in bucket.iter().rev() {
                        let val = e.value.downcast_ref::<R>().expect("map key memo").clone();
                        if e.ptrs.iter().rev().any(|(p, _)| *p == defs_ptr) { shared_hit = Some((e.ptrs[0].0, val)); break; }
                        let bp = e.ptrs[0].0;
                        if n_shared < 2 && !local_cands[..n_local].iter().flatten().any(|(p, _, _)| *p == bp) { shared_cands[n_shared] = Some((bp, e.ptrs[0].1.get::<D>(), val)); n_shared += 1; }
                    }
                }
            }
        }
        if let Some((bp, val)) = shared_hit { attach(bp, &val); return val; }
        for (base_ptr, prev_defs, cached_val) in shared_cands[..n_shared].iter().flatten() { if same_deps(prev_defs, defs, cached_val.clone()) { attach(*base_ptr, cached_val); return cached_val.clone(); } }
    }
    let (defs_keep, value) = (Stored::new(defs.clone()), compute(defs.clone(), name));
    let boxed = DynVal::new(value.clone());
    if use_shared && defs_keep.val.is_inline() && boxed.is_inline() {
        if let Ok(mut g) = memo_store::shared_mko().try_write() {
            if g.epoch != cur_epoch { g.epoch = cur_epoch; for m in &mut g.slots { m.clear(); } }
            let bc = boxed.clone();
            mko_insert(&mut g.slots[slot_idx], name, None, defs_ptr, defs_keep.clone(), || bc, 512, 1, 2);
        }
    }
    let (mk, mp, mb) = if use_shared { (1024, 8, 2) } else { (512, 2, 1) };
    memo_store::with_mut(cur_epoch, |m| { if mko_insert(&mut m.map_key_obs[slot_idx], name, None, defs_ptr, defs_keep, || boxed, mk, mp, mb) { m.mko_extra_mask |= slot_bit; } });
    value
}

pub fn reuseResolutionImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, defs: &D, input: &T, hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool, verify_eq: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool, compute: impl Fn(D, T) -> T,
) -> T {
    if !cache_enabled() { return compute(defs.clone(), input.clone()); }
    let (defs_ptr, input_ptr, cur_epoch) = (deref_addr(defs), deref_addr(input), memo_store::cur_epoch());
    let ptr_idx = memo_store::res_ptr_idx(defs_ptr, input_ptr);
    let prop_obs = |tls: &memo_store::TlsState, active: bool, obs: &context_obs::Obs, retag: Option<usize>| {
        if active && !obs.is_trivial() { let mut ctx = tls.ctx.borrow_mut(); context_obs::propagate_shifted_ctx_retag(&mut ctx, obs, 0, retag); tls.obs_flags.set(ctx.flags()); }
    };
    let search_l2 = |m: &memo_store::ThreadMemo, tls: &memo_store::TlsState, active: bool, ih: u64| {
        if let Some(bucket) = m.resolutions.get(&(defs_ptr, ih)) {
            for e in bucket.iter().rev() {
                if e.input.matches(input, &eq_ty) { prop_obs(tls, active, &e.obs, e.reconciled.then_some(defs_ptr)); return Some((e.result.get::<T>(), 0u8, Rc::clone(e), false)); }
            }
        }
        if cross_ok {
            if let Some(bucket) = m.x_resolutions.get(&ih) {
                for e in bucket.iter().rev().flatten() {
                    if e.input.matches(input, &eq_ty) && context_obs::validate_defs(cur_epoch, defs_ptr, &e.obs, defs, &match_missing, &match_present, &same_def) {
                        let promo = !e.promoted.load(std::sync::atomic::Ordering::Relaxed) && !e.promoted.swap(true, std::sync::atomic::Ordering::Relaxed);
                        prop_obs(tls, active, &e.obs, Some(defs_ptr));
                        return Some((e.result.get::<T>(), 1u8, Rc::clone(e), promo));
                    }
                }
            }
        }
        None
    };
    let check_l1 = |m: &memo_store::ThreadMemo, tls: &memo_store::TlsState, active: bool| -> Option<T> {
        let entry = m.res_ptr.as_deref()?[ptr_idx].as_ref()?;
        if entry.defs_ptr != defs_ptr || entry.input_ptr != input_ptr { return None; }
        prop_obs(tls, active, &entry.payload.obs, entry.payload.reconciled.then_some(defs_ptr));
        Some(entry.payload.result.get::<T>())
    };
    let (l1_or_l2, mb_hash) = memo_store::with_tls(|tls| {
        let (active, has_ov, mut stale) = (tls.obs_flags.get() != 0, tls.has_overlay.get(), false);
        let mb_ih = {
            let mb = tls.memo.borrow();
            if let Some(m) = mb.as_deref() {
                if m.epoch == cur_epoch {
                    if let Some(v) = check_l1(m, tls, active) { return (Some((v, 0u8, None, false)), None); }
                    let ih_opt = memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr);
                    if let Some(ih) = ih_opt { if let Some((v, s, p, pr)) = search_l2(m, tls, active, ih) { return (Some((v, s, Some(p), pr)), Some(ih)); } }
                    ih_opt
                } else { stale = true; memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr) }
            } else { memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr) }
        };
        if stale { *tls.memo.borrow_mut() = None; }
        if has_ov {
            if let Some(ov) = tls.overlay.borrow().as_deref().filter(|s| s.epoch == cur_epoch) {
                if let Some(v) = check_l1(ov, tls, active) { return (Some((v, 0u8, None, false)), None); }
                if let Some(ih) = mb_ih { if let Some((v, s, p, pr)) = search_l2(ov, tls, active, ih) { return (Some((v, s, Some(p), pr)), Some(ih)); } }
            }
        }
        (None, mb_ih)
    });
    if let Some((value, 0, None, _)) = l1_or_l2 { memo_stats::inc(&memo_stats::RES_HIT); return value; }
    let (in_hash, found) = match (l1_or_l2, mb_hash) {
        (Some((v, st, Some(p), pr)), Some(ih)) => (ih, Some((v, st, p, pr))),
        (None, Some(ih)) => (ih, None),
        _ => {
            let h32 = hash_ty(input) as i32;
            let ih = (h32 as i64) as u64;
            (ih, memo_store::with_tls(|tls| { memo_store::store_step_hash_tls(tls, cur_epoch, input, h32); let active = tls.obs_flags.get() != 0; memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_l2(m, tls, active, ih)) }))
        }
    };
    let found = found.or_else(|| {
        if !cross_ok { return None; }
        let (mut cands, mut n_cands): ([Option<std::sync::Arc<memo_store::SharedResEntry>>; 2], usize) = ([None, None], 0);
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(in_hash)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_res.get(&in_hash) { for e in bucket.iter().rev().flatten() { if e.input.matches(input, &eq_ty) { cands[n_cands] = Some(std::sync::Arc::clone(e)); n_cands += 1; } } } }
        }
        for e in cands[..n_cands].iter().flatten() {
            if e.obs.validate_defs(cur_epoch, defs_ptr, defs, &match_missing, &match_present, &same_def) {
                let obs = e.obs.to_obs(defs_ptr);
                context_obs::propagate_shifted_retag(&obs, 0, Some(defs_ptr));
                let val = e.result.get::<T>();
                let payload = Rc::new(memo_store::ResPayload { input: Stored::new(input.clone()), obs, result: Stored::new(val.clone()), reconciled: true, promoted: std::sync::atomic::AtomicBool::new(true) });
                return Some((val, 2u8, payload, false));
            }
        }
        None
    });
    if let Some((value, src_tag, payload, need_sx_promo)) = found {
        memo_stats::inc(match src_tag { 0 => &memo_stats::RES_HIT, 1 => &memo_stats::RES_XHIT, _ => &memo_stats::RES_SXHIT });
        if src_tag > 0 && verify::should_verify() {
            verify::record();
            let vf = context_obs::ResFrame::push();
            let actual = verify::with_verifying(|| compute(defs.clone(), input.clone()));
            let _ = vf.finish();
            assert!(verify_eq(&value, &actual), "Inconsistent cross-defs resolution reuse");
        }
        if need_sx_promo && payload.input.val.is_inline() && payload.result.val.is_inline() {
            if let Some(sobs) = context_obs::SharedObs::try_from_obs(&payload.obs) { memo_store::shared_x_put_res(cur_epoch, in_hash, memo_store::SharedResEntry { input: payload.input.clone(), obs: sobs, result: payload.result.clone() }); }
        }
        let payload = payload.for_input(input, input_ptr);
        memo_store::with_mut(cur_epoch, |m| {
            m.keep_defs(defs_ptr, defs);
            if src_tag == 2 { push_x3(&mut m.x_resolutions, in_hash, Rc::clone(&payload), 8192); }
            if src_tag > 0 { push_bounded(&mut m.resolutions, (defs_ptr, in_hash), Rc::clone(&payload), 2048, 1536, 6, |&(d, _)| d == defs_ptr); }
            m.put_res_ptr(ptr_idx, memo_store::ResPtrEntry { defs_ptr, input_ptr, payload });
        });
        return value;
    }
    let mut frame = context_obs::ResFrame::push();
    memo_stats::inc(&memo_stats::RES_MISS);
    let input_keep = Stored::new(input.clone());
    let result = compute(defs.clone(), input.clone());
    frame.disarm();
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let mut obs = context_obs::finish_res_ctx(ctx);
        let x_ok = cross_ok && !obs.near_limit && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, &match_missing, &match_present, &same_def);
        let payload = Rc::new(memo_store::ResPayload { input: input_keep, obs, result: result_keep, reconciled: x_ok, promoted: std::sync::atomic::AtomicBool::new(false) });
        m.keep_defs(defs_ptr, defs);
        if x_ok { push_x3(&mut m.x_resolutions, in_hash, Rc::clone(&payload), 8192); }
        push_bounded(&mut m.resolutions, (defs_ptr, in_hash), Rc::clone(&payload), 2048, 1536, 6, |&(d, _)| d == defs_ptr);
        m.put_res_ptr(ptr_idx, memo_store::ResPtrEntry { defs_ptr, input_ptr, payload });
    });
    result
}

pub fn reuseMemberResolutionImpl<R, D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, site: i64, defs: &D, name: &str, input: &T, resolve_ctx: R, hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool, verify_eq: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool, compute: impl Fn(R, D, &str, T) -> T,
) -> T {
    if !cache_enabled() { return compute(resolve_ctx, defs.clone(), name, input.clone()); }
    let (defs_ptr, input_ptr, cur_epoch, site_u) = (deref_addr(defs), deref_addr(input), memo_store::cur_epoch(), site as usize);
    let (site_u32, input_tag) = (site_u as u32, (input_ptr >> 4) as u32);
    let name_h = if name.is_empty() { 0 } else { hash_str_bytes(name) };
    let ptr_idx = memo_store::mres_ptr_idx(defs_ptr, input_ptr, name_h, site_u);
    let prop_obs = |tls: &memo_store::TlsState, active: bool, obs: &context_obs::Obs, retag: Option<usize>| {
        if active && !obs.is_trivial() { let mut ctx = tls.ctx.borrow_mut(); context_obs::propagate_shifted_ctx_retag(&mut ctx, obs, 0, retag); tls.obs_flags.set(ctx.flags()); }
    };
    let search_l2 = |m: &memo_store::ThreadMemo, tls: &memo_store::TlsState, active: bool, nh: u64| {
        if let Some(bucket) = m.member_resolutions.get(&(defs_ptr, nh, site_u)) {
            for e in bucket.iter().rev() {
                if e.name.as_ref() == name && e.input.matches(input, &eq_ty) { prop_obs(tls, active, &e.obs, e.reconciled.then_some(defs_ptr)); return Some((e.result.get::<T>(), 0u8, Rc::clone(e), false)); }
            }
        }
        if cross_ok {
            if let Some(bucket) = m.x_member_resolutions.get(&(nh, site_u)) {
                for e in bucket.iter().rev().flatten() {
                    if e.name.as_ref() == name && e.input.matches(input, &eq_ty) && context_obs::validate_defs(cur_epoch, defs_ptr, &e.obs, defs, &match_missing, &match_present, &same_def) {
                        let promo = !e.promoted.load(std::sync::atomic::Ordering::Relaxed) && !e.promoted.swap(true, std::sync::atomic::Ordering::Relaxed);
                        prop_obs(tls, active, &e.obs, Some(defs_ptr));
                        return Some((e.result.get::<T>(), 1u8, Rc::clone(e), promo));
                    }
                }
            }
        }
        None
    };
    let check_l1 = |m: &memo_store::ThreadMemo, tls: &memo_store::TlsState, active: bool| -> Option<T> {
        let e = m.mres_ptr.as_deref()?[ptr_idx].as_ref()?;
        if e.defs_ptr != defs_ptr || e.name_h != name_h || e.site_u != site_u32 || e.input_tag != input_tag { return None; }
        let p = &e.payload;
        if p.input.addr != input_ptr || p.name.as_ref() != name { return None; }
        prop_obs(tls, active, &p.obs, p.reconciled.then_some(defs_ptr));
        Some(p.result.get::<T>())
    };
    let (l1_or_l2, mb_nh) = memo_store::with_tls(|tls| {
        let (active, has_ov, mut stale) = (tls.obs_flags.get() != 0, tls.has_overlay.get(), false);
        let mk_nh = |ih: u64| { let mut h = FxHasher::default(); name_h.hash(&mut h); ih.hash(&mut h); h.finish() };
        let mb_nh_v = {
            let mb = tls.memo.borrow();
            if let Some(m) = mb.as_deref() {
                if m.epoch == cur_epoch {
                    if let Some(v) = check_l1(m, tls, active) { return (Some((v, 0u8, None, false)), None); }
                    let nh_opt = memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr).map(mk_nh);
                    if let Some(nh) = nh_opt { if let Some((v, s, p, pr)) = search_l2(m, tls, active, nh) { return (Some((v, s, Some(p), pr)), Some(nh)); } }
                    nh_opt
                } else { stale = true; memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr).map(mk_nh) }
            } else { memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr).map(mk_nh) }
        };
        if stale { *tls.memo.borrow_mut() = None; }
        if has_ov {
            if let Some(ov) = tls.overlay.borrow().as_deref().filter(|s| s.epoch == cur_epoch) {
                if let Some(v) = check_l1(ov, tls, active) { return (Some((v, 0u8, None, false)), None); }
                if let Some(nh) = mb_nh_v { if let Some((v, s, p, pr)) = search_l2(ov, tls, active, nh) { return (Some((v, s, Some(p), pr)), Some(nh)); } }
            }
        }
        (None, mb_nh_v)
    });
    if let Some((value, 0, None, _)) = l1_or_l2 { memo_stats::inc(&memo_stats::MRES_HIT); return value; }
    let (nh, found) = match (l1_or_l2, mb_nh) {
        (Some((v, st, Some(p), pr)), Some(nh)) => (nh, Some((v, st, p, pr))),
        (None, Some(nh)) => (nh, None),
        _ => {
            let h32 = hash_ty(input) as i32;
            let ih = (h32 as i64) as u64;
            let nh = { let mut h = FxHasher::default(); name_h.hash(&mut h); ih.hash(&mut h); h.finish() };
            (nh, memo_store::with_tls(|tls| { memo_store::store_step_hash_tls(tls, cur_epoch, input, h32); let active = tls.obs_flags.get() != 0; memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_l2(m, tls, active, nh)) }))
        }
    };
    let found = found.or_else(|| {
        if !cross_ok { return None; }
        let (mut cands, mut n_cands): ([Option<std::sync::Arc<memo_store::SharedMemResEntry>>; 2], usize) = ([None, None], 0);
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(nh)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_mres.get(&(nh, site_u)) { for e in bucket.iter().rev().flatten() { if e.name.as_ref() == name && e.input.matches(input, &eq_ty) { cands[n_cands] = Some(std::sync::Arc::clone(e)); n_cands += 1; } } } }
        }
        for e in cands[..n_cands].iter().flatten() {
            if e.obs.validate_defs(cur_epoch, defs_ptr, defs, &match_missing, &match_present, &same_def) {
                let obs = e.obs.to_obs(defs_ptr);
                context_obs::propagate_shifted_retag(&obs, 0, Some(defs_ptr));
                let val = e.result.get::<T>();
                let payload = Rc::new(memo_store::MemResPayload { name: Box::from(name), input: Stored::new(input.clone()), obs, result: Stored::new(val.clone()), reconciled: true, promoted: std::sync::atomic::AtomicBool::new(true) });
                return Some((val, 2u8, payload, false));
            }
        }
        None
    });
    if let Some((value, src_tag, payload, need_sx_promo)) = found {
        memo_stats::inc(match src_tag { 0 => &memo_stats::MRES_HIT, 1 => &memo_stats::MRES_XHIT, _ => &memo_stats::MRES_SXHIT });
        if src_tag > 0 && verify::should_verify() {
            verify::record();
            let vf = context_obs::ResFrame::push();
            let actual = verify::with_verifying(|| compute(resolve_ctx, defs.clone(), name, input.clone()));
            let _ = vf.finish();
            assert!(verify_eq(&value, &actual), "Inconsistent cross-defs member resolution reuse");
        }
        if need_sx_promo && payload.input.val.is_inline() && payload.result.val.is_inline() {
            if let Some(sobs) = context_obs::SharedObs::try_from_obs(&payload.obs) { memo_store::shared_x_put_mres(cur_epoch, nh, site_u, memo_store::SharedMemResEntry { name: std::sync::Arc::from(name), input: payload.input.clone(), obs: sobs, result: payload.result.clone() }); }
        }
        let payload = payload.for_input(input, input_ptr);
        memo_store::with_mut(cur_epoch, |m| {
            m.keep_defs(defs_ptr, defs);
            if src_tag == 2 { push_x3(&mut m.x_member_resolutions, (nh, site_u), Rc::clone(&payload), 8192); }
            if src_tag > 0 { push_bounded(&mut m.member_resolutions, (defs_ptr, nh, site_u), Rc::clone(&payload), 2048, 1536, 4, |&(d, _, _)| d == defs_ptr); }
            m.put_mres_ptr(ptr_idx, memo_store::MemResPtrEntry { defs_ptr, name_h, site_u: site_u32, input_tag, payload });
        });
        return value;
    }
    let mut frame = context_obs::ResFrame::push();
    memo_stats::inc(&memo_stats::MRES_MISS);
    let input_keep = Stored::new(input.clone());
    let result = compute(resolve_ctx, defs.clone(), name, input.clone());
    frame.disarm();
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let mut obs = context_obs::finish_res_ctx(ctx);
        let x_ok = cross_ok && !obs.near_limit && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, &match_missing, &match_present, &same_def);
        let payload = Rc::new(memo_store::MemResPayload { name: Box::from(name), input: input_keep, obs, result: result_keep, reconciled: x_ok, promoted: std::sync::atomic::AtomicBool::new(false) });
        m.keep_defs(defs_ptr, defs);
        if x_ok { push_x3(&mut m.x_member_resolutions, (nh, site_u), Rc::clone(&payload), 8192); }
        push_bounded(&mut m.member_resolutions, (defs_ptr, nh, site_u), Rc::clone(&payload), 2048, 1536, 4, |&(d, _, _)| d == defs_ptr);
        m.put_mres_ptr(ptr_idx, memo_store::MemResPtrEntry { defs_ptr, name_h, site_u: site_u32, input_tag, payload });
    });
    result
}

pub fn reuseStepImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, site: i64, defs: &D, flags: i64, path: Vec<String>, input: &T,
    hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool, verify_eq: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool,
    compute: impl Fn(D, i64, Vec<String>, T) -> T,
) -> T {
    if !cache_enabled() { return compute(defs.clone(), flags, path, input.clone()); }
    let (defs_ptr, f_u, cur_epoch) = (deref_addr(defs), flags as usize, memo_store::cur_epoch());
    let (matching, depth) = if f_u >= 1024 { (true, f_u - 1024) } else { (false, f_u) };
    let in_hash = memo_store::cached_step_hash(cur_epoch, input, &hash_ty);
    let (key, xkey, empty_path) = ((defs_ptr, matching, in_hash, site as usize), (matching, in_hash, site as usize), path.is_empty());

    let found = memo_store::with_lookup_and_ctx(
        cur_epoch,
        |m, ctx| {
            if let Some(bucket) = m.steps.get(&key) {
                for entry in bucket.iter().rev() {
                    if entry.depth == depth && entry.path == path && entry.input.matches(input, &eq_ty) {
                        context_obs::propagate_shifted_ctx(ctx, &entry.obs, 0);
                        return Some((entry.result.get::<T>(), None));
                    }
                }
                if depth < 32 {
                    for entry in bucket.iter().rev() {
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                            if disjoint_path(&path, &entry.obs) && entry.input.matches(input, &eq_ty) {
                                context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                                return Some((entry.result.get::<T>(), None));
                            }
                        }
                    }
                }
            }
            if cross_ok && depth < 32 {
                if let Some(bucket) = m.x_steps.get(&xkey) {
                    for entry in bucket.iter().rev() {
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                            if disjoint_path(&path, &entry.obs) && entry.input.matches(input, &eq_ty)
                                && context_obs::validate_defs(cur_epoch, defs_ptr, &entry.obs, defs, &match_missing, &match_present, &same_def)
                            {
                                context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, Some(defs_ptr));
                                let mut robs = entry.obs.clone(); robs.def_origin = defs_ptr;
                                return Some((entry.result.get::<T>(), Some((entry.depth, robs, entry.result.clone()))));
                            }
                        }
                    }
                }
            }
            None
        },
        |ctx| if empty_path { context_obs::push_res_ctx(ctx) } else { context_obs::push_obs_ctx(ctx) },
    );
    if let Some((result, from_x)) = found {
        memo_stats::inc(if from_x.is_some() { &memo_stats::STEP_XHIT } else { &memo_stats::STEP_HIT });
        if let Some((e_depth, e_obs, e_res)) = from_x {
            if verify::should_verify() {
                verify::record();
                let actual = verify::with_verifying(|| compute(defs.clone(), flags, path, input.clone()));
                assert!(verify_eq(&result, &actual), "Inconsistent cross-defs step reuse");
            }
            let input_keep = Stored::new(input.clone());
            memo_store::with_mut(cur_epoch, |m| {
                m.keep_defs(defs_ptr, defs);
                push_bounded(&mut m.steps, key, memo_store::StepEntry { input: input_keep, depth: e_depth, path: Vec::new(), obs: e_obs, result: e_res }, 1536, 1152, 4, |&(d, _, _, _)| d == defs_ptr);
            });
        }
        return result;
    }
    memo_stats::inc(&memo_stats::STEP_MISS);

    let (input_keep, path_keep) = (Stored::new(input.clone()), path.clone());
    let result = if empty_path {
        let mut f = context_obs::ResFrame::arm(); let r = compute(defs.clone(), flags, path, input.clone()); f.disarm(); r
    } else {
        let mut f = context_obs::Frame::arm(); let r = compute(defs.clone(), flags, path, input.clone()); f.disarm(); r
    };
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let mut obs = if empty_path { context_obs::finish_res_ctx(ctx) } else { context_obs::finish_obs_ctx(ctx) };
        let x_ok = cross_ok && obs.is_context_free() && depth < 32
            && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, &match_missing, &match_present, &same_def);
        m.keep_defs(defs_ptr, defs);
        if x_ok { push_bounded_x(&mut m.x_steps, xkey, memo_store::StepEntry { input: input_keep.clone(), depth, path: Vec::new(), obs: context_obs::clone_obs_for_x(&obs), result: result_keep.clone() }, 4096, 2); }
        push_bounded(&mut m.steps, key, memo_store::StepEntry { input: input_keep, depth, path: path_keep, obs, result: result_keep }, 1536, 1152, 4, |&(d, _, _, _)| d == defs_ptr);
    });
    result
}

pub fn reuseExpansionImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, I, V: Deref + Clone + 'static>(
    cross_ok: bool, defs: &D, tag: &str, input: I, matching: bool, depth: i64, path: Vec<String>, ty: &T,
    hash_cmp_ty: impl Fn(&T) -> i64, same_ty: impl Fn(&T, &T) -> bool, verify_eq: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool,
    compute: impl Fn(D, I) -> T,
) -> T {
    if !cache_enabled() { return compute(defs.clone(), input); }
    let defs_ptr = deref_addr(defs);
    let mut h = FxHasher::default();
    tag.hash(&mut h); matching.hash(&mut h); (hash_cmp_ty(ty) as u64).hash(&mut h);
    let (eh, cur_epoch) = (h.finish(), memo_store::cur_epoch());
    let key = (defs_ptr, eh);

    let found = memo_store::with_read(cur_epoch, |m| {
        if let Some(bucket) = m.expansions.get(&key) {
            for entry in bucket.iter().rev() {
                if entry.depth == depth && entry.matching == matching && entry.path == path && entry.ty.matches(ty, &same_ty) {
                    context_obs::propagate(&entry.obs);
                    return Some((entry.result.get::<T>(), false));
                }
            }
            if depth < 32 {
                for entry in bucket.iter().rev() {
                    let delta = if depth > entry.depth { (depth - entry.depth) as usize } else { 0 };
                    if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                        if entry.matching == matching && disjoint_path(&path, &entry.obs) && entry.ty.matches(ty, &same_ty) {
                            context_obs::propagate_shifted(&entry.obs, shift);
                            return Some((entry.result.get::<T>(), false));
                        }
                    }
                }
            }
        }
        if cross_ok && depth < 32 {
            if let Some(bucket) = m.x_expansions.get(&eh) {
                for entry in bucket.iter().rev() {
                    let delta = if depth > entry.depth { (depth - entry.depth) as usize } else { 0 };
                    if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                        if entry.matching == matching && disjoint_path(&path, &entry.obs) && entry.ty.matches(ty, &same_ty)
                            && context_obs::validate_defs(cur_epoch, defs_ptr, &entry.obs, defs, &match_missing, &match_present, &same_def)
                        {
                            context_obs::propagate_shifted_retag(&entry.obs, shift, Some(defs_ptr));
                            return Some((entry.result.get::<T>(), true));
                        }
                    }
                }
            }
        }
        None
    });
    if let Some((result, from_x)) = found {
        memo_stats::inc(if from_x { &memo_stats::EXP_XHIT } else { &memo_stats::EXP_HIT });
        if from_x && verify::should_verify() {
            verify::record();
            let actual = verify::with_verifying(|| compute(defs.clone(), input));
            assert!(verify_eq(&result, &actual), "Inconsistent cross-defs expansion reuse");
        }
        return result;
    }
    memo_stats::inc(&memo_stats::EXP_MISS);

    let (ty_keep, empty_path) = (Stored::new(ty.clone()), path.is_empty());
    let (result, mut obs) = if empty_path {
        let f = context_obs::ResFrame::push(); let r = compute(defs.clone(), input); (r, f.finish())
    } else {
        let f = context_obs::Frame::push(); let r = compute(defs.clone(), input); (r, f.finish())
    };
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut(cur_epoch, |m| {
        let x_ok = cross_ok && obs.is_context_free() && depth < 32
            && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, &match_missing, &match_present, &same_def);
        m.keep_defs(defs_ptr, defs);
        if x_ok { push_bounded_x(&mut m.x_expansions, eh, memo_store::ExpEntry { matching, depth, path: Vec::new(), ty: ty_keep.clone(), obs: context_obs::clone_obs_for_x(&obs), result: result_keep.clone() }, 4096, 2); }
        push_bounded(&mut m.expansions, key, memo_store::ExpEntry { matching, depth, path, ty: ty_keep, obs, result: result_keep }, 1536, 1152, 4, |&(d, _)| d == defs_ptr);
    });
    result
}

pub fn reuseComparisonImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, I>(
    site: i64, defs: D, subject: T, input: I, matching: bool, depth: i64, path: Vec<String>, ty: T,
    hash_step_ty: impl Fn(&T) -> i64, eq_step_ty: impl Fn(&T, &T) -> bool,
    hash_cmp_ty: impl Fn(&T) -> i64, same_ty: impl Fn(&T, &T) -> bool,
    compare: impl Fn(D, T, I) -> bool,
) -> bool {
    if !cache_enabled() { return compare(defs, subject, input); }
    let (defs_ptr, cur_epoch) = (deref_addr(&defs), memo_store::cur_epoch());
    let subject_hash = memo_store::cached_step_hash(cur_epoch, &subject, &hash_step_ty);
    let mut th = FxHasher::default();
    matching.hash(&mut th); (hash_cmp_ty(&ty) as u64).hash(&mut th);
    let key = (defs_ptr, subject_hash, th.finish(), site as usize);

    let found = memo_store::with_read(cur_epoch, |m| {
        let bucket = m.comparisons.get(&key)?;
        for entry in bucket.iter().rev() {
            if entry.depth == depth && entry.matching == matching && entry.path == path
                && entry.subject.matches(&subject, &eq_step_ty) && entry.ty.matches(&ty, &same_ty)
            { context_obs::propagate(&entry.obs); return Some(entry.value); }
        }
        if depth < 32 {
            for entry in bucket.iter().rev() {
                let delta = if depth > entry.depth { (depth - entry.depth) as usize } else { 0 };
                if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                    if entry.matching == matching && disjoint_path(&path, &entry.obs)
                        && entry.subject.matches(&subject, &eq_step_ty) && entry.ty.matches(&ty, &same_ty)
                    { context_obs::propagate_shifted(&entry.obs, shift); return Some(entry.value); }
                }
            }
        }
        None
    });
    if let Some(value) = found {
        memo_stats::inc(&memo_stats::CMP_HIT);
        if verify::should_verify() {
            verify::record();
            let vf = context_obs::Frame::push();
            let actual = verify::with_verifying(|| compare(defs, subject, input));
            let _ = vf.finish();
            assert_eq!(value, actual, "Inconsistent conditional comparison");
        }
        return value;
    }
    memo_stats::inc(&memo_stats::CMP_MISS);

    let (subject_keep, ty_keep) = (Stored::new(subject.clone()), Stored::new(ty));
    let defs_ref = defs.clone();
    let frame = context_obs::Frame::push();
    let value = compare(defs, subject, input);
    let obs = frame.finish();
    memo_store::with_mut(cur_epoch, |m| {
        m.keep_defs(defs_ptr, &defs_ref);
        push_bounded(&mut m.comparisons, key, memo_store::CmpEntry { subject: subject_keep, matching, depth, path, ty: ty_keep, obs, value }, 1024, 768, 4, |&(d, _, _, _)| d == defs_ptr);
    });
    value
}

fn insert_rel_ctx<K: Eq + Hash>(map: &mut FastMap<K, Rc<memo_store::RelPayload>>, key: K, val: Rc<memo_store::RelPayload>, max_entries: usize, clear_threshold: usize, keep_key: impl Fn(&K) -> bool) {
    if !val.obs.is_context_free() && map.get(&key).is_some_and(|e| e.obs.is_context_free()) { return; }
    insert_bounded(map, key, val, max_entries, clear_threshold, keep_key);
}

fn check_relation_core<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, is_sub: bool, defs: &D, flags: i64, src: &T, dst: &T, is_cmp_pair: bool,
    hash_ty: &impl Fn(&T) -> i64, eq_ty: &impl Fn(&T, &T) -> bool,
    match_missing: &impl Fn(&D, &str) -> bool, match_present: &impl Fn(&D, &str, &V) -> bool, same_def: &impl Fn(&V, &V) -> bool,
    eval: impl FnOnce() -> bool,
) -> bool {
    let (defs_ptr, src_ptr, dst_ptr, f_u) = (deref_addr(defs), deref_addr(src), deref_addr(dst), flags as usize);
    let (is_direct, depth, mode_bits) = (f_u < 1024, f_u & 255, f_u & !255);
    let (mode_u32, pair_tag) = (mode_bits as u32, memo_store::rel_pair_tag(src_ptr, dst_ptr));
    let allow_cross = cross_ok && is_cmp_pair && depth < 40 && (mode_bits < 2048 || (mode_bits >= 4096 && mode_bits < 5120) || mode_bits == 12288);
    let (key, ctx_key, cur_epoch) = ((defs_ptr, f_u, src_ptr, dst_ptr), (defs_ptr, mode_bits, src_ptr, dst_ptr), memo_store::cur_epoch());
    let fast_idx = memo_store::rel_fast_idx(defs_ptr, mode_bits, src_ptr, dst_ptr);
    let mut named_hash: Option<u64> = None;

    let prop = |tls: &memo_store::TlsState, active: bool, obs: &context_obs::Obs, shift: u8, retag: Option<usize>| {
        if active && (shift > 0 || !obs.is_trivial()) { let mut ctx = tls.ctx.borrow_mut(); context_obs::propagate_shifted_ctx_retag(&mut ctx, obs, shift, retag); tls.obs_flags.set(ctx.flags()); }
    };
    let search_named_l2 = |m: &memo_store::ThreadMemo, tls: &memo_store::TlsState, active: bool, nh: u64| {
        if !m.rel_named_ctx.is_empty() {
            if let Some(bucket) = m.rel_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
                for entry in bucket.iter().rev() {
                    let shift_opt = if is_direct { context_obs::can_reuse_direct(&entry.obs, depth.saturating_sub(entry.depth)) } else { context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) };
                    if let Some(shift) = shift_opt {
                        if entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty) { prop(tls, active, &entry.obs, shift, entry.reconciled.then_some(defs_ptr)); return Some((entry.value, true, 0u8, Some(Rc::clone(entry)), false)); }
                    }
                }
            }
        }
        if allow_cross && !m.x_relations.is_empty() {
            if let Some(bucket) = m.x_relations.get(&(mode_bits, nh)) {
                for entry in bucket.iter().rev().flatten() {
                    if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                        if entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty) && context_obs::validate_defs(cur_epoch, defs_ptr, &entry.obs, defs, match_missing, match_present, same_def) {
                            let promo = !entry.promoted.load(std::sync::atomic::Ordering::Relaxed) && !entry.promoted.swap(true, std::sync::atomic::Ordering::Relaxed);
                            prop(tls, active, &entry.obs, shift, Some(defs_ptr));
                            return Some((entry.value, true, 1u8, Some(Rc::clone(entry)), promo));
                        }
                    }
                }
            }
        }
        None
    };
    let check_assumed = |tls: &memo_store::TlsState, nh: u64| {
        if !is_sub { return None; }
        let mut ctx = tls.ctx.borrow_mut();
        let (es, ed, ep, val, min_d, max_d) = ctx.assumed_cache.as_ref()?.get(&(defs_ptr, mode_bits, 0, nh))?;
        if *max_d < depth && ep.is_empty() && es.matches(src, eq_ty) && ed.matches(dst, eq_ty) {
            let (val, min_d, max_d) = (*val, *min_d, *max_d);
            if let Some(top) = ctx.assumed.last_mut() { if min_d < top.0 { top.0 = min_d; } if max_d > top.1 { top.1 = max_d; } }
            if let Some(top) = ctx.obs.last_mut() { top.hit_path = true; top.clear_touched(); top.mark_def_overflow(); }
            tls.obs_flags.set(ctx.flags());
            return Some((val, false, 0u8, None, false));
        }
        None
    };
    let check_l1_in = |m: &memo_store::ThreadMemo, tls: &memo_store::TlsState, active: bool| -> Option<(bool, bool)> {
        let e = m.rel_fast.as_deref()?[fast_idx].as_ref()?;
        if e.defs_ptr != defs_ptr || e.pair_tag != pair_tag || e.mode_bits != mode_u32 { return None; }
        let p = &e.payload;
        if p.src.addr != src_ptr || p.dst.addr != dst_ptr { return None; }
        let shift = if is_direct { context_obs::can_reuse_direct(&p.obs, depth.saturating_sub(p.depth))? } else { context_obs::can_reuse_at(&p.obs, depth.saturating_sub(p.depth))? };
        prop(tls, active, &p.obs, shift, p.reconciled.then_some(defs_ptr));
        Some((p.value, depth != p.depth || p.cond_depth != 0))
    };
    let search_l2_in = |m: &memo_store::ThreadMemo, tls: &memo_store::TlsState, active: bool, nh_fast: Option<u64>| {
        if depth < 40 {
            if !m.rel_ctx_free.is_empty() {
                if let Some(entry) = m.rel_ctx_free.get(&ctx_key) {
                    let shift_opt = if is_direct { context_obs::can_reuse_direct(&entry.obs, depth.saturating_sub(entry.depth)) } else { context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) };
                    if let Some(shift) = shift_opt {
                        prop(tls, active, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                        return Some((entry.value, depth != entry.depth || entry.cond_depth != 0, 0u8, Some(Rc::clone(entry)), false));
                    }
                }
            }
            if let Some(nh) = nh_fast { if let Some(hit) = search_named_l2(m, tls, active, nh) { return Some(hit); } }
        }
        if !m.rel_map.is_empty() {
            if let Some(entry) = m.rel_map.get(&key) { if !is_sub || entry.value { prop(tls, active, &entry.obs, 0, None); return Some((entry.value, false, 0u8, None, false)); } }
        }
        None
    };
    let l1_hit = memo_store::with_tls(|tls| {
        let (active, has_ov, mut stale) = (tls.obs_flags.get() != 0, tls.has_overlay.get(), false);
        let (mut hs_opt, mut hd_opt, mut nh_fast) = (None, None, None);
        {
            let mb = tls.memo.borrow();
            if let Some(m) = mb.as_deref() {
                if m.epoch == cur_epoch {
                    if depth < 40 { if let Some(hit) = check_l1_in(m, tls, active) { return Ok(hit); } }
                    if is_cmp_pair && depth < 40 {
                        let (h1, h2) = memo_store::peek_step_hash_pair_tls(tls, cur_epoch, src_ptr, dst_ptr);
                        hs_opt = h1; hd_opt = h2; nh_fast = h1.zip(h2).map(|(a, b)| combine_pair_hash(a, b));
                    }
                    if let Some(hit) = search_l2_in(m, tls, active, nh_fast) { return Err((Some(hit), hs_opt, hd_opt, nh_fast)); }
                    if !has_ov { return Err((nh_fast.and_then(|nh| check_assumed(tls, nh)), hs_opt, hd_opt, nh_fast)); }
                } else { stale = true; }
            }
        }
        if stale { *tls.memo.borrow_mut() = None; }
        if is_cmp_pair && depth < 40 && hs_opt.is_none() && hd_opt.is_none() {
            let (h1, h2) = memo_store::peek_step_hash_pair_tls(tls, cur_epoch, src_ptr, dst_ptr);
            hs_opt = h1; hd_opt = h2; nh_fast = h1.zip(h2).map(|(a, b)| combine_pair_hash(a, b));
        }
        if has_ov {
            if let Some(ov) = tls.overlay.borrow().as_deref().filter(|s| s.epoch == cur_epoch) {
                if depth < 40 { if let Some(hit) = check_l1_in(ov, tls, active) { return Ok(hit); } }
                return Err((search_l2_in(ov, tls, active, nh_fast).or_else(|| nh_fast.and_then(|nh| check_assumed(tls, nh))), hs_opt, hd_opt, nh_fast));
            }
        }
        Err((nh_fast.and_then(|nh| check_assumed(tls, nh)), hs_opt, hd_opt, nh_fast))
    });
    let (found, need_named_l2, hs_prev, hd_prev) = match l1_hit {
        Ok((value, from_ctx)) => {
            memo_stats::inc(&memo_stats::REL_HIT);
            if from_ctx && verify::should_verify() {
                verify::record();
                let bf = context_obs::BothFrame::push(is_sub, depth);
                let actual = verify::with_verifying(eval);
                let _ = bf.finish();
                assert_eq!(value, actual, "Inconsistent relation reuse");
            }
            return value;
        }
        Err((Some(hit), _, _, nh_f)) => { named_hash = nh_f; (Some(hit), false, None, None) }
        Err((None, _, _, Some(nh))) => { named_hash = Some(nh); (None, false, None, None) }
        Err((None, hs_p, hd_p, None)) => (None, is_cmp_pair && depth < 40, hs_p, hd_p),
    };
    let found = found.or_else(|| {
        if !need_named_l2 { return None; }
        let (hs, hd) = (hs_prev.unwrap_or_else(|| ((hash_ty(src) as i32) as i64) as u64), hd_prev.unwrap_or_else(|| ((hash_ty(dst) as i32) as i64) as u64));
        let nh = combine_pair_hash(hs, hd);
        named_hash = Some(nh);
        memo_store::with_tls(|tls| {
            memo_store::store_step_hash_pair_tls(tls, cur_epoch, hs_prev.is_none().then_some((src, hs as i32)), hd_prev.is_none().then_some((dst, hd as i32)));
            let active = tls.obs_flags.get() != 0;
            memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_named_l2(m, tls, active, nh)).or_else(|| check_assumed(tls, nh))
        })
    });
    let found = found.or_else(|| {
        if !allow_cross { return None; }
        let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
        let (mut cands, mut n_cands): ([Option<(std::sync::Arc<memo_store::SharedRelEntry>, u8)>; 2], usize) = ([None, None], 0);
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(nh)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_rel.get(&(mode_bits, nh)) { for e in bucket.iter().rev().flatten() { if let Some(shift) = e.obs.can_reuse_at(depth.saturating_sub(e.depth)) { if e.src.matches(src, eq_ty) && e.dst.matches(dst, eq_ty) { cands[n_cands] = Some((std::sync::Arc::clone(e), shift)); n_cands += 1; } } } } }
        }
        for (entry, shift) in cands[..n_cands].iter().flatten() {
            if entry.obs.validate_defs(cur_epoch, defs_ptr, defs, match_missing, match_present, same_def) {
                let obs = entry.obs.to_obs(defs_ptr);
                context_obs::propagate_shifted_retag(&obs, *shift, Some(defs_ptr));
                let payload = Rc::new(memo_store::RelPayload { src: Stored::new(src.clone()), dst: Stored::new(dst.clone()), obs, cond_depth: entry.cond_depth, depth: entry.depth, value: entry.value, reconciled: true, promoted: std::sync::atomic::AtomicBool::new(true) });
                return Some((entry.value, true, 2u8, Some(payload), false));
            }
        }
        None
    });
    if let Some((value, from_ctx, src_tag, mb_promo, need_sx_promo)) = found {
        memo_stats::inc(match src_tag { 0 => &memo_stats::REL_HIT, 1 => &memo_stats::REL_XHIT, _ => &memo_stats::REL_SXHIT });
        if let Some(payload) = mb_promo {
            if need_sx_promo && payload.src.val.is_inline() && payload.dst.val.is_inline() {
                if let Some(nh) = named_hash { if let Some(sobs) = context_obs::SharedObs::try_from_obs(&payload.obs) { memo_store::shared_x_put_rel(cur_epoch, mode_bits, nh, memo_store::SharedRelEntry { src: payload.src.clone(), dst: payload.dst.clone(), obs: sobs, cond_depth: payload.cond_depth, depth: payload.depth, value }); } }
            }
            let payload = payload.for_pair(src, src_ptr, dst, dst_ptr);
            memo_store::with_mut(cur_epoch, |m| {
                m.keep_defs(defs_ptr, defs);
                if src_tag == 2 { push_x3(&mut m.x_relations, (mode_bits, named_hash.unwrap_or(0)), Rc::clone(&payload), 16384); }
                if src_tag > 0 {
                    if let Some(nh) = named_hash { push_bounded(&mut m.rel_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 3072, 2304, 6, |&(d, _, _)| d == defs_ptr); }
                    insert_rel_ctx(&mut m.rel_ctx_free, ctx_key, Rc::clone(&payload), 6144, 4608, |&(d, _, _, _)| d == defs_ptr);
                }
                m.put_rel_fast(fast_idx, memo_store::RelFastEntry { defs_ptr, pair_tag, mode_bits: mode_u32, payload });
            });
        }
        if (from_ctx || src_tag > 0) && verify::should_verify() {
            verify::record();
            let bf = context_obs::BothFrame::push(is_sub, depth);
            let actual = verify::with_verifying(eval);
            let _ = bf.finish();
            assert_eq!(value, actual, "Inconsistent relation reuse");
        }
        return value;
    }
    let mut bframe = context_obs::BothFrame::push(is_sub, depth);
    memo_stats::inc(&memo_stats::REL_MISS);
    let value = eval();
    bframe.disarm();
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let (mut obs, used_assumption, min_d, max_d) = context_obs::finish_both_ctx(ctx, is_sub, depth);
        if is_sub && used_assumption {
            if !obs.near_limit && depth < 40 && max_d < depth {
                let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                let ac = ctx.assumed_cache.get_or_insert_with(Default::default);
                if ac.len() < 4096 { ac.insert((defs_ptr, mode_bits, 0, nh), (Stored::new(src.clone()), Stored::new(dst.clone()), Vec::new(), value, min_d, max_d)); }
            }
            return;
        }
        let (src_keep, dst_keep) = (Stored::new(src.clone()), Stored::new(dst.clone()));
        let can_rel_ctx = depth < 40 && if is_direct { !obs.near_limit } else { obs.is_context_free() };
        let x_ok = allow_cross && obs.is_context_free() && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, match_missing, match_present, same_def);
        m.keep_defs(defs_ptr, defs);
        if can_rel_ctx {
            let payload = Rc::new(memo_store::RelPayload { src: src_keep, dst: dst_keep, obs, cond_depth: 0, depth, value, reconciled: x_ok, promoted: std::sync::atomic::AtomicBool::new(false) });
            if x_ok {
                let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                push_x3(&mut m.x_relations, (mode_bits, nh), Rc::clone(&payload), 16384);
            }
            if is_cmp_pair { let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty)); push_bounded(&mut m.rel_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 3072, 2304, 6, |&(d, _, _)| d == defs_ptr); }
            m.put_rel_fast(fast_idx, memo_store::RelFastEntry { defs_ptr, pair_tag, mode_bits: mode_u32, payload: Rc::clone(&payload) });
            insert_rel_ctx(&mut m.rel_ctx_free, ctx_key, payload, 6144, 4608, |&(d, _, _, _)| d == defs_ptr);
        } else if !is_sub || value {
            insert_bounded(&mut m.rel_map, key, memo_store::RelEntry { _src: src_keep, _dst: dst_keep, obs, value }, 2048, 1536, |&(d, _, _, _)| d == defs_ptr);
        }
    });
    value
}

pub fn reuseRelationImpl<R, D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, defs: &D, flags: i64, src: &T, dst: &T, is_cmp_pair: bool, resolve: R,
    hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool,
    compute: impl Fn(R, D, i64, T, T) -> bool,
) -> bool {
    if !cache_enabled() { return compute(resolve, defs.clone(), flags, src.clone(), dst.clone()); }
    check_relation_core(cross_ok, false, defs, flags, src, dst, is_cmp_pair, &hash_ty, &eq_ty, &match_missing, &match_present, &same_def, || compute(resolve, defs.clone(), flags, src.clone(), dst.clone()))
}

pub fn reuseSubRelationImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, R: Clone, P: Clone, V: Deref + Clone + 'static>(
    cross_ok: bool, defs: &D, flags: i64, src: &T, dst: &T, is_cmp_pair: bool, resolve: &R, path: &P,
    hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool,
    compute: impl Fn(R, P, D, i64, T, T) -> bool,
) -> bool {
    if !cache_enabled() { return compute(resolve.clone(), path.clone(), defs.clone(), flags, src.clone(), dst.clone()); }
    check_relation_core(cross_ok, true, defs, flags, src, dst, is_cmp_pair, &hash_ty, &eq_ty, &match_missing, &match_present, &same_def, || compute(resolve.clone(), path.clone(), defs.clone(), flags, src.clone(), dst.clone()))
}

fn check_scoped_core<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, is_sub: bool, defs: &D, flags: i64, path: Vec<String>, src: &T, dst: &T, is_cmp_pair: bool,
    hash_ty: &impl Fn(&T) -> i64, eq_ty: &impl Fn(&T, &T) -> bool,
    match_missing: &impl Fn(&D, &str) -> bool, match_present: &impl Fn(&D, &str, &V) -> bool, same_def: &impl Fn(&V, &V) -> bool,
    eval: impl FnOnce(Vec<String>) -> bool,
) -> bool {
    let (defs_ptr, src_ptr, dst_ptr, f_u) = (deref_addr(defs), deref_addr(src), deref_addr(dst), flags as usize);
    let (cond_depth, rem) = (f_u / 2048, f_u % 2048);
    let (mode_bits, depth) = (rem & !255, rem & 255);
    let allow_cross = cross_ok && mode_bits < 1024 && is_cmp_pair && cond_depth < 32 && depth < 40;
    let (shared_key, cur_epoch) = ((defs_ptr, mode_bits, src_ptr, dst_ptr), memo_store::cur_epoch());
    let (mut pair_hash_opt, mut path_hash_opt): (Option<u64>, Option<u64>) = (None, None);

    let found = memo_store::with_read_and_ctx(cur_epoch, |m, ctx| {
        if cond_depth < 32 && depth < 40 {
            if !m.rel_ctx_free.is_empty() {
                if let Some(entry) = m.rel_ctx_free.get(&shared_key) {
                    if disjoint_path(&path, &entry.obs) {
                        let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                            context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                            return Some((entry.value, true, 0u8, None, false));
                        }
                    }
                }
            }
            let check_snc = is_cmp_pair && !m.rel_named_ctx.is_empty();
            let check_x = allow_cross && !m.x_relations.is_empty();
            if check_snc || check_x {
                let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                if check_snc {
                    if let Some(bucket) = m.rel_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
                        for entry in bucket.iter().rev() {
                            let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                            if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                                if disjoint_path(&path, &entry.obs) && entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty) {
                                    context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                                    return Some((entry.value, true, 0u8, None, false));
                                }
                            }
                        }
                    }
                }
                if check_x {
                    if let Some(bucket) = m.x_relations.get(&(mode_bits, nh)) {
                        for entry in bucket.iter().rev().flatten() {
                            let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                            if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                                if disjoint_path(&path, &entry.obs) && entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty)
                                    && context_obs::validate_defs(cur_epoch, defs_ptr, &entry.obs, defs, match_missing, match_present, same_def)
                                {
                                    let promo = !entry.promoted.load(std::sync::atomic::Ordering::Relaxed) && !entry.promoted.swap(true, std::sync::atomic::Ordering::Relaxed);
                                    context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, Some(defs_ptr));
                                    return Some((entry.value, true, 1u8, Some(Rc::clone(entry)), promo));
                                }
                            }
                        }
                    }
                }
            }
        }
        if is_sub && cond_depth < 32 && depth < 40 {
            if let Some(ac) = ctx.assumed_cache.as_ref() {
                if !ac.is_empty() {
                    let ph = *path_hash_opt.get_or_insert_with(|| hash_str_slice(&path));
                    let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                    if let Some((es, ed, ep, val, min_d, max_d)) = ac.get(&(defs_ptr, f_u & !255, ph, nh)) {
                        if *max_d < depth && *ep == path && es.matches(src, eq_ty) && ed.matches(dst, eq_ty) {
                            if let Some(top) = ctx.assumed.last_mut() { if *min_d < top.0 { top.0 = *min_d; } if *max_d > top.1 { top.1 = *max_d; } }
                            if let Some(top) = ctx.obs.last_mut() { top.hit_path = true; top.clear_touched(); top.mark_def_overflow(); }
                            return Some((*val, false, 0u8, None, false));
                        }
                    }
                }
            }
        }
        if !m.scoped_map.is_empty() {
            let ph = *path_hash_opt.get_or_insert_with(|| hash_str_slice(&path));
            let pair_h = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
            if let Some(bucket) = m.scoped_map.get(&(defs_ptr, f_u, ph, pair_h)) {
                for entry in bucket.iter().rev() {
                    if entry.path == path && entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty) {
                        if !is_sub || entry.value { context_obs::propagate_shifted_ctx(ctx, &entry.obs, 0); return Some((entry.value, false, 0u8, None, false)); }
                        break;
                    }
                }
            }
        }
        None
    });
    let found = found.or_else(|| {
        if !allow_cross { return None; }
        let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
        let (mut cands, mut n_cands): ([Option<(std::sync::Arc<memo_store::SharedRelEntry>, u8)>; 2], usize) = ([None, None], 0);
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(nh)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_rel.get(&(mode_bits, nh)) { for e in bucket.iter().rev().flatten() { let d = cond_depth.saturating_sub(e.cond_depth).max(depth.saturating_sub(e.depth)); if let Some(shift) = e.obs.can_reuse_at(d) { if e.obs.disjoint_path(&path) && e.src.matches(src, eq_ty) && e.dst.matches(dst, eq_ty) { cands[n_cands] = Some((std::sync::Arc::clone(e), shift)); n_cands += 1; } } } } }
        }
        for (entry, shift) in cands[..n_cands].iter().flatten() {
            if entry.obs.validate_defs(cur_epoch, defs_ptr, defs, match_missing, match_present, same_def) {
                let obs = entry.obs.to_obs(defs_ptr);
                context_obs::propagate_shifted_retag(&obs, *shift, Some(defs_ptr));
                let payload = Rc::new(memo_store::RelPayload { src: Stored::new(src.clone()), dst: Stored::new(dst.clone()), obs, cond_depth: entry.cond_depth, depth: entry.depth, value: entry.value, reconciled: true, promoted: std::sync::atomic::AtomicBool::new(true) });
                return Some((entry.value, true, 2u8, Some(payload), false));
            }
        }
        None
    });
    if let Some((value, from_ctx, src_tag, mb_promo, need_sx_promo)) = found {
        memo_stats::inc(match src_tag { 0 => &memo_stats::SREL_HIT, 1 => &memo_stats::SREL_XHIT, _ => &memo_stats::SREL_SXHIT });
        if src_tag > 0 {
            if let Some(payload) = mb_promo {
                if need_sx_promo && payload.src.val.is_inline() && payload.dst.val.is_inline() {
                    if let Some(nh) = pair_hash_opt { if let Some(sobs) = context_obs::SharedObs::try_from_obs(&payload.obs) { memo_store::shared_x_put_rel(cur_epoch, mode_bits, nh, memo_store::SharedRelEntry { src: payload.src.clone(), dst: payload.dst.clone(), obs: sobs, cond_depth: payload.cond_depth, depth: payload.depth, value }); } }
                }
                let payload = payload.for_pair(src, src_ptr, dst, dst_ptr);
                memo_store::with_mut(cur_epoch, |m| {
                    m.keep_defs(defs_ptr, defs);
                    if let Some(nh) = pair_hash_opt {
                        if src_tag == 2 { push_x3(&mut m.x_relations, (mode_bits, nh), Rc::clone(&payload), 16384); }
                        push_bounded(&mut m.rel_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 3072, 2304, 6, |&(d, _, _)| d == defs_ptr);
                    }
                    insert_rel_ctx(&mut m.rel_ctx_free, shared_key, payload, 6144, 4608, |&(d, _, _, _)| d == defs_ptr);
                });
            }
        }
        if (from_ctx || src_tag > 0) && verify::should_verify() {
            verify::record();
            let bf = context_obs::BothFrame::push(is_sub, depth);
            let actual = verify::with_verifying(|| eval(path));
            let _ = bf.finish();
            assert_eq!(value, actual, "Inconsistent scoped relation reuse");
        }
        return value;
    }
    let mut bframe = context_obs::BothFrame::push(is_sub, depth);
    memo_stats::inc(&memo_stats::SREL_MISS);
    let (path_keep, eval_path) = if is_sub { (path, Vec::new()) } else { (path.clone(), path) };
    let value = eval(eval_path);
    bframe.disarm();
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let (mut obs, used_assumption, min_d, max_d) = context_obs::finish_both_ctx(ctx, is_sub, depth);
        if is_sub && used_assumption {
            if !obs.near_limit && cond_depth < 32 && depth < 40 && max_d < depth {
                let ph = *path_hash_opt.get_or_insert_with(|| hash_str_slice(&path_keep));
                let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                let ac = ctx.assumed_cache.get_or_insert_with(Default::default);
                if ac.len() < 4096 { ac.insert((defs_ptr, f_u & !255, ph, nh), (Stored::new(src.clone()), Stored::new(dst.clone()), path_keep, value, min_d, max_d)); }
            }
            return;
        }
        let (src_keep, dst_keep) = (Stored::new(src.clone()), Stored::new(dst.clone()));
        let can_ctx = obs.is_context_free() && cond_depth < 32 && depth < 40;
        m.keep_defs(defs_ptr, defs);
        if can_ctx {
            let x_ok = allow_cross && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, match_missing, match_present, same_def);
            let payload = Rc::new(memo_store::RelPayload { src: src_keep, dst: dst_keep, obs, cond_depth, depth, value, reconciled: x_ok, promoted: std::sync::atomic::AtomicBool::new(false) });
            if x_ok {
                let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                push_x3(&mut m.x_relations, (mode_bits, nh), Rc::clone(&payload), 16384);
            }
            if is_cmp_pair { let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty)); push_bounded(&mut m.rel_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 3072, 2304, 6, |&(d, _, _)| d == defs_ptr); }
            insert_rel_ctx(&mut m.rel_ctx_free, shared_key, payload, 6144, 4608, |&(d, _, _, _)| d == defs_ptr);
        } else if !is_sub || value {
            let ph = *path_hash_opt.get_or_insert_with(|| hash_str_slice(&path_keep));
            let pair_h = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
            push_bounded(&mut m.scoped_map, (defs_ptr, f_u, ph, pair_h), memo_store::ScopedEntry { src: src_keep, dst: dst_keep, path: path_keep, obs, value }, 2048, 1536, 4, |&(d, _, _, _)| d == defs_ptr);
        }
    });
    value
}

pub fn reuseScopedRelationImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, defs: &D, flags: i64, path: Vec<String>, src: &T, dst: &T, is_cmp_pair: bool,
    hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool,
    compute: impl Fn(D, i64, Vec<String>, T, T) -> bool,
) -> bool {
    if !cache_enabled() { return compute(defs.clone(), flags, path, src.clone(), dst.clone()); }
    check_scoped_core(cross_ok, false, defs, flags, path, src, dst, is_cmp_pair, &hash_ty, &eq_ty, &match_missing, &match_present, &same_def, |p| compute(defs.clone(), flags, p, src.clone(), dst.clone()))
}

pub fn reuseSubScopedRelationImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, P: Clone, R: Clone, S: Clone, V: Deref + Clone + 'static>(
    cross_ok: bool, defs: &D, flags: i64, path: Vec<String>, src: &T, dst: &T, is_cmp_pair: bool, proj: &P, resolve: &R, sub_path: &S,
    hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool,
    compute: impl Fn(P, R, S, D, i64, T, T) -> bool,
) -> bool {
    if !cache_enabled() { return compute(proj.clone(), resolve.clone(), sub_path.clone(), defs.clone(), flags, src.clone(), dst.clone()); }
    check_scoped_core(cross_ok, true, defs, flags, path, src, dst, is_cmp_pair, &hash_ty, &eq_ty, &match_missing, &match_present, &same_def, |_| compute(proj.clone(), resolve.clone(), sub_path.clone(), defs.clone(), flags, src.clone(), dst.clone()))
}
