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
#[inline(always)] fn clear_map<K, V>(m: &mut FastMap<K, V>) { if !m.is_empty() { m.clear(); } }
impl Stored {
    #[inline(always)] fn new<T: Deref + Clone + 'static>(p: T) -> Self { Self { addr: deref_addr(&p), val: InlineAny::new(p) } }
    #[inline(always)] fn get<T: Clone + 'static>(&self) -> T { self.val.downcast_ref::<T>().expect("memo type match").clone() }
    #[inline(always)] fn get_ref<T: 'static>(&self) -> &T { self.val.downcast_ref::<T>().expect("memo type match") }
    #[inline(always)] fn matches<T: Deref + 'static>(&self, target: &T, eq_fn: &impl Fn(&T, &T) -> bool) -> bool { self.addr == deref_addr(target) || self.val.downcast_ref::<T>().is_some_and(|e| eq_fn(e, target)) }
}

#[inline] fn hash_str_bytes(s: &str) -> u64 { let mut h = FxHasher::default(); h.write(s.as_bytes()); h.finish() }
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
    let bloom = obs.bloom;
    for s in path {
        let h = hash_str_bytes(s);
        if (bloom & (1u64 << (h & 63))) != 0 && touched.iter().any(|(th, t)| *th == h && t.as_ref() == s.as_str()) { return false; }
    }
    true
}
fn push_bounded_x<K: Eq + Hash, V>(map: &mut FastMap<K, Vec<V>>, key: K, val: V, max_buckets: usize, max_bucket_len: usize) {
    if map.len() >= max_buckets && !map.contains_key(&key) { let mut keep = false; map.retain(|_, _| { keep = !keep; keep }); }
    let bucket = map.entry(key).or_default();
    if bucket.len() >= max_bucket_len { bucket.remove(0); }
    bucket.push(val);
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
    pub static RES_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static RES_XHIT: AtomicUsize = AtomicUsize::new(0);
    pub static RES_SXHIT: AtomicUsize = AtomicUsize::new(0);
    pub static RES_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static MRES_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static MRES_XHIT: AtomicUsize = AtomicUsize::new(0);
    pub static MRES_SXHIT: AtomicUsize = AtomicUsize::new(0);
    pub static MRES_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static EXP_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static EXP_XHIT: AtomicUsize = AtomicUsize::new(0);
    pub static EXP_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static REL_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static REL_XHIT: AtomicUsize = AtomicUsize::new(0);
    pub static REL_SXHIT: AtomicUsize = AtomicUsize::new(0);
    pub static REL_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static SREL_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static SREL_XHIT: AtomicUsize = AtomicUsize::new(0);
    pub static SREL_SXHIT: AtomicUsize = AtomicUsize::new(0);
    pub static SREL_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static STEP_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static STEP_XHIT: AtomicUsize = AtomicUsize::new(0);
    pub static STEP_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static CMP_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static CMP_MISS: AtomicUsize = AtomicUsize::new(0);
    #[inline(always)] pub fn enabled() -> bool { *ENABLED.get_or_init(|| std::env::var("TYPURS_TRACE_MEMO").as_deref() == Ok("1")) }
    #[inline(always)] pub fn inc(c: &AtomicUsize) { if enabled() { c.fetch_add(1, Ordering::Relaxed); } }
    pub fn report() {
        if !enabled() { return; }
        let rows = [
            ("resolutions", RES_HIT.swap(0, Ordering::Relaxed), RES_XHIT.swap(0, Ordering::Relaxed), RES_SXHIT.swap(0, Ordering::Relaxed), RES_MISS.swap(0, Ordering::Relaxed)),
            ("member_res", MRES_HIT.swap(0, Ordering::Relaxed), MRES_XHIT.swap(0, Ordering::Relaxed), MRES_SXHIT.swap(0, Ordering::Relaxed), MRES_MISS.swap(0, Ordering::Relaxed)),
            ("expansions", EXP_HIT.swap(0, Ordering::Relaxed), EXP_XHIT.swap(0, Ordering::Relaxed), 0, EXP_MISS.swap(0, Ordering::Relaxed)),
            ("relations", REL_HIT.swap(0, Ordering::Relaxed), REL_XHIT.swap(0, Ordering::Relaxed), REL_SXHIT.swap(0, Ordering::Relaxed), REL_MISS.swap(0, Ordering::Relaxed)),
            ("scoped_rel", SREL_HIT.swap(0, Ordering::Relaxed), SREL_XHIT.swap(0, Ordering::Relaxed), SREL_SXHIT.swap(0, Ordering::Relaxed), SREL_MISS.swap(0, Ordering::Relaxed)),
            ("steps", STEP_HIT.swap(0, Ordering::Relaxed), STEP_XHIT.swap(0, Ordering::Relaxed), 0, STEP_MISS.swap(0, Ordering::Relaxed)),
            ("comparisons", CMP_HIT.swap(0, Ordering::Relaxed), 0, 0, CMP_MISS.swap(0, Ordering::Relaxed)),
        ];
        for (name, h, xh, sxh, m) in rows {
            let tot = h + xh + sxh + m;
            if tot > 0 {
                let pct = ((h + xh + sxh) as f64) * 100.0 / (tot as f64);
                eprintln!("[memo] {:12} hits={:7} xhits={:7} sxhits={:6} miss={:7} ({:5.1}%)", name, h, xh, sxh, m, pct);
            }
        }
    }
}

mod context_obs {
    use super::Stored;
    use std::rc::Rc;
    use std::sync::Arc;

    const MAX_TOUCHED: usize = 128;
    const MAX_DEF_DEPS: usize = 32;
    const INTERN_MASK: usize = 8191;
    pub const MAX_DEPTH_SHIFT: u8 = 24;
    pub type DefDep = (u64, Rc<str>, Option<Stored>);
    pub type SharedDefDep = (u64, Arc<str>, Option<Stored>);

    #[derive(Clone)]
    pub struct SharedObs {
        pub hit_path: bool, pub near_limit: bool, pub depth_shift: u8, pub bloom: u64,
        pub touched: Option<Arc<Vec<(u64, Arc<str>)>>>,
        pub def_bloom_lo: u64, pub def_bloom_hi: u64,
        pub def_deps: Option<Arc<Vec<SharedDefDep>>>,
    }
    impl SharedObs {
        pub fn try_from_obs(obs: &Obs) -> Option<Self> {
            if obs.def_overflow { return None; }
            if obs.def_deps.as_ref().is_some_and(|v| v.len() > 24) || obs.touched.as_ref().is_some_and(|v| v.len() > 24) { return None; }
            let def_deps = match &obs.def_deps {
                Some(rc) if !rc.is_empty() => {
                    let mut out = Vec::with_capacity(rc.len());
                    for (h, s, dv) in rc.iter() {
                        if let Some(d) = dv { if !d.val.is_inline() { return None; } }
                        out.push((*h, Arc::from(s.as_ref()), dv.clone()));
                    }
                    Some(Arc::new(out))
                }
                _ => None,
            };
            let touched = match &obs.touched {
                Some(rc) if !rc.is_empty() => Some(Arc::new(rc.iter().map(|(h, s)| (*h, Arc::from(s.as_ref()))).collect())),
                _ => None,
            };
            Some(Self { hit_path: obs.hit_path, near_limit: obs.near_limit, depth_shift: obs.depth_shift, bloom: obs.bloom, touched, def_bloom_lo: obs.def_bloom_lo, def_bloom_hi: obs.def_bloom_hi, def_deps })
        }
        #[inline] pub fn to_obs(&self, defs_ptr: usize) -> Obs {
            let touched = self.touched.as_ref().map(|a| Rc::new(a.iter().map(|(h, s)| (*h, Rc::from(s.as_ref()))).collect()));
            let def_deps = self.def_deps.as_ref().map(|a| Rc::new(a.iter().map(|(h, s, d)| (*h, Rc::from(s.as_ref()), d.clone())).collect()));
            Obs { hit_path: self.hit_path, near_limit: self.near_limit, depth_shift: self.depth_shift, bloom: self.bloom, touched, def_overflow: false, def_origin: defs_ptr, def_bloom_lo: self.def_bloom_lo, def_bloom_hi: self.def_bloom_hi, def_deps }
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
                if (self.bloom & (1u64 << (h & 63))) != 0 && touched.iter().any(|(th, t)| *th == h && t.as_ref() == s.as_str()) { return false; }
            }
            true
        }
        pub fn validate_defs<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static>(&self, cur_epoch: usize, defs_ptr: usize, defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool) -> bool {
            let Some(arc) = &self.def_deps else { return true; };
            validate_def_slice(cur_epoch, defs_ptr, arc, defs, mm, mp, sd)
        }
    }

    #[derive(Clone, Default)]
    pub struct Obs {
        pub hit_path: bool,
        pub near_limit: bool,
        pub depth_shift: u8,
        pub bloom: u64,
        touched: Option<Rc<Vec<(u64, Rc<str>)>>>,
        pub def_overflow: bool,
        pub def_origin: usize,
        pub def_bloom_lo: u64,
        pub def_bloom_hi: u64,
        pub def_deps: Option<Rc<Vec<DefDep>>>,
    }

    impl Obs {
        #[inline] pub fn is_context_free(&self) -> bool { !self.hit_path && !self.near_limit }
        #[inline] pub fn is_trivial(&self) -> bool { !self.hit_path && !self.near_limit && self.depth_shift == 0 && self.touched_is_empty() && !self.def_overflow && self.def_deps.is_none() }
        #[inline] pub fn touched_slice(&self) -> Option<&[(u64, Rc<str>)]> { self.touched.as_deref().map(|v| v.as_slice()) }
        #[inline] pub fn touched_is_empty(&self) -> bool { self.touched.as_ref().map_or(true, |v| v.is_empty()) }
        #[inline] pub fn clear_touched(&mut self) { self.bloom = 0; self.touched = None; }
        #[inline] pub fn mark_def_overflow(&mut self) { self.def_overflow = true; self.def_origin = 0; self.def_bloom_lo = 0; self.def_bloom_hi = 0; self.def_deps = None; }

        #[inline]
        fn has_def(&self, h: u64, b0: u64, b1: u64, name: &str) -> bool {
            (self.def_bloom_lo & b0) != 0 && (self.def_bloom_hi & b1) != 0
                && self.def_deps.as_ref().is_some_and(|rc| rc.iter().rev().any(|(th, tn, _)| *th == h && tn.as_ref() == name))
        }

        #[inline]
        fn push_def_interned(&mut self, h: u64, b0: u64, b1: u64, origin: usize, name: &Rc<str>, val: Option<&Stored>) {
            if self.def_overflow { return; }
            if let Some(rc) = &self.def_deps {
                if (self.def_bloom_lo & b0) != 0 && (self.def_bloom_hi & b1) != 0 {
                    if rc.last().is_some_and(|(th, tn, _)| *th == h && (Rc::ptr_eq(tn, name) || tn.as_ref() == name.as_ref())) { return; }
                    if rc.iter().rev().skip(1).any(|(th, tn, _)| *th == h && (Rc::ptr_eq(tn, name) || tn.as_ref() == name.as_ref())) { return; }
                }
                if rc.len() >= MAX_DEF_DEPS { self.mark_def_overflow(); return; }
                if self.def_origin != origin { self.def_origin = 0; }
            } else {
                self.def_origin = origin;
            }
            self.def_bloom_lo |= b0;
            self.def_bloom_hi |= b1;
            let vec = Rc::make_mut(self.def_deps.get_or_insert_with(|| Rc::new(Vec::with_capacity(4))));
            vec.push((h, Rc::clone(name), val.cloned()));
        }

        fn merge_defs_from(&mut self, other: &Obs, retag_origin: Option<usize>) {
            if self.def_overflow { return; }
            if other.def_overflow { self.mark_def_overflow(); return; }
            let Some(orc) = &other.def_deps else { return; };
            if orc.is_empty() { return; }
            let o_orig = retag_origin.unwrap_or(other.def_origin);
            match &self.def_deps {
                None => {
                    self.def_bloom_lo = other.def_bloom_lo; self.def_bloom_hi = other.def_bloom_hi;
                    self.def_origin = o_orig; self.def_deps = Some(Rc::clone(orc));
                    return;
                }
                Some(src) if src.is_empty() => {
                    self.def_bloom_lo = other.def_bloom_lo; self.def_bloom_hi = other.def_bloom_hi;
                    self.def_origin = o_orig; self.def_deps = Some(Rc::clone(orc));
                    return;
                }
                Some(src) if Rc::ptr_eq(src, orc) => {
                    if self.def_origin != o_orig { self.def_origin = 0; }
                    return;
                }
                Some(src) if (self.def_bloom_lo & other.def_bloom_lo) == 0 || (self.def_bloom_hi & other.def_bloom_hi) == 0 => {
                    if src.len() + orc.len() > MAX_DEF_DEPS { self.mark_def_overflow(); return; }
                    self.def_bloom_lo |= other.def_bloom_lo; self.def_bloom_hi |= other.def_bloom_hi;
                    if self.def_origin != o_orig { self.def_origin = 0; }
                    Rc::make_mut(self.def_deps.as_mut().unwrap()).extend_from_slice(orc);
                    return;
                }
                Some(src) if orc.len() == 1 && self.def_origin == o_orig && (self.def_bloom_lo & other.def_bloom_lo) != 0 && (self.def_bloom_hi & other.def_bloom_hi) != 0 => {
                    let (h, name, _) = &orc[0];
                    if src.last().is_some_and(|(th, tn, _)| *th == *h && (Rc::ptr_eq(tn, name) || tn.as_ref() == name.as_ref())) { return; }
                }
                _ => {}
            }
            if self.def_origin != o_orig { self.def_origin = 0; }
            for (h, name, val) in orc.iter() {
                let (b0, b1) = (1u64 << (*h & 63), 1u64 << ((*h >> 6) & 63));
                self.push_def_interned(*h, b0, b1, o_orig, name, val.as_ref());
                if self.def_overflow { break; }
            }
        }

        #[inline]
        fn push_touched_interned(&mut self, h: u64, name: &Rc<str>) {
            if self.hit_path || self.near_limit { return; }
            let bit = 1u64 << (h & 63);
            if let Some(rc) = &self.touched {
                if (self.bloom & bit) != 0 && rc.iter().any(|(th, t)| *th == h && (Rc::ptr_eq(t, name) || t.as_ref() == name.as_ref())) { return; }
                if rc.len() >= MAX_TOUCHED { self.hit_path = true; self.clear_touched(); return; }
            }
            self.bloom |= bit;
            let v = Rc::make_mut(self.touched.get_or_insert_with(|| Rc::new(Vec::with_capacity(4))));
            v.push((h, Rc::clone(name)));
        }

        #[inline] fn merge_from(&mut self, other: &Obs) { self.merge_from_shifted_retag(other, 0, None); }

        fn merge_from_shifted_retag(&mut self, other: &Obs, added_shift: u8, retag_origin: Option<usize>) {
            self.merge_defs_from(other, retag_origin);
            if other.hit_path { self.hit_path = true; }
            if other.near_limit { self.near_limit = true; }
            let total_shift = other.depth_shift.saturating_add(added_shift);
            if total_shift > MAX_DEPTH_SHIFT { self.near_limit = true; }
            else if total_shift > self.depth_shift { self.depth_shift = total_shift; }
            if self.hit_path || self.near_limit { self.clear_touched(); return; }
            let Some(other_rc) = &other.touched else { return; };
            if other_rc.is_empty() { return; }
            match &self.touched {
                None => { self.bloom = other.bloom; self.touched = Some(Rc::clone(other_rc)); return; }
                Some(self_rc) if self_rc.is_empty() => { self.bloom = other.bloom; self.touched = Some(Rc::clone(other_rc)); return; }
                Some(self_rc) if Rc::ptr_eq(self_rc, other_rc) => { return; }
                Some(self_rc) if (self.bloom & other.bloom) == 0 => {
                    if self_rc.len() + other_rc.len() > MAX_TOUCHED { self.hit_path = true; self.clear_touched(); return; }
                    self.bloom |= other.bloom;
                    Rc::make_mut(self.touched.as_mut().unwrap()).extend_from_slice(other_rc);
                    return;
                }
                _ => {}
            }
            for (h, name) in other_rc.iter() {
                self.push_touched_interned(*h, name);
                if self.hit_path { break; }
            }
        }
    }

    #[inline(always)] fn lookup_dc_slot<'a>(dc: &'a super::memo_store::DefLookupCache, cur_epoch: usize, defs_ptr: usize, h: u64, name: &str) -> Option<&'a super::memo_store::DefCacheSlot> {
        if dc.epoch != cur_epoch { return None; }
        let sl = dc.slots.as_deref()?[super::memo_store::DefLookupCache::slot_idx(defs_ptr, h)].as_ref()?;
        (sl.defs_ptr == defs_ptr && sl.hash == h && sl.name.as_ref() == name).then_some(sl)
    }

    fn validate_def_slice<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static, S: AsRef<str>>(
        cur_epoch: usize, defs_ptr: usize, deps: &[(u64, S, Option<Stored>)], defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool,
    ) -> bool {
        super::memo_store::with_tls(|tls| {
            let mut dc_opt = Some(tls.def_cache.borrow());
            for (h, name_s, mb_val) in deps.iter() {
                let name = name_s.as_ref();
                let dc = dc_opt.get_or_insert_with(|| tls.def_cache.borrow());
                match (mb_val, lookup_dc_slot(dc, cur_epoch, defs_ptr, *h, name)) {
                    (None, Some(sl)) => if sl.def_val.is_some() { return false; },
                    (None, None) => { dc_opt = None; if !mm(defs, name) { return false; } }
                    (Some(sv), Some(sl)) => match &sl.def_val {
                        None => return false,
                        Some(actual) if actual.addr == sv.addr => {}
                        Some(actual) => if !sd(actual.get_ref::<V>(), sv.get_ref::<V>()) { return false; }
                    }
                    (Some(sv), None) => { dc_opt = None; if !mp(defs, name, sv.get_ref::<V>()) { return false; } }
                }
            }
            true
        })
    }

    pub fn reconcile_defs<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static>(
        cur_epoch: usize, obs: &mut Obs, defs_ptr: usize, defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool,
    ) -> bool {
        if obs.def_overflow { return false; }
        if obs.def_deps.is_none() || obs.def_origin == defs_ptr { return true; }
        let Some(rc) = obs.def_deps.as_mut() else { return true; };
        let vec = Rc::make_mut(rc);
        let ok = super::memo_store::with_tls(|tls| {
            let mut dc_opt = Some(tls.def_cache.borrow());
            for (h, name, mb_val) in vec.iter_mut() {
                let dc = dc_opt.get_or_insert_with(|| tls.def_cache.borrow());
                let mut clear_val = false;
                match (mb_val.as_ref(), lookup_dc_slot(dc, cur_epoch, defs_ptr, *h, name)) {
                    (None, Some(sl)) => if sl.def_val.is_some() { return false; },
                    (None, None) => { dc_opt = None; if !mm(defs, name) { return false; } }
                    (Some(sv), Some(sl)) => match &sl.def_val {
                        None => clear_val = true,
                        Some(actual) if actual.addr == sv.addr => {}
                        Some(actual) => if !sd(actual.get_ref::<V>(), sv.get_ref::<V>()) { return false; }
                    }
                    (Some(sv), None) => {
                        dc_opt = None;
                        if !mp(defs, name, sv.get_ref::<V>()) {
                            let dc2 = dc_opt.get_or_insert_with(|| tls.def_cache.borrow());
                            if lookup_dc_slot(dc2, cur_epoch, defs_ptr, *h, name).is_some_and(|sl| sl.def_val.is_none()) { clear_val = true; }
                            else { return false; }
                        }
                    }
                }
                if clear_val { *mb_val = None; }
            }
            true
        });
        if ok { obs.def_origin = defs_ptr; true } else { obs.mark_def_overflow(); false }
    }

    pub fn validate_defs<D: std::ops::Deref + Clone + 'static, V: std::ops::Deref + Clone + 'static>(
        cur_epoch: usize, defs_ptr: usize, obs: &Obs, defs: &D, mm: &impl Fn(&D, &str) -> bool, mp: &impl Fn(&D, &str, &V) -> bool, sd: &impl Fn(&V, &V) -> bool,
    ) -> bool {
        if obs.def_overflow { return false; }
        let Some(rc) = &obs.def_deps else { return true; };
        validate_def_slice(cur_epoch, defs_ptr, rc, defs, mm, mp, sd)
    }

    #[inline] pub fn clone_obs_for_x(obs: &Obs) -> Obs { let mut out = obs.clone(); out.def_origin = 0; out }
    #[inline] fn intern_str(table: &mut Option<Box<[Option<(u64, Rc<str>)>]>>, h: u64, name: &str) -> Rc<str> {
        let slots = table.get_or_insert_with(|| vec![None; INTERN_MASK + 1].into_boxed_slice());
        let idx = (h as usize) & INTERN_MASK;
        if let Some((sh, rc)) = &slots[idx] { if *sh == h && rc.as_ref() == name { return Rc::clone(rc); } }
        let rc: Rc<str> = Rc::from(name);
        slots[idx] = Some((h, Rc::clone(&rc)));
        rc
    }
    #[inline] pub fn record_def_cached(ctx: &mut Ctx, defs_ptr: usize, h: u64, rc_name: &Rc<str>, val: Option<&Stored>) {
        let (b0, b1) = (1u64 << (h & 63), 1u64 << ((h >> 6) & 63));
        if let Some(top) = ctx.obs.last_mut() { if !top.def_overflow { top.push_def_interned(h, b0, b1, defs_ptr, rc_name, val); } }
        if let Some(rtop) = ctx.res_obs.last_mut() { if !rtop.def_overflow { rtop.push_def_interned(h, b0, b1, defs_ptr, rc_name, val); } }
    }
    #[inline] pub fn intern_in_ctx(ctx: &mut Ctx, h: u64, name: &str) -> Rc<str> { intern_str(&mut ctx.str_intern, h, name) }
    #[inline] pub fn record_def(defs_ptr: usize, name: &str, val: Option<Stored>) {
        super::memo_store::with_active_def_ctx(|ctx| {
            let need_o = ctx.obs.last().is_some_and(|t| !t.def_overflow);
            let need_r = ctx.res_obs.last().is_some_and(|t| !t.def_overflow);
            if !need_o && !need_r { return; }
            let h = super::hash_str_bytes(name);
            let (b0, b1) = (1u64 << (h & 63), 1u64 << ((h >> 6) & 63));
            let push_o = need_o && !ctx.obs.last().unwrap().has_def(h, b0, b1, name);
            let push_r = need_r && !ctx.res_obs.last().unwrap().has_def(h, b0, b1, name);
            if !push_o && !push_r { return; }
            let rc_name = intern_str(&mut ctx.str_intern, h, name);
            if push_o { ctx.obs.last_mut().unwrap().push_def_interned(h, b0, b1, defs_ptr, &rc_name, val.as_ref()); }
            if push_r { ctx.res_obs.last_mut().unwrap().push_def_interned(h, b0, b1, defs_ptr, &rc_name, val.as_ref()); }
        });
    }
    pub type AssumedCache = super::FastMap<(usize, usize, u64, u64), (super::Stored, super::Stored, Vec<String>, bool, usize, usize)>;
    pub struct Ctx { pub obs: Vec<Obs>, pub res_obs: Vec<Obs>, pub assumed: Vec<(usize, usize)>, pub assumed_cache: Option<AssumedCache>, pub str_intern: Option<Box<[Option<(u64, Rc<str>)>]>> }
    impl Ctx {
        pub const fn new() -> Self { Self { obs: Vec::new(), res_obs: Vec::new(), assumed: Vec::new(), assumed_cache: None, str_intern: None } }
        #[inline(always)] pub fn flags(&self) -> u8 {
            if self.obs.is_empty() && self.res_obs.is_empty() { return 0; }
            if self.obs.last().is_some_and(|t| !t.def_overflow) || self.res_obs.last().is_some_and(|t| !t.def_overflow) { 3 } else { 2 }
        }
    }
    pub struct ResFrame { active: bool }
    impl ResFrame {
        #[inline] pub fn push() -> Self { super::memo_store::with_ctx(push_res_ctx); Self { active: true } }
        #[inline] pub fn arm() -> Self { Self { active: true } }
        #[inline] pub fn disarm(&mut self) { self.active = false; }
        #[inline] pub fn finish(mut self) -> Obs { self.active = false; super::memo_store::with_ctx(finish_res_ctx) }
    }
    impl Drop for ResFrame { fn drop(&mut self) { if self.active { super::memo_store::with_ctx(|ctx| { let _ = finish_res_ctx(ctx); }); } } }
    pub struct Frame { active: bool }
    impl Frame {
        #[inline] pub fn arm() -> Self { Self { active: true } }
        #[inline] pub fn disarm(&mut self) { self.active = false; }
        #[inline] pub fn push() -> Self { super::memo_store::with_ctx(push_obs_ctx); Self { active: true } }
        #[inline] pub fn finish(mut self) -> Obs { self.active = false; super::memo_store::with_ctx(finish_obs_ctx) }
    }
    impl Drop for Frame { fn drop(&mut self) { if self.active { super::memo_store::with_ctx(|ctx| { let _ = finish_obs_ctx(ctx); }); } } }
    pub struct BothFrame { active: bool, propagate_assumed: bool, cur_depth: usize }
    impl BothFrame {
        #[inline] pub fn disarm(&mut self) { self.active = false; }
        #[inline] pub fn push(propagate_assumed: bool, cur_depth: usize) -> Self { super::memo_store::with_ctx(push_both_ctx); Self { active: true, propagate_assumed, cur_depth } }
        #[inline] pub fn finish(mut self) -> (Obs, bool, usize, usize) { self.active = false; let (p, d) = (self.propagate_assumed, self.cur_depth); super::memo_store::with_ctx(|ctx| finish_both_ctx(ctx, p, d)) }
    }
    impl Drop for BothFrame { fn drop(&mut self) { if self.active { let (p, d) = (self.propagate_assumed, self.cur_depth); super::memo_store::with_ctx(|ctx| { let _ = finish_both_ctx(ctx, p, d); }); } } }
    #[inline] pub fn mark_assumed_at(depth: usize) { super::memo_store::with_ctx(|ctx| { if let Some(top) = ctx.assumed.last_mut() { if depth < top.0 { top.0 = depth; } if depth > top.1 { top.1 = depth; } } }); }
    #[inline] pub fn mark_assumed_any() { super::memo_store::with_ctx(|ctx| { if let Some(top) = ctx.assumed.last_mut() { top.0 = 0; top.1 = usize::MAX; } }); }
    #[inline] pub fn record_alias(name: &str, hit: bool) {
        super::memo_store::with_active_ctx(|ctx| {
            let need_o = ctx.obs.last().is_some_and(|t| !t.hit_path && !t.near_limit);
            let need_r = ctx.res_obs.last().is_some_and(|t| !t.hit_path && !t.near_limit);
            if hit && need_o { let top = ctx.obs.last_mut().unwrap(); top.hit_path = true; top.clear_touched(); }
            let push_o = !hit && need_o;
            if !push_o && !need_r { return; }
            let h = super::hash_str_bytes(name);
            let arc = intern_str(&mut ctx.str_intern, h, name);
            if push_o { ctx.obs.last_mut().unwrap().push_touched_interned(h, &arc); }
            if need_r { ctx.res_obs.last_mut().unwrap().push_touched_interned(h, &arc); }
        });
    }
    #[inline] pub fn record_near_limit() {
        super::memo_store::with_ctx(|ctx| {
            if let Some(top) = ctx.obs.last_mut() { top.near_limit = true; top.clear_touched(); }
            if let Some(rtop) = ctx.res_obs.last_mut() { rtop.near_limit = true; rtop.clear_touched(); }
        });
    }
    #[inline] pub fn can_reuse_at(obs: &Obs, added_shift: usize) -> Option<u8> {
        if !obs.is_context_free() || added_shift > MAX_DEPTH_SHIFT as usize { return None; }
        let add = added_shift as u8;
        if obs.depth_shift.saturating_add(add) <= MAX_DEPTH_SHIFT { Some(add) } else { None }
    }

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
            ctx.obs.clear(); ctx.res_obs.clear(); ctx.assumed.clear(); ctx.str_intern = None;
            if let Some(ac) = ctx.assumed_cache.as_mut() { ac.clear(); }
        });
    }
}

mod memo_store {
    use super::{clear_map, context_obs, deref_addr, hash_str_bytes, push_bounded_x, DynVal, FastMap, InlineAny, Stored};
    use std::cell::{Cell, RefCell};
    use std::ops::Deref;
    use std::rc::Rc;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Arc, OnceLock, RwLock};
    pub struct SharedMapKeyObs { pub epoch: usize, pub slots: [FastMap<String, Vec<MapKeyObsEntry>>; 7] }
    static SHARED_MKO: OnceLock<RwLock<SharedMapKeyObs>> = OnceLock::new();
    #[inline] pub fn shared_mko() -> &'static RwLock<SharedMapKeyObs> { SHARED_MKO.get_or_init(|| RwLock::new(SharedMapKeyObs { epoch: 0, slots: Default::default() })) }

    pub const SHARD_N: usize = 256;
    #[derive(Clone)] pub struct SharedResEntry { pub input: Stored, pub obs: context_obs::SharedObs, pub result: Stored }
    #[derive(Clone)] pub struct SharedMemResEntry { pub name: Arc<str>, pub input: Stored, pub obs: context_obs::SharedObs, pub result: Stored }
    #[derive(Clone)] pub struct SharedRelEntry { pub src: Stored, pub dst: Stored, pub obs: context_obs::SharedObs, pub cond_depth: usize, pub depth: usize, pub value: bool }
    #[derive(Default)]
    pub struct SharedShard {
        pub epoch: usize,
        pub x_res: FastMap<u64, Vec<SharedResEntry>>,
        pub x_mres: FastMap<(u64, usize), Vec<SharedMemResEntry>>,
        pub x_rel: FastMap<(usize, u64), Vec<SharedRelEntry>>,
    }
    static SHARED_X: OnceLock<Box<[RwLock<SharedShard>]>> = OnceLock::new();
    #[inline] pub fn shared_x() -> &'static [RwLock<SharedShard>] { SHARED_X.get_or_init(|| (0..SHARD_N).map(|_| RwLock::new(SharedShard::default())).collect::<Vec<_>>().into_boxed_slice()) }
    #[inline(always)] pub fn shard_idx(h: u64) -> usize { ((h ^ (h >> 16)) as usize) & (SHARD_N - 1) }
    #[inline] pub fn shared_x_put_res(cur_epoch: usize, h: u64, entry: SharedResEntry) {
        if let Ok(mut g) = shared_x()[shard_idx(h)].try_write() {
            if g.epoch != cur_epoch { g.epoch = cur_epoch; g.x_res.clear(); g.x_mres.clear(); g.x_rel.clear(); }
            push_bounded_x(&mut g.x_res, h, entry, 128, 2);
        }
    }
    #[inline] pub fn shared_x_put_mres(cur_epoch: usize, nh: u64, site_u: usize, entry: SharedMemResEntry) {
        if let Ok(mut g) = shared_x()[shard_idx(nh)].try_write() {
            if g.epoch != cur_epoch { g.epoch = cur_epoch; g.x_res.clear(); g.x_mres.clear(); g.x_rel.clear(); }
            push_bounded_x(&mut g.x_mres, (nh, site_u), entry, 128, 2);
        }
    }
    #[inline] pub fn shared_x_put_rel(cur_epoch: usize, mode_bits: usize, nh: u64, entry: SharedRelEntry) {
        if let Ok(mut g) = shared_x()[shard_idx(nh)].try_write() {
            if g.epoch != cur_epoch { g.epoch = cur_epoch; g.x_res.clear(); g.x_mres.clear(); g.x_rel.clear(); }
            push_bounded_x(&mut g.x_rel, (mode_bits, nh), entry, 256, 2);
        }
    }

    pub static EPOCH: AtomicUsize = AtomicUsize::new(0);

    pub struct ResPayload { pub input: Stored, pub obs: context_obs::Obs, pub result: Stored, pub reconciled: bool, pub promoted: std::sync::atomic::AtomicBool }
    impl ResPayload {
        #[inline] pub fn for_input<T: Deref + Clone + 'static>(self: Rc<Self>, input: &T, ptr: usize) -> Rc<Self> {
            if self.input.addr == ptr { self } else { Rc::new(Self { input: Stored::new(input.clone()), obs: self.obs.clone(), result: self.result.clone(), reconciled: self.reconciled, promoted: std::sync::atomic::AtomicBool::new(true) }) }
        }
    }
    pub struct MemResPayload { pub name: Box<str>, pub input: Stored, pub obs: context_obs::Obs, pub result: Stored, pub reconciled: bool, pub promoted: std::sync::atomic::AtomicBool }
    impl MemResPayload {
        #[inline] pub fn for_input<T: Deref + Clone + 'static>(self: Rc<Self>, input: &T, ptr: usize) -> Rc<Self> {
            if self.input.addr == ptr { self } else { Rc::new(Self { name: self.name.clone(), input: Stored::new(input.clone()), obs: self.obs.clone(), result: self.result.clone(), reconciled: self.reconciled, promoted: std::sync::atomic::AtomicBool::new(true) }) }
        }
    }
    pub struct RelPayload { pub src: Stored, pub dst: Stored, pub obs: context_obs::Obs, pub cond_depth: usize, pub depth: usize, pub value: bool, pub reconciled: bool, pub promoted: std::sync::atomic::AtomicBool }
    impl RelPayload {
        #[inline] pub fn for_pair<T: Deref + Clone + 'static>(self: Rc<Self>, src: &T, sp: usize, dst: &T, dp: usize) -> Rc<Self> {
            if self.src.addr == sp && self.dst.addr == dp { self } else { Rc::new(Self { src: Stored::new(src.clone()), dst: Stored::new(dst.clone()), obs: self.obs.clone(), cond_depth: self.cond_depth, depth: self.depth, value: self.value, reconciled: self.reconciled, promoted: std::sync::atomic::AtomicBool::new(true) }) }
        }
    }
    pub struct ResPtrEntry { pub defs_ptr: usize, pub payload: Rc<ResPayload> }
    pub struct MemResPtrEntry { pub defs_ptr: usize, pub site_u: usize, pub name_h: u64, pub payload: Rc<MemResPayload> }
    pub struct RelFastEntry { pub defs_ptr: usize, pub mode_bits: usize, pub from_shared: bool, pub payload: Rc<RelPayload> }
    pub struct TypeFlagEntry { pub _input: Stored, pub known: u64, pub values: u64 }
    pub struct TypeValEntry { pub _input: Stored, pub value: DynVal }
    pub struct CmpEntry { pub subject: Stored, pub matching: bool, pub depth: i64, pub path: Vec<String>, pub ty: Stored, pub obs: context_obs::Obs, pub value: bool }
    pub struct ExpEntry { pub matching: bool, pub depth: i64, pub path: Vec<String>, pub ty: Stored, pub obs: context_obs::Obs, pub result: Stored }
    pub struct StepEntry { pub input: Stored, pub depth: usize, pub path: Vec<String>, pub obs: context_obs::Obs, pub result: Stored }
    pub struct RelEntry { pub _src: Stored, pub _dst: Stored, pub obs: context_obs::Obs, pub value: bool }
    pub struct ScopedEntry { pub src: Stored, pub dst: Stored, pub path: Vec<String>, pub obs: context_obs::Obs, pub value: bool }
    pub struct MapKeyObsEntry { pub ptrs: Vec<(usize, Stored)>, pub value: DynVal }
    pub struct DefCacheSlot { pub defs_ptr: usize, pub hash: u64, pub name: Rc<str>, pub def_val: Option<Stored>, pub maybe_val: Option<InlineAny<2>> }
    #[derive(Default)]
    pub struct DefLookupCache { pub epoch: usize, pub live_defs: Vec<(usize, Stored)>, pub slots: Option<Box<[Option<DefCacheSlot>]>>, pub dirty: Vec<u16>, pub nothing_val: Option<InlineAny<2>> }
    impl DefLookupCache {
        pub const fn new() -> Self { Self { epoch: 0, live_defs: Vec::new(), slots: None, dirty: Vec::new(), nothing_val: None } }
        pub fn clear(&mut self) { self.live_defs.clear(); self.dirty.clear(); self.slots = None; }
        pub fn clear_in_place(&mut self) { self.live_defs.clear(); if let Some(s) = &mut self.slots { for i in self.dirty.drain(..) { s[i as usize] = None; } } else { self.dirty.clear(); } }
        #[inline] pub fn slot_idx(defs_ptr: usize, h: u64) -> usize { ((defs_ptr >> 4).wrapping_mul(0x9e37_79b9) ^ (h as usize)) & 16383 }
    }

    pub const RES_PTR_MASK: usize = 8191;
    pub const MRES_PTR_MASK: usize = 2047;
    pub const REL_FAST_MASK: usize = 16383;
    pub const TYPE_FLAG_MASK: usize = 32767;
    pub const STEP_HASH_MASK: usize = 16383;
    #[inline(always)] pub fn res_ptr_idx(defs_ptr: usize, input_ptr: usize) -> usize { ((defs_ptr >> 4) ^ ((input_ptr >> 4).wrapping_mul(0x9e37_79b9))) & RES_PTR_MASK }
    #[inline(always)] pub fn mres_ptr_idx(defs_ptr: usize, input_ptr: usize, name_h: u64, site_u: usize) -> usize { ((defs_ptr >> 4) ^ ((input_ptr >> 4).wrapping_mul(0x9e37_79b9)) ^ (name_h as usize) ^ site_u.wrapping_mul(0x517c_c1b7)) & MRES_PTR_MASK }
    #[inline(always)] pub fn rel_fast_idx(defs_ptr: usize, mode_bits: usize, src_ptr: usize, dst_ptr: usize) -> usize { ((defs_ptr >> 4) ^ mode_bits.wrapping_mul(0x517c_c1b7) ^ ((src_ptr >> 4).wrapping_mul(0x9e37_79b9)) ^ ((dst_ptr >> 4).wrapping_mul(0xbf58_476d))) & REL_FAST_MASK }
    #[inline(always)] pub fn ptr_slot_idx(ptr: usize, mask: usize) -> usize { ((ptr >> 4).wrapping_mul(0x9e37_79b9)) & mask }

    #[derive(Default)]
    pub struct StepHashCache { pub epoch: usize, pub slots: Option<Box<[Option<(Stored, u64)>]>> }

    #[derive(Default)]
    pub struct ThreadMemo {
        pub epoch: usize,
        pub mko_has_extra_ptrs: bool,
        pub live_defs: Vec<(usize, Stored)>,
        pub res_ptr: Option<Box<[Option<ResPtrEntry>]>>, pub res_ptr_dirty: Vec<u16>,
        pub mres_ptr: Option<Box<[Option<MemResPtrEntry>]>>, pub mres_ptr_dirty: Vec<u16>,
        pub rel_fast: Option<Box<[Option<RelFastEntry>]>>, pub rel_fast_dirty: Vec<u16>,
        pub resolutions: FastMap<(usize, u64), Vec<Rc<ResPayload>>>,
        pub x_resolutions: FastMap<u64, Vec<Rc<ResPayload>>>,
        pub member_resolutions: FastMap<(usize, u64, usize), Vec<Rc<MemResPayload>>>,
        pub x_member_resolutions: FastMap<(u64, usize), Vec<Rc<MemResPayload>>>,
        pub type_flags: Option<Box<[Option<TypeFlagEntry>]>>,
        pub type_values: FastMap<(usize, usize), TypeValEntry>,
        pub map_key_obs: [FastMap<String, Vec<MapKeyObsEntry>>; 7],
        pub comparisons: FastMap<(usize, u64, u64, usize), Vec<CmpEntry>>,
        pub expansions: FastMap<(usize, u64), Vec<ExpEntry>>,
        pub x_expansions: FastMap<u64, Vec<ExpEntry>>,
        pub steps: FastMap<(usize, bool, u64, usize), Vec<StepEntry>>,
        pub x_steps: FastMap<(bool, u64, usize), Vec<StepEntry>>,
        pub shared_ctx_free: FastMap<(usize, usize, usize, usize), Rc<RelPayload>>,
        pub shared_named_ctx: FastMap<(usize, usize, u64), Vec<Rc<RelPayload>>>,
        pub x_relations: FastMap<(usize, u64), Vec<Rc<RelPayload>>>,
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
            if !self.res_ptr_dirty.is_empty() { if let Some(s) = &mut self.res_ptr { for i in self.res_ptr_dirty.drain(..) { s[i as usize] = None; } } else { self.res_ptr_dirty.clear(); } }
            if !self.mres_ptr_dirty.is_empty() { if let Some(s) = &mut self.mres_ptr { for i in self.mres_ptr_dirty.drain(..) { s[i as usize] = None; } } else { self.mres_ptr_dirty.clear(); } }
            if !self.rel_fast_dirty.is_empty() { if let Some(s) = &mut self.rel_fast { for i in self.rel_fast_dirty.drain(..) { s[i as usize] = None; } } else { self.rel_fast_dirty.clear(); } }
            clear_map(&mut self.resolutions); clear_map(&mut self.member_resolutions); clear_map(&mut self.comparisons);
            clear_map(&mut self.expansions); clear_map(&mut self.steps); clear_map(&mut self.shared_ctx_free); clear_map(&mut self.shared_named_ctx);
            clear_map(&mut self.rel_map); clear_map(&mut self.rel_ctx_free); clear_map(&mut self.rel_named_ctx); clear_map(&mut self.scoped_map); clear_map(&mut self.map_key_obs[0]);
            if self.mko_has_extra_ptrs { self.mko_has_extra_ptrs = false; for m in &mut self.map_key_obs[1..] { for b in m.values_mut() { for e in b.iter_mut() { e.ptrs.truncate(1); } } } }
        }
        fn clear_all(&mut self) {
            self.trim_per_defs();
            self.res_ptr = None; self.mres_ptr = None; self.rel_fast = None; self.res_ptr_dirty.clear(); self.mres_ptr_dirty.clear(); self.rel_fast_dirty.clear();
            self.x_resolutions.clear(); self.x_member_resolutions.clear();
            self.type_flags = None; self.type_values.clear();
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
            self.shared_ctx_free.shrink_to_fit(); self.shared_named_ctx.shrink_to_fit(); self.x_relations.shrink_to_fit();
            self.rel_map.shrink_to_fit(); self.rel_ctx_free.shrink_to_fit(); self.rel_named_ctx.shrink_to_fit(); self.scoped_map.shrink_to_fit();
        }
    }

    pub struct ScopedFrame { pub map: FastMap<usize, (Stored, DynVal)> }
    pub struct TlsState { pub obs_flags: Cell<u8>, pub has_overlay: Cell<bool>, pub memo: RefCell<Option<Box<ThreadMemo>>>, pub overlay: RefCell<Option<Rc<ThreadMemo>>>, pub snap_pool: RefCell<Option<ThreadMemo>>, pub ctx: RefCell<context_obs::Ctx>, pub step_hashes: RefCell<Option<StepHashCache>>, pub def_cache: RefCell<DefLookupCache>, pub scoped_stack: RefCell<Vec<ScopedFrame>>, pub scoped_pool: RefCell<Vec<ScopedFrame>> }
    struct TlsDropGuard(*mut TlsState);
    impl Drop for TlsDropGuard { fn drop(&mut self) { if !self.0.is_null() { let _ = TLS_PTR.try_with(|c| c.set(std::ptr::null_mut())); unsafe { drop(Box::from_raw(self.0)); } } } }
    thread_local! {
        static TLS_PTR: Cell<*mut TlsState> = const { Cell::new(std::ptr::null_mut()) };
        static TLS_DROP: Cell<TlsDropGuard> = const { Cell::new(TlsDropGuard(std::ptr::null_mut())) };
    }
    #[cold] #[inline(never)] fn init_tls_ptr() -> *mut TlsState {
        let p = Box::into_raw(Box::new(TlsState { obs_flags: Cell::new(0), has_overlay: Cell::new(false), memo: RefCell::new(None), overlay: RefCell::new(None), snap_pool: RefCell::new(None), ctx: RefCell::new(context_obs::Ctx::new()), step_hashes: RefCell::new(None), def_cache: RefCell::new(DefLookupCache::new()), scoped_stack: RefCell::new(Vec::new()), scoped_pool: RefCell::new(Vec::new()) }));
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
            std::mem::swap(&mut s.shared_ctx_free, &mut m.shared_ctx_free); std::mem::swap(&mut s.shared_named_ctx, &mut m.shared_named_ctx);
            std::mem::swap(&mut s.rel_map, &mut m.rel_map); std::mem::swap(&mut s.rel_ctx_free, &mut m.rel_ctx_free); std::mem::swap(&mut s.rel_named_ctx, &mut m.rel_named_ctx); std::mem::swap(&mut s.scoped_map, &mut m.scoped_map);
            Some(Rc::new(s))
        })
    }

    #[inline(always)] pub fn cur_epoch() -> usize { EPOCH.load(Ordering::Relaxed) }
    #[inline(always)] pub fn with_ctx<R>(f: impl FnOnce(&mut context_obs::Ctx) -> R) -> R { with_tls(|tls| { let mut ctx = tls.ctx.borrow_mut(); let out = f(&mut ctx); tls.obs_flags.set(ctx.flags()); out }) }
    #[inline(always)] pub fn with_active_ctx(f: impl FnOnce(&mut context_obs::Ctx)) { with_tls(|tls| { if tls.obs_flags.get() == 0 { return; } let mut ctx = tls.ctx.borrow_mut(); f(&mut ctx); tls.obs_flags.set(ctx.flags()); }); }
    #[inline(always)] pub fn with_active_def_ctx(f: impl FnOnce(&mut context_obs::Ctx)) { with_tls(|tls| { if (tls.obs_flags.get() & 1) == 0 { return; } let mut ctx = tls.ctx.borrow_mut(); f(&mut ctx); tls.obs_flags.set(ctx.flags()); }); }

    #[inline]
    pub fn def_cache_get_maybe<M: Clone + 'static>(cur_epoch: usize, defs_ptr: usize, h: u64, idx: usize, name: &str, record: bool) -> Option<M> {
        with_tls(|tls| {
            let dc = tls.def_cache.borrow();
            if dc.epoch != cur_epoch { return None; }
            let slot = dc.slots.as_deref()?[idx].as_ref()?;
            if slot.defs_ptr != defs_ptr || slot.hash != h || slot.name.as_ref() != name { return None; }
            let mv = slot.maybe_val.as_ref()?.downcast_ref::<M>()?;
            if record && (tls.obs_flags.get() & 1) != 0 {
                let mut ctx = tls.ctx.borrow_mut();
                context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, slot.def_val.as_ref());
                tls.obs_flags.set(ctx.flags());
            }
            Some(mv.clone())
        })
    }

    #[inline]
    pub fn def_cache_get_member(cur_epoch: usize, defs_ptr: usize, h: u64, idx: usize, name: &str) -> Option<bool> {
        with_tls(|tls| {
            let dc = tls.def_cache.borrow();
            if dc.epoch != cur_epoch { return None; }
            let slot = dc.slots.as_deref()?[idx].as_ref()?;
            if slot.defs_ptr != defs_ptr || slot.hash != h || slot.name.as_ref() != name { return None; }
            if (tls.obs_flags.get() & 1) != 0 {
                let mut ctx = tls.ctx.borrow_mut();
                context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, slot.def_val.as_ref());
                tls.obs_flags.set(ctx.flags());
            }
            Some(slot.def_val.is_some())
        })
    }

    #[inline]
    pub fn def_cache_record<D: Deref + Clone + 'static, M: Clone + 'static>(cur_epoch: usize, defs: &D, name: &str, val: Option<Stored>, maybe_out: Option<&M>, record_obs: bool) {
        let (defs_ptr, h) = (deref_addr(defs), hash_str_bytes(name));
        let idx = DefLookupCache::slot_idx(defs_ptr, h);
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
            if val.is_none() && dc.nothing_val.is_none() { if let Some(mo) = maybe_out { dc.nothing_val = Some(InlineAny::<2>::new(mo.clone())); } }
            if let Some(slot) = &mut slots[idx] {
                if slot.defs_ptr == defs_ptr && slot.hash == h && slot.name.as_ref() == name {
                    if slot.maybe_val.is_none() { if let Some(mo) = maybe_out { slot.maybe_val = Some(InlineAny::<2>::new(mo.clone())); } }
                    if active { let mut ctx = tls.ctx.borrow_mut(); context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, slot.def_val.as_ref()); tls.obs_flags.set(ctx.flags()); }
                    return;
                }
            }
            let rc_name = if let Ok(mut ctx) = tls.ctx.try_borrow_mut() {
                let rn = context_obs::intern_in_ctx(&mut ctx, h, name);
                if active { context_obs::record_def_cached(&mut ctx, defs_ptr, h, &rn, val.as_ref()); tls.obs_flags.set(ctx.flags()); }
                rn
            } else { Rc::from(name) };
            if slots[idx].is_none() { dc.dirty.push(idx as u16); }
            let mv = if val.is_none() { dc.nothing_val.clone().or_else(|| maybe_out.map(|m| InlineAny::<2>::new(m.clone()))) } else { maybe_out.map(|m| InlineAny::<2>::new(m.clone())) };
            slots[idx] = Some(DefCacheSlot { defs_ptr, hash: h, name: rc_name, def_val: val, maybe_val: mv });
        });
    }

    #[inline]
    pub fn def_cache_observe_hit(cur_epoch: usize, defs_ptr: usize, h: u64, idx: usize, name: &str) -> bool {
        with_tls(|tls| {
            if (tls.obs_flags.get() & 1) == 0 { return true; }
            let dc = tls.def_cache.borrow();
            if dc.epoch != cur_epoch { return false; }
            let Some(slot) = dc.slots.as_deref().and_then(|s| s[idx].as_ref()) else { return false; };
            if slot.defs_ptr != defs_ptr || slot.hash != h || slot.name.as_ref() != name { return false; }
            let mut ctx = tls.ctx.borrow_mut();
            context_obs::record_def_cached(&mut ctx, defs_ptr, h, &slot.name, slot.def_val.as_ref());
            tls.obs_flags.set(ctx.flags());
            true
        })
    }

    #[inline(always)]
    pub fn peek_step_hash_tls(tls: &TlsState, cur_epoch: usize, ptr: usize) -> Option<u64> {
        let idx = ptr_slot_idx(ptr, STEP_HASH_MASK);
        tls.step_hashes.borrow().as_ref().filter(|c| c.epoch == cur_epoch).and_then(|c| c.slots.as_deref()?[idx].as_ref().filter(|(s, _)| s.addr == ptr).map(|(_, h)| *h))
    }

    #[inline] pub fn store_step_hash_tls<T: Deref + Clone + 'static>(tls: &TlsState, cur_epoch: usize, ty: &T, h: u64) {
        let idx = ptr_slot_idx(deref_addr(ty), STEP_HASH_MASK);
        let mut b = tls.step_hashes.borrow_mut();
        let cache = b.get_or_insert_with(StepHashCache::default);
        if cache.epoch != cur_epoch { cache.slots = None; cache.epoch = cur_epoch; }
        let slots = cache.slots.get_or_insert_with(|| (0..=STEP_HASH_MASK).map(|_| None).collect::<Vec<_>>().into_boxed_slice());
        slots[idx] = Some((Stored::new(ty.clone()), h));
    }
    #[inline] pub fn store_step_hash<T: Deref + Clone + 'static>(cur_epoch: usize, ty: &T, h: u64) { with_tls(|tls| store_step_hash_tls(tls, cur_epoch, ty, h)); }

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
        let h = hash_ty(ty) as u64;
        store_step_hash(cur_epoch, ty, h);
        h
    }
    pub fn trim_file() {
        with_tls(|tls| {
            tls.def_cache.borrow_mut().clear_in_place();
            if !tls.has_overlay.get() { if let Some(m) = tls.memo.borrow_mut().as_deref_mut() { m.trim_per_defs(); } }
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
            *tls.overlay.borrow_mut() = None;
            *tls.snap_pool.borrow_mut() = None;
            { let mut dc = tls.def_cache.borrow_mut(); dc.clear(); dc.epoch = next; }
            if let Some(c) = tls.step_hashes.borrow_mut().as_mut() { c.slots = None; c.epoch = next; }
            if let Some(m) = tls.memo.borrow_mut().as_deref_mut() { m.clear_all(); m.shrink_all(); m.epoch = next; }
        });
    }
}

mod verify {
    use std::cell::Cell;
    use std::sync::OnceLock;
    static VERIFY_ENV: OnceLock<bool> = OnceLock::new();
    thread_local! {
        static VERIFIED: Cell<usize> = const { Cell::new(0) };
        static VERIFYING: Cell<bool> = const { Cell::new(false) };
    }
    #[inline(always)] pub fn should_verify() -> bool {
        *VERIFY_ENV.get_or_init(|| std::env::var("TYPURS_VERIFY_COMPARISONS").as_deref() == Ok("1")) && !VERIFYING.with(|active| active.get())
    }
    pub fn record() { VERIFIED.with(|n| n.set(n.get() + 1)); }
    pub fn with_verifying<R>(f: impl FnOnce() -> R) -> R {
        VERIFYING.with(|active| active.set(true));
        let res = f();
        VERIFYING.with(|active| active.set(false));
        res
    }
    pub fn report() {
        let count = VERIFIED.with(|n| n.replace(0));
        if count > 0 { eprintln!("typurs: verified {count} cached comparisons"); }
    }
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
                    frame.map.clear();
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
    pub fn get<S, T: Deref + Clone + 'static, R: Clone + 'static>(ctx: S, input: T, compute: impl Fn(S, T) -> R) -> R {
        let input_ptr = deref_addr(&input);
        let state = with_tls(|tls| tls.scoped_stack.borrow().last().map(|frame| frame.map.get(&input_ptr).map(|(_, v)| v.downcast_ref::<R>().expect("scoped memo type").clone())));
        let Some(hit_opt) = state else { return compute(ctx, input); };
        if let Some(value) = hit_opt { return value; }
        let input_keep = Stored::new(input.clone());
        let value = compute(ctx, input);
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
    let (hs0, hd0) = memo_store::with_tls(|tls| (memo_store::peek_step_hash_tls(tls, cur_epoch, sp), memo_store::peek_step_hash_tls(tls, cur_epoch, dp)));
    let (hs, hd) = (hs0.unwrap_or_else(|| hash_ty(src) as u64), hd0.unwrap_or_else(|| hash_ty(dst) as u64));
    if hs0.is_none() || hd0.is_none() { memo_store::with_tls(|tls| { if hs0.is_none() { memo_store::store_step_hash_tls(tls, cur_epoch, src, hs); } if hd0.is_none() { memo_store::store_step_hash_tls(tls, cur_epoch, dst, hd); } }); }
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
#[inline(always)] pub fn hashStr(s: &str) -> i64 { let mut h = FxHasher::default(); s.hash(&mut h); let v = h.finish(); ((v ^ (v >> 32)) as i32) as i64 }
#[inline(always)] pub fn markAssumed(flag: bool) -> bool { if flag { context_obs::mark_assumed_any(); } flag }
#[inline(always)] pub fn markAssumedAt(depth: i64, flag: bool) -> bool { if flag { context_obs::mark_assumed_at(depth.max(0) as usize); } flag }
#[inline(always)] pub fn markAliasCheck(name: &str, hit: bool) -> bool { context_obs::record_alias(name, hit); hit }
#[inline(always)] pub fn markNearLimit(flag: bool) -> bool { if flag { context_obs::record_near_limit(); } flag }
#[inline(always)] pub fn markDefMissing<D: Deref + Clone + 'static, A>(defs: &D, name: &str, out: A) -> A { if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, None, None, true); } else { context_obs::record_def(deref_addr(defs), name, None); } out }
#[inline(always)] pub fn markDefMissingMaybe<D: Deref + Clone + 'static, M: Clone + 'static>(defs: &D, name: &str, out: M) -> M { if cache_enabled() { memo_store::def_cache_record::<D, M>(memo_store::cur_epoch(), defs, name, None, Some(&out), true); } else { context_obs::record_def(deref_addr(defs), name, None); } out }
#[inline(always)] pub fn markDefFound<D: Deref + Clone + 'static, V: Deref + Clone + 'static>(defs: &D, name: &str, val: V) -> V { let sv = Stored::new(val.clone()); if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, Some(sv), None, true); } else { context_obs::record_def(deref_addr(defs), name, Some(sv)); } val }
#[inline(always)] pub fn markDefFoundWith<D: Deref + Clone + 'static, V: Deref + Clone + 'static, A>(defs: &D, name: &str, val: V, out: A) -> A { let sv = Stored::new(val); if cache_enabled() { memo_store::def_cache_record::<D, ()>(memo_store::cur_epoch(), defs, name, Some(sv), None, true); } else { context_obs::record_def(deref_addr(defs), name, Some(sv)); } out }
#[inline(always)] pub fn markDefFoundMaybe<D: Deref + Clone + 'static, V: Deref + Clone + 'static, M: Clone + 'static>(defs: &D, name: &str, val: V, out: M) -> M { let sv = Stored::new(val); if cache_enabled() { memo_store::def_cache_record::<D, M>(memo_store::cur_epoch(), defs, name, Some(sv), Some(&out), true); } else { context_obs::record_def(deref_addr(defs), name, Some(sv)); } out }
#[inline(always)] pub fn markDefPeekMissing<D: Deref + Clone + 'static, M: Clone + 'static>(defs: &D, name: &str, out: M) -> M { if cache_enabled() { memo_store::def_cache_record::<D, M>(memo_store::cur_epoch(), defs, name, None, Some(&out), false); } out }
#[inline(always)] pub fn markDefPeekFound<D: Deref + Clone + 'static, V: Deref + Clone + 'static, M: Clone + 'static>(defs: &D, name: &str, val: V, out: M) -> M { if cache_enabled() { memo_store::def_cache_record::<D, M>(memo_store::cur_epoch(), defs, name, Some(Stored::new(val)), Some(&out), false); } out }
#[inline(always)] pub fn isObservingDefs(_tag: i64) -> bool { memo_store::with_tls(|tls| (tls.obs_flags.get() & 1) != 0) }
#[inline] pub fn lookupDefImpl<D: Deref + Clone + 'static, M: Clone + 'static>(defs: &D, name: &str, miss: impl Fn(D, &str) -> M) -> M {
    if !cache_enabled() { return miss(defs.clone(), name); }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    if let Some(hit) = memo_store::def_cache_get_maybe::<M>(cur_epoch, defs_ptr, h, idx, name, true) { return hit; }
    miss(defs.clone(), name)
}
#[inline] pub fn observeDefKeyImpl<D: Deref + Clone + 'static, A>(defs: &D, name: &str, miss: impl Fn(D, &str, A) -> A, out: A) -> A {
    if !cache_enabled() { return miss(defs.clone(), name, out); }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    if memo_store::def_cache_observe_hit(cur_epoch, defs_ptr, h, idx, name) { return out; }
    miss(defs.clone(), name, out)
}
#[inline] pub fn lookupDefPeekImpl<D: Deref + Clone + 'static, M: Clone + 'static>(defs: &D, name: &str, miss: impl Fn(D, &str) -> M) -> M {
    if !cache_enabled() { return miss(defs.clone(), name); }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    if let Some(hit) = memo_store::def_cache_get_maybe::<M>(cur_epoch, defs_ptr, h, idx, name, false) { return hit; }
    miss(defs.clone(), name)
}
#[inline] pub fn memberDefImpl<D: Deref + Clone + 'static>(defs: &D, name: &str, miss: impl Fn(D, &str) -> bool) -> bool {
    if !cache_enabled() { return miss(defs.clone(), name); }
    let (defs_ptr, cur_epoch, h) = (deref_addr(defs), memo_store::cur_epoch(), hash_str_bytes(name));
    let idx = memo_store::DefLookupCache::slot_idx(defs_ptr, h);
    if let Some(hit) = memo_store::def_cache_get_member(cur_epoch, defs_ptr, h, idx, name) { return hit; }
    miss(defs.clone(), name)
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
pub fn memoTypeInScope<S, T: Deref + Clone + 'static, R: Clone + 'static>(ctx: S, input: T, compute: impl Fn(S, T) -> R) -> R {
    scoped_type_memo::get(ctx, input, compute)
}
pub fn reuseTypeFlag<T: Deref + Clone + 'static>(site: i64, input: &T, compute: impl Fn(T) -> bool) -> bool {
    let s = site as usize;
    if !cache_enabled() || s >= 64 { return compute(input.clone()); }
    let (ptr, bit, cur_epoch) = (deref_addr(input), 1u64 << s, memo_store::cur_epoch());
    let idx = memo_store::ptr_slot_idx(ptr, memo_store::TYPE_FLAG_MASK);
    if let Some(v) = memo_store::with_tls(|tls| {
        let b = tls.memo.borrow();
        let m = b.as_deref()?;
        if m.epoch != cur_epoch { return None; }
        let e = m.type_flags.as_deref()?[idx].as_ref()?;
        if e._input.addr == ptr && (e.known & bit) != 0 { Some((e.values & bit) != 0) } else { None }
    }) { return v; }
    let (input_keep, value) = (Stored::new(input.clone()), compute(input.clone()));
    memo_store::with_mut(cur_epoch, |m| {
        let slots = m.type_flags.get_or_insert_with(|| (0..=memo_store::TYPE_FLAG_MASK).map(|_| None).collect::<Vec<_>>().into_boxed_slice());
        match &mut slots[idx] {
            Some(e) if e._input.addr == ptr => { e.known |= bit; if value { e.values |= bit; } else { e.values &= !bit; } }
            slot => { *slot = Some(memo_store::TypeFlagEntry { _input: input_keep, known: bit, values: if value { bit } else { 0 } }); }
        }
    });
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
fn mko_insert(map: &mut FastMap<String, Vec<memo_store::MapKeyObsEntry>>, name: &str, base_ptr: Option<usize>, defs_ptr: usize, defs_keep: Stored, boxed: DynVal, max_keys: usize, max_ptrs: usize, max_bucket: usize) -> bool {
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
        bucket.push(memo_store::MapKeyObsEntry { ptrs: vec![(defs_ptr, defs_keep)], value: boxed });
        return false;
    }
    if map.len() >= max_keys { let mut keep = false; map.retain(|_, _| { keep = !keep; keep }); }
    map.insert(name.to_owned(), vec![memo_store::MapKeyObsEntry { ptrs: vec![(defs_ptr, defs_keep)], value: boxed }]);
    false
}
pub fn reuseMapKeyObserved<D: Deref + Clone + 'static, R: Clone + 'static>(
    site: i64, defs: &D, name: &str, same_deps: impl Fn(&D, &D, R) -> bool, compute: impl Fn(D, &str) -> R,
) -> R {
    if !cache_enabled() { return compute(defs.clone(), name); }
    let (defs_ptr, slot_idx, cur_epoch) = (deref_addr(defs), (site as usize) % 7, memo_store::cur_epoch());
    if let Some(v) = memo_store::with_read(cur_epoch, |m| {
        m.map_key_obs[slot_idx].get(name)?.iter().rev()
            .find(|e| e.ptrs.iter().rev().any(|(p, _)| *p == defs_ptr))
            .map(|e| e.value.downcast_ref::<R>().expect("map key memo").clone())
    }) { return v; }
    let use_shared = slot_idx >= 1;
    if use_shared {
        let mut local_cands: Vec<(usize, D, R)> = Vec::new();
        memo_store::with_read(cur_epoch, |m| {
            if let Some(bucket) = m.map_key_obs[slot_idx].get(name) {
                for e in bucket.iter().rev() {
                    local_cands.push((e.ptrs[0].0, e.ptrs[0].1.get::<D>(), e.value.downcast_ref::<R>().expect("map key memo").clone()));
                }
            }
            None::<()>
        });
        for (base_ptr, prev_defs, cached_val) in &local_cands {
            if same_deps(prev_defs, defs, cached_val.clone()) {
                let (defs_keep, boxed) = (Stored::new(defs.clone()), DynVal::new(cached_val.clone()));
                memo_store::with_mut(cur_epoch, |m| { if mko_insert(&mut m.map_key_obs[slot_idx], name, Some(*base_ptr), defs_ptr, defs_keep, boxed, 1024, 8, 2) { m.mko_has_extra_ptrs = true; } });
                return cached_val.clone();
            }
        }
        let mut shared_cands: Vec<(usize, D, R)> = Vec::new();
        let mut shared_hit: Option<(usize, R)> = None;
        if let Ok(g) = memo_store::shared_mko().try_read() {
            if g.epoch == cur_epoch {
                if let Some(bucket) = g.slots[slot_idx].get(name) {
                    for e in bucket.iter().rev() {
                        let val = e.value.downcast_ref::<R>().expect("map key memo").clone();
                        if e.ptrs.iter().rev().any(|(p, _)| *p == defs_ptr) { shared_hit = Some((e.ptrs[0].0, val)); break; }
                        let bp = e.ptrs[0].0;
                        if !local_cands.iter().any(|(p, _, _)| *p == bp) {
                            shared_cands.push((bp, e.ptrs[0].1.get::<D>(), val));
                        }
                    }
                }
            }
        }
        if let Some((bp, val)) = shared_hit {
            let (defs_keep, boxed) = (Stored::new(defs.clone()), DynVal::new(val.clone()));
            memo_store::with_mut(cur_epoch, |m| { if mko_insert(&mut m.map_key_obs[slot_idx], name, Some(bp), defs_ptr, defs_keep, boxed, 1024, 8, 2) { m.mko_has_extra_ptrs = true; } });
            return val;
        }
        for (base_ptr, prev_defs, cached_val) in shared_cands {
            if same_deps(&prev_defs, defs, cached_val.clone()) {
                let (defs_keep, boxed) = (Stored::new(defs.clone()), DynVal::new(cached_val.clone()));
                memo_store::with_mut(cur_epoch, |m| { if mko_insert(&mut m.map_key_obs[slot_idx], name, Some(base_ptr), defs_ptr, defs_keep, boxed, 1024, 8, 2) { m.mko_has_extra_ptrs = true; } });
                return cached_val;
            }
        }
    }
    let (defs_keep, value) = (Stored::new(defs.clone()), compute(defs.clone(), name));
    let boxed = DynVal::new(value.clone());
    if use_shared && defs_keep.val.is_inline() && boxed.is_inline() {
        if let Ok(mut g) = memo_store::shared_mko().try_write() {
            if g.epoch != cur_epoch { g.epoch = cur_epoch; for m in &mut g.slots { m.clear(); } }
            mko_insert(&mut g.slots[slot_idx], name, None, defs_ptr, defs_keep.clone(), boxed.clone(), 512, 1, 2);
        }
    }
    let (mk, mp, mb) = if use_shared { (1024, 8, 2) } else { (512, 2, 1) };
    memo_store::with_mut(cur_epoch, |m| { if mko_insert(&mut m.map_key_obs[slot_idx], name, None, defs_ptr, defs_keep, boxed, mk, mp, mb) { m.mko_has_extra_ptrs = true; } });
    value
}

pub fn reuseResolutionImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, defs: &D, input: &T, hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool, verify_eq: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool, compute: impl Fn(D, T) -> T,
) -> T {
    if !cache_enabled() { return compute(defs.clone(), input.clone()); }
    let (defs_ptr, input_ptr, cur_epoch) = (deref_addr(defs), deref_addr(input), memo_store::cur_epoch());
    let ptr_idx = memo_store::res_ptr_idx(defs_ptr, input_ptr);
    let search_l2 = |m: &memo_store::ThreadMemo, ctx: &mut context_obs::Ctx, ih: u64| {
        if let Some(bucket) = m.resolutions.get(&(defs_ptr, ih)) {
            for e in bucket.iter().rev() {
                if e.input.matches(input, &eq_ty) {
                    context_obs::propagate_shifted_ctx_retag(ctx, &e.obs, 0, e.reconciled.then_some(defs_ptr));
                    return Some((e.result.get::<T>(), 0u8, Rc::clone(e), false));
                }
            }
        }
        if cross_ok {
            if let Some(bucket) = m.x_resolutions.get(&ih) {
                for e in bucket.iter().rev() {
                    if e.input.matches(input, &eq_ty) && context_obs::validate_defs(cur_epoch, defs_ptr, &e.obs, defs, &match_missing, &match_present, &same_def) {
                        let promo = !e.promoted.load(std::sync::atomic::Ordering::Relaxed) && !e.promoted.swap(true, std::sync::atomic::Ordering::Relaxed);
                        context_obs::propagate_shifted_ctx_retag(ctx, &e.obs, 0, Some(defs_ptr));
                        return Some((e.result.get::<T>(), 1u8, Rc::clone(e), promo));
                    }
                }
            }
        }
        None
    };
    let (l1_or_l2, mb_hash) = memo_store::with_tls(|tls| {
        let active = tls.obs_flags.get() != 0;
        if let Some(val) = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| {
            let entry = m.res_ptr.as_deref()?[ptr_idx].as_ref()?;
            let p = &entry.payload;
            if entry.defs_ptr != defs_ptr || p.input.addr != input_ptr { return None; }
            if active && !p.obs.is_trivial() { let mut ctx = tls.ctx.borrow_mut(); context_obs::propagate_shifted_ctx_retag(&mut ctx, &p.obs, 0, p.reconciled.then_some(defs_ptr)); tls.obs_flags.set(ctx.flags()); }
            Some(p.result.get::<T>())
        }) { return (Some((val, 0u8, None, false)), None); }
        let Some(ih) = memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr) else { return (None, None); };
        let mut ctx = tls.ctx.borrow_mut();
        let hit = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_l2(m, &mut ctx, ih).map(|(v, s, p, pr)| (v, s, Some(p), pr)));
        tls.obs_flags.set(ctx.flags());
        (hit, Some(ih))
    });
    if let Some((value, 0, None, _)) = l1_or_l2 { memo_stats::inc(&memo_stats::RES_HIT); return value; }
    let (in_hash, found) = match (l1_or_l2, mb_hash) {
        (Some((v, st, Some(p), pr)), Some(ih)) => (ih, Some((v, st, p, pr))),
        (None, Some(ih)) => (ih, None),
        _ => {
            let ih = hash_ty(input) as u64;
            (ih, memo_store::with_tls(|tls| { memo_store::store_step_hash_tls(tls, cur_epoch, input, ih); let mut ctx = tls.ctx.borrow_mut(); let out = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_l2(m, &mut ctx, ih)); tls.obs_flags.set(ctx.flags()); out }))
        }
    };
    let found = found.or_else(|| {
        if !cross_ok { return None; }
        let mut cands: [Option<memo_store::SharedResEntry>; 2] = [None, None];
        let mut n_cands = 0usize;
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(in_hash)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_res.get(&in_hash) { for e in bucket.iter().rev().take(2) { cands[n_cands] = Some(e.clone()); n_cands += 1; } } }
        }
        for e in cands[..n_cands].iter().flatten() {
            if e.input.matches(input, &eq_ty) && e.obs.validate_defs(cur_epoch, defs_ptr, defs, &match_missing, &match_present, &same_def) {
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
            if src_tag == 2 { push_bounded_x(&mut m.x_resolutions, in_hash, Rc::clone(&payload), 8192, 3); }
            if src_tag > 0 { push_bounded(&mut m.resolutions, (defs_ptr, in_hash), Rc::clone(&payload), 2048, 1536, 6, |&(d, _)| d == defs_ptr); }
            m.put_res_ptr(ptr_idx, memo_store::ResPtrEntry { defs_ptr, payload });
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
        if x_ok { push_bounded_x(&mut m.x_resolutions, in_hash, Rc::clone(&payload), 8192, 3); }
        push_bounded(&mut m.resolutions, (defs_ptr, in_hash), Rc::clone(&payload), 2048, 1536, 6, |&(d, _)| d == defs_ptr);
        m.put_res_ptr(ptr_idx, memo_store::ResPtrEntry { defs_ptr, payload });
    });
    result
}

pub fn reuseMemberResolutionImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, site: i64, defs: &D, name: &str, input: &T, hash_ty: impl Fn(&T) -> i64, eq_ty: impl Fn(&T, &T) -> bool, verify_eq: impl Fn(&T, &T) -> bool,
    match_missing: impl Fn(&D, &str) -> bool, match_present: impl Fn(&D, &str, &V) -> bool, same_def: impl Fn(&V, &V) -> bool, compute: impl Fn(D, &str, T) -> T,
) -> T {
    if !cache_enabled() { return compute(defs.clone(), name, input.clone()); }
    let (defs_ptr, input_ptr, cur_epoch, site_u) = (deref_addr(defs), deref_addr(input), memo_store::cur_epoch(), site as usize);
    let name_h = if name.is_empty() { 0 } else { hash_str_bytes(name) };
    let ptr_idx = memo_store::mres_ptr_idx(defs_ptr, input_ptr, name_h, site_u);
    let search_l2 = |m: &memo_store::ThreadMemo, ctx: &mut context_obs::Ctx, nh: u64| {
        if let Some(bucket) = m.member_resolutions.get(&(defs_ptr, nh, site_u)) {
            for e in bucket.iter().rev() {
                if e.name.as_ref() == name && e.input.matches(input, &eq_ty) {
                    context_obs::propagate_shifted_ctx_retag(ctx, &e.obs, 0, e.reconciled.then_some(defs_ptr));
                    return Some((e.result.get::<T>(), 0u8, Rc::clone(e), false));
                }
            }
        }
        if cross_ok {
            if let Some(bucket) = m.x_member_resolutions.get(&(nh, site_u)) {
                for e in bucket.iter().rev() {
                    if e.name.as_ref() == name && e.input.matches(input, &eq_ty) && context_obs::validate_defs(cur_epoch, defs_ptr, &e.obs, defs, &match_missing, &match_present, &same_def) {
                        let promo = !e.promoted.load(std::sync::atomic::Ordering::Relaxed) && !e.promoted.swap(true, std::sync::atomic::Ordering::Relaxed);
                        context_obs::propagate_shifted_ctx_retag(ctx, &e.obs, 0, Some(defs_ptr));
                        return Some((e.result.get::<T>(), 1u8, Rc::clone(e), promo));
                    }
                }
            }
        }
        None
    };
    let (l1_or_l2, mb_nh) = memo_store::with_tls(|tls| {
        let active = tls.obs_flags.get() != 0;
        if let Some(val) = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| {
            let e = m.mres_ptr.as_deref()?[ptr_idx].as_ref()?;
            let p = &e.payload;
            if e.defs_ptr != defs_ptr || p.input.addr != input_ptr || e.site_u != site_u || e.name_h != name_h || p.name.as_ref() != name { return None; }
            if active && !p.obs.is_trivial() { let mut ctx = tls.ctx.borrow_mut(); context_obs::propagate_shifted_ctx_retag(&mut ctx, &p.obs, 0, p.reconciled.then_some(defs_ptr)); tls.obs_flags.set(ctx.flags()); }
            Some(p.result.get::<T>())
        }) { return (Some((val, 0u8, None, false)), None); }
        let Some(ih) = memo_store::peek_step_hash_tls(tls, cur_epoch, input_ptr) else { return (None, None); };
        let nh = { let mut h = FxHasher::default(); name_h.hash(&mut h); ih.hash(&mut h); h.finish() };
        let mut ctx = tls.ctx.borrow_mut();
        let hit = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_l2(m, &mut ctx, nh).map(|(v, s, p, pr)| (v, s, Some(p), pr)));
        tls.obs_flags.set(ctx.flags());
        (hit, Some(nh))
    });
    if let Some((value, 0, None, _)) = l1_or_l2 { memo_stats::inc(&memo_stats::MRES_HIT); return value; }
    let (nh, found) = match (l1_or_l2, mb_nh) {
        (Some((v, st, Some(p), pr)), Some(nh)) => (nh, Some((v, st, p, pr))),
        (None, Some(nh)) => (nh, None),
        _ => {
            let ih = hash_ty(input) as u64;
            let nh = { let mut h = FxHasher::default(); name_h.hash(&mut h); ih.hash(&mut h); h.finish() };
            (nh, memo_store::with_tls(|tls| { memo_store::store_step_hash_tls(tls, cur_epoch, input, ih); let mut ctx = tls.ctx.borrow_mut(); let out = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_l2(m, &mut ctx, nh)); tls.obs_flags.set(ctx.flags()); out }))
        }
    };
    let found = found.or_else(|| {
        if !cross_ok { return None; }
        let mut cands: [Option<memo_store::SharedMemResEntry>; 2] = [None, None];
        let mut n_cands = 0usize;
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(nh)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_mres.get(&(nh, site_u)) { for e in bucket.iter().rev().take(2) { cands[n_cands] = Some(e.clone()); n_cands += 1; } } }
        }
        for e in cands[..n_cands].iter().flatten() {
            if e.name.as_ref() == name && e.input.matches(input, &eq_ty) && e.obs.validate_defs(cur_epoch, defs_ptr, defs, &match_missing, &match_present, &same_def) {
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
            let actual = verify::with_verifying(|| compute(defs.clone(), name, input.clone()));
            let _ = vf.finish();
            assert!(verify_eq(&value, &actual), "Inconsistent cross-defs member resolution reuse");
        }
        if need_sx_promo && payload.input.val.is_inline() && payload.result.val.is_inline() {
            if let Some(sobs) = context_obs::SharedObs::try_from_obs(&payload.obs) { memo_store::shared_x_put_mres(cur_epoch, nh, site_u, memo_store::SharedMemResEntry { name: std::sync::Arc::from(name), input: payload.input.clone(), obs: sobs, result: payload.result.clone() }); }
        }
        let payload = payload.for_input(input, input_ptr);
        memo_store::with_mut(cur_epoch, |m| {
            m.keep_defs(defs_ptr, defs);
            if src_tag == 2 { push_bounded_x(&mut m.x_member_resolutions, (nh, site_u), Rc::clone(&payload), 8192, 3); }
            if src_tag > 0 { push_bounded(&mut m.member_resolutions, (defs_ptr, nh, site_u), Rc::clone(&payload), 2048, 1536, 4, |&(d, _, _)| d == defs_ptr); }
            m.put_mres_ptr(ptr_idx, memo_store::MemResPtrEntry { defs_ptr, site_u, name_h, payload });
        });
        return value;
    }
    let mut frame = context_obs::ResFrame::push();
    memo_stats::inc(&memo_stats::MRES_MISS);
    let input_keep = Stored::new(input.clone());
    let result = compute(defs.clone(), name, input.clone());
    frame.disarm();
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let mut obs = context_obs::finish_res_ctx(ctx);
        let x_ok = cross_ok && !obs.near_limit && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, &match_missing, &match_present, &same_def);
        let payload = Rc::new(memo_store::MemResPayload { name: Box::from(name), input: input_keep, obs, result: result_keep, reconciled: x_ok, promoted: std::sync::atomic::AtomicBool::new(false) });
        m.keep_defs(defs_ptr, defs);
        if x_ok { push_bounded_x(&mut m.x_member_resolutions, (nh, site_u), Rc::clone(&payload), 8192, 3); }
        push_bounded(&mut m.member_resolutions, (defs_ptr, nh, site_u), Rc::clone(&payload), 2048, 1536, 4, |&(d, _, _)| d == defs_ptr);
        m.put_mres_ptr(ptr_idx, memo_store::MemResPtrEntry { defs_ptr, site_u, name_h, payload });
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

fn check_relation_core<D: Deref + Clone + 'static, T: Deref + Clone + 'static, V: Deref + Clone + 'static>(
    cross_ok: bool, is_sub: bool, defs: &D, flags: i64, src: &T, dst: &T, is_cmp_pair: bool,
    hash_ty: &impl Fn(&T) -> i64, eq_ty: &impl Fn(&T, &T) -> bool,
    match_missing: &impl Fn(&D, &str) -> bool, match_present: &impl Fn(&D, &str, &V) -> bool, same_def: &impl Fn(&V, &V) -> bool,
    eval: impl FnOnce() -> bool,
) -> bool {
    let (defs_ptr, src_ptr, dst_ptr, f_u) = (deref_addr(defs), deref_addr(src), deref_addr(dst), flags as usize);
    let (is_canonical_direct, depth, mode_bits) = (f_u < 1024, f_u & 255, f_u & !255);
    let is_direct = is_canonical_direct;
    let allow_cross = cross_ok && is_cmp_pair && depth < 40 && (mode_bits < 2048 || (mode_bits >= 4096 && mode_bits < 5120) || mode_bits == 12288);
    let (key, ctx_key, cur_epoch) = ((defs_ptr, f_u, src_ptr, dst_ptr), (defs_ptr, mode_bits, src_ptr, dst_ptr), memo_store::cur_epoch());
    let fast_idx = memo_store::rel_fast_idx(defs_ptr, mode_bits, src_ptr, dst_ptr);
    let mut named_hash: Option<u64> = None;

    let search_named_l2 = |m: &memo_store::ThreadMemo, ctx: &mut context_obs::Ctx, nh: u64| {
        if is_canonical_direct && !m.shared_named_ctx.is_empty() {
            if let Some(bucket) = m.shared_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
                for entry in bucket.iter().rev() {
                    if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                        if entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty) {
                            context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                            return Some((entry.value, true, 0u8, Some((Rc::clone(entry), true)), false));
                        }
                    }
                }
            }
        }
        if !m.rel_named_ctx.is_empty() {
            if let Some(bucket) = m.rel_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
                for entry in bucket.iter().rev() {
                    let shift_opt = if is_direct { context_obs::can_reuse_direct(&entry.obs, depth.saturating_sub(entry.depth)) }
                        else { context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) };
                    if let Some(shift) = shift_opt {
                        if entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty) {
                            context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                            return Some((entry.value, true, 0u8, Some((Rc::clone(entry), false)), false));
                        }
                    }
                }
            }
        }
        if allow_cross && !m.x_relations.is_empty() {
            if let Some(bucket) = m.x_relations.get(&(mode_bits, nh)) {
                for entry in bucket.iter().rev() {
                    if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                        if entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty)
                            && context_obs::validate_defs(cur_epoch, defs_ptr, &entry.obs, defs, match_missing, match_present, same_def)
                        {
                            let promo = !entry.promoted.load(std::sync::atomic::Ordering::Relaxed) && !entry.promoted.swap(true, std::sync::atomic::Ordering::Relaxed);
                            context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, Some(defs_ptr));
                            return Some((entry.value, true, 1u8, Some((Rc::clone(entry), is_canonical_direct)), promo));
                        }
                    }
                }
            }
        }
        None
    };
    let check_assumed = |ctx: &mut context_obs::Ctx, nh: u64| {
        if !is_sub { return None; }
        let ac = ctx.assumed_cache.as_ref()?;
        let (es, ed, ep, val, min_d, max_d) = ac.get(&(defs_ptr, mode_bits, 0, nh))?;
        if *max_d < depth && ep.is_empty() && es.matches(src, eq_ty) && ed.matches(dst, eq_ty) {
            if let Some(top) = ctx.assumed.last_mut() { if *min_d < top.0 { top.0 = *min_d; } if *max_d > top.1 { top.1 = *max_d; } }
            if let Some(top) = ctx.obs.last_mut() { top.hit_path = true; top.clear_touched(); top.mark_def_overflow(); }
            return Some((*val, false, 0u8, None, false));
        }
        None
    };
    let l1_hit = memo_store::with_tls(|tls| {
        let active = tls.obs_flags.get() != 0;
        if depth < 40 {
            if let Some(hit) = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| {
                let e = m.rel_fast.as_deref()?[fast_idx].as_ref()?;
                let p = &e.payload;
                if e.defs_ptr != defs_ptr || e.mode_bits != mode_bits || p.src.addr != src_ptr || p.dst.addr != dst_ptr { return None; }
                let (shift, from_ctx) = if e.from_shared {
                    if !is_canonical_direct { return None; }
                    (context_obs::can_reuse_at(&p.obs, depth.saturating_sub(p.depth))?, depth != p.depth || p.cond_depth != 0)
                } else {
                    let s = if is_canonical_direct { context_obs::can_reuse_direct(&p.obs, depth.saturating_sub(p.depth))? }
                            else { context_obs::can_reuse_at(&p.obs, depth.saturating_sub(p.depth))? };
                    (s, depth != p.depth)
                };
                if active && (shift > 0 || !p.obs.is_trivial()) { let mut ctx = tls.ctx.borrow_mut(); context_obs::propagate_shifted_ctx_retag(&mut ctx, &p.obs, shift, p.reconciled.then_some(defs_ptr)); tls.obs_flags.set(ctx.flags()); }
                Some((p.value, from_ctx))
            }) { return Ok(hit); }
        }
        let mut ctx = tls.ctx.borrow_mut();
        let (hs_opt, hd_opt, nh_fast) = if is_cmp_pair && depth < 40 {
            let (hs, hd) = (memo_store::peek_step_hash_tls(tls, cur_epoch, src_ptr), memo_store::peek_step_hash_tls(tls, cur_epoch, dst_ptr));
            (hs, hd, hs.zip(hd).map(|(a, b)| combine_pair_hash(a, b)))
        } else { (None, None, None) };
        let res = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| {
            if depth < 40 {
                if is_canonical_direct && !m.shared_ctx_free.is_empty() {
                    if let Some(entry) = m.shared_ctx_free.get(&ctx_key) {
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                            context_obs::propagate_shifted_ctx_retag(&mut ctx, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                            return Some((entry.value, depth != entry.depth || entry.cond_depth != 0, 0u8, Some((Rc::clone(entry), true)), false));
                        }
                    }
                }
                if !m.rel_ctx_free.is_empty() {
                    if let Some(entry) = m.rel_ctx_free.get(&ctx_key) {
                        let shift_opt = if is_direct { context_obs::can_reuse_direct(&entry.obs, depth.saturating_sub(entry.depth)) } else { context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) };
                        if let Some(shift) = shift_opt {
                            context_obs::propagate_shifted_ctx_retag(&mut ctx, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                            return Some((entry.value, depth != entry.depth, 0u8, Some((Rc::clone(entry), false)), false));
                        }
                    }
                }
                if let Some(nh) = nh_fast { if let Some(hit) = search_named_l2(m, &mut ctx, nh) { return Some(hit); } }
            }
            if !m.rel_map.is_empty() {
                if let Some(entry) = m.rel_map.get(&key) {
                    if !is_sub || entry.value { context_obs::propagate_shifted_ctx(&mut ctx, &entry.obs, 0); return Some((entry.value, false, 0u8, None, false)); }
                }
            }
            None
        }).or_else(|| nh_fast.and_then(|nh| check_assumed(&mut ctx, nh)));
        tls.obs_flags.set(ctx.flags());
        Err((res, hs_opt, hd_opt, nh_fast))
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
        let (hs, hd) = (hs_prev.unwrap_or_else(|| hash_ty(src) as u64), hd_prev.unwrap_or_else(|| hash_ty(dst) as u64));
        let nh = combine_pair_hash(hs, hd);
        named_hash = Some(nh);
        memo_store::with_tls(|tls| {
            if hs_prev.is_none() { memo_store::store_step_hash_tls(tls, cur_epoch, src, hs); }
            if hd_prev.is_none() { memo_store::store_step_hash_tls(tls, cur_epoch, dst, hd); }
            let mut ctx = tls.ctx.borrow_mut();
            let out = memo_store::read_tls_or_overlay_pub(tls, cur_epoch, |m| search_named_l2(m, &mut ctx, nh))
                .or_else(|| check_assumed(&mut ctx, nh));
            tls.obs_flags.set(ctx.flags());
            out
        })
    });
    let found = found.or_else(|| {
        if !allow_cross { return None; }
        let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
        let mut cands: [Option<memo_store::SharedRelEntry>; 2] = [None, None];
        let mut n_cands = 0usize;
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(nh)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_rel.get(&(mode_bits, nh)) { for e in bucket.iter().rev().take(2) { cands[n_cands] = Some(e.clone()); n_cands += 1; } } }
        }
        for entry in cands[..n_cands].iter().flatten() {
            if let Some(shift) = entry.obs.can_reuse_at(depth.saturating_sub(entry.depth)) {
                if entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty) && entry.obs.validate_defs(cur_epoch, defs_ptr, defs, match_missing, match_present, same_def) {
                    let obs = entry.obs.to_obs(defs_ptr);
                    context_obs::propagate_shifted_retag(&obs, shift, Some(defs_ptr));
                    let payload = Rc::new(memo_store::RelPayload { src: Stored::new(src.clone()), dst: Stored::new(dst.clone()), obs, cond_depth: entry.cond_depth, depth: entry.depth, value: entry.value, reconciled: true, promoted: std::sync::atomic::AtomicBool::new(true) });
                    return Some((entry.value, true, 2u8, Some((payload, is_canonical_direct)), false));
                }
            }
        }
        None
    });
    if let Some((value, from_ctx, src_tag, mb_promo, need_sx_promo)) = found {
        memo_stats::inc(match src_tag { 0 => &memo_stats::REL_HIT, 1 => &memo_stats::REL_XHIT, _ => &memo_stats::REL_SXHIT });
        if let Some((payload, from_shared)) = mb_promo {
            if need_sx_promo && payload.src.val.is_inline() && payload.dst.val.is_inline() {
                if let Some(nh) = named_hash { if let Some(sobs) = context_obs::SharedObs::try_from_obs(&payload.obs) { memo_store::shared_x_put_rel(cur_epoch, mode_bits, nh, memo_store::SharedRelEntry { src: payload.src.clone(), dst: payload.dst.clone(), obs: sobs, cond_depth: payload.cond_depth, depth: payload.depth, value }); } }
            }
            let payload = payload.for_pair(src, src_ptr, dst, dst_ptr);
            memo_store::with_mut(cur_epoch, |m| {
                m.keep_defs(defs_ptr, defs);
                if src_tag == 2 { push_bounded_x(&mut m.x_relations, (mode_bits, named_hash.unwrap_or(0)), Rc::clone(&payload), 16384, 3); }
                if src_tag > 0 {
                    if is_canonical_direct {
                        if let Some(nh) = named_hash { push_bounded(&mut m.shared_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 2048, 1536, 6, |&(d, _, _)| d == defs_ptr); }
                        insert_bounded(&mut m.shared_ctx_free, ctx_key, Rc::clone(&payload), 4096, 3072, |&(d, _, _, _)| d == defs_ptr);
                    } else { insert_bounded(&mut m.rel_ctx_free, ctx_key, Rc::clone(&payload), 4096, 3072, |&(d, _, _, _)| d == defs_ptr); }
                }
                m.put_rel_fast(fast_idx, memo_store::RelFastEntry { defs_ptr, mode_bits, from_shared, payload });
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
        let can_shared = is_canonical_direct && obs.is_context_free() && depth < 40;
        let can_rel_ctx = depth < 40 && if is_direct { !obs.near_limit } else { obs.is_context_free() };
        let x_ok = allow_cross && obs.is_context_free() && context_obs::reconcile_defs(cur_epoch, &mut obs, defs_ptr, defs, match_missing, match_present, same_def);
        m.keep_defs(defs_ptr, defs);
        if can_shared || can_rel_ctx {
            let payload = Rc::new(memo_store::RelPayload { src: src_keep, dst: dst_keep, obs, cond_depth: 0, depth, value, reconciled: x_ok, promoted: std::sync::atomic::AtomicBool::new(false) });
            if x_ok {
                let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                push_bounded_x(&mut m.x_relations, (mode_bits, nh), Rc::clone(&payload), 16384, 3);
            }
            if can_shared {
                if is_cmp_pair { let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty)); push_bounded(&mut m.shared_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 2048, 1536, 6, |&(d, _, _)| d == defs_ptr); }
                m.put_rel_fast(fast_idx, memo_store::RelFastEntry { defs_ptr, mode_bits, from_shared: true, payload: Rc::clone(&payload) });
                insert_bounded(&mut m.shared_ctx_free, ctx_key, payload, 4096, 3072, |&(d, _, _, _)| d == defs_ptr);
            } else {
                if is_cmp_pair { let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty)); push_bounded(&mut m.rel_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 2048, 1536, 6, |&(d, _, _)| d == defs_ptr); }
                m.put_rel_fast(fast_idx, memo_store::RelFastEntry { defs_ptr, mode_bits, from_shared: false, payload: Rc::clone(&payload) });
                insert_bounded(&mut m.rel_ctx_free, ctx_key, payload, 4096, 3072, |&(d, _, _, _)| d == defs_ptr);
            }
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
            if !m.shared_ctx_free.is_empty() {
                if let Some(entry) = m.shared_ctx_free.get(&shared_key) {
                    if disjoint_path(&path, &entry.obs) {
                        let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                            context_obs::propagate_shifted_ctx_retag(ctx, &entry.obs, shift, entry.reconciled.then_some(defs_ptr));
                            return Some((entry.value, true, 0u8, None, false));
                        }
                    }
                }
            }
            let check_snc = is_cmp_pair && !m.shared_named_ctx.is_empty();
            let check_x = allow_cross && !m.x_relations.is_empty();
            if check_snc || check_x {
                let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty));
                if check_snc {
                    if let Some(bucket) = m.shared_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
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
                        for entry in bucket.iter().rev() {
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
        let mut cands: [Option<memo_store::SharedRelEntry>; 2] = [None, None];
        let mut n_cands = 0usize;
        if let Ok(g) = memo_store::shared_x()[memo_store::shard_idx(nh)].try_read() {
            if g.epoch == cur_epoch { if let Some(bucket) = g.x_rel.get(&(mode_bits, nh)) { for e in bucket.iter().rev().take(2) { cands[n_cands] = Some(e.clone()); n_cands += 1; } } }
        }
        for entry in cands[..n_cands].iter().flatten() {
            let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
            if let Some(shift) = entry.obs.can_reuse_at(delta) {
                if entry.obs.disjoint_path(&path) && entry.src.matches(src, eq_ty) && entry.dst.matches(dst, eq_ty)
                    && entry.obs.validate_defs(cur_epoch, defs_ptr, defs, match_missing, match_present, same_def)
                {
                    let obs = entry.obs.to_obs(defs_ptr);
                    context_obs::propagate_shifted_retag(&obs, shift, Some(defs_ptr));
                    let payload = Rc::new(memo_store::RelPayload { src: Stored::new(src.clone()), dst: Stored::new(dst.clone()), obs, cond_depth: entry.cond_depth, depth: entry.depth, value: entry.value, reconciled: true, promoted: std::sync::atomic::AtomicBool::new(true) });
                    return Some((entry.value, true, 2u8, Some(payload), false));
                }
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
                        if src_tag == 2 { push_bounded_x(&mut m.x_relations, (mode_bits, nh), Rc::clone(&payload), 16384, 3); }
                        push_bounded(&mut m.shared_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 2048, 1536, 6, |&(d, _, _)| d == defs_ptr);
                    }
                    insert_bounded(&mut m.shared_ctx_free, shared_key, payload, 4096, 3072, |&(d, _, _, _)| d == defs_ptr);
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
                push_bounded_x(&mut m.x_relations, (mode_bits, nh), Rc::clone(&payload), 16384, 3);
            }
            if is_cmp_pair { let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, src, dst, hash_ty)); push_bounded(&mut m.shared_named_ctx, (defs_ptr, mode_bits, nh), Rc::clone(&payload), 2048, 1536, 6, |&(d, _, _)| d == defs_ptr); }
            insert_bounded(&mut m.shared_ctx_free, shared_key, payload, 4096, 3072, |&(d, _, _, _)| d == defs_ptr);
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
