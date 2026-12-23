use std::any::Any;
use std::hash::{Hash, Hasher};
use std::ops::Deref;
use std::rc::Rc;

#[derive(Default)]
struct FxHasher(u64);

impl Hasher for FxHasher {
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
            h = (h.rotate_left(5) ^ (b as u64)).wrapping_mul(K);
        }
        self.0 = h;
    }

    #[inline]
    fn write_usize(&mut self, i: usize) {
        self.0 = (self.0.rotate_left(5) ^ (i as u64)).wrapping_mul(0x517cc1b727220a95);
    }
}

type FastMap<K, V> = std::collections::HashMap<K, V, std::hash::BuildHasherDefault<FxHasher>>;
type DynRc = Rc<dyn Any + 'static>;

struct InlineVTable {
    type_id: fn() -> std::any::TypeId,
    clone_fn: unsafe fn(*const u8, *mut u8),
    drop_fn: unsafe fn(*mut u8),
}

// Stores any T: Clone + 'static up to WORDS * 8 bytes (align <= 8) inline with
// zero heap allocation; falls back to Rc<dyn Any> only for larger types.
enum InlineAny<const WORDS: usize> {
    Inline { buf: std::mem::MaybeUninit<[u64; WORDS]>, vtable: &'static InlineVTable },
    Boxed(DynRc),
}
unsafe impl<const WORDS: usize> Send for InlineAny<WORDS> {}
unsafe impl<const WORDS: usize> Sync for InlineAny<WORDS> {}

impl<const WORDS: usize> InlineAny<WORDS> {
    #[inline(always)]
    fn new<T: Clone + 'static>(val: T) -> Self {
        if std::mem::size_of::<T>() <= WORDS * 8 && std::mem::align_of::<T>() <= 8 {
            unsafe fn clone_t<T: Clone>(s: *const u8, d: *mut u8) { std::ptr::write(d as *mut T, (&*(s as *const T)).clone()); }
            unsafe fn drop_t<T>(p: *mut u8) { std::ptr::drop_in_place(p as *mut T); }
            let vtable = const { &InlineVTable { type_id: std::any::TypeId::of::<T>, clone_fn: clone_t::<T>, drop_fn: drop_t::<T> } };
            let mut buf = std::mem::MaybeUninit::<[u64; WORDS]>::uninit();
            unsafe { std::ptr::write(buf.as_mut_ptr() as *mut T, val); }
            Self::Inline { buf, vtable }
        } else {
            Self::Boxed(Rc::new(val))
        }
    }
    #[inline(always)]
    fn is_inline(&self) -> bool { matches!(self, Self::Inline { .. }) }
    #[inline(always)]
    fn downcast_ref<T: 'static>(&self) -> Option<&T> {
        match self {
            Self::Inline { buf, vtable } => ((vtable.type_id)() == std::any::TypeId::of::<T>()).then(|| unsafe { &*(buf.as_ptr() as *const T) }),
            Self::Boxed(rc) => rc.downcast_ref::<T>(),
        }
    }
}
impl<const WORDS: usize> Clone for InlineAny<WORDS> {
    #[inline(always)]
    fn clone(&self) -> Self {
        match self {
            Self::Inline { buf, vtable } => {
                let mut out = std::mem::MaybeUninit::<[u64; WORDS]>::uninit();
                unsafe { (vtable.clone_fn)(buf.as_ptr() as *const u8, out.as_mut_ptr() as *mut u8); }
                Self::Inline { buf: out, vtable }
            }
            Self::Boxed(rc) => Self::Boxed(rc.clone()),
        }
    }
}
impl<const WORDS: usize> Drop for InlineAny<WORDS> {
    #[inline(always)]
    fn drop(&mut self) {
        if let Self::Inline { buf, vtable } = self { unsafe { (vtable.drop_fn)(buf.as_mut_ptr() as *mut u8); } }
    }
}

type DynVal = InlineAny<3>;

#[inline(always)]
fn deref_addr<T: Deref>(p: &T) -> usize {
    (&**p) as *const T::Target as *const () as usize
}

#[derive(Clone)]
struct Stored {
    addr: usize,
    val: InlineAny<2>,
}

impl Stored {
    #[inline(always)]
    fn new<T: Deref + Clone + 'static>(p: T) -> Self {
        let addr = deref_addr(&p);
        Self { addr, val: InlineAny::new(p) }
    }
    #[inline(always)]
    fn get<T: Clone + 'static>(&self) -> T {
        self.val.downcast_ref::<T>().expect("memo type match").clone()
    }
    #[inline(always)]
    fn matches<T: Deref + 'static>(&self, target: &T, eq_fn: &impl Fn(&T, &T) -> bool) -> bool {
        self.addr == deref_addr(target) || self.val.downcast_ref::<T>().is_some_and(|e| eq_fn(e, target))
    }
}

#[inline]
fn hash_str_bytes(s: &str) -> u64 {
    let mut h: u64 = 0xcbf29ce484222325;
    for &b in s.as_bytes() {
        h ^= b as u64;
        h = h.wrapping_mul(0x100000001b3);
    }
    h
}

#[inline]
fn hash_str_slice(xs: &[String]) -> u64 {
    if xs.is_empty() {
        return 0;
    }
    let mut h = FxHasher::default();
    xs.len().hash(&mut h);
    for s in xs {
        s.hash(&mut h);
    }
    h.finish()
}

fn disjoint_path(path: &[String], obs: &context_obs::Obs) -> bool {
    let Some(touched) = obs.touched_slice() else {
        return true;
    };
    if touched.is_empty() || path.is_empty() {
        return true;
    }
    let bloom = obs.bloom;
    for s in path {
        let h = hash_str_bytes(s);
        let bit = 1u64 << (h & 63);
        if (bloom & bit) != 0 && touched.iter().any(|(th, t)| *th == h && t == s) {
            return false;
        }
    }
    true
}

fn push_bounded<K: Eq + Hash, V>(
    map: &mut FastMap<K, Vec<V>>,
    key: K,
    val: V,
    max_buckets: usize,
    clear_threshold: usize,
    max_bucket_len: usize,
    keep_key: impl Fn(&K) -> bool,
) {
    if map.len() >= max_buckets && !map.contains_key(&key) {
        map.retain(|k, _| keep_key(k));
        if map.len() >= clear_threshold {
            map.clear();
        }
    }
    let bucket = map.entry(key).or_default();
    if bucket.len() >= max_bucket_len {
        bucket.remove(0);
    }
    bucket.push(val);
}

fn insert_bounded<K: Eq + Hash, V>(
    map: &mut FastMap<K, V>,
    key: K,
    val: V,
    max_entries: usize,
    clear_threshold: usize,
    keep_key: impl Fn(&K) -> bool,
) {
    if map.len() >= max_entries && !map.contains_key(&key) {
        map.retain(|k, _| keep_key(k));
        if map.len() >= clear_threshold {
            map.clear();
        }
    }
    map.insert(key, val);
}

mod memo_stats {
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::OnceLock;

    static ENABLED: OnceLock<bool> = OnceLock::new();
    pub static RES_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static RES_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static MRES_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static MRES_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static EXP_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static EXP_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static REL_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static REL_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static SREL_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static SREL_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static STEP_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static STEP_MISS: AtomicUsize = AtomicUsize::new(0);
    pub static CMP_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static CMP_MISS: AtomicUsize = AtomicUsize::new(0);

    #[inline(always)]
    pub fn enabled() -> bool {
        *ENABLED.get_or_init(|| std::env::var("TYPURS_TRACE_MEMO").as_deref() == Ok("1"))
    }

    #[inline(always)]
    pub fn inc(c: &AtomicUsize) {
        if enabled() {
            c.fetch_add(1, Ordering::Relaxed);
        }
    }

    pub fn report() {
        if !enabled() {
            return;
        }
        let rows = [
            ("resolutions", RES_HIT.swap(0, Ordering::Relaxed), RES_MISS.swap(0, Ordering::Relaxed)),
            ("member_res", MRES_HIT.swap(0, Ordering::Relaxed), MRES_MISS.swap(0, Ordering::Relaxed)),
            ("expansions", EXP_HIT.swap(0, Ordering::Relaxed), EXP_MISS.swap(0, Ordering::Relaxed)),
            ("relations", REL_HIT.swap(0, Ordering::Relaxed), REL_MISS.swap(0, Ordering::Relaxed)),
            ("scoped_rel", SREL_HIT.swap(0, Ordering::Relaxed), SREL_MISS.swap(0, Ordering::Relaxed)),
            ("steps", STEP_HIT.swap(0, Ordering::Relaxed), STEP_MISS.swap(0, Ordering::Relaxed)),
            ("comparisons", CMP_HIT.swap(0, Ordering::Relaxed), CMP_MISS.swap(0, Ordering::Relaxed)),
        ];
        for (name, h, m) in rows {
            let tot = h + m;
            if tot > 0 {
                let pct = (h as f64) * 100.0 / (tot as f64);
                eprintln!("[memo] {:12} hits={:7} miss={:7} ({:5.1}%)", name, h, m, pct);
            }
        }
    }
}

mod context_obs {
    use std::rc::Rc;

    const MAX_TOUCHED: usize = 128;
    pub const MAX_DEPTH_SHIFT: u8 = 24;

    #[derive(Clone, Default)]
    pub struct Obs {
        pub hit_path: bool,
        pub near_limit: bool,
        pub depth_shift: u8,
        pub bloom: u64,
        touched: Option<Rc<Vec<(u64, String)>>>,
    }

    impl Obs {
        #[inline]
        pub fn is_context_free(&self) -> bool {
            !self.hit_path && !self.near_limit
        }

        #[inline]
        pub fn touched_slice(&self) -> Option<&[(u64, String)]> {
            self.touched.as_deref().map(|v| v.as_slice())
        }

        #[inline]
        pub fn touched_is_empty(&self) -> bool {
            self.touched.as_ref().map_or(true, |v| v.is_empty())
        }

        #[inline]
        fn clear_touched(&mut self) {
            self.bloom = 0;
            self.touched = None;
        }

        #[inline]
        fn push_hashed(&mut self, h: u64, name: &str) {
            if self.hit_path || self.near_limit {
                return;
            }
            let bit = 1u64 << (h & 63);
            if let Some(rc) = &self.touched {
                if (self.bloom & bit) != 0 && rc.iter().any(|(th, t)| *th == h && t == name) {
                    return;
                }
                if rc.len() >= MAX_TOUCHED {
                    self.hit_path = true;
                    self.clear_touched();
                    return;
                }
            }
            self.bloom |= bit;
            let v = Rc::make_mut(self.touched.get_or_insert_with(|| Rc::new(Vec::with_capacity(8))));
            v.push((h, name.to_owned()));
        }

        #[inline]
        fn push_name(&mut self, name: &str) {
            if self.hit_path || self.near_limit {
                return;
            }
            self.push_hashed(super::hash_str_bytes(name), name);
        }

        #[inline]
        fn merge_from(&mut self, other: &Obs) {
            self.merge_from_shifted(other, 0);
        }

        fn merge_from_shifted(&mut self, other: &Obs, added_shift: u8) {
            if other.hit_path {
                self.hit_path = true;
            }
            if other.near_limit {
                self.near_limit = true;
            }
            let total_shift = other.depth_shift.saturating_add(added_shift);
            if total_shift > MAX_DEPTH_SHIFT {
                self.near_limit = true;
            } else if total_shift > self.depth_shift {
                self.depth_shift = total_shift;
            }
            if self.hit_path || self.near_limit {
                self.clear_touched();
                return;
            }
            let Some(other_rc) = &other.touched else {
                return;
            };
            if other_rc.is_empty() {
                return;
            }
            match &self.touched {
                None => {
                    self.bloom = other.bloom;
                    self.touched = Some(Rc::clone(other_rc));
                    return;
                }
                Some(self_rc) => {
                    if self_rc.is_empty() {
                        self.bloom = other.bloom;
                        self.touched = Some(Rc::clone(other_rc));
                        return;
                    }
                    if Rc::ptr_eq(self_rc, other_rc) {
                        return;
                    }
                    if (self.bloom & other.bloom) == 0 {
                        if self_rc.len() + other_rc.len() > MAX_TOUCHED {
                            self.hit_path = true;
                            self.clear_touched();
                            return;
                        }
                        self.bloom |= other.bloom;
                        let v = Rc::make_mut(self.touched.as_mut().unwrap());
                        v.extend_from_slice(other_rc);
                        return;
                    }
                }
            }
            for (h, name) in other_rc.iter() {
                self.push_hashed(*h, name);
                if self.hit_path {
                    break;
                }
            }
        }
    }

    pub struct Ctx {
        obs: Vec<Obs>,
        res_obs: Vec<Obs>,
        assumed: Vec<bool>,
    }

    impl Ctx {
        pub const fn new() -> Self {
            Self { obs: Vec::new(), res_obs: Vec::new(), assumed: Vec::new() }
        }
    }

    pub struct ResFrame {
        active: bool,
    }

    impl ResFrame {
        #[inline]
        pub fn push() -> Self {
            super::memo_store::with_ctx(push_res_ctx);
            Self { active: true }
        }
        #[inline]
        pub fn arm() -> Self {
            Self { active: true }
        }
        #[inline]
        pub fn disarm(&mut self) {
            self.active = false;
        }
        #[inline]
        pub fn finish(mut self) -> Obs {
            self.active = false;
            super::memo_store::with_ctx(finish_res_ctx)
        }
    }

    impl Drop for ResFrame {
        fn drop(&mut self) {
            if self.active {
                super::memo_store::with_ctx(|ctx| {
                    let _ = finish_res_ctx(ctx);
                });
            }
        }
    }

    pub struct Frame {
        active: bool,
    }

    impl Frame {
        #[inline]
        pub fn arm() -> Self {
            Self { active: true }
        }
        #[inline]
        pub fn disarm(&mut self) {
            self.active = false;
        }
        #[inline]
        pub fn push() -> Self {
            super::memo_store::with_ctx(push_obs_ctx);
            Self { active: true }
        }
        #[inline]
        pub fn finish(mut self) -> Obs {
            self.active = false;
            super::memo_store::with_ctx(finish_obs_ctx)
        }
    }

    impl Drop for Frame {
        fn drop(&mut self) {
            if self.active {
                super::memo_store::with_ctx(|ctx| {
                    let _ = finish_obs_ctx(ctx);
                });
            }
        }
    }

    pub struct BothFrame {
        active: bool,
        propagate_assumed: bool,
    }

    impl BothFrame {
        #[inline]
        pub fn arm(propagate_assumed: bool) -> Self {
            Self { active: true, propagate_assumed }
        }
        #[inline]
        pub fn disarm(&mut self) {
            self.active = false;
        }
        #[inline]
        pub fn push(propagate_assumed: bool) -> Self {
            super::memo_store::with_ctx(push_both_ctx);
            Self { active: true, propagate_assumed }
        }
        #[inline]
        pub fn finish(mut self) -> (Obs, bool) {
            self.active = false;
            let prop = self.propagate_assumed;
            super::memo_store::with_ctx(|ctx| finish_both_ctx(ctx, prop))
        }
    }

    impl Drop for BothFrame {
        fn drop(&mut self) {
            if self.active {
                let prop = self.propagate_assumed;
                super::memo_store::with_ctx(|ctx| {
                    let _ = finish_both_ctx(ctx, prop);
                });
            }
        }
    }

    #[inline]
    pub fn mark_assumed() {
        super::memo_store::with_ctx(|ctx| {
            if let Some(top) = ctx.assumed.last_mut() {
                *top = true;
            }
        });
    }

    #[inline]
    pub fn record_alias(name: &str, hit: bool) {
        super::memo_store::with_ctx(|ctx| {
            if let Some(top) = ctx.obs.last_mut() {
                if hit {
                    top.hit_path = true;
                    top.clear_touched();
                } else {
                    top.push_name(name);
                }
            }
            if let Some(rtop) = ctx.res_obs.last_mut() {
                rtop.push_name(name);
            }
        });
    }

    #[inline]
    pub fn record_near_limit() {
        super::memo_store::with_ctx(|ctx| {
            if let Some(top) = ctx.obs.last_mut() {
                top.near_limit = true;
                top.clear_touched();
            }
            if let Some(rtop) = ctx.res_obs.last_mut() {
                rtop.near_limit = true;
                rtop.clear_touched();
            }
        });
    }

    #[inline]
    pub fn can_reuse_at(obs: &Obs, added_shift: usize) -> Option<u8> {
        if !obs.is_context_free() || added_shift > MAX_DEPTH_SHIFT as usize {
            return None;
        }
        let add = added_shift as u8;
        if obs.depth_shift.saturating_add(add) <= MAX_DEPTH_SHIFT { Some(add) } else { None }
    }

    #[inline]
    pub fn can_reuse_direct(obs: &Obs, added_shift: usize) -> Option<u8> {
        if obs.near_limit || added_shift > MAX_DEPTH_SHIFT as usize {
            return None;
        }
        let add = added_shift as u8;
        if obs.depth_shift.saturating_add(add) <= MAX_DEPTH_SHIFT { Some(add) } else { None }
    }

    #[inline]
    pub fn propagate_shifted_ctx(ctx: &mut Ctx, obs: &Obs, added_shift: u8) {
        if !obs.hit_path
            && !obs.near_limit
            && obs.depth_shift == 0
            && added_shift == 0
            && obs.touched_is_empty()
        {
            return;
        }
        if let Some(top) = ctx.obs.last_mut() {
            top.merge_from_shifted(obs, added_shift);
        }
        if let Some(rtop) = ctx.res_obs.last_mut() {
            rtop.merge_from_shifted(obs, added_shift);
        }
    }

    #[inline]
    pub fn push_both_ctx(ctx: &mut Ctx) {
        ctx.assumed.push(false);
        ctx.obs.push(Obs::default());
    }

    #[inline]
    pub fn finish_both_ctx(ctx: &mut Ctx, propagate_assumed: bool) -> (Obs, bool) {
        let obs = ctx.obs.pop().unwrap_or_default();
        if let Some(parent) = ctx.obs.last_mut() {
            parent.merge_from(&obs);
        }
        let used = ctx.assumed.pop().unwrap_or(false);
        if used && propagate_assumed {
            if let Some(parent) = ctx.assumed.last_mut() {
                *parent = true;
            }
        }
        (obs, used)
    }

    #[inline]
    pub fn push_res_ctx(ctx: &mut Ctx) {
        ctx.obs.push(Obs::default());
        ctx.res_obs.push(Obs::default());
    }

    #[inline]
    pub fn finish_res_ctx(ctx: &mut Ctx) -> Obs {
        let _ = ctx.obs.pop();
        let robs = ctx.res_obs.pop().unwrap_or_default();
        if let Some(parent) = ctx.obs.last_mut() {
            parent.merge_from(&robs);
        }
        if let Some(rparent) = ctx.res_obs.last_mut() {
            rparent.merge_from(&robs);
        }
        robs
    }

    #[inline]
    pub fn push_obs_ctx(ctx: &mut Ctx) {
        ctx.obs.push(Obs::default());
    }

    #[inline]
    pub fn finish_obs_ctx(ctx: &mut Ctx) -> Obs {
        let obs = ctx.obs.pop().unwrap_or_default();
        if let Some(parent) = ctx.obs.last_mut() {
            parent.merge_from(&obs);
        }
        obs
    }

    #[inline]
    pub fn propagate_shifted(obs: &Obs, added_shift: u8) {
        if !obs.hit_path
            && !obs.near_limit
            && obs.depth_shift == 0
            && added_shift == 0
            && obs.touched_is_empty()
        {
            return;
        }
        super::memo_store::with_ctx(|ctx| propagate_shifted_ctx(ctx, obs, added_shift));
    }

    #[inline]
    pub fn propagate(obs: &Obs) {
        propagate_shifted(obs, 0);
    }

    pub fn clear() {
        super::memo_store::with_ctx(|ctx| {
            ctx.obs.clear();
            ctx.res_obs.clear();
            ctx.assumed.clear();
        });
    }
}

mod memo_store {
    use super::{context_obs, deref_addr, DynVal, FastMap, Stored};
    use std::cell::RefCell;
    use std::ops::Deref;
    use std::rc::Rc;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{OnceLock, RwLock};
    pub struct SharedMapKeyObs { pub epoch: usize, pub slots: [FastMap<String, Vec<MapKeyObsEntry>>; 4] }
    static SHARED_MKO: OnceLock<RwLock<SharedMapKeyObs>> = OnceLock::new();
    #[inline]
    pub fn shared_mko() -> &'static RwLock<SharedMapKeyObs> {
        SHARED_MKO.get_or_init(|| RwLock::new(SharedMapKeyObs { epoch: 0, slots: Default::default() }))
    }

    pub static EPOCH: AtomicUsize = AtomicUsize::new(0);

    pub struct ResEntry {
        pub _defs: Stored,
        pub input: Stored,
        pub obs: context_obs::Obs,
        pub result: Stored,
    }

    pub struct MemResEntry {
        pub _defs: Stored,
        pub name: String,
        pub input: Stored,
        pub obs: context_obs::Obs,
        pub result: Stored,
    }

    pub struct TypeFlagEntry {
        pub _input: Stored,
        pub value: bool,
    }

    pub struct TypeValEntry {
        pub _input: Stored,
        pub value: DynVal,
    }

    pub struct CmpEntry {
        pub _defs: Stored,
        pub subject: Stored,
        pub matching: bool,
        pub depth: i64,
        pub path: Vec<String>,
        pub ty: Stored,
        pub obs: context_obs::Obs,
        pub value: bool,
    }

    pub struct ExpEntry {
        pub _defs: Stored,
        pub matching: bool,
        pub depth: i64,
        pub path: Vec<String>,
        pub ty: Stored,
        pub obs: context_obs::Obs,
        pub result: Stored,
    }

    pub struct StepEntry {
        pub _defs: Stored,
        pub input: Stored,
        pub depth: usize,
        pub path: Vec<String>,
        pub obs: context_obs::Obs,
        pub result: Stored,
    }

    pub struct RelEntry {
        pub _defs: Stored,
        pub _src: Stored,
        pub _dst: Stored,
        pub obs: context_obs::Obs,
        pub value: bool,
    }

    pub struct SharedCtxEntry {
        pub _defs: Stored,
        pub src: Stored,
        pub dst: Stored,
        pub obs: context_obs::Obs,
        pub cond_depth: usize,
        pub depth: usize,
        pub value: bool,
    }

    pub struct RelCtxEntry {
        pub _defs: Stored,
        pub src: Stored,
        pub dst: Stored,
        pub obs: context_obs::Obs,
        pub depth: usize,
        pub value: bool,
    }

    pub struct ScopedEntry {
        pub _defs: Stored,
        pub src: Stored,
        pub dst: Stored,
        pub path: Vec<String>,
        pub obs: context_obs::Obs,
        pub value: bool,
    }

    pub struct MapKeyObsEntry {
        pub ptrs: Vec<(usize, Stored)>,
        pub value: DynVal,
    }

    #[derive(Default)]
    pub struct StepHashCache {
        pub epoch: usize,
        pub map: FastMap<usize, (Stored, u64)>,
    }

    #[derive(Default)]
    pub struct ThreadMemo {
        pub epoch: usize,
        pub resolutions: FastMap<(usize, u64), Vec<ResEntry>>,
        pub member_resolutions: FastMap<(usize, u64, usize), Vec<MemResEntry>>,
        pub type_flags: FastMap<(usize, usize), TypeFlagEntry>,
        pub type_values: FastMap<usize, TypeValEntry>,
        pub map_key_obs: [FastMap<String, Vec<MapKeyObsEntry>>; 4],
        pub comparisons: FastMap<(usize, u64, u64, usize), Vec<CmpEntry>>,
        pub expansions: FastMap<(usize, u64), Vec<ExpEntry>>,
        pub steps: FastMap<(usize, bool, u64, usize), Vec<StepEntry>>,
        pub shared_ctx_free: FastMap<(usize, usize, usize, usize), SharedCtxEntry>,
        pub shared_named_ctx: FastMap<(usize, usize, u64), Vec<SharedCtxEntry>>,
        pub rel_map: FastMap<(usize, usize, usize, usize), RelEntry>,
        pub rel_ctx_free: FastMap<(usize, usize, usize, usize), RelCtxEntry>,
        pub rel_named_ctx: FastMap<(usize, usize, u64), Vec<RelCtxEntry>>,
        pub scoped_map: FastMap<(usize, usize, u64, u64), Vec<ScopedEntry>>,
    }

    impl ThreadMemo {
        #[inline]
        pub fn sync_epoch(&mut self, cur_epoch: usize) {
            if self.epoch != cur_epoch {
                self.clear_all();
                self.epoch = cur_epoch;
            }
        }

        fn clear_all(&mut self) {
            self.resolutions.clear();
            self.member_resolutions.clear();
            self.type_flags.clear();
            self.type_values.clear();
            for map in &mut self.map_key_obs { map.clear(); }
            self.comparisons.clear();
            self.expansions.clear();
            self.steps.clear();
            self.shared_ctx_free.clear();
            self.shared_named_ctx.clear();
            self.rel_map.clear();
            self.rel_ctx_free.clear();
            self.rel_named_ctx.clear();
            self.scoped_map.clear();
        }

        fn shrink_all(&mut self) {
            self.resolutions.shrink_to_fit();
            self.member_resolutions.shrink_to_fit();
            self.type_flags.shrink_to_fit();
            self.type_values.shrink_to_fit();
            for map in &mut self.map_key_obs { map.shrink_to_fit(); }
            self.comparisons.shrink_to_fit();
            self.expansions.shrink_to_fit();
            self.steps.shrink_to_fit();
            self.shared_ctx_free.shrink_to_fit();
            self.shared_named_ctx.shrink_to_fit();
            self.rel_map.shrink_to_fit();
            self.rel_ctx_free.shrink_to_fit();
            self.rel_named_ctx.shrink_to_fit();
            self.scoped_map.shrink_to_fit();
        }
    }

    pub struct TlsState {
        pub memo: RefCell<Option<Box<ThreadMemo>>>,
        pub overlay: RefCell<Option<Rc<ThreadMemo>>>,
        pub ctx: RefCell<context_obs::Ctx>,
        pub step_hashes: RefCell<Option<StepHashCache>>,
    }

    pub struct OverlayGuard {
        prev: Option<Rc<ThreadMemo>>,
    }

    impl OverlayGuard {
        #[inline]
        pub fn enter(snap: Rc<ThreadMemo>) -> Self {
            let prev = TLS.with(|tls| tls.overlay.borrow_mut().replace(snap));
            Self { prev }
        }
    }

    impl Drop for OverlayGuard {
        #[inline]
        fn drop(&mut self) {
            let prev = self.prev.take();
            TLS.with(|tls| {
                *tls.overlay.borrow_mut() = prev;
            });
        }
    }

    pub fn take_snapshot() -> Option<Rc<ThreadMemo>> {
        let cur_epoch = cur_epoch();
        TLS.with(|tls| {
            let mut borrow = tls.memo.borrow_mut();
            let boxed = borrow.take()?;
            if boxed.epoch != cur_epoch {
                return None;
            }
            Some(Rc::new(*boxed))
        })
    }

    thread_local! {
        pub static TLS: TlsState = const {
            TlsState {
                memo: RefCell::new(None),
                overlay: RefCell::new(None),
                ctx: RefCell::new(context_obs::Ctx::new()),
                step_hashes: RefCell::new(None),
            }
        };
    }

    #[inline(always)]
    pub fn cur_epoch() -> usize {
        EPOCH.load(Ordering::Relaxed)
    }

    #[inline(always)]
    pub fn with_ctx<R>(f: impl FnOnce(&mut context_obs::Ctx) -> R) -> R {
        TLS.with(|tls| f(&mut tls.ctx.borrow_mut()))
    }

    #[inline(always)]
    pub fn with_read<R>(cur_epoch: usize, mut f: impl FnMut(&ThreadMemo) -> Option<R>) -> Option<R> {
        TLS.with(|tls| {
            {
                let borrow = tls.memo.borrow();
                if let Some(m) = borrow.as_deref() {
                    if m.epoch == cur_epoch {
                        if let Some(res) = f(m) {
                            return Some(res);
                        }
                    }
                }
            }
            let ov = tls.overlay.borrow();
            if let Some(s) = ov.as_deref() {
                if s.epoch == cur_epoch {
                    return f(s);
                }
            }
            None
        })
    }

    #[inline(always)]
    pub fn with_lookup_and_ctx<R>(
        cur_epoch: usize,
        mut lookup: impl FnMut(&ThreadMemo, &mut context_obs::Ctx) -> Option<R>,
        on_miss: impl FnOnce(&mut context_obs::Ctx),
    ) -> Option<R> {
        TLS.with(|tls| {
            let mut ctx = tls.ctx.borrow_mut();
            {
                let borrow = tls.memo.borrow();
                if let Some(m) = borrow.as_deref() {
                    if m.epoch == cur_epoch {
                        if let Some(res) = lookup(m, &mut ctx) {
                            return Some(res);
                        }
                    }
                }
            }
            {
                let ov = tls.overlay.borrow();
                if let Some(s) = ov.as_deref() {
                    if s.epoch == cur_epoch {
                        if let Some(res) = lookup(s, &mut ctx) {
                            return Some(res);
                        }
                    }
                }
            }
            on_miss(&mut ctx);
            None
        })
    }

    #[inline(always)]
    pub fn with_mut<R>(cur_epoch: usize, f: impl FnOnce(&mut ThreadMemo) -> R) -> R {
        TLS.with(|tls| {
            let mut borrow = tls.memo.borrow_mut();
            let m = borrow.get_or_insert_with(|| Box::new(ThreadMemo::default()));
            m.sync_epoch(cur_epoch);
            f(m)
        })
    }

    #[inline(always)]
    pub fn with_mut_and_ctx<R>(
        cur_epoch: usize,
        f: impl FnOnce(&mut ThreadMemo, &mut context_obs::Ctx) -> R,
    ) -> R {
        TLS.with(|tls| {
            let mut borrow = tls.memo.borrow_mut();
            let m = borrow.get_or_insert_with(|| Box::new(ThreadMemo::default()));
            m.sync_epoch(cur_epoch);
            let mut ctx = tls.ctx.borrow_mut();
            f(m, &mut ctx)
        })
    }

    #[inline]
    pub fn cached_step_hash<T: Deref + Clone + 'static>(
        cur_epoch: usize,
        ty: &T,
        hash_ty: &impl Fn(&T) -> i64,
    ) -> u64 {
        let ptr = deref_addr(ty);
        let hit = TLS.with(|tls| {
            let borrow = tls.step_hashes.borrow();
            borrow
                .as_ref()
                .filter(|c| c.epoch == cur_epoch)
                .and_then(|c| c.map.get(&ptr).map(|(_, h)| *h))
        });
        if let Some(h) = hit {
            return h;
        }
        let h = hash_ty(ty) as u64;
        TLS.with(|tls| {
            let mut borrow = tls.step_hashes.borrow_mut();
            let cache = borrow.get_or_insert_with(StepHashCache::default);
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            } else if cache.map.len() >= 16384 {
                cache.map.clear();
            }
            cache.map.insert(ptr, (Stored::new(ty.clone()), h));
        });
        h
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        if let Some(lock) = SHARED_MKO.get() {
            if let Ok(mut g) = lock.write() { g.epoch = next; for m in &mut g.slots { m.clear(); m.shrink_to_fit(); } }
        }
        TLS.with(|tls| {
            *tls.overlay.borrow_mut() = None;
            if let Some(c) = tls.step_hashes.borrow_mut().as_mut() {
                c.map.clear();
                c.map.shrink_to_fit();
                c.epoch = next;
            }
            let mut borrow = tls.memo.borrow_mut();
            if let Some(m) = borrow.as_deref_mut() {
                m.clear_all();
                m.shrink_all();
                m.epoch = next;
            }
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

    #[inline(always)]
    pub fn should_verify() -> bool {
        *VERIFY_ENV.get_or_init(|| std::env::var("TYPURS_VERIFY_COMPARISONS").as_deref() == Ok("1"))
            && !VERIFYING.with(|active| active.get())
    }

    pub fn record() {
        VERIFIED.with(|n| n.set(n.get() + 1));
    }

    pub fn with_verifying<R>(f: impl FnOnce() -> R) -> R {
        VERIFYING.with(|active| active.set(true));
        let res = f();
        VERIFYING.with(|active| active.set(false));
        res
    }

    pub fn report() {
        let count = VERIFIED.with(|n| n.replace(0));
        if count > 0 {
            eprintln!("typurs: verified {count} cached comparisons");
        }
    }
}

mod scoped_type_memo {
    use super::{deref_addr, DynVal, FastMap, Stored};
    use std::cell::RefCell;
    use std::ops::Deref;

    const MAX_ENTRIES: usize = 16384;

    struct Frame {
        map: FastMap<usize, (Stored, DynVal)>,
    }

    thread_local! {
        static STACK: RefCell<Vec<Frame>> = const { RefCell::new(Vec::new()) };
        static POOL: RefCell<Vec<Frame>> = const { RefCell::new(Vec::new()) };
    }

    struct PopGuard;

    impl Drop for PopGuard {
        fn drop(&mut self) {
            let popped = STACK.with(|cell| cell.borrow_mut().pop());
            if let Some(mut frame) = popped {
                frame.map.clear();
                if frame.map.capacity() <= 512 {
                    POOL.with(|p| {
                        let mut pool = p.borrow_mut();
                        if pool.len() < 4 {
                            pool.push(frame);
                        }
                    });
                }
            }
        }
    }

    pub fn with_scope<R>(body: impl Fn() -> R) -> R {
        let frame = POOL.with(|p| p.borrow_mut().pop()).unwrap_or_else(|| Frame {
            map: FastMap::default(),
        });
        STACK.with(|cell| cell.borrow_mut().push(frame));
        let _guard = PopGuard;
        body()
    }

    pub fn get<S, T: Deref + Clone + 'static, R: Clone + 'static>(
        ctx: S,
        input: T,
        compute: impl Fn(S, T) -> R,
    ) -> R {
        let input_ptr = deref_addr(&input);
        let state = STACK.with(|cell| {
            let stack = cell.borrow();
            match stack.last() {
                None => None,
                Some(frame) => Some(
                    frame
                        .map
                        .get(&input_ptr)
                        .map(|(_, v)| v.downcast_ref::<R>().expect("scoped memo type").clone()),
                ),
            }
        });
        let Some(hit_opt) = state else {
            return compute(ctx, input);
        };
        if let Some(value) = hit_opt {
            return value;
        }
        let input_keep = Stored::new(input.clone());
        let value = compute(ctx, input);
        let boxed = DynVal::new(value.clone());
        STACK.with(|cell| {
            let mut stack = cell.borrow_mut();
            if let Some(frame) = stack.last_mut() {
                if frame.map.len() < MAX_ENTRIES {
                    frame.map.insert(input_ptr, (input_keep, boxed));
                }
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

#[inline]
fn pair_hash<T: Deref + Clone + 'static>(
    cur_epoch: usize,
    src: &T,
    dst: &T,
    hash_ty: &impl Fn(&T) -> i64,
) -> u64 {
    let hs = memo_store::cached_step_hash(cur_epoch, src, hash_ty);
    let hd = memo_store::cached_step_hash(cur_epoch, dst, hash_ty);
    let mut h = FxHasher::default();
    hs.hash(&mut h);
    0x9e37_79b9_7f4a_7c15u64.hash(&mut h);
    hd.hash(&mut h);
    h.finish()
}

pub struct MemoSnapshot(Option<Rc<memo_store::ThreadMemo>>);

#[inline(always)] pub fn sameTypeRef<T: Deref>(a: &T, b: &T) -> bool { deref_addr(a) == deref_addr(b) }
#[inline(always)] pub fn typePtrHash<T: Deref>(ty: &T) -> i64 { let p = deref_addr(ty); ((p ^ (p >> 32)) as i32) as i64 }
#[inline(always)] pub fn hashStr(s: &str) -> i64 { let mut h = FxHasher::default(); s.hash(&mut h); let v = h.finish(); ((v ^ (v >> 32)) as i32) as i64 }
#[inline(always)] pub fn markAssumed(flag: bool) -> bool { if flag { context_obs::mark_assumed(); } flag }
#[inline(always)] pub fn markAliasCheck(name: &str, hit: bool) -> bool { context_obs::record_alias(name, hit); hit }
#[inline(always)] pub fn markNearLimit(flag: bool) -> bool { if flag { context_obs::record_near_limit(); } flag }
pub fn clearResolutions() { memo_store::clear(); verify::report(); context_obs::clear(); }
pub fn reportVerified() { verify::report(); memo_stats::report(); }
pub fn captureMemoSnapshot(_tag: i64) -> MemoSnapshot { if !cache_enabled() { return MemoSnapshot(None); } MemoSnapshot(memo_store::take_snapshot()) }
pub fn withMemoSnapshot<R>(snap: &MemoSnapshot, body: impl Fn() -> R) -> R {
    if let Some(rc) = &snap.0 { let _guard = memo_store::OverlayGuard::enter(rc.clone()); return body(); }
    body()
}
pub fn withTypeMemo<R>(body: impl Fn() -> R) -> R { scoped_type_memo::with_scope(body) }
pub fn memoTypeInScope<S, T: Deref + Clone + 'static, R: Clone + 'static>(ctx: S, input: T, compute: impl Fn(S, T) -> R) -> R {
    scoped_type_memo::get(ctx, input, compute)
}
pub fn reuseTypeFlag<T: Deref + Clone + 'static>(site: i64, input: T, compute: impl Fn(T) -> bool) -> bool {
    if !cache_enabled() { return compute(input); }
    let (key, cur_epoch) = ((deref_addr(&input), site as usize), memo_store::cur_epoch());
    if let Some(v) = memo_store::with_read(cur_epoch, |m| m.type_flags.get(&key).map(|e| e.value)) { return v; }
    let (input_keep, value) = (Stored::new(input.clone()), compute(input));
    memo_store::with_mut(cur_epoch, |m| {
        if m.type_flags.len() >= 16384 { m.type_flags.clear(); }
        m.type_flags.insert(key, memo_store::TypeFlagEntry { _input: input_keep, value });
    });
    value
}
pub fn reuseTypeValue<T: Deref + Clone + 'static, R: Clone + 'static>(input: T, compute: impl Fn(T) -> R) -> R {
    if !cache_enabled() { return compute(input); }
    let (key, cur_epoch) = (deref_addr(&input), memo_store::cur_epoch());
    if let Some(v) = memo_store::with_read(cur_epoch, |m| m.type_values.get(&key).map(|e| e.value.downcast_ref::<R>().expect("type value memo").clone())) { return v; }
    let (input_keep, value) = (Stored::new(input.clone()), compute(input));
    let boxed = DynVal::new(value.clone());
    memo_store::with_mut(cur_epoch, |m| {
        if m.type_values.len() >= 4096 { m.type_values.clear(); }
        m.type_values.insert(key, memo_store::TypeValEntry { _input: input_keep, value: boxed });
    });
    value
}
fn mko_insert(map: &mut FastMap<String, Vec<memo_store::MapKeyObsEntry>>, name: &str, base_ptr: Option<usize>, defs_ptr: usize, defs_keep: Stored, boxed: DynVal) {
    if map.len() >= 4096 { map.clear(); }
    let bucket = map.entry(name.to_owned()).or_default();
    if let Some(bp) = base_ptr {
        if let Some(e) = bucket.iter_mut().rev().find(|e| e.ptrs[0].0 == bp) {
            if e.ptrs.len() >= 256 { e.ptrs.swap_remove(1); }
            e.ptrs.push((defs_ptr, defs_keep));
            return;
        }
    }
    if bucket.len() >= 32 { bucket.remove(0); }
    bucket.push(memo_store::MapKeyObsEntry { ptrs: vec![(defs_ptr, defs_keep)], value: boxed });
}
pub fn reuseMapKeyObserved<D: Deref + Clone + 'static, R: Clone + 'static>(
    site: i64, defs: D, name: &str, same_deps: impl Fn(&D, &D, R) -> bool, compute: impl Fn(D, &str) -> R,
) -> R {
    if !cache_enabled() { return compute(defs, name); }
    let (defs_ptr, slot_idx, cur_epoch) = (deref_addr(&defs), (site as usize) & 3, memo_store::cur_epoch());
    if let Some(v) = memo_store::with_read(cur_epoch, |m| {
        m.map_key_obs[slot_idx].get(name)?.iter().rev()
            .find(|e| e.ptrs.iter().rev().any(|(p, _)| *p == defs_ptr))
            .map(|e| e.value.downcast_ref::<R>().expect("map key memo").clone())
    }) { return v; }
    let mut cands: Vec<(usize, D, R)> = Vec::new();
    let mut shared_hit: Option<(usize, R)> = None;
    if let Ok(g) = memo_store::shared_mko().read() {
        if g.epoch == cur_epoch {
            if let Some(bucket) = g.slots[slot_idx].get(name) {
                for e in bucket.iter().rev() {
                    let val = e.value.downcast_ref::<R>().expect("map key memo").clone();
                    if e.ptrs.iter().rev().any(|(p, _)| *p == defs_ptr) { shared_hit = Some((e.ptrs[0].0, val)); break; }
                    cands.push((e.ptrs[0].0, e.ptrs[0].1.get::<D>(), val));
                }
            }
        }
    }
    if let Some((bp, val)) = shared_hit {
        let (defs_keep, boxed) = (Stored::new(defs), DynVal::new(val.clone()));
        memo_store::with_mut(cur_epoch, |m| mko_insert(&mut m.map_key_obs[slot_idx], name, Some(bp), defs_ptr, defs_keep, boxed));
        return val;
    }
    memo_store::with_read(cur_epoch, |m| {
        if let Some(bucket) = m.map_key_obs[slot_idx].get(name) {
            for e in bucket.iter().rev() {
                let bp = e.ptrs[0].0;
                if !cands.iter().any(|(p, _, _)| *p == bp) {
                    cands.push((bp, e.ptrs[0].1.get::<D>(), e.value.downcast_ref::<R>().expect("map key memo").clone()));
                }
            }
        }
        None::<()>
    });
    for (base_ptr, prev_defs, cached_val) in cands {
        if same_deps(&prev_defs, &defs, cached_val.clone()) {
            let (defs_keep, boxed) = (Stored::new(defs), DynVal::new(cached_val.clone()));
            if defs_keep.val.is_inline() && boxed.is_inline() {
                if let Ok(mut g) = memo_store::shared_mko().write() {
                    if g.epoch != cur_epoch { g.epoch = cur_epoch; for m in &mut g.slots { m.clear(); } }
                    mko_insert(&mut g.slots[slot_idx], name, Some(base_ptr), defs_ptr, defs_keep.clone(), boxed.clone());
                }
            }
            memo_store::with_mut(cur_epoch, |m| mko_insert(&mut m.map_key_obs[slot_idx], name, Some(base_ptr), defs_ptr, defs_keep, boxed));
            return cached_val;
        }
    }
    let (defs_keep, value) = (Stored::new(defs.clone()), compute(defs, name));
    let boxed = DynVal::new(value.clone());
    if defs_keep.val.is_inline() && boxed.is_inline() {
        if let Ok(mut g) = memo_store::shared_mko().write() {
            if g.epoch != cur_epoch { g.epoch = cur_epoch; for m in &mut g.slots { m.clear(); } }
            mko_insert(&mut g.slots[slot_idx], name, None, defs_ptr, defs_keep.clone(), boxed.clone());
        }
    }
    memo_store::with_mut(cur_epoch, |m| mko_insert(&mut m.map_key_obs[slot_idx], name, None, defs_ptr, defs_keep, boxed));
    value
}

pub fn reuseResolutionImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    defs: D,
    input: T,
    hash_ty: impl Fn(&T) -> i64,
    eq_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn(D, T) -> T,
) -> T {
    if !cache_enabled() {
        return compute(defs, input);
    }
    let defs_ptr = deref_addr(&defs);
    let cur_epoch = memo_store::cur_epoch();
    let key = (defs_ptr, memo_store::cached_step_hash(cur_epoch, &input, &hash_ty));

    let found = memo_store::with_lookup_and_ctx(
        cur_epoch,
        |m, ctx| {
            let bucket = m.resolutions.get(&key)?;
            for entry in bucket.iter().rev() {
                if entry.input.matches(&input, &eq_ty) {
                    context_obs::propagate_shifted_ctx(ctx, &entry.obs, 0);
                    return Some(entry.result.get::<T>());
                }
            }
            None
        },
        context_obs::push_res_ctx,
    );
    if let Some(value) = found {
        memo_stats::inc(&memo_stats::RES_HIT);
        return value;
    }
    let mut frame = context_obs::ResFrame::arm();
    memo_stats::inc(&memo_stats::RES_MISS);

    let defs_keep = Stored::new(defs.clone());
    let input_keep = Stored::new(input.clone());
    let result = compute(defs, input);
    frame.disarm();
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let obs = context_obs::finish_res_ctx(ctx);
        push_bounded(
            &mut m.resolutions,
            key,
            memo_store::ResEntry { _defs: defs_keep, input: input_keep, obs, result: result_keep },
            8192,
            6144,
            6,
            |&(d, _)| d == defs_ptr,
        );
    });
    result
}

pub fn reuseMemberResolutionImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    site: i64,
    defs: D,
    name: &str,
    input: T,
    hash_ty: impl Fn(&T) -> i64,
    eq_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn(D, &str, T) -> T,
) -> T {
    if !cache_enabled() {
        return compute(defs, name, input);
    }
    let defs_ptr = deref_addr(&defs);
    let cur_epoch = memo_store::cur_epoch();
    let mut h = FxHasher::default();
    name.hash(&mut h);
    memo_store::cached_step_hash(cur_epoch, &input, &hash_ty).hash(&mut h);
    let key = (defs_ptr, h.finish(), site as usize);

    let found = memo_store::with_read(cur_epoch, |m| {
        let bucket = m.member_resolutions.get(&key)?;
        for entry in bucket.iter().rev() {
            if entry.name == name && entry.input.matches(&input, &eq_ty) {
                context_obs::propagate(&entry.obs);
                return Some(entry.result.get::<T>());
            }
        }
        None
    });
    if let Some(value) = found {
        memo_stats::inc(&memo_stats::MRES_HIT);
        return value;
    }
    memo_stats::inc(&memo_stats::MRES_MISS);

    let defs_keep = Stored::new(defs.clone());
    let input_keep = Stored::new(input.clone());
    let name_keep = name.to_owned();
    let frame = context_obs::ResFrame::push();
    let result = compute(defs, name, input);
    let obs = frame.finish();
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut(cur_epoch, |m| {
        push_bounded(
            &mut m.member_resolutions,
            key,
            memo_store::MemResEntry {
                _defs: defs_keep,
                name: name_keep,
                input: input_keep,
                obs,
                result: result_keep,
            },
            8192,
            6144,
            6,
            |&(d, _, _)| d == defs_ptr,
        );
    });
    result
}

pub fn reuseStepImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    site: i64,
    defs: D,
    flags: i64,
    path: Vec<String>,
    input: T,
    hash_ty: impl Fn(&T) -> i64,
    eq_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn(D, i64, Vec<String>, T) -> T,
) -> T {
    if !cache_enabled() {
        return compute(defs, flags, path, input);
    }
    let defs_ptr = deref_addr(&defs);
    let f_u = flags as usize;
    let matching = f_u >= 1024;
    let depth = if matching { f_u - 1024 } else { f_u };
    let cur_epoch = memo_store::cur_epoch();
    let key = (
        defs_ptr,
        matching,
        memo_store::cached_step_hash(cur_epoch, &input, &hash_ty),
        site as usize,
    );
    let empty_path = path.is_empty();

    let found = memo_store::with_lookup_and_ctx(
        cur_epoch,
        |m, ctx| {
            let bucket = m.steps.get(&key)?;
            for entry in bucket.iter().rev() {
                if entry.depth == depth && entry.path == path && entry.input.matches(&input, &eq_ty) {
                    context_obs::propagate_shifted_ctx(ctx, &entry.obs, 0);
                    return Some(entry.result.get::<T>());
                }
            }
            if depth <= 16 {
                for entry in bucket.iter().rev() {
                    let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) else {
                        continue;
                    };
                    if disjoint_path(&path, &entry.obs) && entry.input.matches(&input, &eq_ty) {
                        context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                        return Some(entry.result.get::<T>());
                    }
                }
            }
            None
        },
        |ctx| {
            if empty_path {
                context_obs::push_res_ctx(ctx);
            } else {
                context_obs::push_obs_ctx(ctx);
            }
        },
    );
    if let Some(result) = found {
        memo_stats::inc(&memo_stats::STEP_HIT);
        return result;
    }
    memo_stats::inc(&memo_stats::STEP_MISS);

    let defs_keep = Stored::new(defs.clone());
    let input_keep = Stored::new(input.clone());
    let path_keep = path.clone();
    let result = if empty_path {
        let mut frame = context_obs::ResFrame::arm();
        let r = compute(defs, flags, path, input);
        frame.disarm();
        r
    } else {
        let mut frame = context_obs::Frame::arm();
        let r = compute(defs, flags, path, input);
        frame.disarm();
        r
    };
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let obs = if empty_path {
            context_obs::finish_res_ctx(ctx)
        } else {
            context_obs::finish_obs_ctx(ctx)
        };
        push_bounded(
            &mut m.steps,
            key,
            memo_store::StepEntry {
                _defs: defs_keep,
                input: input_keep,
                depth,
                path: path_keep,
                obs,
                result: result_keep,
            },
            8192,
            6144,
            6,
            |&(d, _, _, _)| d == defs_ptr,
        );
    });
    result
}

pub fn reuseExpansionImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, I>(
    defs: D,
    tag: &str,
    input: I,
    matching: bool,
    depth: i64,
    path: Vec<String>,
    ty: T,
    hash_cmp_ty: impl Fn(&T) -> i64,
    same_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn(D, I) -> T,
) -> T {
    if !cache_enabled() {
        return compute(defs, input);
    }
    let defs_ptr = deref_addr(&defs);
    let mut h = FxHasher::default();
    tag.hash(&mut h);
    matching.hash(&mut h);
    (hash_cmp_ty(&ty) as u64).hash(&mut h);
    let key = (defs_ptr, h.finish());
    let cur_epoch = memo_store::cur_epoch();

    let found = memo_store::with_read(cur_epoch, |m| {
        let bucket = m.expansions.get(&key)?;
        for entry in bucket.iter().rev() {
            if entry.depth == depth
                && entry.matching == matching
                && entry.path == path
                && entry.ty.matches(&ty, &same_ty)
            {
                context_obs::propagate(&entry.obs);
                return Some(entry.result.get::<T>());
            }
        }
        if depth <= 16 {
            for entry in bucket.iter().rev() {
                let delta = if depth > entry.depth { (depth - entry.depth) as usize } else { 0 };
                let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) else {
                    continue;
                };
                if entry.matching == matching
                    && disjoint_path(&path, &entry.obs)
                    && entry.ty.matches(&ty, &same_ty)
                {
                    context_obs::propagate_shifted(&entry.obs, shift);
                    return Some(entry.result.get::<T>());
                }
            }
        }
        None
    });
    if let Some(result) = found {
        memo_stats::inc(&memo_stats::EXP_HIT);
        return result;
    }
    memo_stats::inc(&memo_stats::EXP_MISS);

    let defs_keep = Stored::new(defs.clone());
    let ty_keep = Stored::new(ty);
    let empty_path = path.is_empty();
    let (result, obs) = if empty_path {
        let frame = context_obs::ResFrame::push();
        let result = compute(defs, input);
        (result, frame.finish())
    } else {
        let frame = context_obs::Frame::push();
        let result = compute(defs, input);
        (result, frame.finish())
    };
    let result_keep = Stored::new(result.clone());
    memo_store::with_mut(cur_epoch, |m| {
        push_bounded(
            &mut m.expansions,
            key,
            memo_store::ExpEntry {
                _defs: defs_keep,
                matching,
                depth,
                path,
                ty: ty_keep,
                obs,
                result: result_keep,
            },
            8192,
            6144,
            8,
            |&(d, _)| d == defs_ptr,
        );
    });
    result
}

pub fn reuseComparisonImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static, I>(
    site: i64,
    defs: D,
    subject: T,
    input: I,
    matching: bool,
    depth: i64,
    path: Vec<String>,
    ty: T,
    hash_step_ty: impl Fn(&T) -> i64,
    eq_step_ty: impl Fn(&T, &T) -> bool,
    hash_cmp_ty: impl Fn(&T) -> i64,
    same_ty: impl Fn(&T, &T) -> bool,
    compare: impl Fn(D, T, I) -> bool,
) -> bool {
    if !cache_enabled() {
        return compare(defs, subject, input);
    }
    let defs_ptr = deref_addr(&defs);
    let cur_epoch = memo_store::cur_epoch();
    let subject_hash = memo_store::cached_step_hash(cur_epoch, &subject, &hash_step_ty);
    let mut th = FxHasher::default();
    matching.hash(&mut th);
    (hash_cmp_ty(&ty) as u64).hash(&mut th);
    let key = (defs_ptr, subject_hash, th.finish(), site as usize);

    let found = memo_store::with_read(cur_epoch, |m| {
        let bucket = m.comparisons.get(&key)?;
        for entry in bucket.iter().rev() {
            if entry.depth == depth
                && entry.matching == matching
                && entry.path == path
                && entry.subject.matches(&subject, &eq_step_ty)
                && entry.ty.matches(&ty, &same_ty)
            {
                context_obs::propagate(&entry.obs);
                return Some(entry.value);
            }
        }
        if depth <= 16 {
            for entry in bucket.iter().rev() {
                let delta = if depth > entry.depth { (depth - entry.depth) as usize } else { 0 };
                let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) else {
                    continue;
                };
                if entry.matching == matching
                    && disjoint_path(&path, &entry.obs)
                    && entry.subject.matches(&subject, &eq_step_ty)
                    && entry.ty.matches(&ty, &same_ty)
                {
                    context_obs::propagate_shifted(&entry.obs, shift);
                    return Some(entry.value);
                }
            }
        }
        None
    });
    if let Some(value) = found {
        memo_stats::inc(&memo_stats::CMP_HIT);
        if verify::should_verify() {
            verify::record();
            let vframe = context_obs::Frame::push();
            let actual = verify::with_verifying(|| compare(defs, subject, input));
            let _ = vframe.finish();
            assert_eq!(value, actual, "Inconsistent conditional comparison");
        }
        return value;
    }
    memo_stats::inc(&memo_stats::CMP_MISS);

    let defs_keep = Stored::new(defs.clone());
    let subject_keep = Stored::new(subject.clone());
    let ty_keep = Stored::new(ty);
    let frame = context_obs::Frame::push();
    let value = compare(defs, subject, input);
    let obs = frame.finish();
    memo_store::with_mut(cur_epoch, |m| {
        push_bounded(
            &mut m.comparisons,
            key,
            memo_store::CmpEntry {
                _defs: defs_keep,
                subject: subject_keep,
                matching,
                depth,
                path,
                ty: ty_keep,
                obs,
                value,
            },
            8192,
            6144,
            8,
            |&(d, _, _, _)| d == defs_ptr,
        );
    });
    value
}

fn check_relation_core<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    is_sub: bool,
    defs: D,
    flags: i64,
    src: T,
    dst: T,
    is_cmp_pair: bool,
    hash_ty: &impl Fn(&T) -> i64,
    eq_ty: &impl Fn(&T, &T) -> bool,
    eval: impl FnOnce() -> bool,
) -> bool {
    let defs_ptr = deref_addr(&defs);
    let src_ptr = deref_addr(&src);
    let dst_ptr = deref_addr(&dst);
    let f_u = flags as usize;
    let is_canonical_direct = f_u < 1024;
    let depth = f_u & 255;
    let mode_bits = f_u & !255;
    let key = (defs_ptr, f_u, src_ptr, dst_ptr);
    let ctx_key = (defs_ptr, mode_bits, src_ptr, dst_ptr);
    let cur_epoch = memo_store::cur_epoch();
    let mut named_hash: Option<u64> = None;

    let found = memo_store::with_lookup_and_ctx(
        cur_epoch,
        |m, ctx| {
            if depth <= 16 {
                if is_canonical_direct && !m.shared_ctx_free.is_empty() {
                    if let Some(entry) = m.shared_ctx_free.get(&ctx_key) {
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                            context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                            return Some((entry.value, depth != entry.depth || entry.cond_depth != 0));
                        }
                    }
                }
                if !m.rel_ctx_free.is_empty() {
                    if let Some(entry) = m.rel_ctx_free.get(&ctx_key) {
                        let shift_opt = if is_canonical_direct {
                            context_obs::can_reuse_direct(&entry.obs, depth.saturating_sub(entry.depth))
                        } else {
                            context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth))
                        };
                        if let Some(shift) = shift_opt {
                            context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                            return Some((entry.value, depth != entry.depth));
                        }
                    }
                }
                let check_shared = is_canonical_direct && !m.shared_named_ctx.is_empty();
                let check_rel = !m.rel_named_ctx.is_empty();
                if is_cmp_pair && (check_shared || check_rel) {
                    let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, &src, &dst, hash_ty));
                    if check_shared {
                        if let Some(bucket) = m.shared_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
                            for entry in bucket.iter().rev() {
                                let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) else {
                                    continue;
                                };
                                if entry.src.matches(&src, eq_ty) && entry.dst.matches(&dst, eq_ty) {
                                    context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                                    return Some((entry.value, true));
                                }
                            }
                        }
                    }
                    if check_rel {
                        if let Some(bucket) = m.rel_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
                            for entry in bucket.iter().rev() {
                                let shift_opt = if is_canonical_direct {
                                    context_obs::can_reuse_direct(&entry.obs, depth.saturating_sub(entry.depth))
                                } else {
                                    context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth))
                                };
                                let Some(shift) = shift_opt else {
                                    continue;
                                };
                                if entry.src.matches(&src, eq_ty) && entry.dst.matches(&dst, eq_ty) {
                                    context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                                    return Some((entry.value, true));
                                }
                            }
                        }
                    }
                }
            }
            if !m.rel_map.is_empty() {
                if let Some(entry) = m.rel_map.get(&key) {
                    if !is_sub || entry.value {
                        context_obs::propagate_shifted_ctx(ctx, &entry.obs, 0);
                        return Some((entry.value, false));
                    }
                }
            }
            None
        },
        context_obs::push_both_ctx,
    );
    if let Some((value, from_ctx)) = found {
        memo_stats::inc(&memo_stats::REL_HIT);
        if from_ctx && verify::should_verify() {
            verify::record();
            let bframe = context_obs::BothFrame::push(is_sub);
            let actual = verify::with_verifying(eval);
            let _ = bframe.finish();
            assert_eq!(value, actual, "Inconsistent relation depth reuse");
        }
        return value;
    }
    let mut bframe = context_obs::BothFrame::arm(is_sub);
    memo_stats::inc(&memo_stats::REL_MISS);

    let value = eval();
    bframe.disarm();
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let (obs, used_assumption) = context_obs::finish_both_ctx(ctx, is_sub);
        if is_sub && used_assumption {
            return;
        }
        let defs_keep = Stored::new(defs);
        let src_keep = Stored::new(src.clone());
        let dst_keep = Stored::new(dst.clone());
        let can_shared = is_canonical_direct && obs.is_context_free() && depth <= 16;
        let can_rel_ctx = depth <= 16 && if is_canonical_direct { !obs.near_limit } else { obs.is_context_free() };
        if can_shared {
            if is_cmp_pair {
                let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, &src, &dst, hash_ty));
                let entry = memo_store::SharedCtxEntry {
                    _defs: defs_keep.clone(), src: src_keep.clone(), dst: dst_keep.clone(),
                    obs: obs.clone(), cond_depth: 0, depth, value,
                };
                push_bounded(&mut m.shared_named_ctx, (defs_ptr, mode_bits, nh), entry, 8192, 3072, 6, |&(d, _, _)| d == defs_ptr);
            }
            let entry = memo_store::SharedCtxEntry { _defs: defs_keep, src: src_keep, dst: dst_keep, obs, cond_depth: 0, depth, value };
            insert_bounded(&mut m.shared_ctx_free, ctx_key, entry, 16384, 12288, |&(d, _, _, _)| d == defs_ptr);
        } else if can_rel_ctx {
            if is_cmp_pair {
                let nh = *named_hash.get_or_insert_with(|| pair_hash(cur_epoch, &src, &dst, hash_ty));
                let entry = memo_store::RelCtxEntry {
                    _defs: defs_keep.clone(), src: src_keep.clone(), dst: dst_keep.clone(),
                    obs: obs.clone(), depth, value,
                };
                push_bounded(&mut m.rel_named_ctx, (defs_ptr, mode_bits, nh), entry, 8192, 3072, 6, |&(d, _, _)| d == defs_ptr);
            }
            let entry = memo_store::RelCtxEntry { _defs: defs_keep, src: src_keep, dst: dst_keep, obs, depth, value };
            insert_bounded(&mut m.rel_ctx_free, ctx_key, entry, 16384, 12288, |&(d, _, _, _)| d == defs_ptr);
        } else if !is_sub || value {
            insert_bounded(
                &mut m.rel_map,
                key,
                memo_store::RelEntry {
                    _defs: defs_keep,
                    _src: src_keep,
                    _dst: dst_keep,
                    obs,
                    value,
                },
                16384,
                12288,
                |&(d, _, _, _)| d == defs_ptr,
            );
        }
    });
    value
}

pub fn reuseRelationImpl<R, D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    defs: D,
    flags: i64,
    src: T,
    dst: T,
    is_cmp_pair: bool,
    resolve: R,
    hash_ty: impl Fn(&T) -> i64,
    eq_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn(R, D, i64, T, T) -> bool,
) -> bool {
    if !cache_enabled() {
        return compute(resolve, defs, flags, src, dst);
    }
    let defs_c = defs.clone();
    let src_c = src.clone();
    let dst_c = dst.clone();
    check_relation_core(false, defs, flags, src, dst, is_cmp_pair, &hash_ty, &eq_ty, move || {
        compute(resolve, defs_c, flags, src_c, dst_c)
    })
}

pub fn reuseSubRelationImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    defs: D,
    flags: i64,
    src: T,
    dst: T,
    is_cmp_pair: bool,
    hash_ty: impl Fn(&T) -> i64,
    eq_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn() -> bool,
) -> bool {
    if !cache_enabled() {
        return compute();
    }
    check_relation_core(true, defs, flags, src, dst, is_cmp_pair, &hash_ty, &eq_ty, compute)
}

fn check_scoped_core<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    is_sub: bool,
    defs: D,
    flags: i64,
    path: Vec<String>,
    src: T,
    dst: T,
    is_cmp_pair: bool,
    hash_ty: &impl Fn(&T) -> i64,
    eq_ty: &impl Fn(&T, &T) -> bool,
    eval: impl FnOnce(Vec<String>) -> bool,
) -> bool {
    let defs_ptr = deref_addr(&defs);
    let src_ptr = deref_addr(&src);
    let dst_ptr = deref_addr(&dst);
    let f_u = flags as usize;
    let cond_depth = f_u / 2048;
    let rem = f_u % 2048;
    let mode_bits = rem & !255;
    let depth = rem & 255;
    let shared_key = (defs_ptr, mode_bits, src_ptr, dst_ptr);
    let cur_epoch = memo_store::cur_epoch();
    let mut pair_hash_opt: Option<u64> = None;
    let mut path_hash_opt: Option<u64> = None;

    let found = memo_store::with_lookup_and_ctx(
        cur_epoch,
        |m, ctx| {
            if cond_depth <= 16 && depth <= 16 {
                if !m.shared_ctx_free.is_empty() {
                    if let Some(entry) = m.shared_ctx_free.get(&shared_key) {
                        if disjoint_path(&path, &entry.obs) {
                            let delta = cond_depth
                                .saturating_sub(entry.cond_depth)
                                .max(depth.saturating_sub(entry.depth));
                            if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                                context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                                return Some((entry.value, true));
                            }
                        }
                    }
                }
                if is_cmp_pair && !m.shared_named_ctx.is_empty() {
                    let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, &src, &dst, hash_ty));
                    if let Some(bucket) = m.shared_named_ctx.get(&(defs_ptr, mode_bits, nh)) {
                        for entry in bucket.iter().rev() {
                            let delta = cond_depth
                                .saturating_sub(entry.cond_depth)
                                .max(depth.saturating_sub(entry.depth));
                            let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) else {
                                continue;
                            };
                            if disjoint_path(&path, &entry.obs)
                                && entry.src.matches(&src, eq_ty)
                                && entry.dst.matches(&dst, eq_ty)
                            {
                                context_obs::propagate_shifted_ctx(ctx, &entry.obs, shift);
                                return Some((entry.value, true));
                            }
                        }
                    }
                }
            }
            if !m.scoped_map.is_empty() {
                let ph = *path_hash_opt.get_or_insert_with(|| hash_str_slice(&path));
                let pair_h = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, &src, &dst, hash_ty));
                if let Some(bucket) = m.scoped_map.get(&(defs_ptr, f_u, ph, pair_h)) {
                    for entry in bucket.iter().rev() {
                        if entry.path == path
                            && entry.src.matches(&src, eq_ty)
                            && entry.dst.matches(&dst, eq_ty)
                        {
                            if !is_sub || entry.value {
                                context_obs::propagate_shifted_ctx(ctx, &entry.obs, 0);
                                return Some((entry.value, false));
                            }
                            break;
                        }
                    }
                }
            }
            None
        },
        context_obs::push_both_ctx,
    );
    if let Some((value, from_ctx)) = found {
        memo_stats::inc(&memo_stats::SREL_HIT);
        if from_ctx && verify::should_verify() {
            verify::record();
            let bframe = context_obs::BothFrame::push(is_sub);
            let actual = verify::with_verifying(|| eval(path));
            let _ = bframe.finish();
            assert_eq!(value, actual, "Inconsistent scoped relation context-free reuse");
        }
        return value;
    }
    let mut bframe = context_obs::BothFrame::arm(is_sub);
    memo_stats::inc(&memo_stats::SREL_MISS);

    let (path_keep, eval_path) = if is_sub { (path, Vec::new()) } else { (path.clone(), path) };
    let value = eval(eval_path);
    bframe.disarm();
    memo_store::with_mut_and_ctx(cur_epoch, |m, ctx| {
        let (obs, used_assumption) = context_obs::finish_both_ctx(ctx, is_sub);
        if is_sub && used_assumption {
            return;
        }
        let defs_keep = Stored::new(defs);
        let src_keep = Stored::new(src.clone());
        let dst_keep = Stored::new(dst.clone());
        let can_ctx = obs.is_context_free() && cond_depth <= 16 && depth <= 16;
        if can_ctx {
            if is_cmp_pair {
                let nh = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, &src, &dst, hash_ty));
                push_bounded(
                    &mut m.shared_named_ctx,
                    (defs_ptr, mode_bits, nh),
                    memo_store::SharedCtxEntry {
                        _defs: defs_keep.clone(),
                        src: src_keep.clone(),
                        dst: dst_keep.clone(),
                        obs: obs.clone(),
                        cond_depth,
                        depth,
                        value,
                    },
                    8192,
                    3072,
                    6,
                    |&(d, _, _)| d == defs_ptr,
                );
            }
            insert_bounded(
                &mut m.shared_ctx_free,
                shared_key,
                memo_store::SharedCtxEntry {
                    _defs: defs_keep,
                    src: src_keep,
                    dst: dst_keep,
                    obs,
                    cond_depth,
                    depth,
                    value,
                },
                16384,
                12288,
                |&(d, _, _, _)| d == defs_ptr,
            );
        } else if !is_sub || value {
            let ph = *path_hash_opt.get_or_insert_with(|| hash_str_slice(&path_keep));
            let pair_h = *pair_hash_opt.get_or_insert_with(|| pair_hash(cur_epoch, &src, &dst, hash_ty));
            push_bounded(
                &mut m.scoped_map,
                (defs_ptr, f_u, ph, pair_h),
                memo_store::ScopedEntry {
                    _defs: defs_keep,
                    src: src_keep,
                    dst: dst_keep,
                    path: path_keep,
                    obs,
                    value,
                },
                8192,
                6144,
                6,
                |&(d, _, _, _)| d == defs_ptr,
            );
        }
    });
    value
}

pub fn reuseScopedRelationImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    defs: D,
    flags: i64,
    path: Vec<String>,
    src: T,
    dst: T,
    is_cmp_pair: bool,
    hash_ty: impl Fn(&T) -> i64,
    eq_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn(D, i64, Vec<String>, T, T) -> bool,
) -> bool {
    if !cache_enabled() {
        return compute(defs, flags, path, src, dst);
    }
    let defs_c = defs.clone();
    let src_c = src.clone();
    let dst_c = dst.clone();
    check_scoped_core(false, defs, flags, path, src, dst, is_cmp_pair, &hash_ty, &eq_ty, move |p| {
        compute(defs_c, flags, p, src_c, dst_c)
    })
}

pub fn reuseSubScopedRelationImpl<D: Deref + Clone + 'static, T: Deref + Clone + 'static>(
    defs: D,
    flags: i64,
    path: Vec<String>,
    src: T,
    dst: T,
    is_cmp_pair: bool,
    hash_ty: impl Fn(&T) -> i64,
    eq_ty: impl Fn(&T, &T) -> bool,
    compute: impl Fn() -> bool,
) -> bool {
    if !cache_enabled() {
        return compute();
    }
    check_scoped_core(true, defs, flags, path, src, dst, is_cmp_pair, &hash_ty, &eq_ty, move |_| {
        compute()
    })
}
