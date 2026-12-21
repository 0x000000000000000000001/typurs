use purust_core::{Func1, Func2, Func3, Func4, Func5, PursString, Value};
use std::hash::{Hash, Hasher};

#[derive(Default)]
struct FxHasher(u64);

impl std::hash::Hasher for FxHasher {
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

type FastMap<K, V> =
    std::collections::HashMap<K, V, std::hash::BuildHasherDefault<FxHasher>>;

trait FieldBool {
    fn as_bool(&self) -> bool;
}

impl FieldBool for bool {
    #[inline(always)]
    fn as_bool(&self) -> bool {
        *self
    }
}

impl FieldBool for Option<Value> {
    #[inline(always)]
    fn as_bool(&self) -> bool {
        self.as_ref().unwrap().unwrap_bool()
    }
}

fn hash_comparison_type(ty: &Purs_Typurs_Syntax::Type, depth: u8, h: &mut FxHasher) {
    use Purs_Typurs_Syntax::Type as T;
    match ty {
        T::TInfer => 0u8.hash(h),
        T::TAny => 1u8.hash(h),
        T::TUnknown => 2u8.hash(h),
        T::TNonNullUnknown => 3u8.hash(h),
        T::TNever => 4u8.hash(h),
        T::TVoid => 5u8.hash(h),
        T::TString => 6u8.hash(h),
        T::TNonPrimitive => 7u8.hash(h),
        T::TSymbol => 8u8.hash(h),
        T::TNumber => 9u8.hash(h),
        T::TBigInt => 10u8.hash(h),
        T::TBoolean => 11u8.hash(h),
        T::TNull => 12u8.hash(h),
        T::TUndefined => 13u8.hash(h),
        T::TTupleOverflow => 14u8.hash(h),
        T::TNamed(at, name, args) => {
            16u8.hash(h);
            (*at == -2).hash(h);
            name.hash(h);
            let len = args.array_len();
            len.hash(h);
            if depth < 3 && len > 0 {
                if let Some(slice) = args.boxed_array_slice_now() {
                    for arg in slice.iter().take(4) {
                        if let Some(r) = purust_core::Record_at_ty::borrow_from_value(arg) {
                            hash_comparison_type(r.ty.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                        } else {
                            let tv = arg.get_ty();
                            hash_comparison_type(tv.unwrap_class::<T>(), depth + 1, h);
                        }
                    }
                }
            }
        }
        T::TLiteral(raw, inner) => {
            17u8.hash(h);
            raw.hash(h);
            if depth < 3 {
                hash_comparison_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TArray(inner) => {
            18u8.hash(h);
            if depth < 3 {
                hash_comparison_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TReadonlyArray(inner) => {
            19u8.hash(h);
            if depth < 3 {
                hash_comparison_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TTuple(_, elems) => {
            20u8.hash(h);
            let len = elems.array_len();
            len.hash(h);
            if depth < 3 && len > 0 {
                if let Some(slice) = elems.boxed_array_slice_now() {
                    for el in slice.iter().take(4) {
                        hash_comparison_type(el.unwrap_class::<T>(), depth + 1, h);
                    }
                }
            }
        }
        T::TSlot(_, label, opt, rest, inner) => {
            21u8.hash(h);
            label.hash(h);
            opt.hash(h);
            rest.hash(h);
            if depth < 3 {
                hash_comparison_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TUnion(elems) => {
            22u8.hash(h);
            let len = elems.array_len();
            len.hash(h);
            if depth < 2 && len > 0 {
                if let Some(slice) = elems.boxed_array_slice_now() {
                    hash_comparison_type(slice[0].unwrap_class::<T>(), depth + 1, h);
                    if len > 1 {
                        hash_comparison_type(slice[len - 1].unwrap_class::<T>(), depth + 1, h);
                    }
                }
            }
        }
        T::TIntersection(elems) => {
            23u8.hash(h);
            let len = elems.array_len();
            len.hash(h);
            if depth < 2 && len > 0 {
                if let Some(slice) = elems.boxed_array_slice_now() {
                    hash_comparison_type(slice[0].unwrap_class::<T>(), depth + 1, h);
                    if len > 1 {
                        hash_comparison_type(slice[len - 1].unwrap_class::<T>(), depth + 1, h);
                    }
                }
            }
        }
        T::TKeyOf(inner) => {
            24u8.hash(h);
            if depth < 3 {
                hash_comparison_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TIndexed(_, obj, key) => {
            25u8.hash(h);
            if depth < 3 {
                hash_comparison_type(obj.as_ref(), depth + 1, h);
                hash_comparison_type(key.as_ref(), depth + 1, h);
            }
        }
        T::TInference(at, name, inner) => {
            26u8.hash(h);
            at.hash(h);
            name.hash(h);
            if depth < 3 {
                hash_comparison_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TUnique(at, name) => {
            27u8.hash(h);
            at.hash(h);
            name.hash(h);
        }
        T::TEnumMember(a, k, _, _) => {
            28u8.hash(h);
            a.hash(h);
            k.hash(h);
        }
        T::TObject(fields) => {
            30u8.hash(h);
            let len = fields.array_len();
            len.hash(h);
            if len > 0 && len <= 16 && depth < 3 {
                if let Some(slice) = fields.boxed_array_slice_now() {
                    for f in slice.iter().take(4) {
                        if let Some(r) = purust_core::Record_at_kind_name_numeric_optional_ty::borrow_from_value(f) {
                            r.name.as_ref().unwrap().unwrap_string_ref().hash(h);
                            r.optional.as_bool().hash(h);
                            hash_comparison_type(r.ty.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                        } else {
                            f.get_name().unwrap_string_ref().hash(h);
                            f.get_optional().unwrap_bool().hash(h);
                            let tv = f.get_ty();
                            hash_comparison_type(tv.unwrap_class::<T>(), depth + 1, h);
                        }
                    }
                }
            } else if len > 16 {
                (ty as *const T as usize).hash(h);
            }
        }
        _ => {
            // sameComparison only matches remaining variants by pointer identity (sameTypeRef).
            29u8.hash(h);
            (ty as *const T as usize).hash(h);
        }
    }
}

fn comparison_type_key(matching: bool, ty: &Purs_Typurs_Syntax::Type) -> u64 {
    let mut h = FxHasher::default();
    matching.hash(&mut h);
    hash_comparison_type(ty, 0, &mut h);
    h.finish()
}

fn hash_str_array(arr: &Value) -> u64 {
    if matches!(arr, Value::EmptyArray) {
        return 0;
    }
    if let Value::Array(v) = arr {
        if v.is_empty() {
            return 0;
        }
        let mut h = FxHasher::default();
        v.len().hash(&mut h);
        for item in v.iter() {
            item.unwrap_string_ref().hash(&mut h);
        }
        h.finish()
    } else {
        let len = arr.array_len();
        if len == 0 {
            return 0;
        }
        let mut h = FxHasher::default();
        len.hash(&mut h);
        for i in 0..len {
            if let Some(item) = arr.array_get_opt(i as i64) {
                item.unwrap_string_ref().hash(&mut h);
            }
        }
        h.finish()
    }
}

fn eq_str_array(a: &Value, b: &Value) -> bool {
    if matches!((a, b), (Value::EmptyArray, Value::EmptyArray)) {
        return true;
    }
    if let (Value::Array(va), Value::Array(vb)) = (a, b) {
        if (&**va as *const Vec<Value>) == (&**vb as *const Vec<Value>) {
            return true;
        }
        if va.is_empty() && vb.is_empty() {
            return true;
        }
        va.len() == vb.len()
            && va
                .iter()
                .zip(vb.iter())
                .all(|(x, y)| x.unwrap_string_ref() == y.unwrap_string_ref())
    } else {
        let la = a.array_len();
        if la != b.array_len() {
            return false;
        }
        if la == 0 {
            return true;
        }
        for i in 0..la {
            match (a.array_get_opt(i as i64), b.array_get_opt(i as i64)) {
                (Some(x), Some(y)) if x.unwrap_string_ref() == y.unwrap_string_ref() => {}
                _ => return false,
            }
        }
        true
    }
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
            let pct = if tot > 0 { 100.0 * h as f64 / tot as f64 } else { 0.0 };
            eprintln!("[memo] {:12} hit={:7} miss={:7} ({:5.1}%)", name, h, m, pct);
        }
    }
}

fn hash_step_type(ty: &Purs_Typurs_Syntax::Type, depth: u8, h: &mut FxHasher) {
    use Purs_Typurs_Syntax::Type as T;
    match ty {
        T::TInfer => 0u8.hash(h),
        T::TAny => 1u8.hash(h),
        T::TUnknown => 2u8.hash(h),
        T::TNonNullUnknown => 3u8.hash(h),
        T::TNever => 4u8.hash(h),
        T::TVoid => 5u8.hash(h),
        T::TString => 6u8.hash(h),
        T::TNonPrimitive => 7u8.hash(h),
        T::TSymbol => 8u8.hash(h),
        T::TNumber => 9u8.hash(h),
        T::TBigInt => 10u8.hash(h),
        T::TBoolean => 11u8.hash(h),
        T::TNull => 12u8.hash(h),
        T::TUndefined => 13u8.hash(h),
        T::TTupleOverflow => 14u8.hash(h),
        T::TNamed(at, name, args) => {
            16u8.hash(h);
            (*at == -2).hash(h);
            name.hash(h);
            let len = args.array_len();
            len.hash(h);
            if depth < 3 && len > 0 {
                if let Some(slice) = args.boxed_array_slice_now() {
                    for arg in slice.iter().take(4) {
                        if let Some(r) = purust_core::Record_at_ty::borrow_from_value(arg) {
                            hash_step_type(r.ty.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                        } else {
                            let tv = arg.get_ty();
                            hash_step_type(tv.unwrap_class::<T>(), depth + 1, h);
                        }
                    }
                }
            }
        }
        T::TLiteral(raw, inner) => {
            17u8.hash(h);
            raw.hash(h);
            if depth < 3 {
                hash_step_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TArray(inner) => {
            18u8.hash(h);
            if depth < 3 {
                hash_step_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TReadonlyArray(inner) => {
            19u8.hash(h);
            if depth < 3 {
                hash_step_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TTuple(info, elems) => {
            20u8.hash(h);
            if let Some(r) = purust_core::Record_at_readonly_starts::borrow_from_value(info) {
                r.readonly.as_bool().hash(h);
            } else {
                info.get_readonly().unwrap_bool().hash(h);
            }
            let len = elems.array_len();
            len.hash(h);
            if depth < 3 && len > 0 {
                if let Some(slice) = elems.boxed_array_slice_now() {
                    for el in slice.iter().take(4) {
                        hash_step_type(el.unwrap_class::<T>(), depth + 1, h);
                    }
                }
            }
        }
        T::TSlot(_, label, opt, rest, inner) => {
            21u8.hash(h);
            label.hash(h);
            opt.hash(h);
            rest.hash(h);
            if depth < 3 {
                hash_step_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TUnion(elems) => {
            22u8.hash(h);
            let len = elems.array_len();
            len.hash(h);
            if depth < 2 && len > 0 {
                if let Some(slice) = elems.boxed_array_slice_now() {
                    hash_step_type(slice[0].unwrap_class::<T>(), depth + 1, h);
                    if len > 1 {
                        hash_step_type(slice[len - 1].unwrap_class::<T>(), depth + 1, h);
                    }
                }
            }
        }
        T::TIntersection(elems) => {
            23u8.hash(h);
            let len = elems.array_len();
            len.hash(h);
            if depth < 2 && len > 0 {
                if let Some(slice) = elems.boxed_array_slice_now() {
                    hash_step_type(slice[0].unwrap_class::<T>(), depth + 1, h);
                    if len > 1 {
                        hash_step_type(slice[len - 1].unwrap_class::<T>(), depth + 1, h);
                    }
                }
            }
        }
        T::TKeyOf(inner) => {
            24u8.hash(h);
            if depth < 3 {
                hash_step_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TIndexed(_, obj, key) => {
            25u8.hash(h);
            if depth < 3 {
                hash_step_type(obj.as_ref(), depth + 1, h);
                hash_step_type(key.as_ref(), depth + 1, h);
            }
        }
        T::TInference(at, name, inner) => {
            26u8.hash(h);
            at.hash(h);
            name.hash(h);
            if depth < 3 {
                hash_step_type(inner.as_ref(), depth + 1, h);
            }
        }
        T::TUnique(at, name) => {
            27u8.hash(h);
            at.hash(h);
            name.hash(h);
        }
        T::TConditional(binder, probe, bound, yes, no) => {
            28u8.hash(h);
            binder.hash(h);
            if depth < 3 {
                hash_step_type(probe.as_ref(), depth + 1, h);
                hash_step_type(bound.as_ref(), depth + 1, h);
                hash_step_type(yes.as_ref(), depth + 1, h);
                hash_step_type(no.as_ref(), depth + 1, h);
            }
        }
        T::TMapped(m) => {
            29u8.hash(h);
            if let Some(r) = purust_core::Record_at_keys_name_optional_readonly_rename_renameAt_value::borrow_from_value(m) {
                r.name.as_ref().unwrap().unwrap_string_ref().hash(h);
                r.optional.as_ref().unwrap().unwrap_string_ref().hash(h);
                r.readonly.as_ref().unwrap().unwrap_string_ref().hash(h);
                if depth < 3 {
                    hash_step_type(r.keys.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                    hash_step_type(r.rename.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                    hash_step_type(r.value.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                }
            } else {
                m.get_name().unwrap_string_ref().hash(h);
                m.get_optional().unwrap_string_ref().hash(h);
                m.get_readonly().unwrap_string_ref().hash(h);
                if depth < 3 {
                    let ks = m.get_keys();
                    let rn = m.get_rename();
                    let vl = m.get_value();
                    hash_step_type(ks.unwrap_class::<T>(), depth + 1, h);
                    hash_step_type(rn.unwrap_class::<T>(), depth + 1, h);
                    hash_step_type(vl.unwrap_class::<T>(), depth + 1, h);
                }
            }
        }
        T::TInstantiation(target, args) => {
            30u8.hash(h);
            let len = args.array_len();
            len.hash(h);
            if depth < 3 {
                hash_step_type(target.as_ref(), depth + 1, h);
                if let Some(slice) = args.boxed_array_slice_now() {
                    for arg in slice.iter().take(4) {
                        if let Some(r) = purust_core::Record_at_ty::borrow_from_value(arg) {
                            hash_step_type(r.ty.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                        } else {
                            let tv = arg.get_ty();
                            hash_step_type(tv.unwrap_class::<T>(), depth + 1, h);
                        }
                    }
                }
            }
        }
        T::TObject(fields) => {
            32u8.hash(h);
            let len = fields.array_len();
            len.hash(h);
            if len > 0 {
                if let Some(slice) = fields.boxed_array_slice_now() {
                    if len <= 32 {
                        if depth < 3 {
                            for f in slice.iter().take(4) {
                                if let Some(r) = purust_core::Record_at_kind_name_numeric_optional_ty::borrow_from_value(f) {
                                    r.name.as_ref().unwrap().unwrap_string_ref().hash(h);
                                    r.optional.as_bool().hash(h);
                                    hash_step_type(r.ty.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                                } else {
                                    f.get_name().unwrap_string_ref().hash(h);
                                    f.get_optional().unwrap_bool().hash(h);
                                    let tv = f.get_ty();
                                    hash_step_type(tv.unwrap_class::<T>(), depth + 1, h);
                                }
                            }
                        }
                    } else {
                        (slice.as_ptr() as usize).hash(h);
                    }
                }
            }
        }
        T::TFunction(tparams, params, ret) => {
            33u8.hash(h);
            let tlen = tparams.array_len();
            let plen = params.array_len();
            if tlen == 0 && plen <= 8 {
                plen.hash(h);
                if depth < 3 {
                    if let Some(slice) = params.boxed_array_slice_now() {
                        for p in slice.iter().take(4) {
                            if let Some(r) = purust_core::Record_name_optional_pattern_rest_ty::borrow_from_value(p) {
                                r.optional.as_bool().hash(h);
                                r.rest.as_bool().hash(h);
                                hash_step_type(r.ty.as_ref().unwrap().unwrap_class::<T>(), depth + 1, h);
                            } else {
                                p.get_optional().unwrap_bool().hash(h);
                                p.get_rest().unwrap_bool().hash(h);
                                let tv = p.get_ty();
                                hash_step_type(tv.unwrap_class::<T>(), depth + 1, h);
                            }
                        }
                    }
                    hash_step_type(ret.as_ref(), depth + 1, h);
                }
            } else {
                (ty as *const T as usize).hash(h);
            }
        }
        T::TEnumMember(a, k, _, _) => {
            34u8.hash(h);
            a.hash(h);
            k.hash(h);
        }
        T::TQuery(at, name, parts) => {
            35u8.hash(h);
            at.hash(h);
            name.hash(h);
            hash_str_array(parts).hash(h);
        }
        _ => {
            31u8.hash(h);
            (ty as *const T as usize).hash(h);
        }
    }
}

fn eq_type_args(a: &Value, b: &Value, depth: u8) -> bool {
    use Purs_Typurs_Syntax::Type as T;
    let la = a.array_len();
    if la != b.array_len() {
        return false;
    }
    if la == 0 {
        return true;
    }
    match (a.boxed_array_slice_now(), b.boxed_array_slice_now()) {
        (Some(sa), Some(sb)) => {
            if std::ptr::eq(sa.as_ptr(), sb.as_ptr()) {
                return true;
            }
            sa.iter().zip(sb.iter()).all(|(p, q)| {
                if let (Some(rp), Some(rq)) = (
                    purust_core::Record_at_ty::borrow_from_value(p),
                    purust_core::Record_at_ty::borrow_from_value(q),
                ) {
                    eq_step_type(
                        rp.ty.as_ref().unwrap().unwrap_class::<T>(),
                        rq.ty.as_ref().unwrap().unwrap_class::<T>(),
                        depth,
                    )
                } else {
                    eq_step_type(
                        p.get_ty().unwrap_class::<T>(),
                        q.get_ty().unwrap_class::<T>(),
                        depth,
                    )
                }
            })
        }
        _ => false,
    }
}

fn eq_type_arr(a: &Value, b: &Value, depth: u8) -> bool {
    use Purs_Typurs_Syntax::Type as T;
    let la = a.array_len();
    if la != b.array_len() {
        return false;
    }
    if la == 0 {
        return true;
    }
    match (a.boxed_array_slice_now(), b.boxed_array_slice_now()) {
        (Some(sa), Some(sb)) => {
            if std::ptr::eq(sa.as_ptr(), sb.as_ptr()) {
                return true;
            }
            sa.iter()
                .zip(sb.iter())
                .all(|(p, q)| eq_step_type(p.unwrap_class::<T>(), q.unwrap_class::<T>(), depth))
        }
        _ => false,
    }
}

fn eq_field_kind(a: &Purs_Typurs_Syntax::FieldKind, b: &Purs_Typurs_Syntax::FieldKind, depth: u8) -> bool {
    use Purs_Typurs_Syntax::FieldKind as K;
    if std::ptr::eq(a, b) {
        return true;
    }
    match (a, b) {
        (K::NamedKey, K::NamedKey)
        | (K::ReadonlyKey, K::ReadonlyKey)
        | (K::MethodKey, K::MethodKey)
        | (K::CallKey, K::CallKey)
        | (K::ConstructKey, K::ConstructKey)
        | (K::ClassKey, K::ClassKey) => true,
        (K::ConstructorTypeKey(x), K::ConstructorTypeKey(y)) => x == y,
        (K::IndexKey(r1, t1), K::IndexKey(r2, t2))
        | (K::ComputedKey(r1, t1), K::ComputedKey(r2, t2)) => {
            r1 == r2 && eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1)
        }
        (K::ComputedMethod(t1), K::ComputedMethod(t2)) => {
            eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1)
        }
        _ => false,
    }
}

fn eq_step_type(a: &Purs_Typurs_Syntax::Type, b: &Purs_Typurs_Syntax::Type, depth: u8) -> bool {
    use Purs_Typurs_Syntax::Type as T;
    if std::ptr::eq(a, b) {
        return true;
    }
    if depth >= 12 {
        return false;
    }
    match (a, b) {
        (T::TInfer, T::TInfer)
        | (T::TAny, T::TAny)
        | (T::TUnknown, T::TUnknown)
        | (T::TNonNullUnknown, T::TNonNullUnknown)
        | (T::TNever, T::TNever)
        | (T::TVoid, T::TVoid)
        | (T::TString, T::TString)
        | (T::TNonPrimitive, T::TNonPrimitive)
        | (T::TSymbol, T::TSymbol)
        | (T::TNumber, T::TNumber)
        | (T::TBigInt, T::TBigInt)
        | (T::TBoolean, T::TBoolean)
        | (T::TNull, T::TNull)
        | (T::TUndefined, T::TUndefined)
        | (T::TTupleOverflow, T::TTupleOverflow) => true,
        (T::TNamed(a1, n1, xs), T::TNamed(a2, n2, ys)) => {
            (*a1 == -2) == (*a2 == -2) && n1 == n2 && eq_type_args(xs, ys, depth + 1)
        }
        (T::TLiteral(r1, t1), T::TLiteral(r2, t2)) => {
            r1 == r2 && eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1)
        }
        (T::TArray(t1), T::TArray(t2)) | (T::TReadonlyArray(t1), T::TReadonlyArray(t2)) => {
            eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1)
        }
        (T::TTuple(i1, xs), T::TTuple(i2, ys)) => {
            let ok = if let (Some(r1), Some(r2)) = (
                purust_core::Record_at_readonly_starts::borrow_from_value(i1),
                purust_core::Record_at_readonly_starts::borrow_from_value(i2),
            ) {
                r1.readonly.as_bool() == r2.readonly.as_bool()
                    && r1.starts.as_ref().unwrap().array_len() == 0
                    && r2.starts.as_ref().unwrap().array_len() == 0
            } else {
                i1.get_readonly().unwrap_bool() == i2.get_readonly().unwrap_bool()
                    && i1.get_starts().array_len() == 0
                    && i2.get_starts().array_len() == 0
            };
            ok && eq_type_arr(xs, ys, depth + 1)
        }
        (T::TSlot(_, l1, o1, r1, t1), T::TSlot(_, l2, o2, r2, t2)) => {
            l1 == l2
                && o1 == o2
                && r1 == r2
                && eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1)
        }
        (T::TUnion(xs), T::TUnion(ys)) | (T::TIntersection(xs), T::TIntersection(ys)) => {
            eq_type_arr(xs, ys, depth + 1)
        }
        (T::TKeyOf(t1), T::TKeyOf(t2)) => eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1),
        (T::TIndexed(_, o1, k1), T::TIndexed(_, o2, k2)) => {
            eq_step_type(o1.as_ref(), o2.as_ref(), depth + 1)
                && eq_step_type(k1.as_ref(), k2.as_ref(), depth + 1)
        }
        (T::TInference(a1, n1, t1), T::TInference(a2, n2, t2)) => {
            a1 == a2 && n1 == n2 && eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1)
        }
        (T::TUnique(a1, n1), T::TUnique(a2, n2)) => a1 == a2 && n1 == n2,
        (T::TConditional(b1, p1, c1, y1, n1), T::TConditional(b2, p2, c2, y2, n2)) => {
            b1 == b2
                && eq_step_type(p1.as_ref(), p2.as_ref(), depth + 1)
                && eq_step_type(c1.as_ref(), c2.as_ref(), depth + 1)
                && eq_step_type(y1.as_ref(), y2.as_ref(), depth + 1)
                && eq_step_type(n1.as_ref(), n2.as_ref(), depth + 1)
        }
        (T::TMapped(m1), T::TMapped(m2)) => {
            if let (Some(r1), Some(r2)) = (
                purust_core::Record_at_keys_name_optional_readonly_rename_renameAt_value::borrow_from_value(m1),
                purust_core::Record_at_keys_name_optional_readonly_rename_renameAt_value::borrow_from_value(m2),
            ) {
                r1.name.as_ref().unwrap().unwrap_string_ref() == r2.name.as_ref().unwrap().unwrap_string_ref()
                    && r1.optional.as_ref().unwrap().unwrap_string_ref() == r2.optional.as_ref().unwrap().unwrap_string_ref()
                    && r1.readonly.as_ref().unwrap().unwrap_string_ref() == r2.readonly.as_ref().unwrap().unwrap_string_ref()
                    && eq_step_type(
                        r1.keys.as_ref().unwrap().unwrap_class::<T>(),
                        r2.keys.as_ref().unwrap().unwrap_class::<T>(),
                        depth + 1,
                    )
                    && eq_step_type(
                        r1.rename.as_ref().unwrap().unwrap_class::<T>(),
                        r2.rename.as_ref().unwrap().unwrap_class::<T>(),
                        depth + 1,
                    )
                    && eq_step_type(
                        r1.value.as_ref().unwrap().unwrap_class::<T>(),
                        r2.value.as_ref().unwrap().unwrap_class::<T>(),
                        depth + 1,
                    )
            } else {
                m1.get_name().unwrap_string_ref() == m2.get_name().unwrap_string_ref()
                    && m1.get_optional().unwrap_string_ref() == m2.get_optional().unwrap_string_ref()
                    && m1.get_readonly().unwrap_string_ref() == m2.get_readonly().unwrap_string_ref()
                    && eq_step_type(
                        m1.get_keys().unwrap_class::<T>(),
                        m2.get_keys().unwrap_class::<T>(),
                        depth + 1,
                    )
                    && eq_step_type(
                        m1.get_rename().unwrap_class::<T>(),
                        m2.get_rename().unwrap_class::<T>(),
                        depth + 1,
                    )
                    && eq_step_type(
                        m1.get_value().unwrap_class::<T>(),
                        m2.get_value().unwrap_class::<T>(),
                        depth + 1,
                    )
            }
        }
        (T::TInstantiation(t1, xs), T::TInstantiation(t2, ys)) => {
            eq_step_type(t1.as_ref(), t2.as_ref(), depth + 1) && eq_type_args(xs, ys, depth + 1)
        }
        (T::TObject(f1), T::TObject(f2)) => {
            let l1 = f1.array_len();
            if l1 != f2.array_len() {
                return false;
            }
            if l1 == 0 {
                return true;
            }
            match (f1.boxed_array_slice_now(), f2.boxed_array_slice_now()) {
                (Some(s1), Some(s2)) => {
                    if std::ptr::eq(s1.as_ptr(), s2.as_ptr()) {
                        return true;
                    }
                    if l1 > 32 {
                        return false;
                    }
                    s1.iter().zip(s2.iter()).all(|(p, q)| {
                        if let (Some(rp), Some(rq)) = (
                            purust_core::Record_at_kind_name_numeric_optional_ty::borrow_from_value(p),
                            purust_core::Record_at_kind_name_numeric_optional_ty::borrow_from_value(q),
                        ) {
                            rp.optional.as_bool() == rq.optional.as_bool()
                                && rp.numeric.as_bool() == rq.numeric.as_bool()
                                && rp.name.as_ref().unwrap().unwrap_string_ref() == rq.name.as_ref().unwrap().unwrap_string_ref()
                                && eq_field_kind(
                                    rp.kind.as_ref().unwrap().unwrap_class::<Purs_Typurs_Syntax::FieldKind>(),
                                    rq.kind.as_ref().unwrap().unwrap_class::<Purs_Typurs_Syntax::FieldKind>(),
                                    depth + 1,
                                )
                                && eq_step_type(
                                    rp.ty.as_ref().unwrap().unwrap_class::<T>(),
                                    rq.ty.as_ref().unwrap().unwrap_class::<T>(),
                                    depth + 1,
                                )
                        } else {
                            p.get_optional().unwrap_bool() == q.get_optional().unwrap_bool()
                                && p.get_numeric().unwrap_bool() == q.get_numeric().unwrap_bool()
                                && p.get_name().unwrap_string_ref() == q.get_name().unwrap_string_ref()
                                && eq_field_kind(
                                    p.get_kind().unwrap_class::<Purs_Typurs_Syntax::FieldKind>(),
                                    q.get_kind().unwrap_class::<Purs_Typurs_Syntax::FieldKind>(),
                                    depth + 1,
                                )
                                && eq_step_type(
                                    p.get_ty().unwrap_class::<T>(),
                                    q.get_ty().unwrap_class::<T>(),
                                    depth + 1,
                                )
                        }
                    })
                }
                _ => false,
            }
        }
        (T::TFunction(tp1, ps1, r1), T::TFunction(tp2, ps2, r2)) => {
            if tp1.array_len() != 0 || tp2.array_len() != 0 {
                return false;
            }
            let pl1 = ps1.array_len();
            if pl1 != ps2.array_len() || pl1 > 8 {
                return false;
            }
            if !eq_step_type(r1.as_ref(), r2.as_ref(), depth + 1) {
                return false;
            }
            if pl1 == 0 {
                return true;
            }
            match (ps1.boxed_array_slice_now(), ps2.boxed_array_slice_now()) {
                (Some(s1), Some(s2)) => {
                    if std::ptr::eq(s1.as_ptr(), s2.as_ptr()) {
                        return true;
                    }
                    s1.iter().zip(s2.iter()).all(|(p, q)| {
                        if let (Some(rp), Some(rq)) = (
                            purust_core::Record_name_optional_pattern_rest_ty::borrow_from_value(p),
                            purust_core::Record_name_optional_pattern_rest_ty::borrow_from_value(q),
                        ) {
                            rp.optional.as_bool() == rq.optional.as_bool()
                                && rp.rest.as_bool() == rq.rest.as_bool()
                                && rp.name.as_ref().unwrap().unwrap_string_ref() == rq.name.as_ref().unwrap().unwrap_string_ref()
                                && matches!(
                                    rp.pattern.as_ref().unwrap().unwrap_class::<Purs_Data_Maybe::Maybe>(),
                                    Purs_Data_Maybe::Maybe::Nothing
                                )
                                && matches!(
                                    rq.pattern.as_ref().unwrap().unwrap_class::<Purs_Data_Maybe::Maybe>(),
                                    Purs_Data_Maybe::Maybe::Nothing
                                )
                                && eq_step_type(
                                    rp.ty.as_ref().unwrap().unwrap_class::<T>(),
                                    rq.ty.as_ref().unwrap().unwrap_class::<T>(),
                                    depth + 1,
                                )
                        } else {
                            p.get_optional().unwrap_bool() == q.get_optional().unwrap_bool()
                                && p.get_rest().unwrap_bool() == q.get_rest().unwrap_bool()
                                && p.get_name().unwrap_string_ref() == q.get_name().unwrap_string_ref()
                                && matches!(
                                    p.get_pattern().unwrap_class::<Purs_Data_Maybe::Maybe>(),
                                    Purs_Data_Maybe::Maybe::Nothing
                                )
                                && matches!(
                                    q.get_pattern().unwrap_class::<Purs_Data_Maybe::Maybe>(),
                                    Purs_Data_Maybe::Maybe::Nothing
                                )
                                && eq_step_type(
                                    p.get_ty().unwrap_class::<T>(),
                                    q.get_ty().unwrap_class::<T>(),
                                    depth + 1,
                                )
                        }
                    })
                }
                _ => false,
            }
        }
        (T::TEnumMember(a1, k1, _, _), T::TEnumMember(a2, k2, _, _)) => a1 == a2 && k1 == k2,
        (T::TQuery(a1, n1, p1), T::TQuery(a2, n2, p2)) => {
            a1 == a2 && n1 == n2 && eq_str_array(p1, p2)
        }
        _ => false,
    }
}

// Resolution is a pure function of two immutable roots. Holding strong handles
// inside a bounded per-thread cache guarantees both allocations keep their
// addresses and cannot be mutated in place while cached. Bumping the epoch
// invalidates every worker thread's cache cleanly at compilation boundaries.
mod resolutions {
    use super::{eq_step_type, hash_step_type, FastMap, FxHasher};
    use purust_core::Func2;
    use std::cell::RefCell;
    use std::hash::Hasher;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Resolve = fn(
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    ) -> std::rc::Rc<Purs_Typurs_Syntax::Type>;

    type Key = (usize, u64, usize);
    const MAX_BUCKETS: usize = 8192;
    const MAX_BUCKET_LEN: usize = 6;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        result: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    #[inline(always)]
    pub fn enabled() -> bool {
        *ENABLED.get_or_init(|| std::env::var("TYPURS_RESOLUTION_CACHE").as_deref() != Ok("0"))
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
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
        let mut h = FxHasher::default();
        hash_step_type(&*input, 0, &mut h);
        let key = (defs_ptr, h.finish(), resolve as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            let bucket = cache.map.get(&key)?;
            for entry in bucket.iter().rev() {
                if std::rc::Rc::ptr_eq(&entry.input, &input)
                    || eq_step_type(&*entry.input, &*input, 0)
                {
                    return Some(entry.result.clone());
                }
            }
            None
        });
        if let Some(value) = found {
            super::memo_stats::inc(&super::memo_stats::RES_HIT);
            return value;
        }
        super::memo_stats::inc(&super::memo_stats::RES_MISS);

        // Resolution can re-enter this function. Do not retain a borrow
        // across the call, or publish a partially resolved type.
        let defs_keep = defs.clone();
        let input_keep = input.clone();
        let result = resolve(defs, input);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                cache.map.retain(|&(d, _, _), _| d == defs_ptr);
                if cache.map.len() >= 6144 {
                    cache.map.clear();
                }
            }
            let bucket = cache.map.entry(key).or_default();
            if bucket.len() >= MAX_BUCKET_LEN {
                bucket.remove(0);
            }
            bucket.push(Entry {
                _defs: defs_keep,
                input: input_keep,
                result: result.clone(),
            });
        });
        result
    }
}

pub fn Typurs_Memo_sameTypeRef(
    a: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    b: std::rc::Rc<Purs_Typurs_Syntax::Type>,
) -> bool {
    std::rc::Rc::ptr_eq(&a, &b)
}

mod assumed {
    use std::cell::RefCell;

    thread_local! {
        static STACK: RefCell<Vec<bool>> = const { RefCell::new(Vec::new()) };
    }

    pub struct Frame {
        propagate: bool,
    }

    impl Frame {
        #[inline]
        pub fn push(propagate: bool) -> Self {
            STACK.with(|cell| cell.borrow_mut().push(false));
            Self { propagate }
        }

        #[inline]
        pub fn finish(self) -> bool {
            let propagate = self.propagate;
            std::mem::forget(self);
            STACK.with(|cell| {
                let mut stack = cell.borrow_mut();
                let used = stack.pop().unwrap_or(false);
                if used && propagate {
                    if let Some(parent) = stack.last_mut() {
                        *parent = true;
                    }
                }
                used
            })
        }
    }

    impl Drop for Frame {
        fn drop(&mut self) {
            STACK.with(|cell| {
                let mut stack = cell.borrow_mut();
                let used = stack.pop().unwrap_or(false);
                if used && self.propagate {
                    if let Some(parent) = stack.last_mut() {
                        *parent = true;
                    }
                }
            });
        }
    }

    #[inline]
    pub fn mark() {
        STACK.with(|cell| {
            if let Some(top) = cell.borrow_mut().last_mut() {
                *top = true;
            }
        });
    }

    pub fn clear() {
        STACK.with(|cell| cell.borrow_mut().clear());
    }
}

pub fn Typurs_Memo_markAssumed(flag: bool) -> bool {
    if flag {
        assumed::mark();
    }
    flag
}

fn empty_str_arr() -> Value {
    Value::EmptyArray
}

fn normalized_ci(input: &ComparisonInput) -> std::rc::Rc<ComparisonInput> {
    let ComparisonInput::ComparisonInput(m, _, _, ty) = input;
    std::rc::Rc::new(ComparisonInput::ComparisonInput(
        *m,
        0,
        empty_str_arr(),
        ty.clone(),
    ))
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

fn disjoint_path(path: &Value, obs: &context_obs::Obs) -> bool {
    if obs.touched.is_empty() {
        return true;
    }
    let bloom = obs.bloom;
    let check_one = |s: &str| -> bool {
        let h = hash_str_bytes(s);
        let bit = 1u64 << (h & 63);
        if (bloom & bit) == 0 {
            return false;
        }
        obs.touched.iter().any(|(th, t)| *th == h && t.as_str() == s)
    };
    if matches!(path, Value::EmptyArray) {
        return true;
    }
    if let Value::Array(v) = path {
        for item in v.iter() {
            if check_one(item.unwrap_string_ref()) {
                return false;
            }
        }
        true
    } else {
        let len = path.array_len();
        for i in 0..len {
            if let Some(item) = path.array_get_opt(i as i64) {
                if check_one(item.unwrap_string_ref()) {
                    return false;
                }
            }
        }
        true
    }
}

mod context_obs {
    use purust_core::PursString;
    use std::cell::RefCell;

    const MAX_TOUCHED: usize = 128;
    pub const MAX_DEPTH_SHIFT: u8 = 24;

    #[derive(Clone, Default)]
    pub struct Obs {
        pub hit_path: bool,
        pub near_limit: bool,
        pub depth_shift: u8,
        pub bloom: u64,
        pub touched: Vec<(u64, PursString)>,
    }

    impl Obs {
        #[inline]
        pub fn is_context_free(&self) -> bool {
            !self.hit_path && !self.near_limit
        }

        #[inline]
        fn push_hashed(&mut self, h: u64, name: &PursString) {
            if self.hit_path || self.near_limit {
                return;
            }
            let bit = 1u64 << (h & 63);
            if (self.bloom & bit) != 0 && self.touched.iter().any(|(th, t)| *th == h && t.as_str() == name.as_str()) {
                return;
            }
            if self.touched.len() >= MAX_TOUCHED {
                self.hit_path = true;
                self.bloom = 0;
                self.touched.clear();
                return;
            }
            self.bloom |= bit;
            self.touched.push((h, name.clone()));
        }

        #[inline]
        fn push_name(&mut self, name: &PursString) {
            if self.hit_path || self.near_limit {
                return;
            }
            self.push_hashed(super::hash_str_bytes(name.as_str()), name);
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
                self.bloom = 0;
                self.touched.clear();
                return;
            }
            if self.touched.is_empty() {
                self.bloom = other.bloom;
                self.touched.extend_from_slice(&other.touched);
                return;
            }
            for (h, name) in &other.touched {
                self.push_hashed(*h, name);
                if self.hit_path {
                    break;
                }
            }
        }
    }

    thread_local! {
        static STACK: RefCell<Vec<Obs>> = const { RefCell::new(Vec::new()) };
    }

    pub struct Frame {
        active: bool,
    }

    impl Frame {
        #[inline]
        pub fn push() -> Self {
            STACK.with(|cell| cell.borrow_mut().push(Obs::default()));
            Self { active: true }
        }

        #[inline]
        pub fn finish(mut self) -> Obs {
            self.active = false;
            STACK.with(|cell| {
                let mut stack = cell.borrow_mut();
                let obs = stack.pop().unwrap_or_default();
                if let Some(parent) = stack.last_mut() {
                    parent.merge_from(&obs);
                }
                obs
            })
        }
    }

    impl Drop for Frame {
        fn drop(&mut self) {
            if self.active {
                STACK.with(|cell| {
                    let mut stack = cell.borrow_mut();
                    if let Some(obs) = stack.pop() {
                        if let Some(parent) = stack.last_mut() {
                            parent.merge_from(&obs);
                        }
                    }
                });
            }
        }
    }

    #[inline]
    pub fn record_alias(name: &PursString, hit: bool) {
        STACK.with(|cell| {
            if let Some(top) = cell.borrow_mut().last_mut() {
                if hit {
                    top.hit_path = true;
                    top.touched.clear();
                } else {
                    top.push_name(name);
                }
            }
        });
    }

    #[inline]
    pub fn record_near_limit() {
        STACK.with(|cell| {
            if let Some(top) = cell.borrow_mut().last_mut() {
                top.near_limit = true;
                top.touched.clear();
            }
        });
    }

    #[inline]
    pub fn can_reuse_at(obs: &Obs, added_shift: usize) -> Option<u8> {
        if !obs.is_context_free() || added_shift > MAX_DEPTH_SHIFT as usize {
            return None;
        }
        let add = added_shift as u8;
        if obs.depth_shift.saturating_add(add) <= MAX_DEPTH_SHIFT {
            Some(add)
        } else {
            None
        }
    }

    #[inline]
    pub fn propagate_shifted(obs: &Obs, added_shift: u8) {
        if !obs.hit_path
            && !obs.near_limit
            && obs.depth_shift == 0
            && added_shift == 0
            && obs.touched.is_empty()
        {
            return;
        }
        STACK.with(|cell| {
            if let Some(top) = cell.borrow_mut().last_mut() {
                top.merge_from_shifted(obs, added_shift);
            }
        });
    }

    #[inline]
    pub fn propagate(obs: &Obs) {
        propagate_shifted(obs, 0);
    }

    pub fn clear() {
        STACK.with(|cell| cell.borrow_mut().clear());
    }
}

pub fn Typurs_Memo_markAliasCheck(name: PursString, hit: bool) -> bool {
    context_obs::record_alias(&name, hit);
    hit
}

pub fn Typurs_Memo_markNearLimit(flag: bool) -> bool {
    if flag {
        context_obs::record_near_limit();
    }
    flag
}

mod type_flags {
    use super::FastMap;
    use purust_core::Func1;
    use std::cell::RefCell;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, usize);
    const MAX_ENTRIES: usize = 16384;

    struct Entry {
        _input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        value: bool,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Entry>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
        });
    }

    pub fn check(
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        compute: Func1<std::rc::Rc<Purs_Typurs_Syntax::Type>, bool>,
    ) -> bool {
        let Func1::Static(pred_fn) = compute else {
            return compute.invoke(input);
        };
        let input_ptr = (&*input) as *const Purs_Typurs_Syntax::Type as usize;
        let key = (input_ptr, pred_fn as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            cache.map.get(&key).map(|entry| entry.value)
        });
        if let Some(value) = found {
            return value;
        }

        let input_keep = input.clone();
        let value = pred_fn(input);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_ENTRIES {
                cache.map.clear();
            }
            cache.map.insert(
                key,
                Entry {
                    _input: input_keep,
                    value,
                },
            );
        });
        value
    }
}

pub fn Typurs_Memo_reuseTypeFlag(
    input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    compute: Func1<std::rc::Rc<Purs_Typurs_Syntax::Type>, bool>,
) -> bool {
    if resolutions::enabled() {
        type_flags::check(input, compute)
    } else {
        compute.invoke(input)
    }
}

mod type_values {
    use super::FastMap;
    use purust_core::{Func1, Value};
    use std::cell::RefCell;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, usize);
    const MAX_ENTRIES: usize = 4096;

    struct Entry {
        _input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        value: Value,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Entry>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
        });
    }

    pub fn get(
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        compute: Func1<std::rc::Rc<Purs_Typurs_Syntax::Type>, Value>,
    ) -> Value {
        let Func1::Static(build_fn) = compute else {
            return compute.invoke(input);
        };
        let input_ptr = (&*input) as *const Purs_Typurs_Syntax::Type as usize;
        let key = (input_ptr, build_fn as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            cache.map.get(&key).map(|entry| entry.value.clone())
        });
        if let Some(value) = found {
            return value;
        }

        let input_keep = input.clone();
        let value = build_fn(input);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_ENTRIES {
                cache.map.clear();
            }
            cache.map.insert(
                key,
                Entry {
                    _input: input_keep,
                    value: value.clone(),
                },
            );
        });
        value
    }
}

pub fn Typurs_Memo_reuseTypeValue(
    input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    compute: Func1<std::rc::Rc<Purs_Typurs_Syntax::Type>, Value>,
) -> Value {
    if resolutions::enabled() {
        type_values::get(input, compute)
    } else {
        compute.invoke(input)
    }
}

mod scoped_type_memo {
    use super::FastMap;
    use purust_core::{Func1, Func2, Value};
    use std::cell::RefCell;

    const MAX_ENTRIES: usize = 16384;

    struct Frame {
        map: FastMap<usize, (std::rc::Rc<Purs_Typurs_Syntax::Type>, Value)>,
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

    pub fn with_scope(body: Func1<(), Value>) -> Value {
        let frame = POOL.with(|p| p.borrow_mut().pop()).unwrap_or_else(|| Frame {
            map: FastMap::default(),
        });
        STACK.with(|cell| {
            cell.borrow_mut().push(frame);
        });
        let _guard = PopGuard;
        body.invoke(())
    }

    pub fn get(
        ctx: Value,
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        compute: Func2<Value, std::rc::Rc<Purs_Typurs_Syntax::Type>, Value>,
    ) -> Value {
        let input_ptr = (&*input) as *const Purs_Typurs_Syntax::Type as usize;
        let state = STACK.with(|cell| {
            let stack = cell.borrow();
            match stack.last() {
                None => None,
                Some(frame) => Some(frame.map.get(&input_ptr).map(|(_, v)| v.clone())),
            }
        });
        let Some(hit_opt) = state else {
            return compute.invoke(ctx, input);
        };
        if let Some(value) = hit_opt {
            return value;
        }
        let input_keep = input.clone();
        let value = compute.invoke(ctx, input);
        STACK.with(|cell| {
            let mut stack = cell.borrow_mut();
            if let Some(frame) = stack.last_mut() {
                if frame.map.len() < MAX_ENTRIES {
                    frame.map.insert(input_ptr, (input_keep, value.clone()));
                }
            }
        });
        value
    }
}

pub fn Typurs_Memo_withTypeMemo(body: Func1<(), Value>) -> Value {
    scoped_type_memo::with_scope(body)
}

pub fn Typurs_Memo_memoTypeInScope(
    ctx: Value,
    input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    compute: Func2<Value, std::rc::Rc<Purs_Typurs_Syntax::Type>, Value>,
) -> Value {
    scoped_type_memo::get(ctx, input, compute)
}

mod map_key_values {
    use super::FastMap;
    use purust_core::{Func2, PursString, Value};
    use std::cell::RefCell;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, PursString, usize);
    const MAX_ENTRIES: usize = 4096;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        value: Value,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Entry>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
        });
    }

    pub fn get(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        name: PursString,
        compute: Func2<std::rc::Rc<Purs_Data_Map_Internal::Map>, PursString, Value>,
    ) -> Value {
        let Func2::Static(build_fn) = compute else {
            return compute.invoke(defs, name);
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let key = (defs_ptr, name.clone(), build_fn as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            cache.map.get(&key).map(|entry| entry.value.clone())
        });
        if let Some(value) = found {
            return value;
        }

        let defs_keep = defs.clone();
        let value = build_fn(defs, name);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_ENTRIES && !cache.map.contains_key(&key) {
                cache.map.retain(|(d, _, _), _| *d == defs_ptr);
                if cache.map.len() >= 3072 {
                    cache.map.clear();
                }
            }
            cache.map.insert(
                key,
                Entry {
                    _defs: defs_keep,
                    value: value.clone(),
                },
            );
        });
        value
    }
}

pub fn Typurs_Memo_reuseMapKeyValue(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    name: PursString,
    compute: Func2<std::rc::Rc<Purs_Data_Map_Internal::Map>, PursString, Value>,
) -> Value {
    if resolutions::enabled() {
        map_key_values::get(defs, name, compute)
    } else {
        compute.invoke(defs, name)
    }
}

pub fn Typurs_Memo_clearResolutions() -> Value {
    Value::Func1(Func1::Static(|_| {
        resolutions::clear();
        member_resolutions::clear();
        steps::clear();
        expansions::clear();
        relations::clear();
        scoped_relations::clear();
        comparisons::clear();
        type_flags::clear();
        type_values::clear();
        map_key_values::clear();
        assumed::clear();
        context_obs::clear();
        Value::Unit
    }))
}

pub fn Typurs_Memo_reportVerified() -> Value {
    Value::Func1(Func1::Static(|_| {
        comparisons::report();
        memo_stats::report();
        Value::Unit
    }))
}

mod member_resolutions {
    use super::{eq_step_type, hash_step_type, resolutions, FastMap, FxHasher};
    use purust_core::{Func3, PursString};
    use std::cell::RefCell;
    use std::hash::{Hash, Hasher};
    use std::sync::atomic::{AtomicUsize, Ordering};

    type ResolveMember = fn(
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        PursString,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    ) -> std::rc::Rc<Purs_Typurs_Syntax::Type>;

    type Key = (usize, u64, usize);
    const MAX_BUCKETS: usize = 8192;
    const MAX_BUCKET_LEN: usize = 6;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        name: PursString,
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        result: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
        });
    }

    pub fn resolve(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        name: PursString,
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        compute: Func3<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            PursString,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
        >,
    ) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
        let resolve_fn: ResolveMember = match compute {
            Func3::Static(f) if resolutions::enabled() => f,
            other => return other.invoke(defs, name, input),
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let mut h = FxHasher::default();
        name.hash(&mut h);
        hash_step_type(&*input, 0, &mut h);
        let key = (defs_ptr, h.finish(), resolve_fn as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            let bucket = cache.map.get(&key)?;
            for entry in bucket.iter().rev() {
                if entry.name == name
                    && (std::rc::Rc::ptr_eq(&entry.input, &input)
                        || eq_step_type(&*entry.input, &*input, 0))
                {
                    return Some(entry.result.clone());
                }
            }
            None
        });
        if let Some(value) = found {
            super::memo_stats::inc(&super::memo_stats::MRES_HIT);
            return value;
        }
        super::memo_stats::inc(&super::memo_stats::MRES_MISS);

        let defs_keep = defs.clone();
        let name_keep = name.clone();
        let input_keep = input.clone();
        let result = resolve_fn(defs, name, input);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                cache.map.retain(|&(d, _, _), _| d == defs_ptr);
                if cache.map.len() >= 6144 {
                    cache.map.clear();
                }
            }
            let bucket = cache.map.entry(key).or_default();
            if bucket.len() >= MAX_BUCKET_LEN {
                bucket.remove(0);
            }
            bucket.push(Entry {
                _defs: defs_keep,
                name: name_keep,
                input: input_keep,
                result: result.clone(),
            });
        });
        result
    }
}

pub fn Typurs_Memo_reuseMemberResolution(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    name: PursString,
    input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    compute: Func3<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        PursString,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >,
) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
    member_resolutions::resolve(defs, name, input, compute)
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
    use super::{context_obs, disjoint_path, eq_step_type, hash_step_type, normalized_ci, ComparisonInput, FastMap, FxHasher};
    use purust_core::{Func2, Func3};
    use std::cell::{Cell, RefCell};
    use std::hash::Hasher;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, u64, u64, usize, usize);
    const MAX_BUCKETS: usize = 8192;
    const MAX_BUCKET_LEN: usize = 8;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        subject: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        input: std::rc::Rc<ComparisonInput>,
        norm_input: std::rc::Rc<ComparisonInput>,
        obs: context_obs::Obs,
        value: bool,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    static VERIFY_ENV: std::sync::OnceLock<bool> = std::sync::OnceLock::new();

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
        static VERIFIED: Cell<usize> = const { Cell::new(0) };
        static VERIFYING: Cell<bool> = const { Cell::new(false) };
    }

    #[inline(always)]
    pub fn should_verify() -> bool {
        *VERIFY_ENV.get_or_init(|| std::env::var("TYPURS_VERIFY_COMPARISONS").as_deref() == Ok("1"))
            && !VERIFYING.with(|active| active.get())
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

    pub fn report() {
        let count = VERIFIED.with(|n| n.replace(0));
        if count > 0 {
            eprintln!("typurs: verified {count} cached comparisons");
        }
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
        });
        report();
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
        let ComparisonInput::ComparisonInput(q_m, q_d, q_path, q_ty) = &*input;
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let mut sh = FxHasher::default();
        hash_step_type(&*subject, 0, &mut sh);
        let subject_hash = sh.finish();
        let ty_hash = super::comparison_type_key(*q_m, &**q_ty);
        let key = (defs_ptr, subject_hash, ty_hash, *run as usize, *equal as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            let bucket = cache.map.get(&key)?;
            for entry in bucket.iter().rev() {
                let ComparisonInput::ComparisonInput(e_m, e_d, _, _) = &*entry.input;
                if *e_d == *q_d
                    && *e_m == *q_m
                    && (std::rc::Rc::ptr_eq(&entry.subject, &subject)
                        || eq_step_type(&*entry.subject, &*subject, 0))
                    && equal(entry.input.clone(), input.clone())
                {
                    context_obs::propagate(&entry.obs);
                    return Some(entry.value);
                }
            }
            if *q_d <= 16 {
                let mut q_norm: Option<std::rc::Rc<ComparisonInput>> = None;
                for entry in bucket.iter().rev() {
                    let ComparisonInput::ComparisonInput(e_m, e_d, _, e_ty) = &*entry.input;
                    let delta = if *q_d > *e_d { (*q_d - *e_d) as usize } else { 0 };
                    let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) else {
                        continue;
                    };
                    if *e_m != *q_m || !disjoint_path(q_path, &entry.obs) {
                        continue;
                    }
                    if !std::rc::Rc::ptr_eq(&entry.subject, &subject)
                        && !eq_step_type(&*entry.subject, &*subject, 0)
                    {
                        continue;
                    }
                    let same_ty = std::rc::Rc::ptr_eq(e_ty, q_ty) || {
                        let qn = q_norm.get_or_insert_with(|| normalized_ci(&input));
                        equal(entry.norm_input.clone(), qn.clone())
                    };
                    if same_ty {
                        context_obs::propagate_shifted(&entry.obs, shift);
                        return Some(entry.value);
                    }
                }
            }
            None
        });
        if let Some(value) = found {
            super::memo_stats::inc(&super::memo_stats::CMP_HIT);
            if should_verify() {
                record_verified();
                let vframe = context_obs::Frame::push();
                let actual = with_verifying(|| run(defs, subject, input));
                let _ = vframe.finish();
                assert_eq!(value, actual, "Inconsistent conditional comparison");
            }
            return value;
        }
        super::memo_stats::inc(&super::memo_stats::CMP_MISS);

        // Resolution can re-enter this function. Do not retain a borrow
        // or publish any result until the full comparison returns.
        let defs_keep = defs.clone();
        let subject_keep = subject.clone();
        let frame = context_obs::Frame::push();
        let value = run(defs, subject, input.clone());
        let obs = frame.finish();
        let norm_input = normalized_ci(&input);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                cache.map.retain(|&(d, _, _, _, _), _| d == defs_ptr);
                if cache.map.len() >= 6144 {
                    cache.map.clear();
                }
            }
            let bucket = cache.map.entry(key).or_default();
            if bucket.len() >= MAX_BUCKET_LEN {
                bucket.remove(0);
            }
            bucket.push(Entry {
                _defs: defs_keep,
                subject: subject_keep,
                input,
                norm_input,
                obs,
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
    use super::{context_obs, disjoint_path, normalized_ci, ComparisonInput, FastMap, FxHasher};
    use purust_core::{Func2, PursString};
    use std::cell::RefCell;
    use std::hash::{Hash, Hasher};
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, u64, usize, usize);
    const MAX_BUCKETS: usize = 8192;
    const MAX_BUCKET_LEN: usize = 8;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        input: std::rc::Rc<ComparisonInput>,
        norm_input: std::rc::Rc<ComparisonInput>,
        obs: context_obs::Obs,
        result: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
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
        let ComparisonInput::ComparisonInput(q_m, q_d, q_path, q_ty) = &*input;
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let mut h = FxHasher::default();
        tag.hash(&mut h);
        q_m.hash(&mut h);
        super::hash_comparison_type(&**q_ty, 0, &mut h);
        let key = (defs_ptr, h.finish(), *run as usize, *equal as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            let bucket = cache.map.get(&key)?;
            for entry in bucket.iter().rev() {
                let ComparisonInput::ComparisonInput(e_m, e_d, _, _) = &*entry.input;
                if *e_d == *q_d && *e_m == *q_m && equal(entry.input.clone(), input.clone()) {
                    context_obs::propagate(&entry.obs);
                    return Some(entry.result.clone());
                }
            }
            if *q_d <= 16 {
                let mut q_norm: Option<std::rc::Rc<ComparisonInput>> = None;
                for entry in bucket.iter().rev() {
                    let ComparisonInput::ComparisonInput(e_m, e_d, _, e_ty) = &*entry.input;
                    let delta = if *q_d > *e_d { (*q_d - *e_d) as usize } else { 0 };
                    let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) else {
                        continue;
                    };
                    if *e_m != *q_m || !disjoint_path(q_path, &entry.obs) {
                        continue;
                    }
                    let same_ty = std::rc::Rc::ptr_eq(e_ty, q_ty) || {
                        let qn = q_norm.get_or_insert_with(|| normalized_ci(&input));
                        equal(entry.norm_input.clone(), qn.clone())
                    };
                    if same_ty {
                        context_obs::propagate_shifted(&entry.obs, shift);
                        return Some(entry.result.clone());
                    }
                }
            }
            None
        });
        if let Some(result) = found {
            super::memo_stats::inc(&super::memo_stats::EXP_HIT);
            return result;
        }
        super::memo_stats::inc(&super::memo_stats::EXP_MISS);

        let defs_keep = defs.clone();
        let frame = context_obs::Frame::push();
        let result = run(defs, input.clone());
        let obs = frame.finish();
        let norm_input = normalized_ci(&input);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                cache.map.retain(|&(d, _, _, _), _| d == defs_ptr);
                if cache.map.len() >= 6144 {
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
                norm_input,
                obs,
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
    use super::{assumed, comparisons, context_obs, eq_step_type, hash_step_type, FastMap, FxHasher};
    use purust_core::{Func1, Func2, Func5};
    use std::cell::RefCell;
    use std::hash::{Hash, Hasher};
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Resolver = Func2<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >;

    type Key = (usize, usize, usize, usize, usize);
    type NamedKey = (usize, usize, u64, usize);
    const MAX_ENTRIES: usize = 16384;
    const MAX_NAMED_BUCKETS: usize = 8192;
    const MAX_NAMED_BUCKET_LEN: usize = 6;

    #[inline]
    fn is_compound(ty: &Purs_Typurs_Syntax::Type) -> bool {
        use Purs_Typurs_Syntax::Type as T;
        matches!(
            ty,
            T::TNamed(..)
                | T::TObject(..)
                | T::TUnion(..)
                | T::TIntersection(..)
                | T::TFunction(..)
                | T::TArray(..)
                | T::TReadonlyArray(..)
                | T::TTuple(..)
                | T::TConditional(..)
                | T::TMapped(..)
                | T::TIndexed(..)
                | T::TKeyOf(..)
                | T::TInstantiation(..)
        )
    }

    #[inline]
    fn named_pair_hash(
        src: &Purs_Typurs_Syntax::Type,
        dst: &Purs_Typurs_Syntax::Type,
    ) -> Option<u64> {
        if is_compound(src) || is_compound(dst) {
            let mut h = FxHasher::default();
            hash_step_type(src, 0, &mut h);
            0x9e37_79b9_7f4a_7c15u64.hash(&mut h);
            hash_step_type(dst, 0, &mut h);
            Some(h.finish())
        } else {
            None
        }
    }

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        _src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        _dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        obs: context_obs::Obs,
        value: bool,
    }

    struct CtxEntry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        obs: context_obs::Obs,
        depth: usize,
        value: bool,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Entry>,
        ctx_free: FastMap<Key, CtxEntry>,
        named_ctx: FastMap<NamedKey, Vec<CtxEntry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.ctx_free.clear();
                cache.ctx_free.shrink_to_fit();
                cache.named_ctx.clear();
                cache.named_ctx.shrink_to_fit();
                cache.epoch = next;
            }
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
        let (res_ptr, run_fn) = match (&resolve, &compute) {
            (Func2::Static(res_fn), Func5::Static(run_fn)) => (*res_fn as usize, *run_fn),
            _ => return compute.invoke(resolve, defs, flags, src, dst),
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let src_ptr = (&*src) as *const Purs_Typurs_Syntax::Type as usize;
        let dst_ptr = (&*dst) as *const Purs_Typurs_Syntax::Type as usize;
        let f_u = flags as usize;
        let depth = f_u & 255;
        let mode_bits = f_u & !255;
        let key = (defs_ptr, f_u, src_ptr, dst_ptr, res_ptr);
        let ctx_key = (defs_ptr, mode_bits, src_ptr, dst_ptr, res_ptr);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);
        let mut named_hash: Option<u64> = None;

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            if depth <= 16 {
                if let Some(entry) = cache.ctx_free.get(&ctx_key) {
                    if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                        context_obs::propagate_shifted(&entry.obs, shift);
                        return Some((entry.value, depth != entry.depth));
                    }
                }
                named_hash = named_pair_hash(&*src, &*dst);
                if let Some(nh) = named_hash {
                    if let Some(bucket) = cache.named_ctx.get(&(defs_ptr, mode_bits, nh, res_ptr)) {
                        for entry in bucket.iter().rev() {
                            let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) else {
                                continue;
                            };
                            if (std::rc::Rc::ptr_eq(&entry.src, &src) || eq_step_type(&*entry.src, &*src, 0))
                                && (std::rc::Rc::ptr_eq(&entry.dst, &dst) || eq_step_type(&*entry.dst, &*dst, 0))
                            {
                                context_obs::propagate_shifted(&entry.obs, shift);
                                return Some((entry.value, true));
                            }
                        }
                    }
                }
            }
            if let Some(entry) = cache.map.get(&key) {
                context_obs::propagate(&entry.obs);
                return Some((entry.value, false));
            }
            None
        });
        if let Some((value, from_ctx)) = found {
            super::memo_stats::inc(&super::memo_stats::REL_HIT);
            if from_ctx && comparisons::should_verify() {
                let vframe = context_obs::Frame::push();
                let aframe = assumed::Frame::push(false);
                let actual = comparisons::with_verifying(|| run_fn(resolve, defs, flags, src, dst));
                let _ = aframe.finish();
                let _ = vframe.finish();
                assert_eq!(value, actual, "Inconsistent relation depth reuse");
            }
            return value;
        }
        super::memo_stats::inc(&super::memo_stats::REL_MISS);

        let defs_keep = defs.clone();
        let src_keep = src.clone();
        let dst_keep = dst.clone();
        let frame = assumed::Frame::push(false);
        let obs_frame = context_obs::Frame::push();
        let value = run_fn(resolve, defs, flags, src, dst);
        let obs = obs_frame.finish();
        let _ = frame.finish();
        let can_ctx = obs.is_context_free() && depth <= 16;
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
                ctx_free: FastMap::default(),
                named_ctx: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.ctx_free.clear();
                cache.named_ctx.clear();
                cache.epoch = cur_epoch;
            }
            if can_ctx {
                if let Some(nh) = named_hash.or_else(|| named_pair_hash(&*src_keep, &*dst_keep)) {
                    let nkey = (defs_ptr, mode_bits, nh, res_ptr);
                    if cache.named_ctx.len() >= MAX_NAMED_BUCKETS && !cache.named_ctx.contains_key(&nkey) {
                        cache.named_ctx.retain(|&(d, _, _, _), _| d == defs_ptr);
                        if cache.named_ctx.len() >= 3072 {
                            cache.named_ctx.clear();
                        }
                    }
                    let bucket = cache.named_ctx.entry(nkey).or_default();
                    if bucket.len() >= MAX_NAMED_BUCKET_LEN {
                        bucket.remove(0);
                    }
                    bucket.push(CtxEntry {
                        _defs: defs_keep.clone(),
                        src: src_keep.clone(),
                        dst: dst_keep.clone(),
                        obs: obs.clone(),
                        depth,
                        value,
                    });
                }
                if cache.ctx_free.len() >= MAX_ENTRIES && !cache.ctx_free.contains_key(&ctx_key) {
                    cache.ctx_free.retain(|&(d, _, _, _, _), _| d == defs_ptr);
                    if cache.ctx_free.len() >= 12288 {
                        cache.ctx_free.clear();
                    }
                }
                cache.ctx_free.insert(
                    ctx_key,
                    CtxEntry {
                        _defs: defs_keep,
                        src: src_keep,
                        dst: dst_keep,
                        obs,
                        depth,
                        value,
                    },
                );
            } else {
                if cache.map.len() >= MAX_ENTRIES && !cache.map.contains_key(&key) {
                    cache.map.retain(|&(d, _, _, _, _), _| d == defs_ptr);
                    if cache.map.len() >= 12288 {
                        cache.map.clear();
                    }
                }
                cache.map.insert(
                    key,
                    Entry {
                        _defs: defs_keep,
                        _src: src_keep,
                        _dst: dst_keep,
                        obs,
                        value,
                    },
                );
            }
        });
        value
    }

    pub fn check_sub(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        flags: i64,
        src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        resolve: Resolver,
        compute: Func1<(), bool>,
    ) -> bool {
        let res_ptr = match &resolve {
            Func2::Static(res_fn) => *res_fn as usize,
            _ => return compute.invoke(()),
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let src_ptr = (&*src) as *const Purs_Typurs_Syntax::Type as usize;
        let dst_ptr = (&*dst) as *const Purs_Typurs_Syntax::Type as usize;
        let f_u = flags as usize;
        let depth = f_u & 255;
        let mode_bits = f_u & !255;
        let key = (defs_ptr, f_u, src_ptr, dst_ptr, res_ptr);
        let ctx_key = (defs_ptr, mode_bits, src_ptr, dst_ptr, res_ptr);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);
        let mut named_hash: Option<u64> = None;

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            if depth <= 16 {
                if let Some(entry) = cache.ctx_free.get(&ctx_key) {
                    if let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) {
                        context_obs::propagate_shifted(&entry.obs, shift);
                        return Some((entry.value, depth != entry.depth));
                    }
                }
                named_hash = named_pair_hash(&*src, &*dst);
                if let Some(nh) = named_hash {
                    if let Some(bucket) = cache.named_ctx.get(&(defs_ptr, mode_bits, nh, res_ptr)) {
                        for entry in bucket.iter().rev() {
                            let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) else {
                                continue;
                            };
                            if (std::rc::Rc::ptr_eq(&entry.src, &src) || eq_step_type(&*entry.src, &*src, 0))
                                && (std::rc::Rc::ptr_eq(&entry.dst, &dst) || eq_step_type(&*entry.dst, &*dst, 0))
                            {
                                context_obs::propagate_shifted(&entry.obs, shift);
                                return Some((entry.value, true));
                            }
                        }
                    }
                }
            }
            if let Some(entry) = cache.map.get(&key) {
                if entry.value {
                    context_obs::propagate(&entry.obs);
                    return Some((true, false));
                }
            }
            None
        });
        if let Some((value, from_ctx)) = found {
            super::memo_stats::inc(&super::memo_stats::REL_HIT);
            if from_ctx && comparisons::should_verify() {
                let vframe = context_obs::Frame::push();
                let aframe = assumed::Frame::push(true);
                let actual = comparisons::with_verifying(|| compute.invoke(()));
                let _ = aframe.finish();
                let _ = vframe.finish();
                assert_eq!(value, actual, "Inconsistent sub-relation depth reuse");
            }
            return value;
        }
        super::memo_stats::inc(&super::memo_stats::REL_MISS);

        let frame = assumed::Frame::push(true);
        let obs_frame = context_obs::Frame::push();
        let value = compute.invoke(());
        let obs = obs_frame.finish();
        let used_assumption = frame.finish();
        if !used_assumption {
            let can_ctx = obs.is_context_free() && depth <= 16;
            if can_ctx {
                RECENT.with(|cell| {
                    let mut slot = cell.borrow_mut();
                    let cache = slot.get_or_insert_with(|| Cache {
                        epoch: cur_epoch,
                        map: FastMap::default(),
                        ctx_free: FastMap::default(),
                        named_ctx: FastMap::default(),
                    });
                    if cache.epoch != cur_epoch {
                        cache.map.clear();
                        cache.ctx_free.clear();
                        cache.named_ctx.clear();
                        cache.epoch = cur_epoch;
                    }
                    if let Some(nh) = named_hash.or_else(|| named_pair_hash(&*src, &*dst)) {
                        let nkey = (defs_ptr, mode_bits, nh, res_ptr);
                        if cache.named_ctx.len() >= MAX_NAMED_BUCKETS && !cache.named_ctx.contains_key(&nkey) {
                            cache.named_ctx.retain(|&(d, _, _, _), _| d == defs_ptr);
                            if cache.named_ctx.len() >= 3072 {
                                cache.named_ctx.clear();
                            }
                        }
                        let bucket = cache.named_ctx.entry(nkey).or_default();
                        if bucket.len() >= MAX_NAMED_BUCKET_LEN {
                            bucket.remove(0);
                        }
                        bucket.push(CtxEntry {
                            _defs: defs.clone(),
                            src: src.clone(),
                            dst: dst.clone(),
                            obs: obs.clone(),
                            depth,
                            value,
                        });
                    }
                    if cache.ctx_free.len() >= MAX_ENTRIES && !cache.ctx_free.contains_key(&ctx_key)
                    {
                        cache.ctx_free.retain(|&(d, _, _, _, _), _| d == defs_ptr);
                        if cache.ctx_free.len() >= 12288 {
                            cache.ctx_free.clear();
                        }
                    }
                    cache.ctx_free.insert(
                        ctx_key,
                        CtxEntry {
                            _defs: defs,
                            src,
                            dst,
                            obs,
                            depth,
                            value,
                        },
                    );
                });
            } else if value {
                RECENT.with(|cell| {
                    let mut slot = cell.borrow_mut();
                    let cache = slot.get_or_insert_with(|| Cache {
                        epoch: cur_epoch,
                        map: FastMap::default(),
                        ctx_free: FastMap::default(),
                        named_ctx: FastMap::default(),
                    });
                    if cache.epoch != cur_epoch {
                        cache.map.clear();
                        cache.ctx_free.clear();
                        cache.named_ctx.clear();
                        cache.epoch = cur_epoch;
                    }
                    if cache.map.len() >= MAX_ENTRIES && !cache.map.contains_key(&key) {
                        cache.map.retain(|&(d, _, _, _, _), _| d == defs_ptr);
                        if cache.map.len() >= 12288 {
                            cache.map.clear();
                        }
                    }
                    cache.map.insert(
                        key,
                        Entry {
                            _defs: defs,
                            _src: src,
                            _dst: dst,
                            obs,
                            value: true,
                        },
                    );
                });
            }
        }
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

pub fn Typurs_Memo_reuseSubRelation(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    flags: i64,
    src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    resolve: Func2<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >,
    compute: Func1<(), bool>,
) -> bool {
    if resolutions::enabled() {
        relations::check_sub(defs, flags, src, dst, resolve, compute)
    } else {
        compute.invoke(())
    }
}

mod steps {
    use super::{context_obs, disjoint_path, eq_step_type, eq_str_array, hash_step_type, FastMap, FxHasher};
    use purust_core::{Func4, Value};
    use std::cell::RefCell;
    use std::hash::Hasher;
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, bool, u64, usize);
    const MAX_BUCKETS: usize = 8192;
    const MAX_BUCKET_LEN: usize = 6;

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        depth: usize,
        path: Value,
        obs: context_obs::Obs,
        result: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.epoch = next;
            }
        });
    }

    pub fn eval(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        flags: i64,
        path: Value,
        input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        compute: Func4<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            i64,
            Value,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
        >,
    ) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
        let Func4::Static(run_fn) = compute else {
            return compute.invoke(defs, flags, path, input);
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let f_u = flags as usize;
        let matching = f_u >= 1024;
        let depth = if matching { f_u - 1024 } else { f_u };
        let mut h = FxHasher::default();
        hash_step_type(&*input, 0, &mut h);
        let key = (defs_ptr, matching, h.finish(), run_fn as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            let bucket = cache.map.get(&key)?;
            for entry in bucket.iter().rev() {
                if entry.depth == depth
                    && eq_step_type(&*entry.input, &*input, 0)
                    && eq_str_array(&entry.path, &path)
                {
                    context_obs::propagate(&entry.obs);
                    return Some(entry.result.clone());
                }
            }
            if depth <= 16 {
                for entry in bucket.iter().rev() {
                    let Some(shift) = context_obs::can_reuse_at(&entry.obs, depth.saturating_sub(entry.depth)) else {
                        continue;
                    };
                    if !disjoint_path(&path, &entry.obs) {
                        continue;
                    }
                    if eq_step_type(&*entry.input, &*input, 0) {
                        context_obs::propagate_shifted(&entry.obs, shift);
                        return Some(entry.result.clone());
                    }
                }
            }
            None
        });
        if let Some(result) = found {
            super::memo_stats::inc(&super::memo_stats::STEP_HIT);
            return result;
        }
        super::memo_stats::inc(&super::memo_stats::STEP_MISS);

        let defs_keep = defs.clone();
        let input_keep = input.clone();
        let path_keep = path.clone();
        let frame = context_obs::Frame::push();
        let result = run_fn(defs, flags, path, input);
        let obs = frame.finish();
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.epoch = cur_epoch;
            }
            if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                cache.map.retain(|&(d, _, _, _), _| d == defs_ptr);
                if cache.map.len() >= 6144 {
                    cache.map.clear();
                }
            }
            let bucket = cache.map.entry(key).or_default();
            if bucket.len() >= MAX_BUCKET_LEN {
                bucket.remove(0);
            }
            bucket.push(Entry {
                _defs: defs_keep,
                input: input_keep,
                depth,
                path: path_keep,
                obs,
                result: result.clone(),
            });
        });
        result
    }
}

pub fn Typurs_Memo_reuseStep(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    flags: i64,
    path: Value,
    input: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    compute: Func4<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        i64,
        Value,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
    >,
) -> std::rc::Rc<Purs_Typurs_Syntax::Type> {
    if resolutions::enabled() {
        steps::eval(defs, flags, path, input, compute)
    } else {
        compute.invoke(defs, flags, path, input)
    }
}

mod scoped_relations {
    use super::{assumed, comparisons, context_obs, disjoint_path, eq_step_type, eq_str_array, hash_step_type, hash_str_array, FastMap, FxHasher};
    use purust_core::{Func1, Func5, Value};
    use std::cell::RefCell;
    use std::hash::{Hash, Hasher};
    use std::sync::atomic::{AtomicUsize, Ordering};

    type Key = (usize, usize, u64, usize, usize, usize);
    type CtxKey = (usize, usize, usize, usize, usize);
    type NamedKey = (usize, usize, u64, usize);
    const MAX_BUCKETS: usize = 8192;
    const MAX_BUCKET_LEN: usize = 6;
    const MAX_NAMED_BUCKETS: usize = 8192;

    #[inline]
    fn is_compound(ty: &Purs_Typurs_Syntax::Type) -> bool {
        use Purs_Typurs_Syntax::Type as T;
        matches!(
            ty,
            T::TNamed(..)
                | T::TObject(..)
                | T::TUnion(..)
                | T::TIntersection(..)
                | T::TFunction(..)
                | T::TArray(..)
                | T::TReadonlyArray(..)
                | T::TTuple(..)
                | T::TConditional(..)
                | T::TMapped(..)
                | T::TIndexed(..)
                | T::TKeyOf(..)
                | T::TInstantiation(..)
        )
    }

    #[inline]
    fn named_pair_hash(
        src: &Purs_Typurs_Syntax::Type,
        dst: &Purs_Typurs_Syntax::Type,
    ) -> Option<u64> {
        if is_compound(src) || is_compound(dst) {
            let mut h = FxHasher::default();
            hash_step_type(src, 0, &mut h);
            0x9e37_79b9_7f4a_7c15u64.hash(&mut h);
            hash_step_type(dst, 0, &mut h);
            Some(h.finish())
        } else {
            None
        }
    }

    struct Entry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        _src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        _dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        path: Value,
        obs: context_obs::Obs,
        value: bool,
    }

    struct CtxEntry {
        _defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        obs: context_obs::Obs,
        cond_depth: usize,
        depth: usize,
        value: bool,
    }

    struct Cache {
        epoch: usize,
        map: FastMap<Key, Vec<Entry>>,
        ctx_free: FastMap<CtxKey, CtxEntry>,
        named_ctx: FastMap<NamedKey, Vec<CtxEntry>>,
    }

    static EPOCH: AtomicUsize = AtomicUsize::new(0);

    thread_local! {
        static RECENT: RefCell<Option<Cache>> = const { RefCell::new(None) };
    }

    pub fn clear() {
        let next = EPOCH.fetch_add(1, Ordering::Relaxed).wrapping_add(1);
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            if let Some(cache) = slot.as_mut() {
                cache.map.clear();
                cache.map.shrink_to_fit();
                cache.ctx_free.clear();
                cache.ctx_free.shrink_to_fit();
                cache.named_ctx.clear();
                cache.named_ctx.shrink_to_fit();
                cache.epoch = next;
            }
        });
    }

    pub fn check(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        flags: i64,
        path: Value,
        src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        compute: Func5<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            i64,
            Value,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            bool,
        >,
    ) -> bool {
        let Func5::Static(run_fn) = compute else {
            return compute.invoke(defs, flags, path, src, dst);
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let src_ptr = (&*src) as *const Purs_Typurs_Syntax::Type as usize;
        let dst_ptr = (&*dst) as *const Purs_Typurs_Syntax::Type as usize;
        let f_u = flags as usize;
        let cond_depth = f_u / 2048;
        let rem = f_u % 2048;
        let mode_bits = rem & !255;
        let depth = rem & 255;
        let path_hash = hash_str_array(&path);
        let key = (defs_ptr, f_u, path_hash, src_ptr, dst_ptr, run_fn as usize);
        let ctx_key = (defs_ptr, mode_bits, src_ptr, dst_ptr, run_fn as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);
        let mut named_hash: Option<u64> = None;

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            if cond_depth <= 16 && depth <= 16 {
                if let Some(entry) = cache.ctx_free.get(&ctx_key) {
                    if disjoint_path(&path, &entry.obs) {
                        let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                            context_obs::propagate_shifted(&entry.obs, shift);
                            return Some((entry.value, true));
                        }
                    }
                }
                named_hash = named_pair_hash(&*src, &*dst);
                if let Some(nh) = named_hash {
                    if let Some(bucket) = cache.named_ctx.get(&(defs_ptr, mode_bits, nh, run_fn as usize)) {
                        for entry in bucket.iter().rev() {
                            let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                            let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) else {
                                continue;
                            };
                            if disjoint_path(&path, &entry.obs)
                                && (std::rc::Rc::ptr_eq(&entry.src, &src) || eq_step_type(&*entry.src, &*src, 0))
                                && (std::rc::Rc::ptr_eq(&entry.dst, &dst) || eq_step_type(&*entry.dst, &*dst, 0))
                            {
                                context_obs::propagate_shifted(&entry.obs, shift);
                                return Some((entry.value, true));
                            }
                        }
                    }
                }
            }
            if let Some(bucket) = cache.map.get(&key) {
                for entry in bucket.iter().rev() {
                    if eq_str_array(&entry.path, &path) {
                        context_obs::propagate(&entry.obs);
                        return Some((entry.value, false));
                    }
                }
            }
            None
        });
        if let Some((value, from_ctx)) = found {
            super::memo_stats::inc(&super::memo_stats::SREL_HIT);
            if from_ctx && comparisons::should_verify() {
                let vframe = context_obs::Frame::push();
                let aframe = assumed::Frame::push(false);
                let actual = comparisons::with_verifying(|| run_fn(defs, flags, path, src, dst));
                let _ = aframe.finish();
                let _ = vframe.finish();
                assert_eq!(value, actual, "Inconsistent scoped relation context-free reuse");
            }
            return value;
        }
        super::memo_stats::inc(&super::memo_stats::SREL_MISS);

        let defs_keep = defs.clone();
        let src_keep = src.clone();
        let dst_keep = dst.clone();
        let path_keep = path.clone();
        let frame = assumed::Frame::push(false);
        let obs_frame = context_obs::Frame::push();
        let value = run_fn(defs, flags, path, src, dst);
        let obs = obs_frame.finish();
        let _ = frame.finish();
        let can_ctx = obs.is_context_free() && cond_depth <= 16 && depth <= 16;
        RECENT.with(|cell| {
            let mut slot = cell.borrow_mut();
            let cache = slot.get_or_insert_with(|| Cache {
                epoch: cur_epoch,
                map: FastMap::default(),
                ctx_free: FastMap::default(),
                named_ctx: FastMap::default(),
            });
            if cache.epoch != cur_epoch {
                cache.map.clear();
                cache.ctx_free.clear();
                cache.named_ctx.clear();
                cache.epoch = cur_epoch;
            }
            if can_ctx {
                if let Some(nh) = named_hash.or_else(|| named_pair_hash(&*src_keep, &*dst_keep)) {
                    let nkey = (defs_ptr, mode_bits, nh, run_fn as usize);
                    if cache.named_ctx.len() >= MAX_NAMED_BUCKETS && !cache.named_ctx.contains_key(&nkey) {
                        cache.named_ctx.retain(|&(d, _, _, _), _| d == defs_ptr);
                        if cache.named_ctx.len() >= 3072 {
                            cache.named_ctx.clear();
                        }
                    }
                    let bucket = cache.named_ctx.entry(nkey).or_default();
                    if bucket.len() >= MAX_BUCKET_LEN {
                        bucket.remove(0);
                    }
                    bucket.push(CtxEntry {
                        _defs: defs_keep.clone(),
                        src: src_keep.clone(),
                        dst: dst_keep.clone(),
                        obs: obs.clone(),
                        cond_depth,
                        depth,
                        value,
                    });
                }
                if cache.ctx_free.len() >= MAX_BUCKETS && !cache.ctx_free.contains_key(&ctx_key) {
                    cache.ctx_free.retain(|&(d, _, _, _, _), _| d == defs_ptr);
                    if cache.ctx_free.len() >= 6144 {
                        cache.ctx_free.clear();
                    }
                }
                cache.ctx_free.insert(
                    ctx_key,
                    CtxEntry {
                        _defs: defs_keep,
                        src: src_keep,
                        dst: dst_keep,
                        obs,
                        cond_depth,
                        depth,
                        value,
                    },
                );
            } else {
                if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                    cache.map.retain(|&(d, _, _, _, _, _), _| d == defs_ptr);
                    if cache.map.len() >= 6144 {
                        cache.map.clear();
                    }
                }
                let bucket = cache.map.entry(key).or_default();
                if bucket.len() >= MAX_BUCKET_LEN {
                    bucket.remove(0);
                }
                bucket.push(Entry {
                    _defs: defs_keep,
                    _src: src_keep,
                    _dst: dst_keep,
                    path: path_keep,
                    obs,
                    value,
                });
            }
        });
        value
    }

    pub fn check_sub(
        defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
        flags: i64,
        path: Value,
        src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
        eval_fn: Func5<
            std::rc::Rc<Purs_Data_Map_Internal::Map>,
            i64,
            Value,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            std::rc::Rc<Purs_Typurs_Syntax::Type>,
            bool,
        >,
        compute: Func1<(), bool>,
    ) -> bool {
        let Func5::Static(run_fn) = eval_fn else {
            return compute.invoke(());
        };
        let defs_ptr = (&*defs) as *const Purs_Data_Map_Internal::Map as usize;
        let src_ptr = (&*src) as *const Purs_Typurs_Syntax::Type as usize;
        let dst_ptr = (&*dst) as *const Purs_Typurs_Syntax::Type as usize;
        let f_u = flags as usize;
        let cond_depth = f_u / 2048;
        let rem = f_u % 2048;
        let mode_bits = rem & !255;
        let depth = rem & 255;
        let path_hash = hash_str_array(&path);
        let key = (defs_ptr, f_u, path_hash, src_ptr, dst_ptr, run_fn as usize);
        let ctx_key = (defs_ptr, mode_bits, src_ptr, dst_ptr, run_fn as usize);
        let cur_epoch = EPOCH.load(Ordering::Relaxed);
        let mut named_hash: Option<u64> = None;

        let found = RECENT.with(|cell| {
            let slot = cell.borrow();
            let cache = slot.as_ref()?;
            if cache.epoch != cur_epoch {
                return None;
            }
            if cond_depth <= 16 && depth <= 16 {
                if let Some(entry) = cache.ctx_free.get(&ctx_key) {
                    if disjoint_path(&path, &entry.obs) {
                        let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                        if let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) {
                            context_obs::propagate_shifted(&entry.obs, shift);
                            return Some((entry.value, true));
                        }
                    }
                }
                named_hash = named_pair_hash(&*src, &*dst);
                if let Some(nh) = named_hash {
                    if let Some(bucket) = cache.named_ctx.get(&(defs_ptr, mode_bits, nh, run_fn as usize)) {
                        for entry in bucket.iter().rev() {
                            let delta = cond_depth.saturating_sub(entry.cond_depth).max(depth.saturating_sub(entry.depth));
                            let Some(shift) = context_obs::can_reuse_at(&entry.obs, delta) else {
                                continue;
                            };
                            if disjoint_path(&path, &entry.obs)
                                && (std::rc::Rc::ptr_eq(&entry.src, &src) || eq_step_type(&*entry.src, &*src, 0))
                                && (std::rc::Rc::ptr_eq(&entry.dst, &dst) || eq_step_type(&*entry.dst, &*dst, 0))
                            {
                                context_obs::propagate_shifted(&entry.obs, shift);
                                return Some((entry.value, true));
                            }
                        }
                    }
                }
            }
            if let Some(bucket) = cache.map.get(&key) {
                for entry in bucket.iter().rev() {
                    if eq_str_array(&entry.path, &path) {
                        if entry.value {
                            context_obs::propagate(&entry.obs);
                            return Some((true, false));
                        }
                        break;
                    }
                }
            }
            None
        });
        if let Some((value, from_ctx)) = found {
            super::memo_stats::inc(&super::memo_stats::SREL_HIT);
            if from_ctx && comparisons::should_verify() {
                let vframe = context_obs::Frame::push();
                let aframe = assumed::Frame::push(true);
                let actual = comparisons::with_verifying(|| compute.invoke(()));
                let _ = aframe.finish();
                let _ = vframe.finish();
                assert_eq!(value, actual, "Inconsistent scoped sub-relation context-free reuse");
            }
            return value;
        }
        super::memo_stats::inc(&super::memo_stats::SREL_MISS);

        let frame = assumed::Frame::push(true);
        let obs_frame = context_obs::Frame::push();
        let value = compute.invoke(());
        let obs = obs_frame.finish();
        let used_assumption = frame.finish();
        if !used_assumption {
            let can_ctx = obs.is_context_free() && cond_depth <= 16 && depth <= 16;
            if can_ctx {
                RECENT.with(|cell| {
                    let mut slot = cell.borrow_mut();
                    let cache = slot.get_or_insert_with(|| Cache {
                        epoch: cur_epoch,
                        map: FastMap::default(),
                        ctx_free: FastMap::default(),
                        named_ctx: FastMap::default(),
                    });
                    if cache.epoch != cur_epoch {
                        cache.map.clear();
                        cache.ctx_free.clear();
                        cache.named_ctx.clear();
                        cache.epoch = cur_epoch;
                    }
                    if let Some(nh) = named_hash.or_else(|| named_pair_hash(&*src, &*dst)) {
                        let nkey = (defs_ptr, mode_bits, nh, run_fn as usize);
                        if cache.named_ctx.len() >= MAX_NAMED_BUCKETS && !cache.named_ctx.contains_key(&nkey) {
                            cache.named_ctx.retain(|&(d, _, _, _), _| d == defs_ptr);
                            if cache.named_ctx.len() >= 3072 {
                                cache.named_ctx.clear();
                            }
                        }
                        let bucket = cache.named_ctx.entry(nkey).or_default();
                        if bucket.len() >= MAX_BUCKET_LEN {
                            bucket.remove(0);
                        }
                        bucket.push(CtxEntry {
                            _defs: defs.clone(),
                            src: src.clone(),
                            dst: dst.clone(),
                            obs: obs.clone(),
                            cond_depth,
                            depth,
                            value,
                        });
                    }
                    if cache.ctx_free.len() >= MAX_BUCKETS && !cache.ctx_free.contains_key(&ctx_key)
                    {
                        cache.ctx_free.retain(|&(d, _, _, _, _), _| d == defs_ptr);
                        if cache.ctx_free.len() >= 6144 {
                            cache.ctx_free.clear();
                        }
                    }
                    cache.ctx_free.insert(
                        ctx_key,
                        CtxEntry {
                            _defs: defs,
                            src,
                            dst,
                            obs,
                            cond_depth,
                            depth,
                            value,
                        },
                    );
                });
            } else if value {
                RECENT.with(|cell| {
                    let mut slot = cell.borrow_mut();
                    let cache = slot.get_or_insert_with(|| Cache {
                        epoch: cur_epoch,
                        map: FastMap::default(),
                        ctx_free: FastMap::default(),
                        named_ctx: FastMap::default(),
                    });
                    if cache.epoch != cur_epoch {
                        cache.map.clear();
                        cache.ctx_free.clear();
                        cache.named_ctx.clear();
                        cache.epoch = cur_epoch;
                    }
                    if cache.map.len() >= MAX_BUCKETS && !cache.map.contains_key(&key) {
                        cache.map.retain(|&(d, _, _, _, _, _), _| d == defs_ptr);
                        if cache.map.len() >= 6144 {
                            cache.map.clear();
                        }
                    }
                    let bucket = cache.map.entry(key).or_default();
                    if bucket.len() >= MAX_BUCKET_LEN {
                        bucket.remove(0);
                    }
                    bucket.push(Entry {
                        _defs: defs,
                        _src: src,
                        _dst: dst,
                        path,
                        obs,
                        value: true,
                    });
                });
            }
        }
        value
    }
}

pub fn Typurs_Memo_reuseScopedRelation(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    flags: i64,
    path: Value,
    src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    compute: Func5<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        i64,
        Value,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        bool,
    >,
) -> bool {
    if resolutions::enabled() {
        scoped_relations::check(defs, flags, path, src, dst, compute)
    } else {
        compute.invoke(defs, flags, path, src, dst)
    }
}

pub fn Typurs_Memo_reuseSubScopedRelation(
    defs: std::rc::Rc<Purs_Data_Map_Internal::Map>,
    flags: i64,
    path: Value,
    src: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    dst: std::rc::Rc<Purs_Typurs_Syntax::Type>,
    eval_fn: Func5<
        std::rc::Rc<Purs_Data_Map_Internal::Map>,
        i64,
        Value,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        std::rc::Rc<Purs_Typurs_Syntax::Type>,
        bool,
    >,
    compute: Func1<(), bool>,
) -> bool {
    if resolutions::enabled() {
        scoped_relations::check_sub(defs, flags, path, src, dst, eval_fn, compute)
    } else {
        compute.invoke(())
    }
}
