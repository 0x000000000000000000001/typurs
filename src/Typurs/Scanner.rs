// UTF-16 storage only. Lexical decisions (including token tags) live in PureScript.
use purust_core::{PursString, Value};
use std::rc::Rc;

#[derive(Clone, Copy)]
struct Span {
    start: u32,
    end: u32,
    byte_start: u32,
    byte_end: u32,
    tag: u8,
    line_break: bool,
    // Non-zero ASCII byte for 1-code-unit ASCII tokens (covers all 1-char
    // punctuation and 1-char ASCII identifiers/digits) in existing 2B padding.
    single_ascii: u8,
}

const SPARSE_UTF16_LIMIT: usize = 1024;
const BLOCK_HAS_NON_ASCII: u32 = 0x8000_0000;

#[derive(Clone)]
enum Storage {
    // Pure ASCII: every UTF-8 byte equals its UTF-16 code unit (< 0x80).
    // Slicing reuses PursString inline/shared storage with zero Vec<u16> copy.
    // `bytes_ptr` caches `text.as_str().as_ptr()` for non-inline heap/static
    // strings (`len > 15`) so hot character reads avoid PursString tag dispatch.
    Ascii {
        text: PursString,
        bytes_ptr: *const u8,
        len: usize,
    },
    // Mostly-ASCII source with a small number of non-ASCII code units:
    // PursString encodes each UTF-16 code unit as one Rust scalar (shifting
    // >= 0xD800 past the surrogate hole). A 64-CU block table gives O(1)
    // byte offsets on all-ASCII blocks, falling back to `non_ascii` only
    // inside the sparse blocks that actually contain a non-ASCII unit.
    SparseUtf16 {
        text: PursString,
        bytes_ptr: *const u8,
        bytes_len: usize,
        len: u32,
        block_extra: Vec<u32>,
        non_ascii: Vec<(u32, u32)>,
    },
    Utf16(PursString, Vec<u16>),
}

// SAFETY: `bytes_ptr` is either null or points into the immutable heap/static
// backing buffer owned by `text: PursString` (non-inline, `bytes_len > 15`),
// which never reallocates or moves for the lifetime of `Storage`.
unsafe impl Send for Storage {}
unsafe impl Sync for Storage {}

#[inline(always)]
fn stable_bytes_ptr(text: &PursString) -> (*const u8, usize) {
    let bytes = text.as_str().as_bytes();
    let len = bytes.len();
    // PursString inline storage holds up to 15 bytes; only cache heap/static buffers.
    let ptr = if len > 15 { bytes.as_ptr() } else { std::ptr::null() };
    (ptr, len)
}

#[inline(always)]
fn cached_bytes<'a>(text: &'a PursString, bytes_ptr: *const u8, bytes_len: usize) -> &'a [u8] {
    if !bytes_ptr.is_null() {
        unsafe { std::slice::from_raw_parts(bytes_ptr, bytes_len) }
    } else {
        text.as_str().as_bytes()
    }
}

#[cold]
#[inline(never)]
fn sparse_byte_offset(non_ascii: &[(u32, u32)], cu: usize) -> usize {
    let cu32 = cu as u32;
    if let Some(&(first, _)) = non_ascii.first() {
        if cu32 <= first {
            return cu;
        }
    }
    if non_ascii.len() <= 8 {
        let mut extra = 0usize;
        for &(idx, cum) in non_ascii {
            if idx < cu32 {
                extra = cum as usize;
            } else {
                break;
            }
        }
        return cu + extra;
    }
    let k = non_ascii.partition_point(|&(idx, _)| idx < cu32);
    if k == 0 {
        cu
    } else {
        cu + non_ascii[k - 1].1 as usize
    }
}

#[inline(always)]
fn sparse_byte_offset_fast(block_extra: &[u32], non_ascii: &[(u32, u32)], cu: usize) -> usize {
    let entry = block_extra[cu >> 6];
    if (entry & BLOCK_HAS_NON_ASCII) == 0 {
        cu + (entry as usize)
    } else {
        sparse_byte_offset(non_ascii, cu)
    }
}

impl Storage {
    #[inline(always)]
    fn len(&self) -> usize {
        match self {
            Storage::Ascii { len, .. } => *len,
            Storage::SparseUtf16 { len, .. } => *len as usize,
            Storage::Utf16(_, units) => units.len(),
        }
    }

    #[inline(always)]
    fn byte_offset(&self, cu: u32) -> u32 {
        match self {
            Storage::Ascii { .. } => cu,
            Storage::SparseUtf16 {
                block_extra,
                non_ascii,
                ..
            } => sparse_byte_offset_fast(block_extra, non_ascii, cu as usize) as u32,
            Storage::Utf16(_, _) => cu,
        }
    }

    #[inline(always)]
    fn has_line_end(&self, lo: usize, hi: usize) -> bool {
        if lo >= hi {
            return false;
        }
        match self {
            Storage::Ascii { text, bytes_ptr, len } => {
                let slice = &cached_bytes(text, *bytes_ptr, *len)[lo..hi];
                if slice.len() == 1 {
                    let b = slice[0];
                    b == b'\n' || b == b'\r'
                } else {
                    slice.iter().any(|&b| b == b'\n' || b == b'\r')
                }
            }
            Storage::SparseUtf16 {
                text,
                bytes_ptr,
                bytes_len,
                block_extra,
                non_ascii,
                ..
            } => {
                let ba = sparse_byte_offset_fast(block_extra, non_ascii, lo);
                let bb = sparse_byte_offset_fast(block_extra, non_ascii, hi);
                let slice = &cached_bytes(text, *bytes_ptr, *bytes_len)[ba..bb];
                if bb - ba == hi - lo {
                    slice.iter().any(|&b| b == b'\n' || b == b'\r')
                } else {
                    has_line_end_utf8(slice)
                }
            }
            Storage::Utf16(_, units) => units[lo..hi].iter().copied().any(line_end),
        }
    }
}

#[cold]
#[inline(never)]
fn has_line_end_utf8(slice: &[u8]) -> bool {
    let mut k = 0;
    while k < slice.len() {
        let b = slice[k];
        if b == b'\n' || b == b'\r' {
            return true;
        }
        if b == 0xE2
            && k + 2 < slice.len()
            && slice[k + 1] == 0x80
            && (slice[k + 2] == 0xA8 || slice[k + 2] == 0xA9)
        {
            return true;
        }
        k += 1;
    }
    false
}

pub struct StreamInner {
    storage: Rc<Storage>,
    lines: std::sync::OnceLock<Vec<u32>>,
    prev_end: u32,
    tokens: Vec<Span>,
    regexes: Vec<u32>,
    eof: Span,
    error: i32,
    has_escaped: bool,
}

impl Clone for StreamInner {
    fn clone(&self) -> Self {
        Self {
            storage: self.storage.clone(),
            lines: std::sync::OnceLock::new(),
            prev_end: self.prev_end,
            tokens: self.tokens.clone(),
            regexes: self.regexes.clone(),
            eof: self.eof,
            error: self.error,
            has_escaped: self.has_escaped,
        }
    }
}

// Private linear token builder confined strictly to Scanner.tokenize; avoids
// per-token nested Arc::make_mut atomic CAS before freezing into immutable Stream.
pub struct Builder {
    inner: std::cell::UnsafeCell<Option<StreamInner>>,
}

// SAFETY: Builder is unexported, created fresh per scan call, mutated linearly
// on one thread inside Scanner.tokenize, and consumed once by freezeBuilder.
unsafe impl Send for Builder {}
unsafe impl Sync for Builder {}

#[cold]
#[inline(never)]
fn compute_lines(storage: &Storage) -> Vec<u32> {
    match storage {
        Storage::Ascii { text, bytes_ptr, len } => {
            let bytes = cached_bytes(text, *bytes_ptr, *len);
            let n = bytes.len();
            let mut lines = Vec::with_capacity((n >> 5).max(8));
            lines.push(0);
            let mut i = 0usize;
            while i < n {
                let b = bytes[i];
                if b == b'\n' || (b == b'\r' && bytes.get(i + 1) != Some(&b'\n')) {
                    lines.push(i as u32 + 1);
                }
                i += 1;
            }
            lines
        }
        Storage::SparseUtf16 { text, bytes_ptr, bytes_len, .. } => {
            let raw = text.as_str();
            let bytes = cached_bytes(text, *bytes_ptr, *bytes_len);
            let n = bytes.len();
            let mut lines = Vec::with_capacity((n >> 5).max(8));
            lines.push(0);
            let mut byte_i = 0usize;
            let mut cu = 0u32;
            while byte_i < n {
                let b = bytes[byte_i];
                if b < 0x80 {
                    if b == b'\n' || (b == b'\r' && bytes.get(byte_i + 1) != Some(&b'\n')) {
                        lines.push(cu + 1);
                    }
                    byte_i += 1;
                    cu += 1;
                } else {
                    let ch = unsafe { raw.get_unchecked(byte_i..) }.chars().next().unwrap();
                    if ch == '\u{2028}' || ch == '\u{2029}' {
                        lines.push(cu + 1);
                    }
                    byte_i += ch.len_utf8();
                    cu += 1;
                }
            }
            lines
        }
        Storage::Utf16(_, units) => {
            let mut lines = Vec::with_capacity((units.len() >> 5).max(8));
            lines.push(0);
            for (i, &c) in units.iter().enumerate() {
                if line_end(c) && !(c == 13 && units.get(i + 1) == Some(&10)) {
                    lines.push(i as u32 + 1);
                }
            }
            lines
        }
    }
}

#[derive(Clone)]
pub struct Stream {
    inner: Rc<StreamInner>,
}

impl std::ops::Deref for Stream {
    type Target = StreamInner;
    #[inline(always)]
    fn deref(&self) -> &StreamInner {
        &self.inner
    }
}

impl StreamInner {
    #[inline]
    fn span(&self, index: usize) -> Span {
        self.tokens.get(index).copied().unwrap_or(self.eof)
    }

    #[inline]
    fn get_lines(&self) -> &[u32] {
        self.lines.get_or_init(|| compute_lines(&self.storage))
    }
}

// Create a fresh outer Stream handle sharing the same immutable StreamInner
// payload, avoiding cross-core atomic refcount bouncing during parallel parsing.
#[inline]
pub fn shareStream(s: &Stream) -> Stream {
    Stream {
        inner: s.inner.clone(),
    }
}

#[inline]
fn line_end(c: u16) -> bool {
    matches!(c, 10 | 13 | 0x2028 | 0x2029)
}

pub fn newBuilder(text: PursString) -> Builder {
    let raw = text.as_str();
    let bytes = raw.as_bytes();
    let n = bytes.len();
    let (storage, len) = if bytes.is_ascii() {
        let len = n as u32;
        let (bytes_ptr, bytes_len) = stable_bytes_ptr(&text);
        (
            Storage::Ascii {
                text,
                bytes_ptr,
                len: bytes_len,
            },
            len,
        )
    } else {
        let start_na = bytes.iter().position(|&b| b >= 0x80).unwrap_or(n);
        let prefix_blocks = (start_na >> 6) + 1;
        let mut block_extra: Vec<u32> = Vec::with_capacity((n >> 6) + 2);
        block_extra.resize(prefix_blocks, 0);
        let mut non_ascii: Vec<(u32, u32)> = Vec::new();
        let mut byte_i = start_na;
        let mut cu = start_na as u32;
        let mut cum_extra = 0u32;
        let mut too_dense = false;
        while byte_i < n {
            if byte_i > start_na && (cu & 63) == 0 {
                block_extra.push(cum_extra);
            }
            let b = bytes[byte_i];
            if b < 0x80 {
                byte_i += 1;
                cu += 1;
            } else {
                let ch = unsafe { raw.get_unchecked(byte_i..) }.chars().next().unwrap();
                let ch_len = ch.len_utf8();
                cum_extra += (ch_len - 1) as u32;
                if non_ascii.len() >= SPARSE_UTF16_LIMIT {
                    too_dense = true;
                    break;
                }
                *block_extra.last_mut().unwrap() |= BLOCK_HAS_NON_ASCII;
                non_ascii.push((cu, cum_extra));
                byte_i += ch_len;
                cu += 1;
            }
        }
        if !too_dense {
            if (cu & 63) == 0 {
                block_extra.push(cum_extra);
            }
            let (bytes_ptr, bytes_len) = stable_bytes_ptr(&text);
            (
                Storage::SparseUtf16 {
                    text,
                    bytes_ptr,
                    bytes_len,
                    len: cu,
                    block_extra,
                    non_ascii,
                },
                cu,
            )
        } else {
            let units = purust_core::purust_string_to_utf16(raw);
            let len = units.len() as u32;
            (Storage::Utf16(text, units), len)
        }
    };
    let eof_byte = storage.byte_offset(len);
    let eof = Span {
        start: len,
        end: len,
        byte_start: eof_byte,
        byte_end: eof_byte,
        tag: 0,
        line_break: false,
        single_ascii: 0,
    };
    Builder {
        inner: std::cell::UnsafeCell::new(Some(StreamInner {
            storage: Rc::new(storage),
            lines: std::sync::OnceLock::new(),
            prev_end: 0,
            tokens: Vec::with_capacity(((len as usize >> 2) + 8).min(262144)),
            regexes: Vec::new(),
            eof,
            error: 0,
            has_escaped: false,
        })),
    }
}

pub fn builderSource(b: &Builder) -> Stream {
    let inner = unsafe { (*b.inner.get()).as_ref().expect("active scanner builder") };
    Stream {
        inner: Rc::new(StreamInner {
            storage: inner.storage.clone(),
            lines: std::sync::OnceLock::new(),
            prev_end: 0,
            tokens: Vec::new(),
            regexes: Vec::new(),
            eof: inner.eof,
            error: 0,
            has_escaped: false,
        }),
    }
}

#[inline(always)]
pub fn pushToken(b: Rc<Builder>, start: u32, end: u32, tag: u8) -> Rc<Builder> {
    let out = unsafe { (*b.inner.get()).as_mut().expect("active scanner builder") };
    let prev_end = out.prev_end;
    let line_break = start > prev_end && out.storage.has_line_end(prev_end as usize, start as usize);
    let (byte_start, byte_end, single_ascii) = match &*out.storage {
        Storage::Ascii { text, bytes_ptr, len } => {
            let sa = if end == start + 1 {
                cached_bytes(text, *bytes_ptr, *len)[start as usize]
            } else {
                0
            };
            (start, end, sa)
        }
        Storage::SparseUtf16 {
            text,
            bytes_ptr,
            bytes_len,
            ..
        } => {
            let bs = out.storage.byte_offset(start);
            let be = out.storage.byte_offset(end);
            let sa = if be == bs + 1 {
                let ch = cached_bytes(text, *bytes_ptr, *bytes_len)[bs as usize];
                if ch < 0x80 { ch } else { 0 }
            } else {
                0
            };
            (bs, be, sa)
        }
        Storage::Utf16(_, units) => {
            let sa = if end == start + 1 {
                let u = units[start as usize];
                if u > 0 && u < 0x80 { u as u8 } else { 0 }
            } else {
                0
            };
            (start, end, sa)
        }
    };
    out.tokens.push(Span {
        start,
        end,
        byte_start,
        byte_end,
        tag,
        line_break,
        single_ascii,
    });
    out.prev_end = end;
    if tag == 10 {
        out.has_escaped = true;
    }
    b
}

// The scanner marks a regex just before appending its token. Keep a sparse
// index so validating regexes never needs to walk unrelated tokens.
#[inline]
pub fn pushRegex(b: Rc<Builder>) -> Rc<Builder> {
    let out = unsafe { (*b.inner.get()).as_mut().expect("active scanner builder") };
    out.regexes.push(out.tokens.len() as u32);
    b
}

#[inline]
pub fn regexAt(s: &Stream, i: usize) -> i32 {
    s.regexes.get(i).map_or(-1, |&index| index as i32)
}

// On lexical failure the EOF marker identifies the first invalid position.
pub fn stopBuilder(b: Rc<Builder>, at: u32, code: i32) -> Rc<Builder> {
    let out = unsafe { (*b.inner.get()).as_mut().expect("active scanner builder") };
    let at = at.min(out.storage.len() as u32);
    let prev_end = out.tokens.last().map_or(0, |t| t.end);
    let line_break = out.storage.has_line_end(prev_end as usize, at as usize);
    out.error = code;
    let at_byte = out.storage.byte_offset(at);
    out.eof = Span {
        start: at,
        end: at,
        byte_start: at_byte,
        byte_end: at_byte,
        tag: 0,
        line_break,
        single_ascii: 0,
    };
    b
}

#[inline]
pub fn freezeBuilder(b: &Builder) -> Stream {
    let inner = unsafe { (*b.inner.get()).take().expect("scanner builder frozen once") };
    Stream { inner: Rc::new(inner) }
}

#[inline]
pub fn builderCount(b: &Builder) -> usize {
    let inner = unsafe { (*b.inner.get()).as_ref().expect("active scanner builder") };
    inner.tokens.len()
}

#[inline]
pub fn builderTag(b: &Builder, i: i32) -> u8 {
    if i < 0 {
        return 0;
    }
    let inner = unsafe { (*b.inner.get()).as_ref().expect("active scanner builder") };
    inner.tokens.get(i as usize).map_or(0, |s| s.tag)
}

#[inline]
pub fn builderTokenText(b: &Builder, i: i32) -> PursString {
    if i < 0 {
        return PursString::EMPTY;
    }
    let inner = unsafe { (*b.inner.get()).as_ref().expect("active scanner builder") };
    let Some(span) = inner.tokens.get(i as usize) else {
        return PursString::EMPTY;
    };
    match &*inner.storage {
        Storage::Ascii { text, .. } | Storage::SparseUtf16 { text, .. } => {
            text.slice_bytes(span.byte_start as usize, span.byte_end as usize)
        }
        Storage::Utf16(_, units) => token_text_utf16(units, span.start as usize, span.end as usize),
    }
}

#[cold]
#[inline(never)]
fn unit_at_sparse_slow(text: &PursString, non_ascii: &[(u32, u32)], i: usize) -> char {
    let b = sparse_byte_offset(non_ascii, i);
    let raw = text.as_str();
    let byte = raw.as_bytes()[b];
    if byte < 0x80 {
        byte as char
    } else {
        unsafe { raw.get_unchecked(b..) }.chars().next().unwrap()
    }
}

#[cold]
#[inline(never)]
fn unit_at_utf16(units: &[u16], i: usize) -> char {
    purust_core::purust_char_from_code_unit(units.get(i).copied().unwrap_or(0))
}

#[inline(always)]
pub fn unitAt(s: &Stream, i: usize) -> char {
    match &*s.storage {
        Storage::Ascii { text, bytes_ptr, len } => {
            cached_bytes(text, *bytes_ptr, *len).get(i).copied().unwrap_or(0) as char
        }
        Storage::SparseUtf16 {
            text,
            bytes_ptr,
            bytes_len,
            len,
            block_extra,
            non_ascii,
        } => {
            if i >= *len as usize {
                '\0'
            } else {
                let entry = block_extra[i >> 6];
                if (entry & BLOCK_HAS_NON_ASCII) == 0 {
                    cached_bytes(text, *bytes_ptr, *bytes_len)[i + (entry as usize)] as char
                } else {
                    unit_at_sparse_slow(text, non_ascii, i)
                }
            }
        }
        Storage::Utf16(_, units) => unit_at_utf16(units, i),
    }
}

#[inline(always)]
pub fn size(s: &Stream) -> usize {
    s.storage.len()
}

#[cold]
#[inline(never)]
fn code_point_sparse_slow(text: &PursString, non_ascii: &[(u32, u32)], i: usize) -> i32 {
    let b = sparse_byte_offset(non_ascii, i);
    let tail = unsafe { text.as_str().get_unchecked(b..) };
    let first = tail.as_bytes()[0];
    if first < 0x80 {
        return first as i32;
    }
    let mut chars = tail.chars();
    let u0 = purust_core::purust_char_to_code_unit(chars.next().unwrap());
    if (0xD800..=0xDBFF).contains(&u0) {
        if let Some(c1) = chars.next() {
            let u1 = purust_core::purust_char_to_code_unit(c1);
            if (0xDC00..=0xDFFF).contains(&u1) {
                return 0x10000 + (((u0 as i32 - 0xD800) << 10) | (u1 as i32 - 0xDC00));
            }
        }
        -1
    } else if (0xDC00..=0xDFFF).contains(&u0) {
        -1
    } else {
        u0 as i32
    }
}

#[cold]
#[inline(never)]
fn code_point_utf16(units: &[u16], i: usize) -> i32 {
    let Some(tail) = units.get(i..) else {
        return -1;
    };
    char::decode_utf16(tail.iter().copied())
        .next()
        .and_then(Result::ok)
        .map_or(-1, |c| c as i32)
}

#[inline(always)]
pub fn codePoint(s: &Stream, i: usize) -> i32 {
    match &*s.storage {
        Storage::Ascii { text, bytes_ptr, len } => {
            cached_bytes(text, *bytes_ptr, *len).get(i).map_or(-1, |&b| b as i32)
        }
        Storage::SparseUtf16 {
            text,
            bytes_ptr,
            bytes_len,
            len,
            block_extra,
            non_ascii,
        } => {
            if i >= *len as usize {
                -1
            } else {
                let entry = block_extra[i >> 6];
                if (entry & BLOCK_HAS_NON_ASCII) == 0 {
                    cached_bytes(text, *bytes_ptr, *bytes_len)[i + (entry as usize)] as i32
                } else {
                    code_point_sparse_slow(text, non_ascii, i)
                }
            }
        }
        Storage::Utf16(_, units) => code_point_utf16(units, i),
    }
}

#[inline]
pub fn slice(s: &Stream, lo: i32, hi: i32) -> PursString {
    let len = s.storage.len();
    let a = (lo.max(0) as usize).min(len);
    let b = (hi.max(0) as usize).clamp(a, len);
    match &*s.storage {
        Storage::Ascii { text, .. } => text.slice_bytes(a, b),
        Storage::SparseUtf16 {
            text,
            len,
            block_extra,
            non_ascii,
            ..
        } => {
            if a == 0 && b == *len as usize {
                text.clone()
            } else {
                let ba = sparse_byte_offset_fast(block_extra, non_ascii, a);
                let bb = sparse_byte_offset_fast(block_extra, non_ascii, b);
                text.slice_bytes(ba, bb)
            }
        }
        // Preserve split surrogate pairs and unpaired units exactly.
        Storage::Utf16(text, units) => {
            if a == 0 && b == units.len() {
                text.clone()
            } else {
                PursString::from_utf16(&units[a..b])
            }
        }
    }
}

#[cold]
#[inline(never)]
fn token_text_utf16(units: &[u16], a: usize, b: usize) -> PursString {
    PursString::from_utf16(&units[a..b])
}

#[inline(always)]
pub fn tokenText(s: &Stream, i: usize) -> PursString {
    // Indices past the current end can become valid as scanning proceeds.
    // Once appended, a token's span never changes, even across snapshots.
    let Some(span) = s.tokens.get(i) else {
        return PursString::EMPTY;
    };
    match &*s.storage {
        Storage::Ascii { text, .. } | Storage::SparseUtf16 { text, .. } => {
            text.slice_bytes(span.byte_start as usize, span.byte_end as usize)
        }
        Storage::Utf16(_, units) => token_text_utf16(units, span.start as usize, span.end as usize),
    }
}

#[inline(always)]
fn bytes_eq_short(a: &[u8], b: &[u8]) -> bool {
    let n = a.len();
    if n != b.len() {
        return false;
    }
    match n {
        0 => true,
        1 => a[0] == b[0],
        2 => a[0] == b[0] && a[1] == b[1],
        3 => a[0] == b[0] && a[1] == b[1] && a[2] == b[2],
        _ => a[0] == b[0] && a[n - 1] == b[n - 1] && a == b,
    }
}

#[inline(always)]
pub fn tokenEquals(s: &Stream, i: usize, expected: &PursString) -> bool {
    let exp = expected.as_str();
    let exp_b = exp.as_bytes();
    let Some(span) = s.tokens.get(i) else {
        return exp_b.is_empty();
    };
    if span.single_ascii != 0 {
        return exp_b.len() == 1 && exp_b[0] == span.single_ascii;
    }
    if exp_b.len() == 1 && exp_b[0] != 0 && exp_b[0] < 0x80 {
        return false;
    }
    match &*s.storage {
        Storage::Ascii { text, bytes_ptr, len } => {
            let a = span.byte_start as usize;
            let b = span.byte_end as usize;
            bytes_eq_short(&cached_bytes(text, *bytes_ptr, *len)[a..b], exp_b)
        }
        Storage::SparseUtf16 { text, bytes_ptr, bytes_len, .. } => {
            let a = span.byte_start as usize;
            let b = span.byte_end as usize;
            bytes_eq_short(&cached_bytes(text, *bytes_ptr, *bytes_len)[a..b], exp_b)
        }
        Storage::Utf16(_, units) => {
            token_text_utf16(units, span.start as usize, span.end as usize).as_str() == exp
        }
    }
}

pub fn containsAny(s: &Stream, needles: Value) -> bool {
    let arr = needles.unwrap_array();
    if arr.is_empty() {
        return false;
    }
    let text = match &*s.storage {
        Storage::Ascii { text: t, .. }
        | Storage::SparseUtf16 { text: t, .. }
        | Storage::Utf16(t, _) => t.as_str(),
    };
    for item in arr.iter() {
        if text.contains(item.unwrap_string_ref()) {
            return true;
        }
    }
    false
}

#[inline(always)]
pub fn count(s: &Stream) -> usize {
    s.tokens.len()
}

#[inline(always)]
pub fn start(s: &Stream, i: usize) -> u32 {
    s.span(i).start
}

#[inline(always)]
pub fn end(s: &Stream, i: usize) -> u32 {
    s.span(i).end
}

#[inline(always)]
pub fn tokenTag(s: &Stream, i: usize) -> u8 {
    s.span(i).tag
}

#[inline(always)]
pub fn hasLineBreak(s: &Stream, i: usize) -> bool {
    match s.tokens.get(i) {
        Some(span) => span.line_break,
        None if s.error != 0 => s.eof.line_break,
        None => s.storage.has_line_end(s.prev_end as usize, s.storage.len()),
    }
}

// Zero-based UTF-16 line starts. A negative result indicates EOF.
#[inline]
pub fn lineStart(s: &Stream, line: usize) -> i32 {
    s.get_lines().get(line).map_or(-1, |&pos| pos as i32)
}

pub fn positionAt(s: &Stream, pos: u32) -> String {
    let lines = s.get_lines();
    let line = lines.partition_point(|&offset| offset <= pos);
    format!("{},{}", line, 1 + pos - lines[line - 1])
}

#[inline]
pub fn hasEscaped(s: &Stream) -> bool {
    s.has_escaped
}

#[inline]
pub fn issueCode(s: &Stream) -> i32 {
    s.error
}
