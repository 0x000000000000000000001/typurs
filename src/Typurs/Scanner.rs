// UTF-16 storage only. Lexical decisions (including token tags) live in PureScript.
use purust_core::PursString;
use std::rc::Rc;

#[derive(Clone, Copy)]
struct Span {
    start: u32,
    end: u32,
    tag: u8,
    line_break: bool,
}

#[derive(Clone)]
enum Storage {
    // Pure ASCII: every UTF-8 byte equals its UTF-16 code unit (< 0x80).
    // Slicing reuses PursString inline/shared storage with zero Vec<u16> copy.
    Ascii(PursString),
    Utf16(PursString, Vec<u16>),
}

impl Storage {
    #[inline]
    fn len(&self) -> usize {
        match self {
            Storage::Ascii(text) => text.as_str().len(),
            Storage::Utf16(_, units) => units.len(),
        }
    }

    #[inline]
    fn has_line_end(&self, lo: usize, hi: usize) -> bool {
        match self {
            Storage::Ascii(text) => text.as_str().as_bytes()[lo..hi]
                .iter()
                .any(|&b| b == b'\n' || b == b'\r'),
            Storage::Utf16(_, units) => units[lo..hi].iter().copied().any(line_end),
        }
    }
}

#[derive(Clone)]
pub struct Stream {
    storage: Storage,
    lines: Vec<u32>,
    tokens: Vec<Span>,
    regexes: Vec<u32>,
    eof: Span,
    error: i32,
}

impl Stream {
    #[inline]
    fn span(&self, index: usize) -> Span {
        self.tokens.get(index).copied().unwrap_or(self.eof)
    }
}

#[inline]
fn line_end(c: u16) -> bool {
    matches!(c, 10 | 13 | 0x2028 | 0x2029)
}

pub fn fromText(text: PursString) -> Stream {
    let (storage, lines, len) = if text.as_str().is_ascii() {
        let bytes = text.as_str().as_bytes();
        let mut lines = Vec::with_capacity((bytes.len() >> 5).max(8));
        lines.push(0);
        for (i, &b) in bytes.iter().enumerate() {
            if b == b'\n' || (b == b'\r' && bytes.get(i + 1) != Some(&b'\n')) {
                lines.push(i as u32 + 1);
            }
        }
        let len = bytes.len() as u32;
        (Storage::Ascii(text), lines, len)
    } else {
        let units = purust_core::purust_string_to_utf16(text.as_str());
        let mut lines = Vec::with_capacity((units.len() >> 5).max(8));
        lines.push(0);
        for (i, &c) in units.iter().enumerate() {
            if line_end(c) && !(c == 13 && units.get(i + 1) == Some(&10)) {
                lines.push(i as u32 + 1);
            }
        }
        let len = units.len() as u32;
        (Storage::Utf16(text, units), lines, len)
    };
    let eof = Span {
        start: len,
        end: len,
        tag: 0,
        line_break: lines.len() > 1,
    };
    Stream {
        storage,
        lines,
        tokens: Vec::with_capacity((len as usize >> 3).min(4096)),
        regexes: Vec::new(),
        eof,
        error: 0,
    }
}

// The scanner passes the stream linearly. make_mut also preserves value
// semantics if a caller retains a snapshot rather than transferring ownership.
pub fn appendToken(mut s: Rc<Stream>, start: u32, end: u32, tag: u8) -> Rc<Stream> {
    let out = Rc::make_mut(&mut s);
    let prev_end = out.tokens.last().map_or(0, |t| t.end);
    let line_break = out.storage.has_line_end(prev_end as usize, start as usize);
    out.tokens.push(Span {
        start,
        end,
        tag,
        line_break,
    });
    out.eof.line_break = end < *out.lines.last().unwrap();
    s
}

// The scanner marks a regex just before appending its token. Keep a sparse
// index so validating regexes never needs to walk unrelated tokens.
pub fn markRegex(mut s: Rc<Stream>) -> Rc<Stream> {
    let out = Rc::make_mut(&mut s);
    out.regexes.push(out.tokens.len() as u32);
    s
}

pub fn regexAt(s: &Stream, i: usize) -> i32 {
    s.regexes.get(i).map_or(-1, |&index| index as i32)
}

// On lexical failure the EOF marker identifies the first invalid position.
pub fn stopAt(mut s: Rc<Stream>, at: u32, code: i32) -> Rc<Stream> {
    let out = Rc::make_mut(&mut s);
    let at = at.min(out.storage.len() as u32);
    let prev_end = out.tokens.last().map_or(0, |t| t.end);
    let line_break = out.storage.has_line_end(prev_end as usize, at as usize);
    out.error = code;
    out.eof = Span {
        start: at,
        end: at,
        tag: 0,
        line_break,
    };
    s
}

pub fn unitAt(s: &Stream, i: usize) -> char {
    match &s.storage {
        Storage::Ascii(text) => text.as_str().as_bytes().get(i).copied().unwrap_or(0) as char,
        Storage::Utf16(_, units) => {
            purust_core::purust_char_from_code_unit(units.get(i).copied().unwrap_or(0))
        }
    }
}

pub fn size(s: &Stream) -> usize {
    s.storage.len()
}

pub fn codePoint(s: &Stream, i: usize) -> i32 {
    match &s.storage {
        Storage::Ascii(text) => text.as_str().as_bytes().get(i).map_or(-1, |&b| b as i32),
        Storage::Utf16(_, units) => {
            let Some(tail) = units.get(i..) else {
                return -1;
            };
            char::decode_utf16(tail.iter().copied())
                .next()
                .and_then(Result::ok)
                .map_or(-1, |c| c as i32)
        }
    }
}

pub fn slice(s: &Stream, lo: i32, hi: i32) -> PursString {
    let len = s.storage.len();
    let a = (lo.max(0) as usize).min(len);
    let b = (hi.max(0) as usize).clamp(a, len);
    match &s.storage {
        Storage::Ascii(text) => text.slice_bytes(a, b),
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

pub fn tokenText(s: &Stream, i: usize) -> PursString {
    // Indices past the current end can become valid as scanning proceeds.
    // Once appended, a token's span never changes, even across snapshots.
    let Some(span) = s.tokens.get(i) else {
        return PursString::EMPTY;
    };
    let a = span.start as usize;
    let b = span.end as usize;
    match &s.storage {
        Storage::Ascii(text) => text.slice_bytes(a, b),
        Storage::Utf16(_, units) => PursString::from_utf16(&units[a..b]),
    }
}

pub fn count(s: &Stream) -> usize {
    s.tokens.len()
}

pub fn start(s: &Stream, i: usize) -> u32 {
    s.span(i).start
}

pub fn end(s: &Stream, i: usize) -> u32 {
    s.span(i).end
}

pub fn tokenTag(s: &Stream, i: usize) -> u8 {
    s.span(i).tag
}

pub fn hasLineBreak(s: &Stream, i: usize) -> bool {
    s.span(i).line_break
}

// Zero-based UTF-16 line starts. A negative result indicates EOF.
pub fn lineStart(s: &Stream, line: usize) -> i32 {
    s.lines.get(line).map_or(-1, |&pos| pos as i32)
}

pub fn positionAt(s: &Stream, pos: u32) -> String {
    let line = s.lines.partition_point(|&offset| offset <= pos);
    format!("{},{}", line, 1 + pos - s.lines[line - 1])
}

pub fn issueCode(s: &Stream) -> i32 {
    s.error
}
