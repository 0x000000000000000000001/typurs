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
pub struct Stream {
    // A byte index equals a code-unit offset throughout an ASCII source.
    // Keep the original value so slices can reuse its inline/shared storage.
    ascii: Option<PursString>,
    units: Vec<u16>,
    lines: Vec<u32>,
    tokens: Vec<Span>,
    regexes: Vec<u32>,
    eof: Span,
    error: i32,
}

impl Stream {
    fn span(&self, index: usize) -> Span {
        self.tokens.get(index).copied().unwrap_or(self.eof)
    }
}

fn line_end(c: u16) -> bool {
    matches!(c, 10 | 13 | 0x2028 | 0x2029)
}

pub fn fromText(text: PursString) -> Stream {
    let units = purust_core::purust_string_to_utf16(text.as_str());
    let mut lines = vec![0];
    for (i, &c) in units.iter().enumerate() {
        if line_end(c) && !(c == 13 && units.get(i + 1) == Some(&10)) {
            lines.push(i as u32 + 1);
        }
    }
    let len = units.len() as u32;
    let eof = Span {
        start: len,
        end: len,
        tag: 0,
        line_break: lines.len() > 1,
    };
    Stream {
        ascii: (text.as_str().len() == units.len()).then_some(text),
        units,
        tokens: Vec::new(),
        regexes: Vec::new(),
        lines,
        eof,
        error: 0,
    }
}

// The scanner passes the stream linearly. make_mut also preserves value
// semantics if a caller retains a snapshot rather than transferring ownership.
pub fn appendToken(mut s: Rc<Stream>, start: u32, end: u32, tag: u8) -> Rc<Stream> {
    let out = Rc::make_mut(&mut s);
    let prev_end = out.tokens.last().map_or(0, |t| t.end);
    let line_break = out.units[prev_end as usize..start as usize]
        .iter()
        .copied()
        .any(line_end);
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
    let at = at.min(out.units.len() as u32);
    let prev_end = out.tokens.last().map_or(0, |t| t.end);
    let line_break = out.units[prev_end as usize..at as usize]
        .iter()
        .copied()
        .any(line_end);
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
    purust_core::purust_char_from_code_unit(s.units.get(i).copied().unwrap_or(0))
}

pub fn size(s: &Stream) -> usize {
    s.units.len()
}

pub fn codePoint(s: &Stream, i: usize) -> i32 {
    let Some(units) = s.units.get(i..) else {
        return -1;
    };
    char::decode_utf16(units.iter().copied())
        .next()
        .and_then(Result::ok)
        .map_or(-1, |c| c as i32)
}

pub fn unicodeIdentifier(value: u32, first: bool) -> bool {
    char::from_u32(value).is_some_and(|c| {
        if first {
            unicode_id_start::is_id_start(c)
        } else {
            unicode_id_start::is_id_continue(c)
        }
    })
}

pub fn slice(s: &Stream, lo: i32, hi: i32) -> PursString {
    let a = (lo.max(0) as usize).min(s.units.len());
    let b = (hi.max(0) as usize).clamp(a, s.units.len());
    match &s.ascii {
        Some(text) => text.slice_bytes(a, b),
        // Preserve split surrogate pairs and unpaired units exactly.
        None => PursString::from_std_string(purust_core::purust_string_from_utf16(&s.units[a..b])),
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
