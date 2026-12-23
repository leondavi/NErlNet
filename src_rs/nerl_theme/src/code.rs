//! Syntax highlighting for JSON and the torch layer DSL, plus a code view
//! widget (line numbers, copy button, optional editing with live colouring).
//!
//! Highlighting is lexical: invalid or partial input still colours what it
//! can and falls back to plain text for the rest, so it works while typing.

use crate::palette::ThemeMode;
use egui::text::{LayoutJob, TextFormat};
use egui::{Color32, FontId, RichText, Stroke, Ui};

/// Token classes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Tok {
    Key,
    /// A `_doc_*` key or its value: shown muted, like a comment.
    Doc,
    Str,
    Num,
    /// `true`, `false`, `null`.
    Lit,
    Punct,
    /// Torch DSL layer name.
    Name,
    Space,
    Plain,
}

/// Which grammar to highlight.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Lang {
    Json,
    TorchDsl,
    Plain,
}

/// Token colours for a theme mode (readable on the code background).
pub fn token_color(t: Tok, mode: ThemeMode) -> Color32 {
    let dark = mode.is_dark();
    let rgb = |d: (u8, u8, u8), l: (u8, u8, u8)| {
        let c = if dark { d } else { l };
        Color32::from_rgb(c.0, c.1, c.2)
    };
    match t {
        Tok::Key => rgb((0x7D, 0xD3, 0xFC), (0x03, 0x69, 0xA1)),
        Tok::Doc => rgb((0x6B, 0x70, 0x80), (0x9C, 0xA3, 0xAF)),
        Tok::Str => rgb((0xA7, 0xF3, 0xD0), (0x04, 0x78, 0x57)),
        Tok::Num => rgb((0xFD, 0xBA, 0x74), (0xB4, 0x53, 0x09)),
        Tok::Lit => rgb((0xF4, 0x72, 0xB6), (0x9D, 0x17, 0x4D)),
        Tok::Punct => rgb((0x8B, 0x90, 0xA0), (0x6B, 0x72, 0x80)),
        Tok::Name => rgb((0xC4, 0xB5, 0xFD), (0x6D, 0x28, 0xD9)),
        Tok::Space | Tok::Plain => rgb((0xE5, 0xE7, 0xEB), (0x1F, 0x29, 0x37)),
    }
}

/// Split JSON text into `(token, byte range)` spans covering the whole input.
pub fn tokenize_json(s: &str) -> Vec<(Tok, std::ops::Range<usize>)> {
    let b = s.as_bytes();
    let mut out: Vec<(Tok, std::ops::Range<usize>)> = Vec::new();
    let mut i = 0;
    let mut doc_value = false; // the value after a `_doc_*` key
    while i < b.len() {
        let c = b[i];
        let start = i;
        let tok = match c {
            b'"' => {
                i += 1;
                while i < b.len() && b[i] != b'"' {
                    i += if b[i] == b'\\' { 2 } else { 1 };
                }
                i = (i + 1).min(b.len()); // unterminated: the rest is the string
                                          // a key is a string followed (after spaces) by ':'
                let mut j = i;
                while j < b.len() && (b[j] == b' ' || b[j] == b'\t') {
                    j += 1;
                }
                if j < b.len() && b[j] == b':' {
                    let is_doc = s[start..i].starts_with("\"_doc_");
                    doc_value = is_doc;
                    if is_doc {
                        Tok::Doc
                    } else {
                        Tok::Key
                    }
                } else if std::mem::take(&mut doc_value) {
                    Tok::Doc
                } else {
                    Tok::Str
                }
            }
            b'-' | b'0'..=b'9' => {
                i += 1;
                while i < b.len() && matches!(b[i], b'0'..=b'9' | b'.' | b'e' | b'E' | b'+' | b'-') {
                    i += 1;
                }
                doc_value = false;
                Tok::Num
            }
            b'{' | b'}' | b'[' | b']' | b':' | b',' => {
                i += 1;
                if c != b':' {
                    doc_value = false;
                }
                Tok::Punct
            }
            b' ' | b'\t' | b'\n' | b'\r' => {
                while i < b.len() && matches!(b[i], b' ' | b'\t' | b'\n' | b'\r') {
                    i += 1;
                }
                Tok::Space
            }
            _ if s[i..].starts_with("true") || s[i..].starts_with("null") => {
                i += 4;
                Tok::Lit
            }
            _ if s[i..].starts_with("false") => {
                i += 5;
                Tok::Lit
            }
            _ => {
                // anything else: advance one UTF-8 character
                i += s[i..].chars().next().map(char::len_utf8).unwrap_or(1);
                Tok::Plain
            }
        };
        out.push((tok, start..i));
    }
    out
}

/// Split torch DSL text (`conv2d(in=1,out=16,k=3x3); relu()`) into spans.
pub fn tokenize_dsl(s: &str) -> Vec<(Tok, std::ops::Range<usize>)> {
    let b = s.as_bytes();
    let mut out = Vec::new();
    let mut i = 0;
    while i < b.len() {
        let start = i;
        let c = b[i];
        let tok = if c.is_ascii_alphabetic() || c == b'_' {
            while i < b.len() && (b[i].is_ascii_alphanumeric() || b[i] == b'_') {
                i += 1;
            }
            let mut j = i;
            while j < b.len() && b[j] == b' ' {
                j += 1;
            }
            match b.get(j) {
                Some(b'(') => Tok::Name,
                Some(b'=') => Tok::Key,
                _ => Tok::Str,
            }
        } else if c.is_ascii_digit() || c == b'-' || c == b'.' {
            i += 1;
            while i < b.len() && (b[i].is_ascii_digit() || matches!(b[i], b'.' | b'x' | b'e' | b'-')) {
                i += 1;
            }
            Tok::Num
        } else if matches!(c, b'(' | b')' | b';' | b',' | b'=') {
            i += 1;
            Tok::Punct
        } else if c.is_ascii_whitespace() {
            while i < b.len() && b[i].is_ascii_whitespace() {
                i += 1;
            }
            Tok::Space
        } else {
            i += s[i..].chars().next().map(char::len_utf8).unwrap_or(1);
            Tok::Plain
        };
        out.push((tok, start..i));
    }
    out
}

/// A coloured [`LayoutJob`] for `text`.
pub fn layout_job(text: &str, lang: Lang, mode: ThemeMode, size: f32) -> LayoutJob {
    let spans = match lang {
        Lang::Json => tokenize_json(text),
        Lang::TorchDsl => tokenize_dsl(text),
        Lang::Plain => vec![(Tok::Plain, 0..text.len())],
    };
    let mut job = LayoutJob::default();
    for (t, r) in spans {
        let mut fmt = TextFormat { font_id: FontId::monospace(size), color: token_color(t, mode), ..Default::default() };
        if t == Tok::Doc {
            fmt.italics = true;
        }
        job.append(&text[r], 0.0, fmt);
    }
    job
}

/// Read-only or editable code view with line numbers and a copy button.
/// Returns `true` when an editable buffer changed.
pub fn code_view(ui: &mut Ui, id: &str, text: &mut String, lang: Lang, editable: bool, max_height: f32) -> bool {
    let mode = ThemeMode::of_ui(ui);
    let c = crate::colors(mode);
    let size = 12.5;
    ui.horizontal(|ui| {
        ui.label(RichText::new(format!("{} lines · {} bytes", text.lines().count(), text.len())).small().color(c.text_faint));
        if ui.small_button(format!("{} Copy", crate::icons::COPY)).clicked() {
            ui.ctx().copy_text(text.clone());
        }
    });
    let mut changed = false;
    egui::Frame::new()
        .fill(ui.visuals().code.bg_color)
        .stroke(Stroke::new(1.0, c.hairline))
        .corner_radius(10)
        .inner_margin(egui::Margin::symmetric(8, 6))
        .show(ui, |ui| {
            egui::ScrollArea::both().id_salt(id).max_height(max_height).auto_shrink([false, true]).show(ui, |ui| {
                ui.horizontal_top(|ui| {
                    let n = text.lines().count().max(1);
                    let gutter: String = (1..=n).map(|i| format!("{i:>4}\n")).collect();
                    ui.label(RichText::new(gutter.trim_end()).font(FontId::monospace(size)).color(c.text_faint));
                    let mut layouter = |ui: &Ui, buf: &dyn egui::TextBuffer, wrap: f32| {
                        let mut job = layout_job(buf.as_str(), lang, mode, size);
                        job.wrap.max_width = wrap;
                        ui.fonts_mut(|f| f.layout_job(job))
                    };
                    let te = egui::TextEdit::multiline(text)
                        .id_salt((id, "edit"))
                        .font(FontId::monospace(size))
                        .code_editor()
                        .frame(egui::Frame::NONE)
                        .desired_width(f32::INFINITY)
                        .interactive(editable)
                        .layouter(&mut layouter);
                    changed = ui.add(te).changed();
                });
            });
        });
    changed
}

#[cfg(test)]
mod tests {
    use super::*;

    fn kinds(s: &str) -> Vec<(Tok, &str)> {
        tokenize_json(s).into_iter().filter(|(t, _)| *t != Tok::Space).map(|(t, r)| (t, &s[r])).collect()
    }

    #[test]
    fn json_tokens() {
        let k = kinds(r#"{"a": "b\"c", "n": -1.5e3, "t": true, "z": null, "_doc_x": "doc"}"#);
        assert!(k.contains(&(Tok::Key, "\"a\"")));
        assert!(k.contains(&(Tok::Str, r#""b\"c""#)), "escaped quote kept inside the string: {k:?}");
        assert!(k.contains(&(Tok::Num, "-1.5e3")));
        assert!(k.contains(&(Tok::Lit, "true")));
        assert!(k.contains(&(Tok::Lit, "null")));
        assert!(k.contains(&(Tok::Doc, "\"_doc_x\"")));
        assert!(k.contains(&(Tok::Doc, "\"doc\"")));
    }

    #[test]
    fn spans_cover_input_and_handle_unicode_and_invalid() {
        for s in ["{\"é\": \"ünïcödé 🚀\"}", "{\"open\": \"unterminated", "not json at all ✓", ""] {
            let spans = tokenize_json(s);
            let joined: String = spans.iter().map(|(_, r)| &s[r.clone()]).collect();
            assert_eq!(joined, s);
        }
        assert_eq!(kinds("{\"open\": \"unterminated").last().map(|x| x.0), Some(Tok::Str));
    }

    #[test]
    fn dsl_tokens() {
        let s = "conv2d(in=1,out=16,k=3x3); relu()";
        let k: Vec<(Tok, &str)> = tokenize_dsl(s).into_iter().filter(|(t, _)| *t != Tok::Space).map(|(t, r)| (t, &s[r])).collect();
        assert_eq!(k[0], (Tok::Name, "conv2d"));
        assert!(k.contains(&(Tok::Key, "in")));
        assert!(k.contains(&(Tok::Num, "3x3")));
        assert!(k.contains(&(Tok::Name, "relu")));
        assert!(k.contains(&(Tok::Punct, ";")));
    }
}
