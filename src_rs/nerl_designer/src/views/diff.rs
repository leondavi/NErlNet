//! Line diff (LCS) used to preview generated files before writing them.

use egui::{RichText, Ui};
use nerl_theme::palette;

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Op {
    Same,
    Add,
    Del,
}

/// Line-level diff of `a` → `b`.
pub fn diff<'a>(a: &'a str, b: &'a str) -> Vec<(Op, &'a str)> {
    let a: Vec<&str> = a.lines().collect();
    let b: Vec<&str> = b.lines().collect();
    let (n, m) = (a.len(), b.len());
    if n * m > 6_000_000 {
        // too large for an exact LCS: show replace-all
        let mut out: Vec<(Op, &str)> = a.iter().map(|l| (Op::Del, *l)).collect();
        out.extend(b.iter().map(|l| (Op::Add, *l)));
        return out;
    }
    let mut dp = vec![vec![0u32; m + 1]; n + 1];
    for i in (0..n).rev() {
        for j in (0..m).rev() {
            dp[i][j] = if a[i] == b[j] { dp[i + 1][j + 1] + 1 } else { dp[i + 1][j].max(dp[i][j + 1]) };
        }
    }
    let (mut i, mut j) = (0, 0);
    let mut out = Vec::with_capacity(n + m);
    while i < n && j < m {
        if a[i] == b[j] {
            out.push((Op::Same, a[i]));
            i += 1;
            j += 1;
        } else if dp[i + 1][j] >= dp[i][j + 1] {
            out.push((Op::Del, a[i]));
            i += 1;
        } else {
            out.push((Op::Add, b[j]));
            j += 1;
        }
    }
    out.extend(a[i..].iter().map(|l| (Op::Del, *l)));
    out.extend(b[j..].iter().map(|l| (Op::Add, *l)));
    out
}

pub fn stats(d: &[(Op, &str)]) -> (usize, usize) {
    (d.iter().filter(|x| x.0 == Op::Add).count(), d.iter().filter(|x| x.0 == Op::Del).count())
}

/// Render a compact unified diff (changed lines with 2 lines of context).
pub fn show(ui: &mut Ui, id: &str, d: &[(Op, &str)]) {
    let keep: Vec<bool> = (0..d.len()).map(|i| (i.saturating_sub(2)..(i + 3).min(d.len())).any(|k| d[k].0 != Op::Same)).collect();
    egui::ScrollArea::vertical().id_salt(id).max_height(280.0).show(ui, |ui| {
        let mut skipped = false;
        for (i, (op, line)) in d.iter().enumerate() {
            if !keep[i] {
                skipped = true;
                continue;
            }
            if skipped {
                ui.label(RichText::new("   ⋯").monospace().weak());
                skipped = false;
            }
            let (sign, col) = match op {
                Op::Same => (" ", ui.visuals().weak_text_color()),
                Op::Add => ("+", palette::SUCCESS),
                Op::Del => ("−", palette::ERROR),
            };
            ui.label(RichText::new(format!("{sign} {line}")).monospace().size(11.5).color(col));
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn basic() {
        let d = diff("a\nb\nc", "a\nx\nc\nd");
        assert_eq!(stats(&d), (2, 1));
    }
}
