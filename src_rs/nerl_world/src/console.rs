//! Bounded log buffers shown in the console panes.

use std::collections::VecDeque;

/// Severity of a console line.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Level {
    Debug,
    Info,
    Ok,
    Warn,
    Error,
}

impl Level {
    /// Map Python logging level names (and our own) to a [`Level`].
    pub fn parse(s: &str) -> Level {
        match s.to_ascii_lowercase().as_str() {
            "debug" => Level::Debug,
            "warning" | "warn" => Level::Warn,
            "error" | "critical" | "fatal" => Level::Error,
            "ok" | "success" => Level::Ok,
            _ => Level::Info,
        }
    }

    /// Guess the level of a raw output line (Erlang/shell logs).
    pub fn guess(line: &str) -> Level {
        let l = line.to_ascii_lowercase();
        if l.contains("error")
            || l.contains("traceback")
            || l.contains("exception")
            || l.contains("crash")
        {
            Level::Error
        } else if l.contains("warn") {
            Level::Warn
        } else {
            Level::Info
        }
    }
}

/// One console line.
#[derive(Clone, Debug)]
pub struct LogLine {
    pub time: String,
    pub level: Level,
    pub source: String,
    pub text: String,
}

/// A ring buffer of log lines with a monotonically increasing revision
/// (lets views auto-scroll only when something new arrived).
#[derive(Clone, Debug)]
pub struct LogBuffer {
    lines: VecDeque<LogLine>,
    capacity: usize,
    revision: u64,
}

impl Default for LogBuffer {
    fn default() -> Self {
        LogBuffer::with_capacity(20_000)
    }
}

impl LogBuffer {
    pub fn with_capacity(capacity: usize) -> LogBuffer {
        LogBuffer {
            lines: VecDeque::new(),
            capacity,
            revision: 0,
        }
    }

    pub fn push(&mut self, level: Level, source: &str, text: impl Into<String>) {
        let text = text.into();
        for part in text.split('\n') {
            if self.lines.len() == self.capacity {
                self.lines.pop_front();
            }
            self.lines.push_back(LogLine {
                time: chrono::Local::now().format("%H:%M:%S").to_string(),
                level,
                source: source.to_string(),
                text: part.to_string(),
            });
        }
        self.revision += 1;
    }

    pub fn info(&mut self, source: &str, text: impl Into<String>) {
        self.push(Level::Info, source, text);
    }

    pub fn warn(&mut self, source: &str, text: impl Into<String>) {
        self.push(Level::Warn, source, text);
    }

    pub fn error(&mut self, source: &str, text: impl Into<String>) {
        self.push(Level::Error, source, text);
    }

    pub fn ok(&mut self, source: &str, text: impl Into<String>) {
        self.push(Level::Ok, source, text);
    }

    pub fn lines(&self) -> impl DoubleEndedIterator<Item = &LogLine> + ExactSizeIterator {
        self.lines.iter()
    }

    pub fn len(&self) -> usize {
        self.lines.len()
    }

    pub fn is_empty(&self) -> bool {
        self.lines.is_empty()
    }

    /// Number of `push` calls so far (lets readers process only new lines).
    pub fn revision(&self) -> u64 {
        self.revision
    }

    /// Plain-text dump (for "Copy" / saving next to the results).
    pub fn to_text(&self) -> String {
        self.lines
            .iter()
            .map(|l| format!("{} [{:?}] {}: {}", l.time, l.level, l.source, l.text))
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// Last line at or above `level`, if any.
    pub fn last_at_least(&self, level: Level) -> Option<&LogLine> {
        self.lines.iter().rev().find(|l| l.level >= level)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ring_buffer_is_bounded_and_splits_lines() {
        let mut b = LogBuffer::with_capacity(3);
        b.info("t", "a\nb");
        b.warn("t", "c");
        b.error("t", "d");
        assert_eq!(b.len(), 3);
        assert_eq!(b.lines().next().unwrap().text, "b");
        assert_eq!(b.last_at_least(Level::Warn).unwrap().text, "d");
        assert_eq!(b.revision(), 3);
    }

    #[test]
    fn level_parsing() {
        assert_eq!(Level::parse("WARNING"), Level::Warn);
        assert_eq!(Level::parse("critical"), Level::Error);
        assert_eq!(Level::guess("=ERROR REPORT===="), Level::Error);
    }
}
