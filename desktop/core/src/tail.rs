//! The last lines of the sidecar's stderr, shown when it fails.

use std::collections::VecDeque;
use std::io::{BufRead, Read};

const LINE_LIMIT: usize = 8192;

/// Keep draining even when a child logs non-UTF-8 bytes or an oversized line.
pub fn drain_stderr(mut reader: impl BufRead, mut emit: impl FnMut(&str)) {
    let mut bytes = Vec::new();
    loop {
        bytes.clear();
        match reader.by_ref().take(LINE_LIMIT as u64 + 1).read_until(b'\n', &mut bytes) {
            Ok(0) | Err(_) => return,
            Ok(_) => {}
        }
        if bytes.last() == Some(&b'\n') {
            bytes.pop();
            if bytes.last() == Some(&b'\r') {
                bytes.pop();
            }
        } else if bytes.len() > LINE_LIMIT {
            bytes.truncate(LINE_LIMIT);
            bytes.extend_from_slice(b" [truncated]");
            emit(&String::from_utf8_lossy(&bytes));
            if reader.skip_until(b'\n').is_err() {
                return;
            }
            continue;
        }
        emit(&String::from_utf8_lossy(&bytes));
    }
}

pub struct Tail {
    lines: VecDeque<String>,
    max: usize,
}

impl Tail {
    pub fn new(max: usize) -> Self {
        Tail { lines: VecDeque::with_capacity(max), max }
    }

    pub fn push(&mut self, line: &str) {
        if self.lines.len() == self.max {
            self.lines.pop_front();
        }
        self.lines.push_back(line.trim_end().to_string());
    }

    /// The kept lines, without leading or trailing blank ones.
    pub fn text(&self) -> String {
        let lines: Vec<&str> = self.lines.iter().map(String::as_str).collect();
        let start = lines.iter().position(|l| !l.trim().is_empty()).unwrap_or(lines.len());
        let end = lines.iter().rposition(|l| !l.trim().is_empty()).map_or(start, |i| i + 1);
        lines[start..end].join("\n")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn malformed_and_long_lines_do_not_hide_later_errors() {
        let mut input = b"bad\xff\r\n".to_vec();
        input.extend(vec![b'x'; LINE_LIMIT + 5]);
        input.extend_from_slice(b"\nfailed");
        let mut lines = Vec::new();
        drain_stderr(input.as_slice(), |line| lines.push(line.to_owned()));
        assert_eq!(lines, ["bad�".to_owned(), "x".repeat(LINE_LIMIT) + " [truncated]", "failed".to_owned()]);
    }

    #[test]
    fn keeps_the_last_lines() {
        let mut t = Tail::new(3);
        assert_eq!(t.text(), "");
        for l in ["", "a", "b\r", "c", "", ""] {
            t.push(l);
        }
        assert_eq!(t.text(), "c");
        t.push("d");
        assert_eq!(t.text(), "d");
        let mut t = Tail::new(3);
        for l in ["a", "b", "c", "d"] {
            t.push(l);
        }
        assert_eq!(t.text(), "b\nc\nd");
    }
}
