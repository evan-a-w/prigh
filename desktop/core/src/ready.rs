//! The sidecar's page lines: JSON objects on its stdout, one per page the
//! window is to show: `{"url":"http://127.0.0.1:PORT/..."}` (its own site),
//! or `{"url":"https://backend/...","remote":true}` (the backend's own
//! prigh-web, `prigh desktop -ui remote`), which may have `"cookie"` (a
//! sign-in proxy's `Cookie` header for that site, from signing in through
//! the default browser), `"signin"` (the sidecar's page offering to sign in,
//! for when the site wants it again) and `"here":true` (the user chose to
//! sign in to the proxy in the window), or `{"url":...,"external":true}`, a
//! page for the default browser instead (signing in there). The first is its
//! ready line. Only
//! flat objects of strings and other scalars are accepted: enough for the
//! contract, with no JSON dependency.

#[derive(Debug, PartialEq, Eq)]
pub struct Error(pub String);

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct Page {
    pub url: String,
    /// The backend's site, not the sidecar's.
    pub remote: bool,
    pub cookie: Option<String>,
    pub signin: Option<String>,
    pub here: bool,
    /// For the default browser, not the window.
    pub external: bool,
}

const PAGE_LIMIT: u64 = 256 * 1024;

/// A protocol framing error is fatal: do not wait for an unbounded line
/// or silently abandon a sidecar waiting for the window.
pub fn read_line(reader: &mut impl std::io::BufRead) -> Result<Option<String>, Error> {
    use std::io::{BufRead, Read};
    let mut line = String::new();
    match reader.take(PAGE_LIMIT + 1).read_line(&mut line) {
        Ok(0) => Ok(None),
        Ok(n) if n as u64 > PAGE_LIMIT => Err(Error("prigh desktop's page line exceeds 256 KiB".into())),
        Ok(_) => Ok(Some(line)),
        Err(e) => Err(Error(format!("reading prigh desktop's page line: {e}"))),
    }
}

#[test]
fn bounded_page_lines() {
    let mut input = &b"first\n\xff\n"[..];
    assert_eq!(read_line(&mut input).unwrap().as_deref(), Some("first\n"));
    assert!(read_line(&mut input).is_err());
    assert!(read_line(&mut vec![b'x'; PAGE_LIMIT as usize + 1].as_slice()).is_err());
    assert_eq!(read_line(&mut &b""[..]), Ok(None));
}

pub fn parse(line: &str) -> Result<Page, Error> {
    let fields = parse_object(line.trim())
        .map_err(|e| Error(format!("prigh desktop printed {:?}, not its ready line ({e})", truncate(line))))?;
    let url = fields
        .iter()
        .find_map(|(k, v)| match v {
            Value::Str(s) if k == "url" => Some(s.clone()),
            _ => None,
        })
        .ok_or_else(|| Error(format!("prigh desktop's ready line has no \"url\": {:?}", truncate(line))))?;
    let flag = |name: &str| fields.iter().any(|(k, v)| k == name && matches!(v, Value::Scalar(s) if s == "true"));
    let string = |name: &str| {
        fields.iter().find_map(|(k, v)| match v {
            Value::Str(s) if k == name && !s.is_empty() => Some(s.clone()),
            _ => None,
        })
    };
    if url.starts_with("http://") || url.starts_with("https://") {
        Ok(Page {
            remote: flag("remote"),
            cookie: string("cookie"),
            signin: string("signin"),
            here: flag("here"),
            external: flag("external"),
            url,
        })
    } else {
        Err(Error(format!("prigh desktop's ready line has a url that is not http(s): {url:?}")))
    }
}

fn truncate(s: &str) -> String {
    let s = s.trim_end();
    if s.chars().count() > 200 {
        s.chars().take(200).collect::<String>() + "…"
    } else {
        s.to_string()
    }
}

enum Value {
    Str(String),
    /// A number, true, false or null, as written.
    Scalar(String),
}

type Fields = Vec<(String, Value)>;

fn parse_object(s: &str) -> Result<Fields, String> {
    let mut p = Parser { s: s.as_bytes(), i: 0 };
    p.ws();
    p.expect(b'{')?;
    let mut fields = Vec::new();
    p.ws();
    if p.peek() == Some(b'}') {
        p.i += 1;
    } else {
        loop {
            p.ws();
            let key = p.string()?;
            p.ws();
            p.expect(b':')?;
            p.ws();
            let value = if p.peek() == Some(b'"') { Value::Str(p.string()?) } else { Value::Scalar(p.scalar()?) };
            fields.push((key, value));
            p.ws();
            match p.next() {
                Some(b',') => continue,
                Some(b'}') => break,
                _ => return Err("expected , or }".into()),
            }
        }
    }
    p.ws();
    if p.i != p.s.len() {
        return Err("trailing characters".into());
    }
    Ok(fields)
}

struct Parser<'a> {
    s: &'a [u8],
    i: usize,
}

impl Parser<'_> {
    fn peek(&self) -> Option<u8> {
        self.s.get(self.i).copied()
    }
    fn next(&mut self) -> Option<u8> {
        let c = self.peek();
        self.i += 1;
        c
    }
    fn ws(&mut self) {
        while matches!(self.peek(), Some(b' ' | b'\t' | b'\r' | b'\n')) {
            self.i += 1;
        }
    }
    fn expect(&mut self, c: u8) -> Result<(), String> {
        if self.next() == Some(c) {
            Ok(())
        } else {
            Err(format!("expected {}", c as char))
        }
    }
    fn scalar(&mut self) -> Result<String, String> {
        let start = self.i;
        while matches!(self.peek(), Some(c) if c.is_ascii_alphanumeric() || b"+-.".contains(&c)) {
            self.i += 1;
        }
        if start == self.i {
            Err("expected a string, number, true, false or null".into())
        } else {
            Ok(String::from_utf8_lossy(&self.s[start..self.i]).into_owned())
        }
    }
    fn hex4(&mut self) -> Result<u32, String> {
        let h = self.s.get(self.i..self.i + 4).ok_or("short \\u escape")?;
        self.i += 4;
        u32::from_str_radix(std::str::from_utf8(h).map_err(|_| "bad \\u escape")?, 16)
            .map_err(|_| "bad \\u escape".into())
    }
    fn string(&mut self) -> Result<String, String> {
        self.expect(b'"')?;
        let mut out: Vec<u8> = Vec::new();
        loop {
            match self.next() {
                None => return Err("unterminated string".into()),
                Some(b'"') => break,
                Some(b'\\') => {
                    let c = match self.next() {
                        Some(b'"') => '"',
                        Some(b'\\') => '\\',
                        Some(b'/') => '/',
                        Some(b'b') => '\u{8}',
                        Some(b'f') => '\u{c}',
                        Some(b'n') => '\n',
                        Some(b'r') => '\r',
                        Some(b't') => '\t',
                        Some(b'u') => {
                            let hi = self.hex4()?;
                            let code = if (0xD800..0xDC00).contains(&hi) {
                                if self.next() != Some(b'\\') || self.next() != Some(b'u') {
                                    return Err("lone surrogate".into());
                                }
                                let lo = self.hex4()?;
                                0x10000 + ((hi - 0xD800) << 10) + (lo.wrapping_sub(0xDC00) & 0x3FF)
                            } else {
                                hi
                            };
                            char::from_u32(code).ok_or("bad \\u escape")?
                        }
                        _ => return Err("bad escape".into()),
                    };
                    let mut buf = [0; 4];
                    out.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
                }
                Some(c) => out.push(c),
            }
        }
        String::from_utf8(out).map_err(|_| "invalid UTF-8".into())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ready_lines() {
        let page = |url: &str, remote| {
            Ok(Page { url: url.to_string(), remote, cookie: None, signin: None, here: false, external: false })
        };
        assert_eq!(
            parse(r#"{"url":"http://127.0.0.1:41234/#signin=abc"}"#),
            page("http://127.0.0.1:41234/#signin=abc", false)
        );
        // escapes, spacing, other fields, a trailing CR
        assert_eq!(
            parse("{ \"pid\": 12, \"ok\": true, \"url\" : \"http:\\/\\/127.0.0.1:1\\/x?a=\\u00e9\" }\r\n"),
            page("http://127.0.0.1:1/x?a=é", false)
        );
        // the backend's own site
        assert_eq!(
            parse(r#"{"url":"https://ai.example.com/#app=desktop&host=laptop","remote":true}"#),
            page("https://ai.example.com/#app=desktop&host=laptop", true)
        );
        assert_eq!(parse(r#"{"url":"http://x/","remote":false}"#), page("http://x/", false));
        assert_eq!(parse(r#"{"url":"http://x/","remote":"true"}"#), page("http://x/", false));
        // signed in to a proxy in front of it
        assert_eq!(
            parse(
                r#"{"url":"https://ai.example.com/","remote":true,"cookie":"a=b; c=d","signin":"http://127.0.0.1:1/#desktop=k&signin=1","here":true}"#
            ),
            Ok(Page {
                url: "https://ai.example.com/".to_string(),
                remote: true,
                cookie: Some("a=b; c=d".to_string()),
                signin: Some("http://127.0.0.1:1/#desktop=k&signin=1".to_string()),
                here: true,
                external: false
            })
        );
        assert!(
            parse(r#"{"url":"https://ai.example.com/#cli-signin=1.2&program=desktop","external":true}"#)
                .unwrap()
                .external
        );
    }

    #[test]
    fn errors() {
        let err = |s| parse(s).unwrap_err().0;
        assert_eq!(
            err("listening on 7790"),
            "prigh desktop printed \"listening on 7790\", not its ready line (expected {)"
        );
        assert_eq!(err(r#"{"addr":"x"}"#), "prigh desktop's ready line has no \"url\": \"{\\\"addr\\\":\\\"x\\\"}\"");
        assert_eq!(
            err(r#"{"url":"file:///etc/passwd"}"#),
            "prigh desktop's ready line has a url that is not http(s): \"file:///etc/passwd\""
        );
        assert_eq!(
            err(r#"{"url":"http://x"} junk"#),
            "prigh desktop printed \"{\\\"url\\\":\\\"http://x\\\"} junk\", not its ready line (trailing characters)"
        );
        assert!(parse(r#"{"url":"http://x"#).is_err());
        assert!(parse(r#"{"url":12}"#).is_err());
        assert!(parse("").is_err());
    }
}
