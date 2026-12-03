//! The command line.

use crate::detect::Kind;
use crate::driver::{Config, Format};
use crate::keybind::Keybind;
use std::time::Duration;

pub const USAGE: &str = "usage: prigh-computer [--backend auto|wlroots|portal|x11|macos|windows|fake] [--monitor NAME|INDEX|ask] [--max-long-side N] [--max-pixels N] \
[--format png|jpeg] [--settle-ms N] [--watch-seconds N] [--stop-on-input true|false] [--stop-keybind KEYBIND|none] [--fake-size WxH] [--probe]
JSON lines on stdin and stdout: {\"id\":1,\"op\":\"info\"}, {\"id\":2,\"op\":\"act\",\"action\":{\"action\":\"screenshot\"}}";

#[derive(Debug, Clone)]
pub struct Args {
    pub backend: Option<Kind>,
    pub monitor: Option<String>,
    pub config: Config,
    pub fake_size: (u32, u32),
    pub probe: bool,
}

fn number<T: std::str::FromStr>(flag: &str, v: &str) -> Result<T, String> {
    v.parse().map_err(|_| format!("{flag} {v:?}: expected a number"))
}

/// `args` without the program name; `env_backend` is $PRIGH_COMPUTER_BACKEND
/// and `env_monitor` is $PRIGH_COMPUTER_MONITOR.
pub fn parse(args: &[String], env_backend: Option<&str>, env_monitor: Option<&str>) -> Result<Args, String> {
    let mut out = Args {
        backend: None,
        monitor: env_monitor.map(str::trim).filter(|m| !m.is_empty()).map(str::to_string),
        config: Config::default(),
        fake_size: (2560, 1600),
        probe: false,
    };
    if let Some(b) = env_backend.filter(|b| !b.is_empty()) {
        out.backend = Kind::parse(b).map_err(|e| format!("$PRIGH_COMPUTER_BACKEND: {e}"))?;
    }
    let mut it = args.iter();
    while let Some(flag) = it.next() {
        let (flag, inline) = match flag.split_once('=') {
            Some((f, v)) => (f, Some(v.to_string())),
            None => (flag.as_str(), None),
        };
        let mut value = || inline.clone().or_else(|| it.next().cloned()).ok_or_else(|| format!("{flag} needs a value"));
        match flag {
            "--backend" => out.backend = Kind::parse(&value()?)?,
            "--monitor" => {
                let raw = value()?;
                let trimmed = raw.trim();
                out.monitor = (!trimmed.is_empty()).then(|| trimmed.to_string());
            }
            "--max-long-side" => out.config.limits.max_long_side = number(flag, &value()?)?,
            "--max-pixels" => out.config.limits.max_pixels = number(flag, &value()?)?,
            "--format" => {
                out.config.format = match value()?.as_str() {
                    "png" => Format::Png,
                    "jpeg" | "jpg" => Format::Jpeg,
                    other => return Err(format!("--format {other:?}: use png or jpeg")),
                }
            }
            "--settle-ms" => {
                let raw = value()?;
                let ms: f64 = number(flag, &raw)?;
                if !ms.is_finite() || ms < 0.0 || ms > u64::MAX as f64 {
                    return Err(format!("--settle-ms {raw:?}: expected a finite non-negative number"));
                }
                let secs = ms / 1000.0;
                out.config.settle = Duration::try_from_secs_f64(secs)
                    .map_err(|_| format!("--settle-ms {raw:?}: duration out of range"))?;
            }
            "--watch-seconds" => {
                let raw = value()?;
                let secs: f64 = number(flag, &raw)?;
                if !secs.is_finite() || secs < 0.0 {
                    return Err(format!("--watch-seconds {raw:?}: expected a finite non-negative number"));
                }
                out.config.watch = Duration::try_from_secs_f64(secs)
                    .map_err(|_| format!("--watch-seconds {raw:?}: duration out of range"))?;
            }
            "--stop-on-input" => {
                let raw = value()?;
                out.config.stop_on_input = match raw.to_ascii_lowercase().as_str() {
                    "true" | "1" | "yes" => true,
                    "false" | "0" | "no" => false,
                    _ => return Err(format!("--stop-on-input {raw:?}: expected true or false")),
                };
            }
            "--stop-keybind" => {
                let raw = value()?;
                if raw.trim().is_empty() || raw.eq_ignore_ascii_case("none") || raw.eq_ignore_ascii_case("off") {
                    out.config.stop_keybind = None;
                } else {
                    out.config.stop_keybind = Some(Keybind::parse(&raw)?);
                }
            }
            "--fake-size" => {
                let v = value()?;
                out.fake_size = v
                    .split_once('x')
                    .and_then(|(w, h)| Some((w.parse().ok()?, h.parse().ok()?)))
                    .filter(|&(w, h)| w > 0 && h > 0)
                    .ok_or_else(|| format!("--fake-size {v:?}: expected WIDTHxHEIGHT"))?;
            }
            "--probe" => out.probe = true,
            "--help" | "-h" | "-help" => return Err(USAGE.into()),
            other => return Err(format!("unknown argument {other:?}\n{USAGE}")),
        }
    }
    if out.config.limits.max_long_side < 16 || out.config.limits.max_pixels < 256 {
        return Err("--max-long-side must be at least 16 and --max-pixels at least 256".into());
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn p(a: &[&str], env: Option<&str>) -> Result<Args, String> {
        parse(&a.iter().map(|s| s.to_string()).collect::<Vec<_>>(), env, None)
    }

    fn p_env(a: &[&str], env_backend: Option<&str>, env_monitor: Option<&str>) -> Result<Args, String> {
        parse(&a.iter().map(|s| s.to_string()).collect::<Vec<_>>(), env_backend, env_monitor)
    }

    #[test]
    fn parses() {
        let a = p(&[], None).unwrap();
        assert_eq!(a.backend, None);
        assert_eq!(a.monitor, None);
        assert_eq!(a.config.limits.max_long_side, 1280);
        let a = p(
            &["--backend", "fake", "--max-long-side=800", "--format", "jpeg", "--fake-size", "640x400", "--probe"],
            None,
        )
        .unwrap();
        assert_eq!(a.backend, Some(Kind::Fake));
        assert_eq!(a.config.limits.max_long_side, 800);
        assert_eq!(a.config.format, Format::Jpeg);
        assert_eq!(a.fake_size, (640, 400));
        assert!(a.probe);
        assert_eq!(p(&[], Some("fake")).unwrap().backend, Some(Kind::Fake));
        assert_eq!(p(&["--backend", "x11"], Some("fake")).unwrap().backend, Some(Kind::X11));
        assert!(p(&["--fake-size", "640"], None).unwrap_err().contains("WIDTHxHEIGHT"));
        assert!(p(&["--bogus"], None).unwrap_err().starts_with("unknown argument"));
        assert!(p(&["--format"], None).unwrap_err().contains("needs a value"));
        assert!(p(&[], Some("mac")).unwrap_err().starts_with("$PRIGH_COMPUTER_BACKEND"));
        // watch-seconds and settle-ms reject negative, NaN, inf and huge values without panicking
        assert!(p(&["--watch-seconds", "-1"], None).is_err());
        assert!(p(&["--watch-seconds", "NaN"], None).is_err());
        assert!(p(&["--watch-seconds", "inf"], None).is_err());
        assert!(p(&["--watch-seconds", "-inf"], None).is_err());
        assert!(p(&["--watch-seconds", "1e300"], None).is_err());
        assert_eq!(p(&["--watch-seconds", "0"], None).unwrap().config.watch, Duration::ZERO);
        assert_eq!(p(&["--watch-seconds", "12.5"], None).unwrap().config.watch, Duration::from_millis(12500));
        assert!(p(&["--settle-ms", "-5"], None).is_err());
        assert!(p(&["--settle-ms", "NaN"], None).is_err());
        assert!(p(&["--settle-ms", "inf"], None).is_err());
        assert_eq!(p(&["--settle-ms", "250"], None).unwrap().config.settle, Duration::from_millis(250));
        // stop-on-input and stop-keybind
        let a = p(&["--stop-on-input", "false", "--stop-keybind", "Alt+F12"], None).unwrap();
        assert!(!a.config.stop_on_input);
        assert_eq!(a.config.stop_keybind.unwrap().display(), "Alt+F12");
        let a = p(&["--stop-keybind", "none"], None).unwrap();
        assert_eq!(a.config.stop_keybind, None);
    }

    #[test]
    fn parses_monitor_flag_and_env() {
        assert_eq!(p_env(&[], None, Some("DP-1")).unwrap().monitor.as_deref(), Some("DP-1"));
        assert_eq!(p_env(&[], None, Some("  ")).unwrap().monitor, None);
        assert_eq!(p_env(&["--monitor", "HDMI-A-1"], None, Some("DP-1")).unwrap().monitor.as_deref(), Some("HDMI-A-1"));
        assert_eq!(p_env(&["--monitor=2"], None, None).unwrap().monitor.as_deref(), Some("2"));
        assert_eq!(p_env(&["--monitor", "ask"], None, None).unwrap().monitor.as_deref(), Some("ask"));
        assert_eq!(p_env(&["--monitor", ""], None, Some("DP-1")).unwrap().monitor, None);
        assert!(p_env(&["--monitor"], None, None).unwrap_err().contains("needs a value"));
    }
}
