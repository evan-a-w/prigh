//! The JSON-lines protocol (one request per line, answered in order) over a
//! [Backend]: actions in the scaled space are mapped to real pixels,
//! performed, left to settle and answered with a scaled screenshot.
//!
//! The kill switch: before each action, and between the steps of long ones
//! (typing, drags, held keys), the pointer must still be where the helper
//! left it; if the user moved it, the action stops with `interrupted`.

use crate::action::{Action, Button, Point};
use crate::backend::Backend;
use crate::keybind::Keybind;
use crate::keysym::Keysym;
use crate::scale::{Limits, Mapping};
use base64::Engine;
use image::RgbaImage;
use serde_json::{json, Map, Value};
use std::time::{Duration, Instant};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Format {
    Png,
    Jpeg,
}

#[derive(Debug, Clone)]
pub struct Config {
    pub limits: Limits,
    pub format: Format,
    pub settle: Duration,
    /// How long after the helper's last action a moved pointer still counts
    /// as the user taking over (rather than the user working between the
    /// agent's turns).
    pub watch: Duration,
    /// When `true`, moving the mouse or pressing a physical key stops computer use.
    /// When `false`, only `stop_keybind` stops it.
    pub stop_on_input: bool,
    /// Emergency stop keybind (e.g. `"Ctrl+Shift+Escape"`), active regardless
    /// of `stop_on_input`. `None` disables the keybind.
    pub stop_keybind: Option<Keybind>,
}

impl Default for Config {
    fn default() -> Self {
        Config {
            limits: Limits::default(),
            format: Format::Png,
            settle: Duration::from_millis(300),
            watch: Duration::from_secs(30),
            stop_on_input: true,
            stop_keybind: Some(Keybind::default_stop()),
        }
    }
}

pub const INTERRUPTED: &str = "you moved the mouse: stopped (computer use paused until the next prompt)";
pub const KEY_INTERRUPTED: &str = "you pressed a key: stopped (computer use paused until the next prompt)";

/// Set when the helper is told to stop (a signal): the action in hand stops
/// at its next step, letting go of what it holds.
pub static STOPPING: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);

enum Failure {
    Error(String),
    Interrupted(String),
}

impl From<String> for Failure {
    fn from(e: String) -> Self {
        Failure::Error(e)
    }
}

type R<T> = Result<T, Failure>;

pub struct Driver {
    backend: Box<dyn Backend>,
    config: Config,
    /// Where the helper last put the pointer (real pixels), and when.
    left_at: Option<((i32, i32), Instant)>,
    /// Keysyms currently held down by the driver (ignored by user-key checks).
    held_keys: Vec<Keysym>,
}

/// The base64 image with its size, as `screenshot` in a reply.
pub struct Encoded {
    pub mime_type: &'static str,
    pub data: String,
    pub width: u32,
    pub height: u32,
}

pub fn encode(img: &RgbaImage, format: Format) -> Result<Encoded, String> {
    let rgb = image::DynamicImage::ImageRgba8(img.clone()).into_rgb8();
    let mut bytes = Vec::new();
    let mime_type = match format {
        Format::Png => {
            rgb.write_to(&mut std::io::Cursor::new(&mut bytes), image::ImageFormat::Png)
                .map_err(|e| format!("encoding the screenshot: {e}"))?;
            "image/png"
        }
        Format::Jpeg => {
            image::codecs::jpeg::JpegEncoder::new_with_quality(&mut bytes, 80)
                .encode_image(&rgb)
                .map_err(|e| format!("encoding the screenshot: {e}"))?;
            "image/jpeg"
        }
    };
    Ok(Encoded {
        mime_type,
        data: base64::engine::general_purpose::STANDARD.encode(bytes),
        width: img.width(),
        height: img.height(),
    })
}

/// `img` shrunk to `w`×`h` (as it is when that is its size).
fn resized(img: RgbaImage, w: u32, h: u32) -> RgbaImage {
    if img.width() == w && img.height() == h {
        img
    } else {
        image::imageops::resize(&img, w, h, image::imageops::FilterType::Triangle)
    }
}

/// Computes the number of sub-steps for a relative move.
/// When `steps` is `None`, auto-splits large deltas smoothly (~18 px per step,
/// capped at 60 steps, at least 1 step).
pub(crate) fn relative_steps(dx: i32, dy: i32, steps: Option<u32>) -> u32 {
    if let Some(s) = steps {
        return s.clamp(1, 200);
    }
    let dist = (dx as f64).hypot(dy as f64);
    if dist <= 18.0 {
        1
    } else {
        (dist / 18.0).ceil().clamp(1.0, 60.0) as u32
    }
}

/// Splits `(dx, dy)` into `n` integer sub-step deltas whose exact sum equals
/// `(dx, dy)`, distributing remainders evenly across the steps.
pub(crate) fn split_relative_deltas(dx: i32, dy: i32, steps: u32) -> Vec<(i32, i32)> {
    let n = steps.max(1) as i64;
    let mut out = Vec::with_capacity(n as usize);
    let mut prev_x = 0i64;
    let mut prev_y = 0i64;
    for i in 1..=n {
        let next_x = (dx as i64 * i) / n;
        let next_y = (dy as i64 * i) / n;
        out.push(((next_x - prev_x) as i32, (next_y - prev_y) as i32));
        prev_x = next_x;
        prev_y = next_y;
    }
    out
}

impl Driver {
    pub fn new(backend: Box<dyn Backend>, config: Config) -> Driver {
        Driver { backend, config, left_at: None, held_keys: Vec::new() }
    }

    /// Disarms the pointer watch and resets the backend's input monitor
    /// baseline (called between turns/prompts so user activity between turns
    /// never false-positives).
    pub fn reset(&mut self) {
        self.left_at = None;
        self.backend.reset_input_monitor();
    }

    fn apply_config_fields(&mut self, obj: &Map<String, Value>) -> Result<(), String> {
        let prev_stop_on_input = self.config.stop_on_input;
        let mut next_stop_on_input = self.config.stop_on_input;
        let mut next_stop_keybind = self.config.stop_keybind;

        if let Some(v) = obj.get("stop_on_input") {
            next_stop_on_input = v.as_bool().ok_or_else(|| format!("stop_on_input must be a boolean, got {v}"))?;
        }
        if let Some(v) = obj.get("stop_keybind") {
            next_stop_keybind = match v {
                Value::Null => None,
                Value::String(s) if s.trim().is_empty() => None,
                Value::String(s) => Some(Keybind::parse(s)?),
                other => return Err(format!("stop_keybind must be a keybind string or null, got {other}")),
            };
        }

        self.config.stop_on_input = next_stop_on_input;
        self.config.stop_keybind = next_stop_keybind;
        if !prev_stop_on_input && next_stop_on_input {
            // Re-enabling takeover detection: start from a clean baseline so
            // input while it was disabled does not retroactively trigger.
            self.reset();
        }
        Ok(())
    }

    fn mapping(&self) -> Mapping {
        let s = self.backend.screen();
        Mapping::new(&self.config.limits, s.width, s.height)
    }

    pub fn info(&self) -> Value {
        let s = self.backend.screen();
        let m = self.mapping();
        json!({
            "backend": s.backend,
            "detail": s.detail,
            "platform": std::env::consts::OS,
            "output": s.output,
            "width": s.width,
            "height": s.height,
            "scale": s.scale,
            "scaled_width": m.scaled_w,
            "scaled_height": m.scaled_h,
            "monitors": s.monitors,
        })
    }

    /// Fails with [Failure::Interrupted] when the stop keybind was pressed,
    /// or (when `stop_on_input` is `true`) when the user moved the pointer or
    /// pressed a physical key, and fails with [Failure::Error] when [STOPPING].
    fn check(&mut self) -> R<()> {
        if STOPPING.load(std::sync::atomic::Ordering::Relaxed) {
            return Err(Failure::Error("the helper was stopped".into()));
        }
        if let Some(kb) = self.config.stop_keybind {
            if self.backend.poll_keybind(&kb) {
                self.left_at = None;
                return Err(Failure::Interrupted(format!("computer use stopped by keybind ({})", kb.display())));
            }
        }
        if !self.config.stop_on_input {
            return Ok(());
        }
        if let Some((left, at)) = self.left_at {
            if at.elapsed() > self.config.watch {
                self.left_at = None;
            } else if let Some((x, y)) = self.backend.cursor()? {
                let tol = self.backend.cursor_tolerance().max(0);
                if (x - left.0).abs() > tol || (y - left.1).abs() > tol {
                    self.left_at = None;
                    return Err(Failure::Interrupted(INTERRUPTED.to_string()));
                }
            }
        }
        if self.backend.poll_user_key(&self.held_keys) {
            self.left_at = None;
            return Err(Failure::Interrupted(KEY_INTERRUPTED.to_string()));
        }
        Ok(())
    }

    fn move_real(&mut self, x: i32, y: i32) -> R<()> {
        self.backend.move_to(x, y)?;
        self.backend.sync()?;
        let pos = match self.backend.cursor()? {
            Some(actual) => {
                // Accept actual cursor position when close to requested target
                // (accounts for HiDPI/fractional scale truncation or clamping
                // without adopting a stale pre-move location on async backends).
                let grace = (self.backend.cursor_tolerance() * 2).max(8);
                if (actual.0 - x).abs() <= grace && (actual.1 - y).abs() <= grace {
                    actual
                } else {
                    (x, y)
                }
            }
            None => (x, y),
        };
        self.left_at = Some((pos, Instant::now()));
        Ok(())
    }

    /// Notes that the helper acted without moving the pointer (the switch
    /// stays armed).
    fn touch(&mut self) {
        if let Some((p, _)) = self.left_at {
            self.left_at = Some((p, Instant::now()));
        } else if let Ok(Some(p)) = self.backend.cursor() {
            self.left_at = Some((p, Instant::now()));
        }
    }

    /// Refreshes `left_at` from the backend's current cursor position.
    fn watch(&mut self) {
        match self.backend.cursor() {
            Ok(Some(p)) => self.left_at = Some((p, Instant::now())),
            _ => self.left_at = None,
        }
    }

    fn press_keys(&mut self, keys: &[Keysym]) -> R<()> {
        for &k in keys {
            self.held_keys.push(k);
        }
        self.backend.keys(keys, true)?;
        Ok(())
    }

    fn release_keys(&mut self, keys: &[Keysym]) -> Result<(), String> {
        for &k in keys {
            if let Some(i) = self.held_keys.iter().rposition(|h| *h == k) {
                self.held_keys.remove(i);
            }
        }
        self.backend.keys(keys, false)
    }

    fn to_real(&self, p: Point) -> R<(i32, i32)> {
        Ok(self.mapping().to_real(p.0, p.1)?)
    }

    fn at(&mut self, p: Option<Point>) -> R<Option<(i32, i32)>> {
        match p {
            None => Ok(None),
            Some(p) => {
                let r = self.to_real(p)?;
                self.move_real(r.0, r.1)?;
                Ok(Some(r))
            }
        }
    }

    fn with_keys<T>(&mut self, keys: Option<&[Keysym]>, f: impl FnOnce(&mut Self) -> R<T>) -> R<T> {
        if let Some(k) = keys {
            self.press_keys(k)?;
        }
        let result = f(self);
        if let Some(k) = keys {
            let mut rev = k.to_vec();
            rev.reverse();
            let released = self.release_keys(&rev);
            if result.is_ok() {
                released?;
            }
        }
        result
    }

    fn sleep_checking(&mut self, d: Duration) -> R<()> {
        let end = Instant::now() + d;
        while Instant::now() < end {
            std::thread::sleep((end - Instant::now()).min(Duration::from_millis(100)));
            self.check()?;
            if let Some((p, _)) = self.left_at {
                self.left_at = Some((p, Instant::now()));
            }
        }
        Ok(())
    }

    fn screenshot(&mut self) -> R<Encoded> {
        let m = self.mapping();
        let img = self.backend.capture()?;
        let img = resized(img, m.scaled_w, m.scaled_h);
        Ok(encode(&img, self.config.format)?)
    }

    fn zoom(&mut self, (x0, y0, x1, y1): (i64, i64, i64, i64)) -> R<Encoded> {
        let m = self.mapping();
        let clamp = |v: i64, max: u32| v.clamp(0, max as i64 - 1);
        let (rx0, ry0) = m.to_real(clamp(x0, m.scaled_w), clamp(y0, m.scaled_h))?;
        let (rx1, ry1) = m.to_real(clamp(x1 - 1, m.scaled_w), clamp(y1 - 1, m.scaled_h))?;
        // to the far edge of the last scaled pixel
        let edge = |v: i64, scaled: u32, real: u32| {
            (v.clamp(0, scaled as i64) as u64 * real as u64).div_ceil(scaled as u64) as u32
        };
        let rx1 = edge(x1, m.scaled_w, m.real_w).max(rx1 as u32 + 1);
        let ry1 = edge(y1, m.scaled_h, m.real_h).max(ry1 as u32 + 1);
        let img = self.backend.capture()?;
        let (w, h) = (rx1.min(img.width()) - rx0 as u32, ry1.min(img.height()) - ry0 as u32);
        let crop = image::imageops::crop_imm(&img, rx0 as u32, ry0 as u32, w, h).to_image();
        let (fw, fh) = self.config.limits.fit(w, h);
        Ok(encode(&resized(crop, fw, fh), self.config.format)?)
    }

    fn click(&mut self, button: Button, count: u32) -> R<()> {
        for i in 0..count {
            if i > 0 {
                std::thread::sleep(Duration::from_millis(40));
            }
            self.backend.button(button, true)?;
            self.backend.button(button, false)?;
        }
        Ok(())
    }

    fn type_text(&mut self, text: &str) -> R<()> {
        let chars: Vec<char> = text.chars().collect();
        for chunk in chars.chunks(8) {
            self.check()?;
            self.backend.type_text(&chunk.iter().collect::<String>())?;
        }
        Ok(())
    }

    /// Performs an action: what it did (in words), and the real point it
    /// aimed at.
    fn perform(&mut self, action: &Action) -> R<(String, Option<(i32, i32)>)> {
        let show = |p: Point| format!("({}, {})", p.0, p.1);
        let fmt_at = |p: Option<Point>| p.map(|p| format!(" at {}", show(p))).unwrap_or_default();
        self.check()?;
        Ok(match action {
            Action::Screenshot => {
                if self.left_at.is_some() {
                    self.touch();
                }
                ("screenshot".into(), None)
            }
            Action::CursorPosition => {
                if self.left_at.is_some() {
                    self.touch();
                }
                ("cursor position".into(), None)
            }
            Action::Wait { seconds } => {
                self.sleep_checking(Duration::from_secs_f64(*seconds))?;
                self.touch();
                (format!("waited {seconds}s"), None)
            }
            Action::Zoom { region } => {
                if self.left_at.is_some() {
                    self.touch();
                }
                (format!("zoomed into [{}, {}, {}, {}]", region.0, region.1, region.2, region.3), None)
            }
            Action::Move { at } => {
                let r = self.at(Some(*at))?;
                (format!("moved to {}", show(*at)), r)
            }
            Action::MoveRelative { dx, dy, steps } => {
                // Pointer-locked apps (e.g. 3D games) hold or re-center the
                // cursor while reading relative deltas, so disarm position
                // drift checks during the motion.
                self.left_at = None;
                let n = relative_steps(*dx, *dy, *steps);
                let deltas = split_relative_deltas(*dx, *dy, n);
                for (i, (sx, sy)) in deltas.into_iter().enumerate() {
                    if i > 0 {
                        self.sleep_checking(Duration::from_millis(6))?;
                    }
                    self.backend.move_relative(sx as f64, sy as f64)?;
                }
                let steps_note = match steps {
                    Some(s) => format!(" in {s} {}", if *s == 1 { "step" } else { "steps" }),
                    None if n > 1 => format!(" in {n} steps"),
                    None => String::new(),
                };
                (format!("moved relative ({dx:+}, {dy:+}){steps_note}"), None)
            }
            Action::Click { at, button, count, keys } => {
                let r = self.at(*at)?;
                let keys = keys.as_ref().map(|k| k.keys.clone());
                self.with_keys(keys.as_deref(), |d| d.click(*button, *count))?;
                self.touch();
                let what = match count {
                    1 => "clicked",
                    2 => "double-clicked",
                    _ => "triple-clicked",
                };
                (format!("{what} {}{}", button.name(), fmt_at(*at)), r)
            }
            Action::MouseDown { at, button } | Action::MouseUp { at, button } => {
                let down = matches!(action, Action::MouseDown { .. });
                let r = self.at(*at)?;
                self.backend.button(*button, down)?;
                self.touch();
                (format!("{} {}{}", if down { "pressed" } else { "released" }, button.name(), fmt_at(*at)), r)
            }
            Action::Drag { path, button, keys } => {
                let keys = keys.as_ref().map(|k| k.keys.clone());
                let reals = path.iter().map(|p| self.to_real(*p)).collect::<R<Vec<_>>>()?;
                self.move_real(reals[0].0, reals[0].1)?;
                let last = *reals.last().unwrap();
                self.with_keys(keys.as_deref(), |d| {
                    d.backend.button(*button, true)?;
                    let moved = (|| -> R<()> {
                        for &(x, y) in &reals[1..] {
                            std::thread::sleep(Duration::from_millis(30));
                            d.check()?;
                            d.move_real(x, y)?;
                        }
                        Ok(())
                    })();
                    let released = d.backend.button(*button, false);
                    moved?;
                    Ok(released?)
                })?;
                (
                    format!("dragged {} from {} to {}", button.name(), show(path[0]), show(*path.last().unwrap())),
                    Some(last),
                )
            }
            Action::Scroll { at, dx, dy, keys } => {
                let r = self.at(*at)?;
                let keys = keys.as_ref().map(|k| k.keys.clone());
                self.with_keys(keys.as_deref(), |d| Ok(d.backend.scroll(*dx, *dy)?))?;
                self.touch();
                (format!("scrolled {dx},{dy}{}", fmt_at(*at)), r)
            }
            Action::Type { text } => {
                self.type_text(text)?;
                self.touch();
                (format!("typed {} characters", text.chars().count()), None)
            }
            Action::Key { combos } => {
                for (i, c) in combos.iter().enumerate() {
                    if i > 0 {
                        self.check()?;
                    }
                    self.press_keys(&c.keys)?;
                    let mut rev = c.keys.clone();
                    rev.reverse();
                    self.release_keys(&rev)?;
                }
                self.touch();
                (format!("pressed {}", combos.iter().map(|c| c.text.as_str()).collect::<Vec<_>>().join(" ")), None)
            }
            Action::HoldKey { combo, duration } => {
                self.press_keys(&combo.keys)?;
                self.touch();
                let held = self.sleep_checking(Duration::from_secs_f64(*duration));
                let mut rev = combo.keys.clone();
                rev.reverse();
                let released = self.release_keys(&rev);
                held?;
                released?;
                (format!("held {} for {duration}s", combo.text), None)
            }
        })
    }

    pub fn act(&mut self, action: &Action) -> Map<String, Value> {
        let mut out = Map::new();
        let result = (|| -> R<()> {
            let (text, real) = self.perform(action)?;
            self.backend.sync()?;
            let mut shot = None;
            match action {
                Action::Wait { .. } => {}
                Action::Zoom { region } => shot = Some(self.zoom(*region)?),
                Action::Screenshot | Action::CursorPosition => shot = Some(self.screenshot()?),
                Action::MoveRelative { .. } => {
                    // Keep left_at = None while settling so pointer-locked apps
                    // re-centering the cursor do not false-trigger mouse takeover,
                    // then refresh left_at from the settled cursor position.
                    self.sleep_checking(self.config.settle)?;
                    self.watch();
                    shot = Some(self.screenshot()?);
                }
                _ => {
                    self.sleep_checking(self.config.settle)?;
                    shot = Some(self.screenshot()?);
                }
            }
            out.insert("ok".into(), json!(true));
            out.insert("text".into(), json!(text));
            let m = self.mapping();
            let cursor = match self.backend.cursor()? {
                Some(p) => Some(p),
                None => self.left_at.map(|(p, _)| p),
            };
            if let Some((x, y)) = cursor {
                let (sx, sy) = m.to_scaled(x, y);
                out.insert("cursor".into(), json!({"x": sx, "y": sy}));
            }
            if let Some((x, y)) = real {
                out.insert("real".into(), json!({"x": x, "y": y}));
            }
            if let Some(s) = shot {
                out.insert(
                    "screenshot".into(),
                    json!({"mime_type": s.mime_type, "data": s.data, "width": s.width, "height": s.height}),
                );
            }
            Ok(())
        })();
        match result {
            Ok(()) => out,
            Err(f) => {
                let _ = self.backend.release_all().and_then(|()| self.backend.sync());
                self.held_keys.clear();
                let (error, interrupted) = match f {
                    Failure::Error(e) => (e, false),
                    Failure::Interrupted(msg) => {
                        self.backend.reset_input_monitor();
                        (msg, true)
                    }
                };
                let mut m = Map::new();
                m.insert("ok".into(), json!(false));
                m.insert("error".into(), json!(error));
                m.insert("interrupted".into(), json!(interrupted));
                m
            }
        }
    }

    /// Answers one request line.
    pub fn handle_line(&mut self, line: &str) -> Value {
        let req: Value = match serde_json::from_str(line) {
            Ok(v) => v,
            Err(e) => {
                return json!({"id": null, "ok": false, "error": format!("not JSON ({e}): send one object per line, like {{\"id\":1,\"op\":\"info\"}}"), "interrupted": false})
            }
        };
        let id = req.get("id").cloned().unwrap_or(Value::Null);
        let fail = |e: String| json!({"id": id, "ok": false, "error": e, "interrupted": false});
        let Some(obj) = req.as_object() else {
            return fail("request must be a JSON object".into());
        };
        let mut body = match obj.get("op").and_then(Value::as_str) {
            Some("info") => {
                let mut m = Map::new();
                m.insert("ok".into(), json!(true));
                m.insert("info".into(), self.info());
                m
            }
            Some("configure") => {
                if let Err(e) = self.apply_config_fields(obj) {
                    return fail(e);
                }
                let mut m = Map::new();
                m.insert("ok".into(), json!(true));
                m.insert("stop_on_input".into(), json!(self.config.stop_on_input));
                m.insert(
                    "stop_keybind".into(),
                    match self.config.stop_keybind {
                        Some(kb) => json!(kb.display()),
                        None => Value::Null,
                    },
                );
                m
            }
            Some("reset") => {
                self.reset();
                let mut m = Map::new();
                m.insert("ok".into(), json!(true));
                m
            }
            Some("act") => {
                if let Err(e) = self.apply_config_fields(obj) {
                    return fail(e);
                }
                match obj.get("action").map(Action::parse) {
                    None => return fail("act needs \"action\": {\"action\":\"screenshot\"}, ...".into()),
                    Some(Err(e)) => return fail(e),
                    Some(Ok(action)) => self.act(&action),
                }
            }
            Some(op @ ("fake_log" | "fake_user_move" | "fake_user_key" | "fake_keybind")) => {
                let Some(fake) = self.backend.as_fake() else {
                    return fail(format!("{op} is only for --backend fake"));
                };
                let mut m = Map::new();
                m.insert("ok".into(), json!(true));
                match op {
                    "fake_log" => {
                        m.insert("log".into(), json!(fake.log));
                    }
                    "fake_user_move" => {
                        let coord = |k: &str| obj.get(k).and_then(Value::as_i64).unwrap_or(0) as i32;
                        fake.user_move(coord("x"), coord("y"));
                    }
                    "fake_user_key" => {
                        fake.user_key();
                    }
                    "fake_keybind" => {
                        let kb = match obj.get("keybind") {
                            None | Some(Value::Null) => None,
                            Some(Value::String(s)) => match Keybind::parse(s) {
                                Ok(kb) => Some(kb),
                                Err(e) => return fail(e),
                            },
                            Some(other) => return fail(format!("keybind must be a string, got {other}")),
                        };
                        fake.trigger_keybind(kb);
                    }
                    _ => unreachable!(),
                }
                m
            }
            Some(other) => return fail(format!("unknown op {other:?}: use info, act, configure or reset")),
            None => return fail("\"op\" is missing: info, act, configure or reset".into()),
        };
        body.insert("id".into(), id);
        Value::Object(body)
    }
}

impl Drop for Driver {
    fn drop(&mut self) {
        let _ = self.backend.release_all().and_then(|()| self.backend.sync());
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::fake::Fake;

    fn driver() -> Driver {
        let config = Config {
            limits: Limits { max_long_side: 320, max_pixels: 1_000_000 },
            format: Format::Png,
            settle: Duration::ZERO,
            watch: Duration::from_secs(30),
            ..Config::default()
        };
        Driver::new(Box::new(Fake::new(640, 400, None).unwrap()), config)
    }

    /// The reply without the image data, which is checked apart.
    fn ask(d: &mut Driver, line: &str) -> String {
        let mut v = d.handle_line(line);
        if let Some(s) = v.get_mut("screenshot") {
            let data = s["data"].as_str().unwrap().to_string();
            let bytes = base64::engine::general_purpose::STANDARD.decode(data).unwrap();
            let img = image::load_from_memory(&bytes).unwrap();
            assert_eq!(
                (img.width() as u64, img.height() as u64),
                (s["width"].as_u64().unwrap(), s["height"].as_u64().unwrap())
            );
            s["data"] = json!("…");
        }
        v.to_string()
    }

    #[test]
    fn protocol() {
        let mut d = driver();
        let lines = [
            r#"{"id":1,"op":"info"}"#,
            r#"{"id":2,"op":"act","action":{"action":"screenshot"}}"#,
            r#"{"id":3,"op":"act","action":{"action":"click","x":160,"y":100}}"#,
            r#"{"id":4,"op":"act","action":{"action":"click","x":10,"y":20,"button":"right","count":2,"keys":"ctrl"}}"#,
            r#"{"id":5,"op":"act","action":{"action":"type","text":"hello wörld"}}"#,
            r#"{"id":6,"op":"act","action":{"action":"key","combo":"ctrl+shift+t Return"}}"#,
            r#"{"id":7,"op":"act","action":{"action":"scroll","x":5,"y":5,"dy":3}}"#,
            r#"{"id":8,"op":"act","action":{"action":"drag","path":[[0,0],[50,50],[100,60]]}}"#,
            r#"{"id":9,"op":"act","action":{"action":"wait","seconds":0}}"#,
            r#"{"id":10,"op":"act","action":{"action":"zoom","region":[0,0,80,50]}}"#,
            r#"{"id":11,"op":"act","action":{"action":"cursor_position"}}"#,
            r#"{"id":12,"op":"act","action":{"action":"click","x":320,"y":0}}"#,
            r#"{"id":13,"op":"act","action":{"action":"fly"}}"#,
            r#"{"id":14,"op":"nope"}"#,
            r#"not json"#,
            r#"{"id":15,"op":"fake_log"}"#,
        ];
        // the expected output is Linux's
        let platform = format!("\"platform\":\"{}\"", std::env::consts::OS);
        let out: Vec<String> =
            lines.iter().map(|l| ask(&mut d, l).replace(&platform, "\"platform\":\"linux\"")).collect();
        let expected = [
            r#"{"id":1,"info":{"backend":"fake","detail":"in-memory framebuffer","height":400,"monitors":[{"height":400,"name":"fake-1","primary":true,"scale":1.0,"width":640},{"height":400,"name":"fake-2","primary":false,"scale":1.0,"width":640}],"output":"fake-1","platform":"linux","scale":1.0,"scaled_height":200,"scaled_width":320,"width":640},"ok":true}"#,
            r#"{"cursor":{"x":160,"y":100},"id":2,"ok":true,"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"screenshot"}"#,
            r#"{"cursor":{"x":160,"y":100},"id":3,"ok":true,"real":{"x":320,"y":200},"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"clicked left at (160, 100)"}"#,
            r#"{"cursor":{"x":10,"y":20},"id":4,"ok":true,"real":{"x":20,"y":40},"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"double-clicked right at (10, 20)"}"#,
            r#"{"cursor":{"x":10,"y":20},"id":5,"ok":true,"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"typed 11 characters"}"#,
            r#"{"cursor":{"x":10,"y":20},"id":6,"ok":true,"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"pressed ctrl+shift+t Return"}"#,
            r#"{"cursor":{"x":5,"y":5},"id":7,"ok":true,"real":{"x":10,"y":10},"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"scrolled 0,3 at (5, 5)"}"#,
            r#"{"cursor":{"x":100,"y":60},"id":8,"ok":true,"real":{"x":200,"y":120},"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"dragged left from (0, 0) to (100, 60)"}"#,
            r#"{"cursor":{"x":100,"y":60},"id":9,"ok":true,"text":"waited 0s"}"#,
            r#"{"cursor":{"x":100,"y":60},"id":10,"ok":true,"screenshot":{"data":"…","height":100,"mime_type":"image/png","width":160},"text":"zoomed into [0, 0, 80, 50]"}"#,
            r#"{"cursor":{"x":100,"y":60},"id":11,"ok":true,"screenshot":{"data":"…","height":200,"mime_type":"image/png","width":320},"text":"cursor position"}"#,
            r#"{"error":"(320, 0) is off the screen: x must be within 0..319 and y within 0..199 (the screenshot's size)","id":12,"interrupted":false,"ok":false}"#,
            r#"{"error":"unknown action \"fly\": use one of screenshot, click, move, move_relative, drag, mouse_down, mouse_up, scroll, type, key, hold_key, wait, zoom, cursor_position","id":13,"interrupted":false,"ok":false}"#,
            r#"{"error":"unknown op \"nope\": use info, act, configure or reset","id":14,"interrupted":false,"ok":false}"#,
            r#"{"error":"not JSON (expected ident at line 1 column 2): send one object per line, like {\"id\":1,\"op\":\"info\"}","id":null,"interrupted":false,"ok":false}"#,
            r#"{"id":15,"log":["move 320,200","button left down","button left up","move 20,40","key Control_L down","button right down","button right up","button right down","button right up","key Control_L up","text hello wö","text rld","key Control_L+Shift_L+t down","key t+Shift_L+Control_L up","key Return down","key Return up","move 10,10","scroll 0,3","move 0,0","button left down","move 100,100","move 200,120","button left up"],"ok":true}"#,
        ];
        for (i, (o, e)) in out.iter().zip(expected.iter()).enumerate() {
            assert_eq!(o, e, "line {}", i + 1);
        }
    }

    #[test]
    fn kill_switch() {
        let mut d = driver();
        ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move","x":100,"y":100}}"#);
        // the pointer is where the helper left it: no interruption
        assert!(ask(&mut d, r#"{"id":2,"op":"act","action":{"action":"type","text":"a"}}"#).contains(r#""ok":true"#));
        assert_eq!(ask(&mut d, r#"{"id":3,"op":"fake_user_move","x":5,"y":5}"#), r#"{"id":3,"ok":true}"#);
        assert_eq!(
            ask(&mut d, r#"{"id":4,"op":"act","action":{"action":"type","text":"hello"}}"#),
            r#"{"error":"you moved the mouse: stopped (computer use paused until the next prompt)","id":4,"interrupted":true,"ok":false}"#
        );
        // nothing was typed after the user moved; the next action goes on
        assert!(ask(&mut d, r#"{"id":5,"op":"act","action":{"action":"screenshot"}}"#).contains(r#""ok":true"#));
        let log = ask(&mut d, r#"{"id":6,"op":"fake_log"}"#);
        assert!(log.ends_with(r#""text a","user moved to 5,5"],"ok":true}"#), "{log}");
    }

    #[test]
    fn kill_switch_only_while_recent() {
        let mut d = driver();
        d.config.watch = Duration::ZERO;
        ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move","x":100,"y":100}}"#);
        d.left_at.as_mut().unwrap().1 -= Duration::from_millis(5);
        ask(&mut d, r#"{"id":2,"op":"fake_user_move","x":5,"y":5}"#);
        assert!(ask(&mut d, r#"{"id":3,"op":"act","action":{"action":"type","text":"x"}}"#).contains(r#""ok":true"#));
    }

    #[test]
    fn a_failure_releases_every_key() {
        let mut d = driver();
        d.backend.as_fake().unwrap().refuse = crate::keysym::of_name("t");
        assert_eq!(
            ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"key","combo":"ctrl+shift+t"}}"#),
            r#"{"error":"the fake refuses t","id":1,"interrupted":false,"ok":false}"#
        );
        assert_eq!(
            ask(&mut d, r#"{"id":2,"op":"fake_log"}"#),
            r#"{"id":2,"log":["key Control_L+Shift_L+t down","released Shift_L+Control_L"],"ok":true}"#
        );
        // keys held during a click that fails
        d.backend.as_fake().unwrap().refuse = crate::keysym::of_name("shift");
        ask(&mut d, r#"{"id":3,"op":"act","action":{"action":"click","x":1,"y":1,"keys":"super+shift"}}"#);
        let fake = d.backend.as_fake().unwrap();
        assert_eq!(fake.log[2..], ["move 2,2", "key Super_L+Shift_L down", "released Super_L"]);
    }

    #[test]
    fn jpeg() {
        let mut d = driver();
        d.config.format = Format::Jpeg;
        assert!(ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"screenshot"}}"#).contains("image/jpeg"));
    }

    #[test]
    fn stop_on_input_key_and_keybind() {
        let mut d = driver();
        // Default: stop_on_input = true, stop_keybind = Ctrl+Shift+Escape
        assert!(
            ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move","x":100,"y":100}}"#).contains(r#""ok":true"#)
        );
        // Physical key press interrupts when stop_on_input is true
        assert_eq!(ask(&mut d, r#"{"id":2,"op":"fake_user_key"}"#), r#"{"id":2,"ok":true}"#);
        assert_eq!(
            ask(&mut d, r#"{"id":3,"op":"act","action":{"action":"type","text":"hi"}}"#),
            r#"{"error":"you pressed a key: stopped (computer use paused until the next prompt)","id":3,"interrupted":true,"ok":false}"#
        );
        // Keybind interrupts with its display string even when stop_on_input is true
        assert_eq!(
            ask(&mut d, r#"{"id":4,"op":"fake_keybind","keybind":"Ctrl+Shift+Escape"}"#),
            r#"{"id":4,"ok":true}"#
        );
        assert_eq!(
            ask(&mut d, r#"{"id":5,"op":"act","action":{"action":"screenshot"}}"#),
            r#"{"error":"computer use stopped by keybind (Ctrl+Shift+Escape)","id":5,"interrupted":true,"ok":false}"#
        );
    }

    #[test]
    fn stop_on_input_false_only_stops_on_keybind() {
        let mut d = driver();
        assert_eq!(
            ask(&mut d, r#"{"id":1,"op":"configure","stop_on_input":false,"stop_keybind":"alt+f12"}"#),
            r#"{"id":1,"ok":true,"stop_keybind":"Alt+F12","stop_on_input":false}"#
        );
        assert!(
            ask(&mut d, r#"{"id":2,"op":"act","action":{"action":"move","x":100,"y":100}}"#).contains(r#""ok":true"#)
        );
        // Moving the mouse does NOT interrupt
        ask(&mut d, r#"{"id":3,"op":"fake_user_move","x":5,"y":5}"#);
        assert!(ask(&mut d, r#"{"id":4,"op":"act","action":{"action":"type","text":"a"}}"#).contains(r#""ok":true"#));
        // Pressing a regular key does NOT interrupt
        ask(&mut d, r#"{"id":5,"op":"fake_user_key"}"#);
        assert!(ask(&mut d, r#"{"id":6,"op":"act","action":{"action":"type","text":"b"}}"#).contains(r#""ok":true"#));
        // Pressing a DIFFERENT keybind does NOT interrupt
        ask(&mut d, r#"{"id":7,"op":"fake_keybind","keybind":"Ctrl+Shift+Escape"}"#);
        assert!(ask(&mut d, r#"{"id":8,"op":"act","action":{"action":"type","text":"c"}}"#).contains(r#""ok":true"#));
        // Pressing the configured stop_keybind DOES interrupt!
        ask(&mut d, r#"{"id":9,"op":"fake_keybind","keybind":"Alt+F12"}"#);
        assert_eq!(
            ask(&mut d, r#"{"id":10,"op":"act","action":{"action":"type","text":"d"}}"#),
            r#"{"error":"computer use stopped by keybind (Alt+F12)","id":10,"interrupted":true,"ok":false}"#
        );
        // Disabling stop_keybind with null
        assert_eq!(
            ask(&mut d, r#"{"id":11,"op":"configure","stop_keybind":null}"#),
            r#"{"id":11,"ok":true,"stop_keybind":null,"stop_on_input":false}"#
        );
        ask(&mut d, r#"{"id":12,"op":"fake_keybind","keybind":"Alt+F12"}"#);
        assert!(ask(&mut d, r#"{"id":13,"op":"act","action":{"action":"screenshot"}}"#).contains(r#""ok":true"#));
        // Invalid keybind rejected
        assert!(ask(&mut d, r#"{"id":14,"op":"configure","stop_keybind":"Ctrl+Bogus"}"#).contains(r#""ok":false"#));
        // Inline config override on act
        assert!(ask(&mut d, r#"{"id":15,"op":"act","stop_keybind":"Super+Escape","action":{"action":"screenshot"}}"#)
            .contains(r#""ok":true"#));
        ask(&mut d, r#"{"id":16,"op":"fake_keybind","keybind":"Super+Escape"}"#);
        assert_eq!(
            ask(&mut d, r#"{"id":17,"op":"act","action":{"action":"screenshot"}}"#),
            r#"{"error":"computer use stopped by keybind (Super+Escape)","id":17,"interrupted":true,"ok":false}"#
        );
    }

    #[test]
    fn reset_disarms_between_turns() {
        let mut d = driver();
        assert!(
            ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move","x":100,"y":100}}"#).contains(r#""ok":true"#)
        );
        // User moves mouse and presses a key between turns
        ask(&mut d, r#"{"id":2,"op":"fake_user_move","x":10,"y":10}"#);
        ask(&mut d, r#"{"id":3,"op":"fake_user_key"}"#);
        // Reset before the next turn disarms left_at and clears pending input
        assert_eq!(ask(&mut d, r#"{"id":4,"op":"reset"}"#), r#"{"id":4,"ok":true}"#);
        assert!(ask(&mut d, r#"{"id":5,"op":"act","action":{"action":"type","text":"ok"}}"#).contains(r#""ok":true"#));
    }

    #[test]
    fn hidpi_rounding_does_not_false_positive() {
        let mut d = driver();
        {
            let fake = d.backend.as_fake().unwrap();
            fake.scale = 2.5;
            // Compositor rounds cursor position by 3px on move_to
            fake.cursor_offset = (-3, 2);
        }
        assert!(
            ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move","x":100,"y":100}}"#).contains(r#""ok":true"#)
        );
        // Next action must NOT false-positive because move_real recorded actual cursor position
        assert!(ask(&mut d, r#"{"id":2,"op":"act","action":{"action":"type","text":"hi"}}"#).contains(r#""ok":true"#));
    }

    #[test]
    fn observation_refreshes_watch_only_when_armed() {
        let mut d = driver();
        // Before any input action, screenshot does NOT arm left_at
        assert!(ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"screenshot"}}"#).contains(r#""ok":true"#));
        assert!(d.left_at.is_none());
        ask(&mut d, r#"{"id":2,"op":"fake_user_move","x":5,"y":5}"#);
        assert!(ask(&mut d, r#"{"id":3,"op":"act","action":{"action":"screenshot"}}"#).contains(r#""ok":true"#));
        // Once armed, screenshot refreshes left_at timestamp
        assert!(ask(&mut d, r#"{"id":4,"op":"act","action":{"action":"move","x":50,"y":50}}"#).contains(r#""ok":true"#));
        d.left_at.as_mut().unwrap().1 -= Duration::from_millis(5);
        let t1 = d.left_at.unwrap().1;
        assert!(ask(&mut d, r#"{"id":5,"op":"act","action":{"action":"screenshot"}}"#).contains(r#""ok":true"#));
        let t2 = d.left_at.unwrap().1;
        assert!(t2 > t1);
    }

    #[test]
    fn wait_keeps_watch_alive_and_checks_interrupts() {
        let mut d = driver();
        // Watch window of 80ms, wait for 150ms: sleep_checking refreshes left_at so watch does not expire
        d.config.watch = Duration::from_millis(80);
        assert!(ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move","x":50,"y":50}}"#).contains(r#""ok":true"#));
        assert!(
            ask(&mut d, r#"{"id":2,"op":"act","action":{"action":"wait","seconds":0.15}}"#).contains(r#""ok":true"#)
        );
        // Watch is still armed right after Wait! Moving the mouse now interrupts.
        ask(&mut d, r#"{"id":3,"op":"fake_user_move","x":10,"y":10}"#);
        assert_eq!(
            ask(&mut d, r#"{"id":4,"op":"act","action":{"action":"type","text":"nope"}}"#),
            r#"{"error":"you moved the mouse: stopped (computer use paused until the next prompt)","id":4,"interrupted":true,"ok":false}"#
        );
    }

    #[test]
    fn info_reports_monitors_and_fake_selects_monitor() {
        let fake = Fake::new(800, 600, Some("fake-2")).unwrap();
        let d = Driver::new(Box::new(fake), Config::default());
        let info = d.info();
        assert_eq!(info["output"], json!("fake-2"));
        let monitors = info["monitors"].as_array().unwrap();
        assert_eq!(monitors.len(), 2);
        assert_eq!(monitors[0]["name"], json!("fake-1"));
        assert_eq!(monitors[0]["primary"], json!(true));
        assert_eq!(monitors[1]["name"], json!("fake-2"));
        assert_eq!(monitors[1]["primary"], json!(false));

        let fake_by_idx = Fake::new(800, 600, Some("2")).unwrap();
        assert_eq!(fake_by_idx.screen().output.as_deref(), Some("fake-2"));

        let err = Fake::new(800, 600, Some("no-such-monitor")).err().unwrap();
        assert!(err.contains("fake-1") && err.contains("fake-2"), "{err}");
    }

    #[test]
    fn move_relative_step_splitting_exact_sum() {
        // Auto steps
        assert_eq!(relative_steps(0, 0, None), 1);
        assert_eq!(relative_steps(10, -5, None), 1);
        assert_eq!(relative_steps(18, 0, None), 1);
        assert_eq!(relative_steps(36, 0, None), 2);
        assert_eq!(relative_steps(100, 0, None), 6);
        assert_eq!(relative_steps(5000, 5000, None), 60);
        // Explicit steps clamped/respected
        assert_eq!(relative_steps(100, 0, Some(1)), 1);
        assert_eq!(relative_steps(100, 0, Some(15)), 15);
        assert_eq!(relative_steps(100, 0, Some(200)), 200);

        // Exact sums & even remainder distribution for various signs/remainders
        for &(dx, dy, n) in &[
            (0, 0, 1),
            (10, -7, 3),
            (-10, 7, 3),
            (10, 0, 4),
            (-10, 0, 4),
            (1, -1, 5),
            (360, -123, 17),
            (-1000, 999, 60),
        ] {
            let parts = split_relative_deltas(dx, dy, n);
            assert_eq!(parts.len(), n as usize);
            let sum_x: i32 = parts.iter().map(|p| p.0).sum();
            let sum_y: i32 = parts.iter().map(|p| p.1).sum();
            assert_eq!((sum_x, sum_y), (dx, dy), "failed for ({dx}, {dy}) in {n} steps: {parts:?}");
            // Each step differs by at most 1 from average
            let avg_x = dx / n as i32;
            let avg_y = dy / n as i32;
            for (sx, sy) in &parts {
                assert!((sx - avg_x).abs() <= 1, "uneven x step {sx} for {dx}/{n}");
                assert!((sy - avg_y).abs() <= 1, "uneven y step {sy} for {dy}/{n}");
            }
        }
    }

    #[test]
    fn move_relative_driver_execution_and_watch() {
        let mut d = driver();
        // Fake starts at (320, 200) on 640x400 (scaled 320x200).
        let reply =
            ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move_relative","dx":100,"dy":-40,"steps":4}}"#);
        assert!(reply.contains(r#""ok":true"#), "{reply}");
        assert!(reply.contains(r#""screenshot":{"data":"…""#), "{reply}");
        assert!(reply.contains(r#""text":"moved relative (+100, -40) in 4 steps""#), "{reply}");
        // Cursor moved from (320, 200) -> (420, 160), scaled (210, 80)
        assert!(reply.contains(r#""cursor":{"x":210,"y":80}"#), "{reply}");
        // left_at was refreshed from cursor after move_relative
        assert_eq!(d.left_at.unwrap().0, (420, 160));
        // Verify Fake recorded 4 relative steps summing to (100, -40)
        let log = d.backend.as_fake().unwrap().log.clone();
        assert_eq!(
            log,
            vec![
                "move_relative(25, -10)",
                "move_relative(25, -10)",
                "move_relative(25, -10)",
                "move_relative(25, -10)",
            ]
        );

        // Next move_relative succeeds without false takeover, and moving mouse
        // afterwards DOES trigger takeover because watch() re-armed left_at.
        let reply2 = ask(&mut d, r#"{"id":2,"op":"act","action":{"action":"move_relative","dx":-20,"dy":10}}"#);
        assert!(reply2.contains(r#""ok":true"#), "{reply2}");
        assert_eq!(d.left_at.unwrap().0, (400, 170));

        ask(&mut d, r#"{"id":3,"op":"fake_user_move","x":10,"y":10}"#);
        assert_eq!(
            ask(&mut d, r#"{"id":4,"op":"act","action":{"action":"move_relative","dx":5,"dy":0}}"#),
            r#"{"error":"you moved the mouse: stopped (computer use paused until the next prompt)","id":4,"interrupted":true,"ok":false}"#
        );
    }

    #[test]
    fn move_relative_respects_stop_keybind_and_non_zero_settle() {
        let mut d = driver();
        d.config.settle = Duration::from_millis(5);
        // Move to arm left_at first, then run move_relative with non-zero settle:
        // cursor moves during relative motion and must NOT false-trigger takeover during settle.
        assert!(ask(&mut d, r#"{"id":1,"op":"act","action":{"action":"move","x":50,"y":50}}"#).contains(r#""ok":true"#));
        assert!(ask(&mut d, r#"{"id":2,"op":"act","action":{"action":"move_relative","dx":60,"dy":-20,"steps":3}}"#)
            .contains(r#""ok":true"#));
        // Trigger stop keybind before move_relative -> interrupted immediately, no motion sent.
        d.backend.as_fake().unwrap().log.clear();
        ask(&mut d, r#"{"id":3,"op":"fake_keybind","keybind":"Ctrl+Shift+Escape"}"#);
        assert_eq!(
            ask(&mut d, r#"{"id":4,"op":"act","action":{"action":"move_relative","dx":50,"dy":0,"steps":5}}"#),
            r#"{"error":"computer use stopped by keybind (Ctrl+Shift+Escape)","id":4,"interrupted":true,"ok":false}"#
        );
        assert!(!d.backend.as_fake().unwrap().log.iter().any(|e| e.starts_with("move_relative")));
    }
}
