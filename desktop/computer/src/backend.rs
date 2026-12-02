//! What each desktop gives the helper: the controlled output's pixels and
//! input on it, all in that output's real (physical) pixels. The driver
//! ([crate::driver]) does the rest (scaling, the kill switch, settling,
//! encoding), so a new platform (xdg-desktop-portal, macOS, Windows) only
//! implements this trait and joins [crate::detect].

use crate::action::Button;
use crate::keybind::Keybind;
use crate::keysym::Keysym;
use image::RgbaImage;
use serde::Serialize;

/// One monitor / output exposed by a backend.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct MonitorInfo {
    pub name: String,
    pub width: u32,
    pub height: u32,
    pub scale: f64,
    pub primary: bool,
}

/// What the backend controls, as `info` reports it.
#[derive(Debug, Clone, PartialEq)]
pub struct Screen {
    /// "wlroots", "x11", "fake", ...
    pub backend: &'static str,
    /// The compositor or server ("Hyprland", "sway", "X.Org").
    pub detail: String,
    /// The output's name ("DP-1"), if it has one.
    pub output: Option<String>,
    pub width: u32,
    pub height: u32,
    /// The compositor's HiDPI scale factor for the output (1.0 without one).
    pub scale: f64,
    /// All monitors / outputs known to this backend.
    pub monitors: Vec<MonitorInfo>,
}

fn format_monitors(monitors: &[MonitorInfo]) -> String {
    monitors
        .iter()
        .enumerate()
        .map(|(i, m)| {
            let idx = i + 1;
            let primary = if m.primary { ", primary" } else { "" };
            format!("{idx}: {} ({}x{}{primary})", m.name, m.width, m.height)
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Resolves a monitor selector (`None`, `"auto"`, `"primary"`, `"default"`,
/// exact monitor name, 1-based index, `"display <id>"` / raw display id, or
/// unambiguous case-insensitive substring) to an index into `monitors`.
pub fn select_monitor_index(monitors: &[MonitorInfo], requested: Option<&str>) -> Result<usize, String> {
    if monitors.is_empty() {
        return Err("no monitors available".into());
    }
    let primary = monitors.iter().position(|m| m.primary).unwrap_or(0);
    let req = requested.map(str::trim).unwrap_or("");
    if req.is_empty()
        || req.eq_ignore_ascii_case("auto")
        || req.eq_ignore_ascii_case("primary")
        || req.eq_ignore_ascii_case("default")
    {
        return Ok(primary);
    }
    if let Some(i) = monitors.iter().position(|m| m.name.eq_ignore_ascii_case(req)) {
        return Ok(i);
    }
    if let Ok(n) = req.parse::<usize>() {
        if n >= 1 && n <= monitors.len() {
            return Ok(n - 1);
        }
    }
    let display_name = format!("display {req}");
    if let Some(i) = monitors.iter().position(|m| m.name.eq_ignore_ascii_case(&display_name)) {
        return Ok(i);
    }
    if !req.chars().all(|c| c.is_ascii_digit()) {
        let needle = req.to_ascii_lowercase();
        let matches: Vec<usize> = monitors
            .iter()
            .enumerate()
            .filter(|(_, m)| m.name.to_ascii_lowercase().contains(&needle))
            .map(|(i, _)| i)
            .collect();
        match matches.len() {
            1 => return Ok(matches[0]),
            n if n > 1 => {
                return Err(format!(
                    "monitor {req:?} is ambiguous; available monitors: {}",
                    format_monitors(monitors)
                ));
            }
            _ => {}
        }
    }
    Err(format!("monitor {req:?} not found; available monitors: {}", format_monitors(monitors)))
}

pub trait Backend {
    fn screen(&self) -> Screen;

    /// The whole output, at its real resolution, with the pointer drawn.
    fn capture(&mut self) -> Result<RgbaImage, String>;

    fn move_to(&mut self, x: i32, y: i32) -> Result<(), String>;
    /// Relative pointer motion delta in pixels (+dx right, +dy down), for
    /// pointer-locked apps (e.g. 3D games) that ignore absolute moves.
    fn move_relative(&mut self, dx: f64, dy: f64) -> Result<(), String>;
    fn button(&mut self, button: Button, down: bool) -> Result<(), String>;
    /// Wheel notches: +dy down, +dx right.
    fn scroll(&mut self, dx: i32, dy: i32) -> Result<(), String>;
    /// Presses (in order) or releases (pass them reversed) keys.
    fn keys(&mut self, keys: &[Keysym], down: bool) -> Result<(), String>;
    /// Types text, whatever its characters, independent of the user's layout.
    fn type_text(&mut self, text: &str) -> Result<(), String>;
    /// Releases every key still held: after a failure, and at exit.
    fn release_all(&mut self) -> Result<(), String> {
        Ok(())
    }

    /// Where the pointer is now, if this desktop can tell: the kill switch
    /// compares it with where the helper left it.
    fn cursor(&mut self) -> Result<Option<(i32, i32)>, String>;

    /// Pixel tolerance when comparing the pointer's reported position against
    /// where the helper moved it (scale-aware on HiDPI backends so fractional
    /// or logical-pixel rounding does not trigger false takeovers).
    fn cursor_tolerance(&self) -> i32 {
        2
    }

    /// Returns `true` if the user pressed `keybind` (non-blocking check).
    fn poll_keybind(&mut self, _keybind: &Keybind) -> bool {
        false
    }

    /// Returns `true` if a non-synthetic physical key was pressed by the user,
    /// ignoring keys currently held by the driver (`held`).
    fn poll_user_key(&mut self, _held: &[Keysym]) -> bool {
        false
    }

    /// Resets any input-monitor baseline (draining queued events / updating
    /// held-key baseline between turns).
    fn reset_input_monitor(&mut self) {}

    /// Makes sure everything sent so far has been processed.
    fn sync(&mut self) -> Result<(), String> {
        Ok(())
    }

    /// For the fake backend's test ops ([crate::fake]).
    fn as_fake(&mut self) -> Option<&mut crate::fake::Fake> {
        None
    }
}

/// Draws an arrow pointer with its tip at (x, y): white with a black
/// outline, so it shows on any background. For backends whose capture
/// leaves the pointer out (X11's GetImage).
pub fn draw_pointer(img: &mut RgbaImage, x: i32, y: i32) {
    const SHAPE: [&str; 16] = [
        "X",
        "XX",
        "X.X",
        "X..X",
        "X...X",
        "X....X",
        "X.....X",
        "X......X",
        "X.......X",
        "X........X",
        "X.....XXXXX",
        "X..X..X",
        "X.X X..X",
        "XX  X..X",
        "X    X..X",
        "     XXX",
    ];
    for (dy, row) in SHAPE.iter().enumerate() {
        for (dx, c) in row.chars().enumerate() {
            let colour = match c {
                'X' => [0, 0, 0, 255],
                '.' => [255, 255, 255, 255],
                _ => continue,
            };
            let (px, py) = (x + dx as i32, y + dy as i32);
            if px >= 0 && py >= 0 && (px as u32) < img.width() && (py as u32) < img.height() {
                img.put_pixel(px as u32, py as u32, image::Rgba(colour));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn mon(name: &str, w: u32, h: u32, primary: bool) -> MonitorInfo {
        MonitorInfo { name: name.into(), width: w, height: h, scale: 1.0, primary }
    }

    #[test]
    fn select_monitor_defaults_and_matches() {
        let monitors = vec![
            mon("DP-1", 2560, 1440, false),
            mon("HDMI-A-1", 1920, 1080, true),
            mon("DP-2", 3840, 2160, false),
        ];

        // Defaults select primary (index 1)
        assert_eq!(select_monitor_index(&monitors, None), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("   ")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("auto")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("AUTO")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("primary")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("default")), Ok(1));

        // Exact & case-insensitive name match
        assert_eq!(select_monitor_index(&monitors, Some("DP-1")), Ok(0));
        assert_eq!(select_monitor_index(&monitors, Some("dp-1")), Ok(0));
        assert_eq!(select_monitor_index(&monitors, Some("hdmi-a-1")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some(" DP-2 ")), Ok(2));

        // 1-based index
        assert_eq!(select_monitor_index(&monitors, Some("1")), Ok(0));
        assert_eq!(select_monitor_index(&monitors, Some("2")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("3")), Ok(2));

        // Unambiguous substring
        assert_eq!(select_monitor_index(&monitors, Some("hdmi")), Ok(1));

        // Ambiguous substring lists available monitors
        let err = select_monitor_index(&monitors, Some("DP")).unwrap_err();
        assert!(err.contains("ambiguous"), "{err}");
        assert!(err.contains("DP-1"), "{err}");
        assert!(err.contains("HDMI-A-1"), "{err}");
        assert!(err.contains("DP-2"), "{err}");

        // Invalid name / out-of-range index lists available monitors
        let err = select_monitor_index(&monitors, Some("VGA-1")).unwrap_err();
        assert!(err.contains("not found"), "{err}");
        assert!(err.contains("DP-1"), "{err}");
        assert!(err.contains("HDMI-A-1"), "{err}");

        let err = select_monitor_index(&monitors, Some("0")).unwrap_err();
        assert!(err.contains("not found"), "{err}");
        let err = select_monitor_index(&monitors, Some("4")).unwrap_err();
        assert!(err.contains("not found"), "{err}");
    }

    #[test]
    fn select_monitor_no_primary_falls_back_to_first() {
        let monitors = vec![mon("eDP-1", 1920, 1200, false), mon("DP-1", 2560, 1440, false)];
        assert_eq!(select_monitor_index(&monitors, None), Ok(0));
        assert_eq!(select_monitor_index(&monitors, Some("primary")), Ok(0));
        assert!(select_monitor_index(&[], None).is_err());
    }

    #[test]
    fn select_monitor_macos_display_ids() {
        let monitors = vec![
            mon("display 69733248", 3024, 1964, true),
            mon("display 72491234", 3840, 2160, false),
        ];
        assert_eq!(select_monitor_index(&monitors, Some("1")), Ok(0));
        assert_eq!(select_monitor_index(&monitors, Some("2")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("display 72491234")), Ok(1));
        assert_eq!(select_monitor_index(&monitors, Some("DISPLAY 69733248")), Ok(0));
        assert_eq!(select_monitor_index(&monitors, Some("72491234")), Ok(1));
        // Out-of-range index "3" must NOT substring-match "display 69733248"
        let err = select_monitor_index(&monitors, Some("3")).unwrap_err();
        assert!(err.contains("not found"), "{err}");
        assert!(err.contains("display 69733248"), "{err}");
        assert!(err.contains("display 72491234"), "{err}");
    }
}
