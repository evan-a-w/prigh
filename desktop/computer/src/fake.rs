//! An in-memory desktop for tests (`--backend fake`): a framebuffer with a
//! pointer drawn on it, and a log of the input it was given, in real
//! pixels. `fake_user_move` moves its pointer as a user would, to test the
//! kill switch.

use crate::action::Button;
use crate::backend::{draw_pointer, select_monitor_index, Backend, MonitorInfo, Screen};
use crate::keybind::Keybind;
use crate::keysym::{xkb_name, Keysym};
use image::{Rgba, RgbaImage};

pub struct Fake {
    output: String,
    monitors: Vec<MonitorInfo>,
    width: u32,
    height: u32,
    pub scale: f64,
    pointer: (i32, i32),
    /// Simulated compositor rounding offset applied when `move_to` runs
    /// (for testing HiDPI/fractional scale truncation without false positives).
    pub cursor_offset: (i32, i32),
    /// Where buttons went down, drawn as dots.
    marks: Vec<(i32, i32)>,
    pub log: Vec<String>,
    held: Vec<Keysym>,
    /// A key the fake fails to press, to test what a failure leaves held.
    pub refuse: Option<Keysym>,
    /// Simulated physical user key press pending for `poll_user_key`.
    pending_user_key: bool,
    /// Simulated keybind press pending for `poll_keybind`:
    /// `None` = nothing, `Some(None)` = matches any configured keybind,
    /// `Some(Some(kb))` = matches only `kb`.
    pending_keybind: Option<Option<Keybind>>,
}

impl Fake {
    pub fn new(width: u32, height: u32, monitor: Option<&str>) -> Result<Fake, String> {
        let monitors = vec![
            MonitorInfo { name: "fake-1".into(), width, height, scale: 1.0, primary: true },
            MonitorInfo { name: "fake-2".into(), width, height, scale: 1.0, primary: false },
        ];
        let idx = select_monitor_index(&monitors, monitor)?;
        let output = monitors[idx].name.clone();
        Ok(Fake {
            output,
            monitors,
            width,
            height,
            scale: 1.0,
            pointer: (width as i32 / 2, height as i32 / 2),
            cursor_offset: (0, 0),
            marks: Vec::new(),
            log: Vec::new(),
            held: Vec::new(),
            refuse: None,
            pending_user_key: false,
            pending_keybind: None,
        })
    }

    pub fn user_move(&mut self, x: i32, y: i32) {
        self.pointer = (x, y);
        self.log.push(format!("user moved to {x},{y}"));
    }

    pub fn user_key(&mut self) {
        self.pending_user_key = true;
        self.log.push("user pressed key".into());
    }

    pub fn trigger_keybind(&mut self, keybind: Option<Keybind>) {
        self.pending_keybind = Some(keybind);
        match keybind {
            Some(kb) => self.log.push(format!("user pressed keybind {}", kb.display())),
            None => self.log.push("user pressed keybind".into()),
        }
    }
}

impl Backend for Fake {
    fn screen(&self) -> Screen {
        let monitors = self
            .monitors
            .iter()
            .map(|m| {
                let mut m = m.clone();
                if m.name == self.output {
                    m.scale = self.scale;
                }
                m
            })
            .collect();
        Screen {
            backend: "fake",
            detail: "in-memory framebuffer".into(),
            output: Some(self.output.clone()),
            width: self.width,
            height: self.height,
            scale: self.scale,
            monitors,
        }
    }

    fn capture(&mut self) -> Result<RgbaImage, String> {
        let mut img = RgbaImage::from_fn(self.width, self.height, |x, y| {
            // a "window" in the middle of a grey desktop
            if x > self.width / 4 && x < self.width * 3 / 4 && y > self.height / 4 && y < self.height * 3 / 4 {
                Rgba([250, 250, 250, 255])
            } else {
                Rgba([90, 110, 130, 255])
            }
        });
        for &(mx, my) in &self.marks {
            for dy in -3..=3 {
                for dx in -3..=3 {
                    let (px, py) = (mx + dx, my + dy);
                    if px >= 0 && py >= 0 && (px as u32) < self.width && (py as u32) < self.height {
                        img.put_pixel(px as u32, py as u32, Rgba([220, 40, 40, 255]));
                    }
                }
            }
        }
        draw_pointer(&mut img, self.pointer.0, self.pointer.1);
        Ok(img)
    }

    fn move_to(&mut self, x: i32, y: i32) -> Result<(), String> {
        self.pointer = (x + self.cursor_offset.0, y + self.cursor_offset.1);
        self.log.push(format!("move {x},{y}"));
        Ok(())
    }

    fn move_relative(&mut self, dx: f64, dy: f64) -> Result<(), String> {
        let rx = dx.round() as i32;
        let ry = dy.round() as i32;
        let max_x = self.width.saturating_sub(1) as i32;
        let max_y = self.height.saturating_sub(1) as i32;
        self.pointer = ((self.pointer.0 + rx).clamp(0, max_x), (self.pointer.1 + ry).clamp(0, max_y));
        self.log.push(format!("move_relative({rx}, {ry})"));
        Ok(())
    }

    fn button(&mut self, button: Button, down: bool) -> Result<(), String> {
        if down {
            self.marks.push(self.pointer);
        }
        self.log.push(format!("button {} {}", button.name(), if down { "down" } else { "up" }));
        Ok(())
    }

    fn scroll(&mut self, dx: i32, dy: i32) -> Result<(), String> {
        self.log.push(format!("scroll {dx},{dy}"));
        Ok(())
    }

    fn keys(&mut self, keys: &[Keysym], down: bool) -> Result<(), String> {
        let names: Vec<String> = keys.iter().map(|k| xkb_name(*k)).collect();
        self.log.push(format!("key {} {}", names.join("+"), if down { "down" } else { "up" }));
        for &k in keys {
            if !down {
                if let Some(i) = self.held.iter().rposition(|h| *h == k) {
                    self.held.remove(i);
                }
            } else if self.refuse == Some(k) {
                return Err(format!("the fake refuses {}", xkb_name(k)));
            } else {
                self.held.push(k);
            }
        }
        Ok(())
    }

    fn release_all(&mut self) -> Result<(), String> {
        if !self.held.is_empty() {
            let names: Vec<String> = self.held.iter().rev().map(|k| xkb_name(*k)).collect();
            self.log.push(format!("released {}", names.join("+")));
            self.held.clear();
        }
        Ok(())
    }

    fn type_text(&mut self, text: &str) -> Result<(), String> {
        self.log.push(format!("text {text}"));
        Ok(())
    }

    fn cursor(&mut self) -> Result<Option<(i32, i32)>, String> {
        Ok(Some(self.pointer))
    }

    fn cursor_tolerance(&self) -> i32 {
        (self.scale.ceil() as i32).max(2)
    }

    fn poll_keybind(&mut self, keybind: &Keybind) -> bool {
        match self.pending_keybind {
            Some(None) => {
                self.pending_keybind = None;
                true
            }
            Some(Some(kb)) if kb == *keybind => {
                self.pending_keybind = None;
                true
            }
            _ => false,
        }
    }

    fn poll_user_key(&mut self, _held: &[Keysym]) -> bool {
        std::mem::take(&mut self.pending_user_key)
    }

    fn reset_input_monitor(&mut self) {
        self.pending_user_key = false;
        self.pending_keybind = None;
    }

    fn as_fake(&mut self) -> Option<&mut Fake> {
        Some(self)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn move_relative_clamps_and_logs() {
        let mut fake = Fake::new(100, 80, None).unwrap();
        assert_eq!(fake.cursor().unwrap(), Some((50, 40)));
        fake.move_relative(20.4, -10.6).unwrap();
        assert_eq!(fake.cursor().unwrap(), Some((70, 29)));
        fake.move_relative(500.0, -500.0).unwrap();
        assert_eq!(fake.cursor().unwrap(), Some((99, 0)));
        fake.move_relative(-500.0, 500.0).unwrap();
        assert_eq!(fake.cursor().unwrap(), Some((0, 79)));
        assert_eq!(
            fake.log,
            vec!["move_relative(20, -11)", "move_relative(500, -500)", "move_relative(-500, 500)"]
        );
    }
}
