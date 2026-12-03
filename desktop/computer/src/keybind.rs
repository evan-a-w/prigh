//! Human-readable keybinds (like `"Ctrl+Shift+Escape"`, `"Alt+F12"`,
//! `"Super+Escape"`, `"Escape"`) for stopping computer use, with platform
//! keycode matching helpers for Linux evdev, X11, Windows, and macOS.

use std::fmt;

/// The default emergency stop keybind.
pub const DEFAULT_STOP_KEYBIND: &str = "Ctrl+Shift+Escape";

#[derive(Debug, Default, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Modifiers {
    pub ctrl: bool,
    pub shift: bool,
    pub alt: bool,
    pub super_: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Key {
    /// Lowercase ASCII letter `'a'..='z'` or digit `'0'..='9'`.
    Char(char),
    Escape,
    /// Function key 1..=12.
    F(u8),
    Space,
    Tab,
    Enter,
    Backspace,
    Pause,
    Break,
    End,
    Home,
    Delete,
    Insert,
    ScrollLock,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct Keybind {
    pub modifiers: Modifiers,
    pub key: Key,
}

// Linux evdev modifier codes (linux/input-event-codes.h).
pub const EVDEV_CTRL: [u16; 2] = [29, 97]; // KEY_LEFTCTRL, KEY_RIGHTCTRL
pub const EVDEV_SHIFT: [u16; 2] = [42, 54]; // KEY_LEFTSHIFT, KEY_RIGHTSHIFT
pub const EVDEV_ALT: [u16; 2] = [56, 100]; // KEY_LEFTALT, KEY_RIGHTALT
pub const EVDEV_SUPER: [u16; 2] = [125, 126]; // KEY_LEFTMETA, KEY_RIGHTMETA

// X11 modifier keysyms.
pub const X11_CTRL: [u32; 2] = [0xffe3, 0xffe4]; // Control_L, Control_R
pub const X11_SHIFT: [u32; 2] = [0xffe1, 0xffe2]; // Shift_L, Shift_R
pub const X11_ALT: [u32; 2] = [0xffe9, 0xffea]; // Alt_L, Alt_R
pub const X11_SUPER: [u32; 2] = [0xffeb, 0xffec]; // Super_L, Super_R

// Windows virtual-key codes for modifiers.
pub const WIN_CTRL: [u16; 3] = [0x11, 0xa2, 0xa3]; // VK_CONTROL, VK_LCONTROL, VK_RCONTROL
pub const WIN_SHIFT: [u16; 3] = [0x10, 0xa0, 0xa1]; // VK_SHIFT, VK_LSHIFT, VK_RSHIFT
pub const WIN_ALT: [u16; 3] = [0x12, 0xa4, 0xa5]; // VK_MENU, VK_LMENU, VK_RMENU
pub const WIN_SUPER: [u16; 2] = [0x5b, 0x5c]; // VK_LWIN, VK_RWIN

// macOS Carbon / CoreGraphics CGKeyCode values for modifiers.
pub const MAC_CTRL: [u16; 2] = [0x3b, 0x3e]; // kVK_Control, kVK_RightControl
pub const MAC_SHIFT: [u16; 2] = [0x38, 0x3c]; // kVK_Shift, kVK_RightShift
pub const MAC_ALT: [u16; 2] = [0x3a, 0x3d]; // kVK_Option, kVK_RightOption
pub const MAC_SUPER: [u16; 2] = [0x37, 0x36]; // kVK_Command, kVK_RightCommand

impl Key {
    fn parse(token: &str) -> Option<Key> {
        let lower = token.to_ascii_lowercase();
        let mut chars = lower.chars();
        if let (Some(c), None) = (chars.next(), chars.next()) {
            if c.is_ascii_lowercase() || c.is_ascii_digit() {
                return Some(Key::Char(c));
            }
            return None;
        }
        if let Some(rest) = lower.strip_prefix('f') {
            if let Ok(n) = rest.parse::<u8>() {
                if (1..=12).contains(&n) {
                    return Some(Key::F(n));
                }
            }
        }
        match lower.as_str() {
            "escape" | "esc" => Some(Key::Escape),
            "space" | "spacebar" => Some(Key::Space),
            "tab" => Some(Key::Tab),
            "enter" | "return" => Some(Key::Enter),
            "backspace" | "bksp" => Some(Key::Backspace),
            "pause" => Some(Key::Pause),
            "break" => Some(Key::Break),
            "end" => Some(Key::End),
            "home" => Some(Key::Home),
            "delete" | "del" => Some(Key::Delete),
            "insert" | "ins" => Some(Key::Insert),
            "scrolllock" | "scroll_lock" => Some(Key::ScrollLock),
            _ => None,
        }
    }

    pub fn display(self) -> String {
        match self {
            Key::Char(c) => c.to_ascii_uppercase().to_string(),
            Key::Escape => "Escape".into(),
            Key::F(n) => format!("F{n}"),
            Key::Space => "Space".into(),
            Key::Tab => "Tab".into(),
            Key::Enter => "Enter".into(),
            Key::Backspace => "Backspace".into(),
            Key::Pause => "Pause".into(),
            Key::Break => "Break".into(),
            Key::End => "End".into(),
            Key::Home => "Home".into(),
            Key::Delete => "Delete".into(),
            Key::Insert => "Insert".into(),
            Key::ScrollLock => "ScrollLock".into(),
        }
    }

    /// Linux evdev keycodes (`linux/input-event-codes.h`) for this key.
    pub fn evdev_codes(self) -> &'static [u16] {
        match self {
            Key::Escape => &[1],
            Key::Char('1') => &[2],
            Key::Char('2') => &[3],
            Key::Char('3') => &[4],
            Key::Char('4') => &[5],
            Key::Char('5') => &[6],
            Key::Char('6') => &[7],
            Key::Char('7') => &[8],
            Key::Char('8') => &[9],
            Key::Char('9') => &[10],
            Key::Char('0') => &[11],
            Key::Backspace => &[14],
            Key::Tab => &[15],
            Key::Char('q') => &[16],
            Key::Char('w') => &[17],
            Key::Char('e') => &[18],
            Key::Char('r') => &[19],
            Key::Char('t') => &[20],
            Key::Char('y') => &[21],
            Key::Char('u') => &[22],
            Key::Char('i') => &[23],
            Key::Char('o') => &[24],
            Key::Char('p') => &[25],
            Key::Enter => &[28, 96], // KEY_ENTER, KEY_KPENTER
            Key::Char('a') => &[30],
            Key::Char('s') => &[31],
            Key::Char('d') => &[32],
            Key::Char('f') => &[33],
            Key::Char('g') => &[34],
            Key::Char('h') => &[35],
            Key::Char('j') => &[36],
            Key::Char('k') => &[37],
            Key::Char('l') => &[38],
            Key::Char('z') => &[44],
            Key::Char('x') => &[45],
            Key::Char('c') => &[46],
            Key::Char('v') => &[47],
            Key::Char('b') => &[48],
            Key::Char('n') => &[49],
            Key::Char('m') => &[50],
            Key::Space => &[57],
            Key::F(1) => &[59],
            Key::F(2) => &[60],
            Key::F(3) => &[61],
            Key::F(4) => &[62],
            Key::F(5) => &[63],
            Key::F(6) => &[64],
            Key::F(7) => &[65],
            Key::F(8) => &[66],
            Key::F(9) => &[67],
            Key::F(10) => &[68],
            Key::ScrollLock => &[70],
            Key::F(11) => &[87],
            Key::F(12) => &[88],
            Key::Home => &[102],
            Key::End => &[107],
            Key::Insert => &[110],
            Key::Delete => &[111],
            Key::Pause => &[119],
            Key::Break => &[411, 119], // KEY_BREAK, KEY_PAUSE
            Key::Char(_) | Key::F(_) => &[],
        }
    }

    /// X11 keysyms for this key.
    pub fn x11_keysyms(self) -> &'static [u32] {
        match self {
            Key::Char('a') => &[b'a' as u32, b'A' as u32],
            Key::Char('b') => &[b'b' as u32, b'B' as u32],
            Key::Char('c') => &[b'c' as u32, b'C' as u32],
            Key::Char('d') => &[b'd' as u32, b'D' as u32],
            Key::Char('e') => &[b'e' as u32, b'E' as u32],
            Key::Char('f') => &[b'f' as u32, b'F' as u32],
            Key::Char('g') => &[b'g' as u32, b'G' as u32],
            Key::Char('h') => &[b'h' as u32, b'H' as u32],
            Key::Char('i') => &[b'i' as u32, b'I' as u32],
            Key::Char('j') => &[b'j' as u32, b'J' as u32],
            Key::Char('k') => &[b'k' as u32, b'K' as u32],
            Key::Char('l') => &[b'l' as u32, b'L' as u32],
            Key::Char('m') => &[b'm' as u32, b'M' as u32],
            Key::Char('n') => &[b'n' as u32, b'N' as u32],
            Key::Char('o') => &[b'o' as u32, b'O' as u32],
            Key::Char('p') => &[b'p' as u32, b'P' as u32],
            Key::Char('q') => &[b'q' as u32, b'Q' as u32],
            Key::Char('r') => &[b'r' as u32, b'R' as u32],
            Key::Char('s') => &[b's' as u32, b'S' as u32],
            Key::Char('t') => &[b't' as u32, b'T' as u32],
            Key::Char('u') => &[b'u' as u32, b'U' as u32],
            Key::Char('v') => &[b'v' as u32, b'V' as u32],
            Key::Char('w') => &[b'w' as u32, b'W' as u32],
            Key::Char('x') => &[b'x' as u32, b'X' as u32],
            Key::Char('y') => &[b'y' as u32, b'Y' as u32],
            Key::Char('z') => &[b'z' as u32, b'Z' as u32],
            Key::Char('0') => &[b'0' as u32],
            Key::Char('1') => &[b'1' as u32],
            Key::Char('2') => &[b'2' as u32],
            Key::Char('3') => &[b'3' as u32],
            Key::Char('4') => &[b'4' as u32],
            Key::Char('5') => &[b'5' as u32],
            Key::Char('6') => &[b'6' as u32],
            Key::Char('7') => &[b'7' as u32],
            Key::Char('8') => &[b'8' as u32],
            Key::Char('9') => &[b'9' as u32],
            Key::Escape => &[0xff1b],
            Key::F(1) => &[0xffbe],
            Key::F(2) => &[0xffbf],
            Key::F(3) => &[0xffc0],
            Key::F(4) => &[0xffc1],
            Key::F(5) => &[0xffc2],
            Key::F(6) => &[0xffc3],
            Key::F(7) => &[0xffc4],
            Key::F(8) => &[0xffc5],
            Key::F(9) => &[0xffc6],
            Key::F(10) => &[0xffc7],
            Key::F(11) => &[0xffc8],
            Key::F(12) => &[0xffc9],
            Key::Space => &[0x0020],
            Key::Tab => &[0xff09],
            Key::Enter => &[0xff0d, 0xff8d], // Return, KP_Enter
            Key::Backspace => &[0xff08],
            Key::Pause => &[0xff13],
            Key::Break => &[0xff6b, 0xff13], // Break, Pause
            Key::End => &[0xff57],
            Key::Home => &[0xff50],
            Key::Delete => &[0xffff],
            Key::Insert => &[0xff63],
            Key::ScrollLock => &[0xff14],
            Key::Char(_) | Key::F(_) => &[],
        }
    }

    /// Windows virtual-key (`VK_*`) codes for this key.
    pub fn windows_vks(self) -> &'static [u16] {
        match self {
            Key::Char('a') => &[0x41],
            Key::Char('b') => &[0x42],
            Key::Char('c') => &[0x43],
            Key::Char('d') => &[0x44],
            Key::Char('e') => &[0x45],
            Key::Char('f') => &[0x46],
            Key::Char('g') => &[0x47],
            Key::Char('h') => &[0x48],
            Key::Char('i') => &[0x49],
            Key::Char('j') => &[0x4a],
            Key::Char('k') => &[0x4b],
            Key::Char('l') => &[0x4c],
            Key::Char('m') => &[0x4d],
            Key::Char('n') => &[0x4e],
            Key::Char('o') => &[0x4f],
            Key::Char('p') => &[0x50],
            Key::Char('q') => &[0x51],
            Key::Char('r') => &[0x52],
            Key::Char('s') => &[0x53],
            Key::Char('t') => &[0x54],
            Key::Char('u') => &[0x55],
            Key::Char('v') => &[0x56],
            Key::Char('w') => &[0x57],
            Key::Char('x') => &[0x58],
            Key::Char('y') => &[0x59],
            Key::Char('z') => &[0x5a],
            Key::Char('0') => &[0x30],
            Key::Char('1') => &[0x31],
            Key::Char('2') => &[0x32],
            Key::Char('3') => &[0x33],
            Key::Char('4') => &[0x34],
            Key::Char('5') => &[0x35],
            Key::Char('6') => &[0x36],
            Key::Char('7') => &[0x37],
            Key::Char('8') => &[0x38],
            Key::Char('9') => &[0x39],
            Key::Escape => &[0x1b],
            Key::F(1) => &[0x70],
            Key::F(2) => &[0x71],
            Key::F(3) => &[0x72],
            Key::F(4) => &[0x73],
            Key::F(5) => &[0x74],
            Key::F(6) => &[0x75],
            Key::F(7) => &[0x76],
            Key::F(8) => &[0x77],
            Key::F(9) => &[0x78],
            Key::F(10) => &[0x79],
            Key::F(11) => &[0x7a],
            Key::F(12) => &[0x7b],
            Key::Space => &[0x20],
            Key::Tab => &[0x09],
            Key::Enter => &[0x0d],
            Key::Backspace => &[0x08],
            Key::Pause => &[0x13],
            Key::Break => &[0x03, 0x13], // VK_CANCEL, VK_PAUSE
            Key::End => &[0x23],
            Key::Home => &[0x24],
            Key::Delete => &[0x2e],
            Key::Insert => &[0x2d],
            Key::ScrollLock => &[0x91],
            Key::Char(_) | Key::F(_) => &[],
        }
    }

    /// macOS CoreGraphics (`CGKeyCode` / `kVK_*`) codes for this key.
    pub fn macos_keycodes(self) -> &'static [u16] {
        match self {
            Key::Char('a') => &[0x00],
            Key::Char('s') => &[0x01],
            Key::Char('d') => &[0x02],
            Key::Char('f') => &[0x03],
            Key::Char('h') => &[0x04],
            Key::Char('g') => &[0x05],
            Key::Char('z') => &[0x06],
            Key::Char('x') => &[0x07],
            Key::Char('c') => &[0x08],
            Key::Char('v') => &[0x09],
            Key::Char('b') => &[0x0b],
            Key::Char('q') => &[0x0c],
            Key::Char('w') => &[0x0d],
            Key::Char('e') => &[0x0e],
            Key::Char('r') => &[0x0f],
            Key::Char('y') => &[0x10],
            Key::Char('t') => &[0x11],
            Key::Char('1') => &[0x12],
            Key::Char('2') => &[0x13],
            Key::Char('3') => &[0x14],
            Key::Char('4') => &[0x15],
            Key::Char('6') => &[0x16],
            Key::Char('5') => &[0x17],
            Key::Char('9') => &[0x19],
            Key::Char('7') => &[0x1a],
            Key::Char('8') => &[0x1c],
            Key::Char('0') => &[0x1d],
            Key::Char('o') => &[0x1f],
            Key::Char('u') => &[0x20],
            Key::Char('i') => &[0x22],
            Key::Char('p') => &[0x23],
            Key::Enter => &[0x24, 0x4c], // Return, KP Enter
            Key::Char('l') => &[0x25],
            Key::Char('j') => &[0x26],
            Key::Char('k') => &[0x28],
            Key::Char('n') => &[0x2d],
            Key::Char('m') => &[0x2e],
            Key::Tab => &[0x30],
            Key::Space => &[0x31],
            Key::Backspace => &[0x33],
            Key::Escape => &[0x35],
            Key::F(5) => &[0x60],
            Key::F(6) => &[0x61],
            Key::F(7) => &[0x62],
            Key::F(3) => &[0x63],
            Key::F(8) => &[0x64],
            Key::F(9) => &[0x65],
            Key::F(11) => &[0x67],
            Key::ScrollLock => &[0x6b], // F14 (PC ScrollLock on macOS)
            Key::F(10) => &[0x6d],
            Key::F(12) => &[0x6f],
            Key::Pause | Key::Break => &[0x71], // F15 (PC Pause/Break on macOS)
            Key::Insert => &[0x72],
            Key::Home => &[0x73],
            Key::Delete => &[0x75],
            Key::F(4) => &[0x76],
            Key::End => &[0x77],
            Key::F(2) => &[0x78],
            Key::F(1) => &[0x7a],
            Key::Char(_) | Key::F(_) => &[],
        }
    }
}

impl Keybind {
    /// Default stop keybind (`Ctrl+Shift+Escape`).
    pub fn default_stop() -> Keybind {
        Keybind {
            modifiers: Modifiers { ctrl: true, shift: true, alt: false, super_: false },
            key: Key::Escape,
        }
    }

    /// Parses a human-readable keybind string like `"Ctrl+Shift+Escape"`,
    /// `"Alt+F12"`, `"Super+Escape"`, `"Escape"`, or `"Ctrl+Alt+X"`.
    pub fn parse(s: &str) -> Result<Keybind, String> {
        let trimmed = s.trim();
        if trimmed.is_empty() {
            return Err("empty keybind: expected something like \"Ctrl+Shift+Escape\" or \"Alt+F12\"".into());
        }
        let mut modifiers = Modifiers::default();
        let mut key: Option<Key> = None;

        for raw in trimmed.split('+') {
            let tok = raw.trim();
            if tok.is_empty() {
                return Err(format!("invalid keybind {s:?}: empty key name around '+'"));
            }
            match tok.to_ascii_lowercase().as_str() {
                "ctrl" | "control" => {
                    if modifiers.ctrl {
                        return Err(format!("invalid keybind {s:?}: duplicate Ctrl modifier"));
                    }
                    modifiers.ctrl = true;
                }
                "shift" => {
                    if modifiers.shift {
                        return Err(format!("invalid keybind {s:?}: duplicate Shift modifier"));
                    }
                    modifiers.shift = true;
                }
                "alt" | "option" | "opt" => {
                    if modifiers.alt {
                        return Err(format!("invalid keybind {s:?}: duplicate Alt modifier"));
                    }
                    modifiers.alt = true;
                }
                "super" | "meta" | "cmd" | "command" | "win" | "windows" => {
                    if modifiers.super_ {
                        return Err(format!("invalid keybind {s:?}: duplicate Super modifier"));
                    }
                    modifiers.super_ = true;
                }
                _ => {
                    let parsed = Key::parse(tok).ok_or_else(|| {
                        format!(
                            "unknown key {tok:?} in keybind {s:?}: use modifiers (Ctrl, Shift, Alt, Super) and a key \
                             (A-Z, 0-9, Escape, F1-F12, Space, Tab, Enter, Backspace, Pause, Break, End, Home, Delete, \
                             Insert, ScrollLock)"
                        )
                    })?;
                    if key.is_some() {
                        return Err(format!("invalid keybind {s:?}: expected only one non-modifier key"));
                    }
                    key = Some(parsed);
                }
            }
        }

        let key = key.ok_or_else(|| {
            format!("invalid keybind {s:?}: missing non-modifier key (e.g. \"Ctrl+Shift+Escape\")")
        })?;
        Ok(Keybind { modifiers, key })
    }

    /// Canonical display string, e.g. `"Ctrl+Shift+Escape"`.
    pub fn display(&self) -> String {
        let mut parts: Vec<String> = Vec::with_capacity(5);
        if self.modifiers.ctrl {
            parts.push("Ctrl".into());
        }
        if self.modifiers.shift {
            parts.push("Shift".into());
        }
        if self.modifiers.alt {
            parts.push("Alt".into());
        }
        if self.modifiers.super_ {
            parts.push("Super".into());
        }
        parts.push(self.key.display());
        parts.join("+")
    }

    /// Checks whether the current Linux evdev pressed-key state matches this keybind.
    pub fn matches_evdev(&self, is_down: impl Fn(u16) -> bool) -> bool {
        let mods = evdev_modifiers(&is_down);
        mods == self.modifiers && self.key.evdev_codes().iter().any(|&c| is_down(c))
    }

    /// Checks whether an evdev key-press event `(modifiers_held, evdev_code)` matches this keybind.
    pub fn matches_evdev_event(&self, mods: Modifiers, evdev_code: u16) -> bool {
        mods == self.modifiers && self.key.evdev_codes().contains(&evdev_code)
    }

    /// Checks whether the current X11 keysym pressed state matches this keybind.
    pub fn matches_x11(&self, is_keysym_down: impl Fn(u32) -> bool) -> bool {
        let mods = Modifiers {
            ctrl: X11_CTRL.iter().any(|&s| is_keysym_down(s)),
            shift: X11_SHIFT.iter().any(|&s| is_keysym_down(s)),
            alt: X11_ALT.iter().any(|&s| is_keysym_down(s)),
            super_: X11_SUPER.iter().any(|&s| is_keysym_down(s)),
        };
        mods == self.modifiers && self.key.x11_keysyms().iter().any(|&s| is_keysym_down(s))
    }

    /// Checks whether the current Windows VK pressed state matches this keybind.
    pub fn matches_windows(&self, is_vk_down: impl Fn(u16) -> bool) -> bool {
        let mods = Modifiers {
            ctrl: WIN_CTRL.iter().any(|&v| is_vk_down(v)),
            shift: WIN_SHIFT.iter().any(|&v| is_vk_down(v)),
            alt: WIN_ALT.iter().any(|&v| is_vk_down(v)),
            super_: WIN_SUPER.iter().any(|&v| is_vk_down(v)),
        };
        mods == self.modifiers && self.key.windows_vks().iter().any(|&v| is_vk_down(v))
    }

    /// Checks whether the current macOS `CGKeyCode` pressed state matches this keybind.
    pub fn matches_macos(&self, is_code_down: impl Fn(u16) -> bool) -> bool {
        let mods = Modifiers {
            ctrl: MAC_CTRL.iter().any(|&c| is_code_down(c)),
            shift: MAC_SHIFT.iter().any(|&c| is_code_down(c)),
            alt: MAC_ALT.iter().any(|&c| is_code_down(c)),
            super_: MAC_SUPER.iter().any(|&c| is_code_down(c)),
        };
        mods == self.modifiers && self.key.macos_keycodes().iter().any(|&c| is_code_down(c))
    }
}

impl fmt::Display for Keybind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.display())
    }
}

/// Derives active modifiers from a Linux evdev pressed-key predicate.
pub fn evdev_modifiers(is_down: impl Fn(u16) -> bool) -> Modifiers {
    Modifiers {
        ctrl: EVDEV_CTRL.iter().any(|&c| is_down(c)),
        shift: EVDEV_SHIFT.iter().any(|&c| is_down(c)),
        alt: EVDEV_ALT.iter().any(|&c| is_down(c)),
        super_: EVDEV_SUPER.iter().any(|&c| is_down(c)),
    }
}

/// Checks whether X11 keycode `kc` is set in an `XQueryKeymap` 32-byte bitmask.
pub fn x11_keymap_has(keymap: &[u8; 32], kc: u8) -> bool {
    (keymap[(kc / 8) as usize] & (1 << (kc % 8))) != 0
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_and_normalizes() {
        assert_eq!(Keybind::parse("Ctrl+Shift+Escape").unwrap(), Keybind::default_stop());
        assert_eq!(Keybind::parse("Ctrl+Shift+Escape").unwrap().display(), "Ctrl+Shift+Escape");
        assert_eq!(Keybind::parse("shift+control+esc").unwrap().display(), "Ctrl+Shift+Escape");
        assert_eq!(Keybind::parse("  alt + f12  ").unwrap().display(), "Alt+F12");
        assert_eq!(Keybind::parse("option+f1").unwrap().display(), "Alt+F1");
        assert_eq!(Keybind::parse("Super+Escape").unwrap().display(), "Super+Escape");
        assert_eq!(Keybind::parse("cmd+escape").unwrap().display(), "Super+Escape");
        assert_eq!(Keybind::parse("win+meta").unwrap_err().contains("duplicate Super"), true);
        assert_eq!(Keybind::parse("Escape").unwrap().display(), "Escape");
        assert_eq!(Keybind::parse("Ctrl+Alt+x").unwrap().display(), "Ctrl+Alt+X");
        assert_eq!(Keybind::parse("meta+ctrl+alt+shift+0").unwrap().display(), "Ctrl+Shift+Alt+Super+0");
    }

    #[test]
    fn parses_all_supported_keys() {
        for c in 'a'..='z' {
            let kb = Keybind::parse(&c.to_string()).unwrap();
            assert_eq!(kb.display(), c.to_ascii_uppercase().to_string());
            assert!(!kb.key.evdev_codes().is_empty(), "{c}");
            assert!(!kb.key.x11_keysyms().is_empty(), "{c}");
            assert!(!kb.key.windows_vks().is_empty(), "{c}");
            assert!(!kb.key.macos_keycodes().is_empty(), "{c}");
        }
        for c in '0'..='9' {
            let kb = Keybind::parse(&c.to_string()).unwrap();
            assert_eq!(kb.display(), c.to_string());
            assert!(!kb.key.evdev_codes().is_empty(), "{c}");
            assert!(!kb.key.x11_keysyms().is_empty(), "{c}");
            assert!(!kb.key.windows_vks().is_empty(), "{c}");
            assert!(!kb.key.macos_keycodes().is_empty(), "{c}");
        }
        for n in 1..=12 {
            let s = format!("f{n}");
            let kb = Keybind::parse(&s).unwrap();
            assert_eq!(kb.display(), format!("F{n}"));
            assert!(!kb.key.evdev_codes().is_empty(), "{s}");
            assert!(!kb.key.x11_keysyms().is_empty(), "{s}");
            assert!(!kb.key.windows_vks().is_empty(), "{s}");
            assert!(!kb.key.macos_keycodes().is_empty(), "{s}");
        }
        let named = [
            ("escape", "Escape"),
            ("esc", "Escape"),
            ("space", "Space"),
            ("tab", "Tab"),
            ("enter", "Enter"),
            ("return", "Enter"),
            ("backspace", "Backspace"),
            ("pause", "Pause"),
            ("break", "Break"),
            ("end", "End"),
            ("home", "Home"),
            ("delete", "Delete"),
            ("insert", "Insert"),
            ("scrolllock", "ScrollLock"),
            ("scroll_lock", "ScrollLock"),
        ];
        for (input, expected) in named {
            let kb = Keybind::parse(input).unwrap();
            assert_eq!(kb.display(), expected);
            assert!(!kb.key.evdev_codes().is_empty(), "{input}");
            assert!(!kb.key.x11_keysyms().is_empty(), "{input}");
            assert!(!kb.key.windows_vks().is_empty(), "{input}");
            assert!(!kb.key.macos_keycodes().is_empty(), "{input}");
        }
    }

    #[test]
    fn rejects_invalid_keybinds() {
        for bad in [
            "",
            "   ",
            "Ctrl",
            "Ctrl+Shift",
            "Ctrl+",
            "+Escape",
            "Ctrl++Escape",
            "A+B",
            "Ctrl+A+B",
            "Ctrl+Ctrl+A",
            "Alt+Option+F1",
            "F0",
            "F13",
            "Ctrl+Bogus",
            "!",
        ] {
            assert!(Keybind::parse(bad).is_err(), "expected {bad:?} to fail");
        }
    }

    #[test]
    fn matches_platforms() {
        let kb = Keybind::parse("Ctrl+Shift+Escape").unwrap();

        // Linux evdev (left or right ctrl/shift)
        assert!(kb.matches_evdev(|c| matches!(c, 29 | 42 | 1)));
        assert!(kb.matches_evdev(|c| matches!(c, 97 | 54 | 1)));
        assert!(!kb.matches_evdev(|c| matches!(c, 29 | 1))); // missing shift
        assert!(!kb.matches_evdev(|c| matches!(c, 29 | 42 | 56 | 1))); // extra alt
        assert!(!kb.matches_evdev(|c| matches!(c, 29 | 42 | 30))); // wrong key (A)

        // X11
        assert!(kb.matches_x11(|s| matches!(s, 0xffe3 | 0xffe1 | 0xff1b)));
        assert!(kb.matches_x11(|s| matches!(s, 0xffe4 | 0xffe2 | 0xff1b)));
        assert!(!kb.matches_x11(|s| matches!(s, 0xffe3 | 0xff1b)));

        // X11 keymap bit helper
        let mut km = [0u8; 32];
        km[9 / 8] |= 1 << (9 % 8);
        assert!(x11_keymap_has(&km, 9));
        assert!(!x11_keymap_has(&km, 10));

        // Windows
        assert!(kb.matches_windows(|v| matches!(v, 0x11 | 0x10 | 0x1b)));
        assert!(kb.matches_windows(|v| matches!(v, 0xa2 | 0xa1 | 0x1b)));
        assert!(!kb.matches_windows(|v| matches!(v, 0x11 | 0x1b)));

        // macOS
        assert!(kb.matches_macos(|c| matches!(c, 0x3b | 0x38 | 0x35)));
        assert!(kb.matches_macos(|c| matches!(c, 0x3e | 0x3c | 0x35)));
        assert!(!kb.matches_macos(|c| matches!(c, 0x3b | 0x35)));

        // Single key without modifiers
        let esc = Keybind::parse("Escape").unwrap();
        assert!(esc.matches_evdev(|c| c == 1));
        assert!(!esc.matches_evdev(|c| matches!(c, 29 | 1)));
    }
}
