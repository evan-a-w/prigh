//! Linux keyboard & stop-keybind monitoring:
//! - Non-blocking `/dev/input/event*` reader (for Wayland wlroots & portal),
//!   skipping virtual devices (`wlr_virtual_keyboard`, `ydotool`, `prigh`, ...)
//!   and failing open gracefully when `/dev/input` is not readable.
//! - X11 `XQueryKeymap` helper (used directly by [crate::x11] and as a fallback
//!   on Wayland when `/dev/input` is unreadable and `$DISPLAY` is set).

use crate::keybind::{evdev_modifiers, x11_keymap_has, Keybind, Modifiers};
use crate::keysym::Keysym;
use std::ffi::CString;
use std::os::fd::{AsRawFd, FromRawFd, OwnedFd};
use std::os::unix::ffi::OsStrExt;
use x11rb::connection::Connection;
use x11rb::protocol::xproto::ConnectionExt as _;
use x11rb::rust_connection::RustConnection;

const EV_KEY: u16 = 0x01;
const KEY_ESC: usize = 1;
const KEY_A: usize = 30;
const KEY_BITS_LEN: usize = 96; // 768 bits, covers 0..=KEY_MAX (0x2ff)
const MAX_PENDING_PRESSES: usize = 256;

/// Linux asm-generic `_IOR(type, nr, size)` ioctl request number.
const fn ior(ty: u8, nr: u8, size: usize) -> libc::Ioctl {
    ((2u32 << 30) | ((size as u32) << 16) | ((ty as u32) << 8) | (nr as u32)) as libc::Ioctl
}

const fn eviocgname(len: usize) -> libc::Ioctl {
    ior(b'E', 0x06, len)
}

const fn eviocgkey(len: usize) -> libc::Ioctl {
    ior(b'E', 0x18, len)
}

const fn eviocgbit(ev: u8, len: usize) -> libc::Ioctl {
    ior(b'E', 0x20 + ev, len)
}

fn bit_is_set(bits: &[u8], bit: usize) -> bool {
    let byte = bit / 8;
    byte < bits.len() && (bits[byte] & (1 << (bit % 8))) != 0
}

fn set_bit(bits: &mut [u8], bit: usize, on: bool) {
    let byte = bit / 8;
    if byte < bits.len() {
        if on {
            bits[byte] |= 1 << (bit % 8);
        } else {
            bits[byte] &= !(1 << (bit % 8));
        }
    }
}

/// Returns `true` if the evdev device name looks like a virtual / synthetic
/// keyboard that should be ignored by physical takeover detection.
pub fn is_virtual_device_name(name: &str) -> bool {
    let lower = name.to_ascii_lowercase();
    [
        "virtual",
        "wlr",
        "ydotool",
        "prigh",
        "uinput",
        "xdotool",
        "dotool",
        "xtest",
        "libei",
    ]
    .iter()
    .any(|needle| lower.contains(needle))
}

struct EvdevDevice {
    fd: OwnedFd,
    pressed: [u8; KEY_BITS_LEN],
}

impl EvdevDevice {
    fn sync_key_state(&mut self) {
        self.pressed = [0u8; KEY_BITS_LEN];
        unsafe {
            let _ = libc::ioctl(self.fd.as_raw_fd(), eviocgkey(self.pressed.len()), self.pressed.as_mut_ptr());
        }
    }
}

/// Non-blocking reader over physical keyboard `/dev/input/event*` devices.
pub struct EvdevMonitor {
    devices: Vec<EvdevDevice>,
    pending_presses: Vec<(Modifiers, u16)>,
    user_key_pressed: bool,
}

impl EvdevMonitor {
    /// Opens all readable physical keyboard devices under `/dev/input/event*`.
    /// Fails open with zero devices if `/dev/input` is unreadable.
    pub fn open() -> EvdevMonitor {
        let mut devices = Vec::new();
        let Ok(entries) = std::fs::read_dir("/dev/input") else {
            return EvdevMonitor { devices, pending_presses: Vec::new(), user_key_pressed: false };
        };
        for entry in entries.flatten() {
            let name = entry.file_name();
            if !name.to_string_lossy().starts_with("event") {
                continue;
            }
            let path = entry.path();
            let Ok(cpath) = CString::new(path.as_os_str().as_bytes()) else { continue };
            let raw = unsafe { libc::open(cpath.as_ptr(), libc::O_RDONLY | libc::O_NONBLOCK | libc::O_CLOEXEC) };
            if raw < 0 {
                continue;
            }
            let fd = unsafe { OwnedFd::from_raw_fd(raw) };

            // Check device name and skip virtual devices.
            let mut name_buf = [0u8; 256];
            let n = unsafe { libc::ioctl(fd.as_raw_fd(), eviocgname(name_buf.len()), name_buf.as_mut_ptr()) };
            if n > 0 {
                let end = name_buf.iter().position(|&b| b == 0).unwrap_or(name_buf.len());
                let dev_name = String::from_utf8_lossy(&name_buf[..end]);
                if is_virtual_device_name(&dev_name) {
                    continue;
                }
            }

            // Must support EV_KEY and standard keyboard keys (ESC + A).
            let mut ev_bits = [0u8; 8];
            if unsafe { libc::ioctl(fd.as_raw_fd(), eviocgbit(0, ev_bits.len()), ev_bits.as_mut_ptr()) } < 0 {
                continue;
            }
            if !bit_is_set(&ev_bits, EV_KEY as usize) {
                continue;
            }
            let mut key_bits = [0u8; KEY_BITS_LEN];
            if unsafe { libc::ioctl(fd.as_raw_fd(), eviocgbit(EV_KEY as u8, key_bits.len()), key_bits.as_mut_ptr()) }
                < 0
            {
                continue;
            }
            if !bit_is_set(&key_bits, KEY_ESC) || !bit_is_set(&key_bits, KEY_A) {
                continue;
            }

            let mut dev = EvdevDevice { fd, pressed: [0u8; KEY_BITS_LEN] };
            dev.sync_key_state();
            devices.push(dev);
        }
        let mut mon = EvdevMonitor { devices, pending_presses: Vec::new(), user_key_pressed: false };
        mon.reset();
        mon
    }

    pub fn has_devices(&self) -> bool {
        !self.devices.is_empty()
    }

    fn is_down(&self, code: u16) -> bool {
        let bit = code as usize;
        self.devices.iter().any(|d| bit_is_set(&d.pressed, bit))
    }

    fn drain(&mut self) {
        let mut idx = 0;
        while idx < self.devices.len() {
            let mut disconnected = false;
            loop {
                let mut ev: libc::input_event = unsafe { std::mem::zeroed() };
                let size = std::mem::size_of::<libc::input_event>();
                let r = unsafe {
                    libc::read(self.devices[idx].fd.as_raw_fd(), (&mut ev as *mut libc::input_event).cast(), size)
                };
                if r == size as isize {
                    if ev.type_ == EV_KEY {
                        let code = ev.code;
                        match ev.value {
                            1 => {
                                set_bit(&mut self.devices[idx].pressed, code as usize, true);
                                let mods = evdev_modifiers(|c| self.is_down(c));
                                if self.pending_presses.len() < MAX_PENDING_PRESSES {
                                    self.pending_presses.push((mods, code));
                                }
                                self.user_key_pressed = true;
                            }
                            0 => {
                                set_bit(&mut self.devices[idx].pressed, code as usize, false);
                            }
                            2 => {
                                set_bit(&mut self.devices[idx].pressed, code as usize, true);
                            }
                            _ => {}
                        }
                    }
                } else if r < 0 {
                    let err = std::io::Error::last_os_error().raw_os_error().unwrap_or(0);
                    if err == libc::EAGAIN || err == libc::EWOULDBLOCK {
                        break;
                    }
                    if err == libc::EINTR {
                        continue;
                    }
                    disconnected = true;
                    break;
                } else {
                    break;
                }
            }
            if disconnected {
                self.devices.swap_remove(idx);
            } else {
                idx += 1;
            }
        }
    }

    pub fn poll_keybind(&mut self, keybind: &Keybind) -> bool {
        self.drain();
        let hit_event = self.pending_presses.iter().any(|&(mods, code)| keybind.matches_evdev_event(mods, code));
        self.pending_presses.clear();
        let hit_state = keybind.matches_evdev(|c| self.is_down(c));
        if hit_event || hit_state {
            self.user_key_pressed = false;
            true
        } else {
            false
        }
    }

    pub fn poll_user_key(&mut self) -> bool {
        self.drain();
        std::mem::take(&mut self.user_key_pressed)
    }

    pub fn reset(&mut self) {
        self.drain();
        self.pending_presses.clear();
        self.user_key_pressed = false;
        for d in &mut self.devices {
            d.sync_key_state();
        }
    }
}

/// Checks whether `keymap` (from `XQueryKeymap`) has `keybind` pressed, using
/// the X11 keyboard mapping (`min_keycode`, `per_keycode`, `map`).
pub fn x11_keymap_matches_keybind(
    keymap: &[u8; 32],
    min_keycode: u8,
    per_keycode: usize,
    map: &[u32],
    keybind: &Keybind,
) -> bool {
    if per_keycode == 0 {
        return false;
    }
    let count = map.len() / per_keycode;
    let cols = per_keycode.min(2);
    keybind.matches_x11(|sym| {
        for i in 0..count {
            let kc = min_keycode.saturating_add(i as u8);
            if !x11_keymap_has(keymap, kc) {
                continue;
            }
            let row = &map[i * per_keycode..i * per_keycode + cols];
            if row.contains(&sym) {
                return true;
            }
        }
        false
    })
}

/// Checks whether `keymap` has any key pressed that is not in `baseline`,
/// not in `held_keycodes`, and not mapped to any keysym in `held_keysyms`.
/// Updates `baseline` to clear bits for keys that have been released.
pub fn x11_keymap_has_user_key(
    keymap: &[u8; 32],
    baseline: &mut [u8; 32],
    min_keycode: u8,
    per_keycode: usize,
    map: &[u32],
    held_keysyms: &[Keysym],
    held_keycodes: &[u8],
) -> bool {
    for i in 0..32 {
        baseline[i] &= keymap[i];
    }
    let mut ignored = *baseline;
    for &kc in held_keycodes {
        ignored[(kc / 8) as usize] |= 1 << (kc % 8);
    }
    if per_keycode > 0 && !held_keysyms.is_empty() {
        let count = map.len() / per_keycode;
        let cols = per_keycode.min(2);
        for i in 0..count {
            let row = &map[i * per_keycode..i * per_keycode + cols];
            if held_keysyms.iter().any(|sym| row.contains(sym)) {
                let kc = min_keycode.saturating_add(i as u8);
                ignored[(kc / 8) as usize] |= 1 << (kc % 8);
            }
        }
    }
    for kc in min_keycode..=255u8 {
        if x11_keymap_has(keymap, kc) && !x11_keymap_has(&ignored, kc) {
            return true;
        }
        if kc == 255 {
            break;
        }
    }
    false
}

/// Optional X11 `XQueryKeymap` fallback for Wayland sessions where `/dev/input`
/// is unreadable and `$DISPLAY` is available.
pub struct X11KeyMonitor {
    conn: RustConnection,
    min_keycode: u8,
    per_keycode: usize,
    map: Vec<u32>,
    baseline: [u8; 32],
}

impl X11KeyMonitor {
    pub fn connect() -> Result<X11KeyMonitor, String> {
        let (conn, _) = RustConnection::connect(None).map_err(|e| format!("X11 key monitor: {e}"))?;
        let setup = conn.setup();
        let (min_keycode, max_keycode) = (setup.min_keycode, setup.max_keycode);
        let mapping = conn
            .get_keyboard_mapping(min_keycode, max_keycode - min_keycode + 1)
            .map_err(|e| e.to_string())?
            .reply()
            .map_err(|e| e.to_string())?;
        let baseline = conn
            .query_keymap()
            .ok()
            .and_then(|c| c.reply().ok())
            .map(|r| r.keys)
            .unwrap_or([0u8; 32]);
        Ok(X11KeyMonitor {
            conn,
            min_keycode,
            per_keycode: mapping.keysyms_per_keycode as usize,
            map: mapping.keysyms,
            baseline,
        })
    }

    fn query(&self) -> Option<[u8; 32]> {
        self.conn.query_keymap().ok()?.reply().ok().map(|r| r.keys)
    }

    pub fn poll_keybind(&mut self, keybind: &Keybind) -> bool {
        let Some(keys) = self.query() else { return false };
        x11_keymap_matches_keybind(&keys, self.min_keycode, self.per_keycode, &self.map, keybind)
    }

    pub fn poll_user_key(&mut self, held: &[Keysym]) -> bool {
        let Some(keys) = self.query() else { return false };
        x11_keymap_has_user_key(&keys, &mut self.baseline, self.min_keycode, self.per_keycode, &self.map, held, &[])
    }

    pub fn reset(&mut self) {
        if let Some(keys) = self.query() {
            self.baseline = keys;
        }
    }
}

/// Combined Linux input monitor for Wayland backends: uses physical
/// `/dev/input/event*` devices when readable, else falls back to X11
/// `XQueryKeymap` if `$DISPLAY` is set, else fails open gracefully.
pub struct LinuxInputMonitor {
    evdev: EvdevMonitor,
    x11: Option<X11KeyMonitor>,
}

impl LinuxInputMonitor {
    pub fn new() -> LinuxInputMonitor {
        let evdev = EvdevMonitor::open();
        let x11 = if !evdev.has_devices() && std::env::var_os("DISPLAY").is_some_and(|v| !v.is_empty()) {
            X11KeyMonitor::connect().ok()
        } else {
            None
        };
        LinuxInputMonitor { evdev, x11 }
    }

    pub fn poll_keybind(&mut self, keybind: &Keybind) -> bool {
        if self.evdev.has_devices() {
            self.evdev.poll_keybind(keybind)
        } else if let Some(x11) = &mut self.x11 {
            x11.poll_keybind(keybind)
        } else {
            false
        }
    }

    pub fn poll_user_key(&mut self, held: &[Keysym]) -> bool {
        if self.evdev.has_devices() {
            self.evdev.poll_user_key()
        } else if let Some(x11) = &mut self.x11 {
            x11.poll_user_key(held)
        } else {
            false
        }
    }

    pub fn reset(&mut self) {
        self.evdev.reset();
        if let Some(x11) = &mut self.x11 {
            x11.reset();
        }
    }
}

impl Default for LinuxInputMonitor {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn filters_virtual_devices() {
        assert!(is_virtual_device_name("wlr_virtual_keyboard_v1"));
        assert!(is_virtual_device_name("ydotool virtual device"));
        assert!(is_virtual_device_name("prigh-computer keyboard"));
        assert!(is_virtual_device_name("Virtual core XTEST keyboard"));
        assert!(is_virtual_device_name("uinput-keyboard"));
        assert!(!is_virtual_device_name("AT Translated Set 2 keyboard"));
        assert!(!is_virtual_device_name("Keychron K2 Pro"));
        assert!(!is_virtual_device_name("Logitech USB Keyboard"));
    }

    #[test]
    fn x11_keymap_helpers() {
        // Synthetic X11 keymap starting at min_keycode = 8, 2 keysyms per keycode:
        // kc 8: unused
        // kc 9: Escape (0xff1b)
        // kc 10: 'a' / 'A'
        // kc 11: Control_L (0xffe3)
        // kc 12: Shift_L (0xffe1)
        let min = 8u8;
        let per = 2usize;
        let map = vec![
            0, 0, // kc 8
            0xff1b, 0xff1b, // kc 9: Escape
            b'a' as u32, b'A' as u32, // kc 10: a/A
            0xffe3, 0xffe3, // kc 11: Control_L
            0xffe1, 0xffe1, // kc 12: Shift_L
        ];
        let set = |km: &mut [u8; 32], kc: u8| km[(kc / 8) as usize] |= 1 << (kc % 8);

        let kb = Keybind::parse("Ctrl+Shift+Escape").unwrap();
        let mut km = [0u8; 32];
        set(&mut km, 9);
        set(&mut km, 11);
        assert!(!x11_keymap_matches_keybind(&km, min, per, &map, &kb));
        set(&mut km, 12);
        assert!(x11_keymap_matches_keybind(&km, min, per, &map, &kb));

        // User key detection ignores held keys and baseline
        let mut baseline = [0u8; 32];
        let mut km2 = [0u8; 32];
        set(&mut km2, 10); // 'a' pressed
        assert!(x11_keymap_has_user_key(&km2, &mut baseline, min, per, &map, &[], &[]));
        // Ignored when held via keysym
        assert!(!x11_keymap_has_user_key(&km2, &mut baseline, min, per, &map, &[b'a' as u32], &[]));
        // Ignored when held via keycode
        assert!(!x11_keymap_has_user_key(&km2, &mut baseline, min, per, &map, &[], &[10]));
        // Ignored when in baseline, until released
        let mut baseline = km2;
        assert!(!x11_keymap_has_user_key(&km2, &mut baseline, min, per, &map, &[], &[]));
        // Release 'a' -> baseline clears
        let empty = [0u8; 32];
        assert!(!x11_keymap_has_user_key(&empty, &mut baseline, min, per, &map, &[], &[]));
        assert_eq!(baseline, empty);
        // Press 'a' again -> detected!
        assert!(x11_keymap_has_user_key(&km2, &mut baseline, min, per, &map, &[], &[]));
    }
}
