//! wlroots compositors (Hyprland, sway, river, ...): screenshots through
//! `wlr-screencopy-unstable-v1`, the pointer through
//! `zwlr_virtual_pointer_v1` bound to the controlled output, and keys
//! through `zwp_virtual_keyboard_v1` as a physical keyboard with the
//! user's layout and real evdev codes, plus keys of its own for characters
//! the layout lacks ([crate::keymap]).
//! No permission prompts: these protocols are open to any client.
//!
//! The output is the focused one (Hyprland and sway say which), else the
//! first. Where the pointer is can be asked only of Hyprland (its IPC):
//! elsewhere the kill switch has nothing to compare and stays off.

use crate::action::Button;
use crate::backend::{select_monitor_index, Backend, MonitorInfo, Screen};
use crate::keybind::Keybind;
use crate::keymap::{Event, Keyboard};
use crate::keysym::{of_char, Keysym};
use crate::linux_input::LinuxInputMonitor;
use crate::xkb;
use image::RgbaImage;
use serde_json::Value;
use std::io::{Read, Write};
use std::os::fd::{AsFd, FromRawFd, OwnedFd};
use std::os::unix::net::UnixStream;
use std::path::PathBuf;
use std::time::Instant;
use wayland_client::globals::{registry_queue_init, GlobalListContents};
use wayland_client::protocol::{wl_buffer, wl_output, wl_registry, wl_seat, wl_shm, wl_shm_pool};
use wayland_client::{delegate_noop, Connection, Dispatch, EventQueue, Proxy, QueueHandle, WEnum};
use wayland_protocols_misc::zwp_virtual_keyboard_v1::client::{
    zwp_virtual_keyboard_manager_v1, zwp_virtual_keyboard_v1,
};
use wayland_protocols_wlr::screencopy::v1::client::{zwlr_screencopy_frame_v1, zwlr_screencopy_manager_v1};
use wayland_protocols_wlr::virtual_pointer::v1::client::{zwlr_virtual_pointer_manager_v1, zwlr_virtual_pointer_v1};

const NEEDED: [&str; 3] =
    ["zwlr_virtual_pointer_manager_v1", "zwlr_screencopy_manager_v1", "zwp_virtual_keyboard_manager_v1"];

/// Whether the compositor at $WAYLAND_DISPLAY offers what this backend
/// needs.
pub fn has_globals() -> Result<bool, String> {
    let conn = Connection::connect_to_env().map_err(|e| e.to_string())?;
    let (globals, _queue) = registry_queue_init::<Probe>(&conn).map_err(|e| e.to_string())?;
    let list = globals.contents().clone_list();
    Ok(NEEDED.iter().all(|n| list.iter().any(|g| g.interface == *n)))
}

struct Probe;
impl Dispatch<wl_registry::WlRegistry, GlobalListContents> for Probe {
    fn event(
        _: &mut Self,
        _: &wl_registry::WlRegistry,
        _: wl_registry::Event,
        _: &GlobalListContents,
        _: &Connection,
        _: &QueueHandle<Self>,
    ) {
    }
}

#[derive(Debug, Default, Clone)]
struct OutputInfo {
    name: Option<String>,
    width: i32,
    height: i32,
    scale: i32,
}

#[derive(Debug, Default)]
struct Frame {
    buffer: Option<(wl_shm::Format, u32, u32, u32)>,
    buffer_done: bool,
    flags: u32,
    ready: bool,
    failed: bool,
}

impl Frame {
    fn waiting_for_buffer(&self, v3: bool) -> bool {
        !self.failed && if v3 { !self.buffer_done } else { self.buffer.is_none() }
    }
}

#[test]
fn screencopy_negotiation_ends_even_without_a_shm_offer() {
    let mut frame = Frame::default();
    assert!(frame.waiting_for_buffer(true));
    frame.buffer_done = true;
    assert!(!frame.waiting_for_buffer(true));
    frame.failed = true;
    assert!(!frame.waiting_for_buffer(false));
}

#[derive(Default)]
struct State {
    outputs: Vec<(wl_output::WlOutput, OutputInfo)>,
    frame: Frame,
}

impl Dispatch<wl_registry::WlRegistry, GlobalListContents> for State {
    fn event(
        _: &mut Self,
        _: &wl_registry::WlRegistry,
        _: wl_registry::Event,
        _: &GlobalListContents,
        _: &Connection,
        _: &QueueHandle<Self>,
    ) {
    }
}

impl Dispatch<wl_output::WlOutput, ()> for State {
    fn event(
        state: &mut Self,
        output: &wl_output::WlOutput,
        event: wl_output::Event,
        _: &(),
        _: &Connection,
        _: &QueueHandle<Self>,
    ) {
        let Some((_, info)) = state.outputs.iter_mut().find(|(o, _)| o == output) else { return };
        match event {
            wl_output::Event::Name { name } => info.name = Some(name),
            wl_output::Event::Scale { factor } => info.scale = factor,
            wl_output::Event::Mode { flags: WEnum::Value(flags), width, height, .. }
                if flags.contains(wl_output::Mode::Current) =>
            {
                info.width = width;
                info.height = height;
            }
            _ => {}
        }
    }
}

impl Dispatch<zwlr_screencopy_frame_v1::ZwlrScreencopyFrameV1, ()> for State {
    fn event(
        state: &mut Self,
        _: &zwlr_screencopy_frame_v1::ZwlrScreencopyFrameV1,
        event: zwlr_screencopy_frame_v1::Event,
        _: &(),
        _: &Connection,
        _: &QueueHandle<Self>,
    ) {
        use zwlr_screencopy_frame_v1::Event;
        match event {
            Event::Buffer { format: WEnum::Value(format), width, height, stride } => {
                state.frame.buffer = Some((format, width, height, stride))
            }
            Event::Buffer { .. } => state.frame.failed = true,
            Event::BufferDone => state.frame.buffer_done = true,
            Event::Flags { flags } => state.frame.flags = u32::from(flags),
            Event::Ready { .. } => state.frame.ready = true,
            Event::Failed => state.frame.failed = true,
            _ => {}
        }
    }
}

delegate_noop!(State: ignore wl_shm::WlShm);
delegate_noop!(State: ignore wl_seat::WlSeat);
delegate_noop!(State: ignore wl_buffer::WlBuffer);
delegate_noop!(State: wl_shm_pool::WlShmPool);
delegate_noop!(State: zwlr_screencopy_manager_v1::ZwlrScreencopyManagerV1);
delegate_noop!(State: zwlr_virtual_pointer_manager_v1::ZwlrVirtualPointerManagerV1);
delegate_noop!(State: zwlr_virtual_pointer_v1::ZwlrVirtualPointerV1);
delegate_noop!(State: zwp_virtual_keyboard_manager_v1::ZwpVirtualKeyboardManagerV1);
delegate_noop!(State: zwp_virtual_keyboard_v1::ZwpVirtualKeyboardV1);

/// A shared-memory file of `size` bytes.
fn memfd(size: usize) -> Result<OwnedFd, String> {
    let fd = unsafe { libc::memfd_create(c"prigh-computer".as_ptr(), libc::MFD_CLOEXEC) };
    if fd < 0 {
        return Err(format!("memfd_create: {}", std::io::Error::last_os_error()));
    }
    let fd = unsafe { OwnedFd::from_raw_fd(fd) };
    let file = std::fs::File::from(fd.try_clone().map_err(|e| e.to_string())?);
    file.set_len(size as u64).map_err(|e| format!("sizing shared memory: {e}"))?;
    Ok(fd)
}

/// Hyprland's IPC socket, when this is Hyprland.
fn hyprland_socket() -> Option<PathBuf> {
    let sig = std::env::var("HYPRLAND_INSTANCE_SIGNATURE").ok()?;
    let runtime = std::env::var("XDG_RUNTIME_DIR").unwrap_or_default();
    [
        PathBuf::from(&runtime).join("hypr").join(&sig).join(".socket.sock"),
        PathBuf::from("/tmp/hypr").join(&sig).join(".socket.sock"),
    ]
    .into_iter()
    .find(|p| p.exists())
}

fn hyprland_ipc(socket: &PathBuf, request: &str) -> Result<Value, String> {
    let mut s = UnixStream::connect(socket).map_err(|e| format!("Hyprland IPC: {e}"))?;
    s.write_all(request.as_bytes()).map_err(|e| format!("Hyprland IPC: {e}"))?;
    let mut out = String::new();
    s.read_to_string(&mut out).map_err(|e| format!("Hyprland IPC: {e}"))?;
    serde_json::from_str(&out).map_err(|e| format!("Hyprland IPC {request}: {e}"))
}

/// i3/sway IPC: one message of `kind`, its JSON reply.
fn sway(kind: u32) -> Result<Value, String> {
    let path = std::env::var("SWAYSOCK").map_err(|_| "no $SWAYSOCK".to_string())?;
    let mut s = UnixStream::connect(path).map_err(|e| format!("sway IPC: {e}"))?;
    let mut msg = b"i3-ipc".to_vec();
    msg.extend_from_slice(&0u32.to_le_bytes());
    msg.extend_from_slice(&kind.to_le_bytes());
    s.write_all(&msg).map_err(|e| format!("sway IPC: {e}"))?;
    let mut header = [0u8; 14];
    s.read_exact(&mut header).map_err(|e| format!("sway IPC: {e}"))?;
    let len = u32::from_le_bytes(header[6..10].try_into().unwrap()) as usize;
    let mut body = vec![0u8; len];
    s.read_exact(&mut body).map_err(|e| format!("sway IPC: {e}"))?;
    serde_json::from_slice(&body).map_err(|e| format!("sway IPC: {e}"))
}

/// The layout keys are sent in: Hyprland's configured one (what it matches
/// binds through), else xkbcommon's default (`$XKB_DEFAULT_LAYOUT`, ...,
/// else us).
fn layout(hyprland: Option<&PathBuf>) -> xkb::Keymap {
    let option = |name: &str| -> String {
        let Some(socket) = hyprland else { return String::new() };
        match hyprland_ipc(socket, &format!("j/getoption input:{name}")) {
            Ok(v) => v["str"].as_str().filter(|s| *s != "[[EMPTY]]").unwrap_or_default().to_string(),
            Err(_) => String::new(),
        }
    };
    let file = option("kb_file");
    if !file.is_empty() {
        let path = match file.strip_prefix("~/") {
            Some(rest) => PathBuf::from(std::env::var("HOME").unwrap_or_default()).join(rest),
            None => PathBuf::from(&file),
        };
        if let Some(k) = std::fs::read_to_string(path).ok().and_then(|t| xkb::Keymap::from_text(&t).ok()) {
            return k;
        }
    }
    let names = xkb::Names {
        rules: option("kb_rules"),
        model: option("kb_model"),
        layout: option("kb_layout"),
        variant: option("kb_variant"),
        options: option("kb_options"),
    };
    xkb::Keymap::from_names(&names)
        .or_else(|_| xkb::Keymap::from_names(&xkb::Names::default()))
        .or_else(|_| xkb::Keymap::from_names(&xkb::Names { layout: "us".into(), ..Default::default() }))
        .expect("xkbcommon compiles the us layout")
}

fn focused_name(outputs: &Value) -> Option<String> {
    outputs.as_array()?.iter().find(|o| o["focused"].as_bool() == Some(true))?["name"].as_str().map(str::to_string)
}

pub struct Wlroots {
    queue: EventQueue<State>,
    qh: QueueHandle<State>,
    state: State,
    shm: wl_shm::WlShm,
    screencopy: zwlr_screencopy_manager_v1::ZwlrScreencopyManagerV1,
    pointer: zwlr_virtual_pointer_v1::ZwlrVirtualPointerV1,
    keyboard: zwp_virtual_keyboard_v1::ZwpVirtualKeyboardV1,
    output: wl_output::WlOutput,
    screen: Screen,
    keyboard_state: Keyboard,
    start: Instant,
    hyprland: Option<PathBuf>,
    input_monitor: LinuxInputMonitor,
}

impl Wlroots {
    pub fn connect(monitor: Option<&str>) -> Result<Wlroots, String> {
        let conn =
            Connection::connect_to_env().map_err(|e| format!("cannot connect to the Wayland compositor: {e}"))?;
        let (globals, mut queue) = registry_queue_init::<State>(&conn).map_err(|e| format!("Wayland registry: {e}"))?;
        let qh = queue.handle();
        let missing = |what: &str, e: wayland_client::globals::BindError| {
            format!("the compositor lacks {what} ({e}): it is not a wlroots compositor (Hyprland, sway, ...)")
        };
        let shm: wl_shm::WlShm = globals.bind(&qh, 1..=1, ()).map_err(|e| missing("wl_shm", e))?;
        let seat: wl_seat::WlSeat = globals.bind(&qh, 1..=1, ()).map_err(|e| missing("wl_seat", e))?;
        let screencopy: zwlr_screencopy_manager_v1::ZwlrScreencopyManagerV1 =
            globals.bind(&qh, 1..=3, ()).map_err(|e| missing("wlr-screencopy", e))?;
        let pointers: zwlr_virtual_pointer_manager_v1::ZwlrVirtualPointerManagerV1 =
            globals.bind(&qh, 1..=2, ()).map_err(|e| missing("the wlr virtual pointer", e))?;
        let keyboards: zwp_virtual_keyboard_manager_v1::ZwpVirtualKeyboardManagerV1 =
            globals.bind(&qh, 1..=1, ()).map_err(|e| missing("the virtual keyboard", e))?;
        let mut state = State::default();
        for g in globals.contents().clone_list() {
            if g.interface == "wl_output" {
                let o: wl_output::WlOutput = globals.registry().bind(g.name, g.version.min(4), &qh, ());
                state.outputs.push((o, OutputInfo { scale: 1, ..Default::default() }));
            }
        }
        queue.roundtrip(&mut state).map_err(|e| e.to_string())?;
        queue.roundtrip(&mut state).map_err(|e| e.to_string())?;
        if state.outputs.is_empty() {
            return Err("the compositor has no outputs (no screen to control)".into());
        }
        let hyprland = hyprland_socket();
        let hypr_monitors = hyprland.as_ref().and_then(|s| hyprland_ipc(s, "j/monitors").ok());
        let (detail, focused) = if hyprland.is_some() {
            ("Hyprland".to_string(), hypr_monitors.as_ref().and_then(focused_name))
        } else if std::env::var("SWAYSOCK").is_ok() {
            ("sway".to_string(), sway(3).ok().as_ref().and_then(focused_name))
        } else {
            (std::env::var("XDG_CURRENT_DESKTOP").unwrap_or_else(|_| "wlroots".into()), None)
        };
        let focused_idx =
            focused.as_deref().and_then(|name| state.outputs.iter().position(|(_, i)| i.name.as_deref() == Some(name)));
        let primary_idx = focused_idx.unwrap_or(0);
        let hypr_scale_for = |name: Option<&str>| -> Option<f64> {
            let name = name?;
            hypr_monitors
                .as_ref()?
                .as_array()?
                .iter()
                .find(|m| m["name"].as_str() == Some(name))?
                .get("scale")?
                .as_f64()
                .filter(|s| s.is_finite() && *s > 0.0)
        };
        let monitors: Vec<MonitorInfo> = state
            .outputs
            .iter()
            .enumerate()
            .map(|(idx, (_, i))| MonitorInfo {
                name: i.name.clone().unwrap_or_else(|| format!("output-{}", idx + 1)),
                width: i.width.max(1) as u32,
                height: i.height.max(1) as u32,
                scale: hypr_scale_for(i.name.as_deref()).unwrap_or_else(|| i.scale.max(1) as f64),
                primary: idx == primary_idx,
            })
            .collect();
        let index = select_monitor_index(&monitors, monitor)?;
        let (output, info) = state.outputs[index].clone();
        let scale = monitors[index].scale;
        let pointer = if pointers.version() >= 2 {
            pointers.create_virtual_pointer_with_output(Some(&seat), Some(&output), &qh, ())
        } else {
            pointers.create_virtual_pointer(Some(&seat), &qh, ())
        };
        let keyboard = keyboards.create_virtual_keyboard(&seat, &qh, ());
        let mut me = Wlroots {
            queue,
            qh,
            state,
            shm,
            screencopy,
            pointer,
            keyboard,
            output,
            screen: Screen {
                backend: "wlroots",
                detail,
                output: info.name.clone().or_else(|| Some(monitors[index].name.clone())),
                width: info.width.max(1) as u32,
                height: info.height.max(1) as u32,
                scale,
                monitors,
            },
            keyboard_state: Keyboard::new(&layout(hyprland.as_ref()))?,
            start: Instant::now(),
            hyprland,
            input_monitor: LinuxInputMonitor::new(),
        };
        me.send_keys()?;
        // The real size is what screencopy gives (a rotated output's too).
        let first = me.capture()?;
        me.screen.width = first.width();
        me.screen.height = first.height();
        if let Some(m) = me.screen.monitors.get_mut(index) {
            m.width = first.width();
            m.height = first.height();
        }
        Ok(me)
    }

    fn time(&self) -> u32 {
        self.start.elapsed().as_millis() as u32
    }

    fn flush(&mut self) -> Result<(), String> {
        self.queue.flush().map_err(|e| format!("Wayland: {e}"))
    }

    /// Sends what the keyboard did since the last call.
    fn send_keys(&mut self) -> Result<(), String> {
        for e in self.keyboard_state.take_events() {
            match e {
                Event::Keymap(text) => {
                    let mut text = text.into_bytes();
                    text.push(0);
                    let fd = memfd(text.len())?;
                    let mut file = std::fs::File::from(fd.try_clone().map_err(|e| e.to_string())?);
                    file.write_all(&text).map_err(|e| format!("writing the keymap: {e}"))?;
                    self.keyboard.keymap(1, fd.as_fd(), text.len() as u32);
                }
                Event::Key { evdev, down } => {
                    let t = self.time();
                    self.keyboard.key(t, evdev, down as u32);
                }
                Event::Mods(m) => self.keyboard.modifiers(m.depressed, m.latched, m.locked, m.group),
            }
        }
        self.flush()
    }

    fn pointer_frame(&mut self) -> Result<(), String> {
        self.pointer.frame();
        self.flush()
    }
}

impl Wlroots {
    fn copy_frame(&mut self, frame: &zwlr_screencopy_frame_v1::ZwlrScreencopyFrameV1) -> Result<RgbaImage, String> {
        let v3 = frame.version() >= 3;
        while self.state.frame.waiting_for_buffer(v3) {
            self.queue.blocking_dispatch(&mut self.state).map_err(|e| format!("Wayland: {e}"))?;
        }
        if self.state.frame.failed {
            return Err("the compositor refused the screenshot (screencopy failed)".into());
        }
        let (format, w, h, stride) = self.state.frame.buffer.ok_or("no shared-memory screencopy buffer")?;
        if w == 0 || h == 0 || w > stride / 4 {
            return Err(format!("invalid screencopy buffer {w}x{h} with stride {stride}"));
        }
        let size = stride.checked_mul(h).and_then(|n| i32::try_from(n).ok()).ok_or("screencopy buffer too large")?;
        let fd = memfd(size as usize)?;
        let pool = self.shm.create_pool(fd.as_fd(), size, &self.qh, ());
        let buffer = pool.create_buffer(0, w as i32, h as i32, stride as i32, format, &self.qh, ());
        frame.copy(&buffer);
        let result = (|| {
            while !self.state.frame.ready {
                if self.state.frame.failed {
                    return Err("the compositor could not copy the screen (screencopy failed)".to_string());
                }
                self.queue.blocking_dispatch(&mut self.state).map_err(|e| format!("Wayland: {e}"))?;
            }
            let file = std::fs::File::from(fd.try_clone().map_err(|e| e.to_string())?);
            let map = unsafe { memmap2::Mmap::map(&file) }.map_err(|e| format!("mapping the screenshot: {e}"))?;
            // wl_shm formats are little-endian: ARGB8888 is B, G, R, A in memory.
            let order: [usize; 3] = match format {
                wl_shm::Format::Argb8888 | wl_shm::Format::Xrgb8888 => [2, 1, 0],
                wl_shm::Format::Abgr8888 | wl_shm::Format::Xbgr8888 => [0, 1, 2],
                other => return Err(format!("unsupported screencopy format {other:?}")),
            };
            let y_invert = self.state.frame.flags & 1 != 0;
            Ok(RgbaImage::from_fn(w, h, |x, y| {
                let row = if y_invert { h - 1 - y } else { y };
                let p = (row * stride + x * 4) as usize;
                image::Rgba([map[p + order[0]], map[p + order[1]], map[p + order[2]], 255])
            }))
        })();
        buffer.destroy();
        pool.destroy();
        result
    }
}

impl Backend for Wlroots {
    fn screen(&self) -> Screen {
        self.screen.clone()
    }

    fn capture(&mut self) -> Result<RgbaImage, String> {
        self.state.frame = Frame::default();
        let frame = self.screencopy.capture_output(1, &self.output, &self.qh, ());
        let result = self.copy_frame(&frame);
        frame.destroy();
        self.flush()?;
        result
    }

    fn move_to(&mut self, x: i32, y: i32) -> Result<(), String> {
        let t = self.time();
        self.pointer.motion_absolute(t, x.max(0) as u32, y.max(0) as u32, self.screen.width, self.screen.height);
        self.pointer_frame()
    }

    fn move_relative(&mut self, dx: f64, dy: f64) -> Result<(), String> {
        let t = self.time();
        self.pointer.motion(t, dx, dy);
        self.pointer_frame()
    }

    fn button(&mut self, button: Button, down: bool) -> Result<(), String> {
        let t = self.time();
        let state = if down { wl_pointer_state::Pressed } else { wl_pointer_state::Released };
        self.pointer.button(t, button.evdev(), state);
        self.pointer_frame()
    }

    fn scroll(&mut self, dx: i32, dy: i32) -> Result<(), String> {
        use wayland_client::protocol::wl_pointer::{Axis, AxisSource};
        let t = self.time();
        self.pointer.axis_source(AxisSource::Wheel);
        if dy != 0 {
            self.pointer.axis_discrete(t, Axis::VerticalScroll, 15.0 * dy as f64, dy);
        }
        if dx != 0 {
            self.pointer.axis_discrete(t, Axis::HorizontalScroll, 15.0 * dx as f64, dx);
        }
        self.pointer_frame()
    }

    fn keys(&mut self, keys: &[Keysym], down: bool) -> Result<(), String> {
        if down {
            self.keyboard_state.prepare(keys)?;
            for &k in keys {
                self.keyboard_state.press(k)?;
            }
        } else {
            for &k in keys {
                self.keyboard_state.release(k);
            }
        }
        self.send_keys()
    }

    fn type_text(&mut self, text: &str) -> Result<(), String> {
        let syms: Vec<Keysym> = text.chars().map(of_char).collect();
        self.keyboard_state.prepare(&syms)?;
        for k in syms {
            self.keyboard_state.tap(k)?;
            self.send_keys()?;
            std::thread::sleep(std::time::Duration::from_millis(2));
        }
        Ok(())
    }

    fn release_all(&mut self) -> Result<(), String> {
        self.keyboard_state.release_all();
        self.send_keys()
    }

    fn cursor(&mut self) -> Result<Option<(i32, i32)>, String> {
        let Some(socket) = &self.hyprland else { return Ok(None) };
        let pos = hyprland_ipc(socket, "j/cursorpos")?;
        let monitors = hyprland_ipc(socket, "j/monitors")?;
        let name = self.screen.output.clone().unwrap_or_default();
        let Some(m) = monitors.as_array().and_then(|ms| ms.iter().find(|m| m["name"].as_str() == Some(&name))) else {
            return Ok(None);
        };
        let f = |v: &Value| v.as_f64().unwrap_or(0.0);
        let scale = f(&m["scale"]).max(0.1);
        let x = (f(&pos["x"]) - f(&m["x"])) * scale;
        let y = (f(&pos["y"]) - f(&m["y"])) * scale;
        Ok(Some((x.round() as i32, y.round() as i32)))
    }

    fn cursor_tolerance(&self) -> i32 {
        (self.screen.scale.ceil() as i32).max(2)
    }

    fn poll_keybind(&mut self, keybind: &Keybind) -> bool {
        self.input_monitor.poll_keybind(keybind)
    }

    fn poll_user_key(&mut self, held: &[Keysym]) -> bool {
        self.input_monitor.poll_user_key(held)
    }

    fn reset_input_monitor(&mut self) {
        self.input_monitor.reset();
    }

    fn sync(&mut self) -> Result<(), String> {
        self.flush()?;
        self.queue.roundtrip(&mut self.state).map(|_| ()).map_err(|e| format!("Wayland: {e}"))
    }
}

use wayland_client::protocol::wl_pointer::ButtonState as wl_pointer_state;
