//! macOS: screenshots with ScreenCaptureKit (SCScreenshotManager, macOS 14
//! and later; CGDisplayCreateImage before), input as Quartz events posted
//! to the HID event tap, the pointer from a new event's location (so the
//! kill switch works). It controls the main display, in its pixels (twice
//! its points on Retina): [quartz::Display] converts.
//!
//! macOS asks the user to allow Screen Recording and Accessibility, for the
//! app that started the helper (the prigh app, or the terminal): until they
//! are given, capture and input fail with where to give them
//! ([quartz::permission_error]).
//!
//! What is sent is decided in [crate::quartz], tested on every platform;
//! this is only the calls.

use crate::action::Button;
use crate::backend::{draw_pointer, select_monitor_index, Backend, MonitorInfo, Screen};
use crate::keybind::Keybind;
use crate::keysym::Keysym;
use crate::quartz::{self, Clicks, Display, TextEvent};
use block2::RcBlock;
use image::RgbaImage;
use objc2::msg_send;
use objc2::rc::{autoreleasepool, Allocated, Retained};
use objc2::runtime::{AnyClass, AnyObject};
use std::ffi::{c_char, c_void, CStr};
use std::sync::mpsc;
use std::time::{Duration, Instant};

type CFTypeRef = *const c_void;
type CGEventRef = *mut c_void;
type CGImageRef = *mut c_void;

#[repr(C)]
#[derive(Debug, Clone, Copy)]
struct CGPoint {
    x: f64,
    y: f64,
}

#[repr(C)]
#[derive(Debug, Clone, Copy)]
struct CGSize {
    width: f64,
    height: f64,
}

#[repr(C)]
#[derive(Debug, Clone, Copy)]
struct CGRect {
    origin: CGPoint,
    size: CGSize,
}

const HID_SYSTEM_STATE: i32 = 1;
const HID_EVENT_TAP: u32 = 0;
const SCROLL_UNIT_LINE: u32 = 1;
const MOUSE_EVENT_CLICK_STATE: u32 = 1;
const MOUSE_EVENT_BUTTON_NUMBER: u32 = 3;
const MOUSE_EVENT_DELTA_X: u32 = 4;
const MOUSE_EVENT_DELTA_Y: u32 = 5;
const IMAGE_ALPHA_PREMULTIPLIED_LAST: u32 = 1;
const BITMAP_BYTE_ORDER_32_BIG: u32 = 4 << 12;

#[link(name = "CoreFoundation", kind = "framework")]
extern "C" {
    fn CFRelease(cf: CFTypeRef);
    fn CFRetain(cf: CFTypeRef) -> CFTypeRef;
    fn CFDictionaryCreate(
        allocator: CFTypeRef,
        keys: *const CFTypeRef,
        values: *const CFTypeRef,
        count: isize,
        key_callbacks: *const c_void,
        value_callbacks: *const c_void,
    ) -> CFTypeRef;
    static kCFTypeDictionaryKeyCallBacks: c_void;
    static kCFTypeDictionaryValueCallBacks: c_void;
    static kCFBooleanTrue: CFTypeRef;
    static kCFBooleanFalse: CFTypeRef;
}

#[link(name = "CoreGraphics", kind = "framework")]
extern "C" {
    fn CGMainDisplayID() -> u32;
    fn CGGetActiveDisplayList(max_displays: u32, active_displays: *mut u32, display_count: *mut u32) -> i32;
    fn CGDisplayBounds(display: u32) -> CGRect;
    fn CGDisplayCopyDisplayMode(display: u32) -> *mut c_void;
    fn CGDisplayModeGetPixelWidth(mode: *mut c_void) -> usize;
    fn CGDisplayModeGetPixelHeight(mode: *mut c_void) -> usize;
    fn CGDisplayModeRelease(mode: *mut c_void);
    fn CGDisplayCreateImage(display: u32) -> CGImageRef;
    fn CGPreflightScreenCaptureAccess() -> bool;
    fn CGRequestScreenCaptureAccess() -> bool;

    fn CGEventSourceCreate(state: i32) -> *mut c_void;
    fn CGEventSourceSetLocalEventsSuppressionInterval(source: *mut c_void, seconds: f64);
    fn CGEventSourceKeyState(state: i32, key: u16) -> bool;
    fn CGEventCreate(source: *mut c_void) -> CGEventRef;
    fn CGEventGetLocation(event: CGEventRef) -> CGPoint;
    fn CGEventCreateMouseEvent(source: *mut c_void, kind: u32, at: CGPoint, button: u32) -> CGEventRef;
    fn CGEventCreateKeyboardEvent(source: *mut c_void, key: u16, down: bool) -> CGEventRef;
    fn CGEventCreateScrollWheelEvent2(
        source: *mut c_void,
        units: u32,
        wheels: u32,
        wheel1: i32,
        wheel2: i32,
        wheel3: i32,
    ) -> CGEventRef;
    fn CGEventKeyboardSetUnicodeString(event: CGEventRef, length: usize, string: *const u16);
    fn CGEventSetIntegerValueField(event: CGEventRef, field: u32, value: i64);
    fn CGEventSetFlags(event: CGEventRef, flags: u64);
    fn CGEventPost(tap: u32, event: CGEventRef);

    fn CGImageGetWidth(image: CGImageRef) -> usize;
    fn CGImageGetHeight(image: CGImageRef) -> usize;
    fn CGImageRelease(image: CGImageRef);
    fn CGColorSpaceCreateWithName(name: CFTypeRef) -> *mut c_void;
    fn CGColorSpaceRelease(space: *mut c_void);
    static kCGColorSpaceSRGB: CFTypeRef;
    fn CGBitmapContextCreate(
        data: *mut c_void,
        width: usize,
        height: usize,
        bits_per_component: usize,
        bytes_per_row: usize,
        space: *mut c_void,
        info: u32,
    ) -> *mut c_void;
    fn CGContextDrawImage(context: *mut c_void, rect: CGRect, image: CGImageRef);
    fn CGContextRelease(context: *mut c_void);
}

#[link(name = "ApplicationServices", kind = "framework")]
extern "C" {
    fn AXIsProcessTrustedWithOptions(options: CFTypeRef) -> bool;
    static kAXTrustedCheckOptionPrompt: CFTypeRef;
}

extern "C" {
    fn dlopen(path: *const c_char, mode: i32) -> *mut c_void;
}

/// Whether this process may post events, asking (once: macOS asks only
/// the first time) if `prompt`.
fn accessibility(prompt: bool) -> bool {
    unsafe {
        let key = kAXTrustedCheckOptionPrompt;
        let value = if prompt { kCFBooleanTrue } else { kCFBooleanFalse };
        let options = CFDictionaryCreate(
            std::ptr::null(),
            &key,
            &value,
            1,
            &kCFTypeDictionaryKeyCallBacks as *const c_void,
            &kCFTypeDictionaryValueCallBacks as *const c_void,
        );
        let trusted = AXIsProcessTrustedWithOptions(options);
        if !options.is_null() {
            CFRelease(options);
        }
        trusted
    }
}

fn responsible_app() -> String {
    let var = |k: &str| std::env::var(k).ok();
    quartz::responsible_app(var("__CFBundleIdentifier").as_deref(), var("TERM_PROGRAM").as_deref())
}

// Keep ownership in the channel so a late completion after timeout also releases it.
struct Content(Retained<AnyObject>);
// Only used for the immutable SCShareableContent snapshot.
unsafe impl Send for Content {}

struct Image(CGImageRef);
unsafe impl Send for Image {}

impl Drop for Image {
    fn drop(&mut self) {
        unsafe { CGImageRelease(self.0) };
    }
}

fn description(error: *mut AnyObject) -> String {
    match unsafe { error.as_ref() } {
        None => "no reason given".into(),
        Some(error) => unsafe {
            let text: Option<Retained<AnyObject>> = msg_send![error, localizedDescription];
            text.map_or_else(
                || "no reason given".into(),
                |t| {
                    let p: *const c_char = msg_send![&*t, UTF8String];
                    if p.is_null() {
                        "no reason given".into()
                    } else {
                        CStr::from_ptr(p).to_string_lossy().into_owned()
                    }
                },
            )
        },
    }
}

fn class(name: &CStr) -> Result<&'static AnyClass, String> {
    AnyClass::get(name).ok_or_else(|| format!("ScreenCaptureKit lacks {}", name.to_string_lossy()))
}

const TIMEOUT: Duration = Duration::from_secs(10);

/// ScreenCaptureKit's screenshot of `display` at `w`×`h` pixels, pointer
/// included; `None` before macOS 14 (no SCScreenshotManager).
fn sck_capture(display: u32, w: usize, h: usize) -> Result<Option<Image>, String> {
    // Loaded, not linked: the framework is missing before macOS 12.3.
    static LOADED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    if !*LOADED.get_or_init(|| unsafe {
        !dlopen(c"/System/Library/Frameworks/ScreenCaptureKit.framework/ScreenCaptureKit".as_ptr(), 1).is_null()
    }) {
        return Ok(None);
    }
    let Some(manager) = AnyClass::get(c"SCScreenshotManager") else { return Ok(None) };
    autoreleasepool(|_| unsafe {
        let (tx, rx) = mpsc::channel::<Result<Content, String>>();
        let block: RcBlock<dyn Fn(*mut AnyObject, *mut AnyObject)> =
            RcBlock::new(move |content: *mut AnyObject, error: *mut AnyObject| {
                let r = match Retained::retain(content) {
                    Some(c) => Ok(Content(c)),
                    None => Err(description(error)),
                };
                let _ = tx.send(r);
            });
        let _: () = msg_send![class(c"SCShareableContent")?, getShareableContentWithCompletionHandler: &*block];
        let content = rx
            .recv_timeout(TIMEOUT)
            .map_err(|_| "ScreenCaptureKit did not list the displays in time".to_string())?
            .map_err(|e| format!("ScreenCaptureKit cannot list the displays: {e}"))?;
        let content = content.0;
        let displays: Retained<AnyObject> = msg_send![&*content, displays];
        let n: usize = msg_send![&*displays, count];
        let mut found = None;
        for i in 0..n {
            let d: Retained<AnyObject> = msg_send![&*displays, objectAtIndex: i];
            let id: u32 = msg_send![&*d, displayID];
            if id == display {
                found = Some(d);
            }
        }
        let display = found.ok_or_else(|| format!("ScreenCaptureKit does not list display {display}"))?;
        let empty: Retained<AnyObject> = msg_send![class(c"NSArray")?, array];
        let filter: Allocated<AnyObject> = msg_send![class(c"SCContentFilter")?, alloc];
        let filter: Retained<AnyObject> = msg_send![filter, initWithDisplay: &*display, excludingWindows: &*empty];
        let config: Retained<AnyObject> = msg_send![class(c"SCStreamConfiguration")?, new];
        let _: () = msg_send![&*config, setWidth: w];
        let _: () = msg_send![&*config, setHeight: h];
        let _: () = msg_send![&*config, setShowsCursor: true];

        let (tx, rx) = mpsc::channel::<Result<Image, String>>();
        let block: RcBlock<dyn Fn(*mut c_void, *mut AnyObject)> =
            RcBlock::new(move |image: *mut c_void, error: *mut AnyObject| {
                let r = if image.is_null() {
                    Err(description(error))
                } else {
                    CFRetain(image);
                    Ok(Image(image))
                };
                let _ = tx.send(r);
            });
        let _: () = msg_send![
            manager,
            captureImageWithFilter: &*filter,
            configuration: &*config,
            completionHandler: &*block
        ];
        let image = rx
            .recv_timeout(TIMEOUT)
            .map_err(|_| "ScreenCaptureKit took no screenshot in time".to_string())?
            .map_err(|e| format!("ScreenCaptureKit took no screenshot: {e}"))?;
        Ok(Some(image))
    })
}

/// The image's pixels, drawn into an RGBA bitmap of its size (whatever the
/// image's own layout).
unsafe fn rgba(image: CGImageRef) -> Result<RgbaImage, String> {
    let (w, h) = (CGImageGetWidth(image), CGImageGetHeight(image));
    let len = quartz::bitmap_len(w, h).ok_or_else(|| format!("invalid screenshot dimensions: {w}×{h}"))?;
    let mut data = vec![0u8; len];
    let space = CGColorSpaceCreateWithName(kCGColorSpaceSRGB);
    let context = CGBitmapContextCreate(
        data.as_mut_ptr() as *mut c_void,
        w,
        h,
        8,
        w * 4,
        space,
        IMAGE_ALPHA_PREMULTIPLIED_LAST | BITMAP_BYTE_ORDER_32_BIG,
    );
    if !space.is_null() {
        CGColorSpaceRelease(space);
    }
    if context.is_null() {
        return Err(format!("cannot make a {w}×{h} bitmap for the screenshot"));
    }
    let rect = CGRect { origin: CGPoint { x: 0.0, y: 0.0 }, size: CGSize { width: w as f64, height: h as f64 } };
    CGContextDrawImage(context, rect, image);
    CGContextRelease(context);
    for px in data.as_chunks_mut::<4>().0 {
        px[3] = 255;
    }
    RgbaImage::from_raw(w as u32, h as u32, data).ok_or_else(|| "the screenshot's bitmap is short".into())
}

pub struct Macos {
    display_id: u32,
    display: Display,
    screen: Screen,
    source: *mut c_void,
    /// Modifiers held, which every event carries.
    held_keys: Vec<Keysym>,
    held_buttons: Vec<Button>,
    clicks: Clicks,
    /// Last pointer target sent by `move_to` (global points) and when, used by
    /// `button()` when fresh to avoid the `CGEventPost` -> `CGEventGetLocation` race.
    last_sent: Option<((f64, f64), Instant)>,
    /// Baseline key state for physical keyboard takeover detection.
    baseline_keys: [bool; 128],
    may_post: bool,
    asked_screen: bool,
}

impl Macos {
    pub fn connect(monitor: Option<&str>) -> Result<Macos, String> {
        // Also connects to the window server, which ScreenCaptureKit needs
        // before its first call in a process that is not an app.
        let main_id = unsafe { CGMainDisplayID() };
        let mut enumerated = Self::active_displays(main_id);
        if enumerated.is_empty() {
            let display = Self::measure(main_id)?;
            let info = MonitorInfo {
                name: format!("display {main_id}"),
                width: display.pixels.0,
                height: display.pixels.1,
                scale: display.scale(),
                primary: true,
            };
            enumerated.push((main_id, display, info));
        }
        let monitors: Vec<MonitorInfo> = enumerated.iter().map(|(_, _, m)| m.clone()).collect();
        let idx = select_monitor_index(&monitors, monitor)?;
        let (display_id, display) = (enumerated[idx].0, enumerated[idx].1);
        let source = unsafe { CGEventSourceCreate(HID_SYSTEM_STATE) };
        if source.is_null() {
            return Err("macOS made no event source for input".into());
        }
        // Otherwise the user's own mouse and keys are ignored for a moment
        // after each event: the kill switch would not see them.
        unsafe { CGEventSourceSetLocalEventsSuppressionInterval(source, 0.0) };
        let mut missing = Vec::new();
        if !unsafe { CGPreflightScreenCaptureAccess() } {
            missing.push("Screen Recording");
        }
        if !accessibility(false) {
            missing.push("Accessibility");
        }
        let mut detail = Self::version();
        if !missing.is_empty() {
            detail.push_str(&format!(
                "; {} must still allow it (System Settings > Privacy & Security > {})",
                responsible_app(),
                missing.join(", ")
            ));
        }
        let mut baseline_keys = [false; 128];
        for (code, slot) in baseline_keys.iter_mut().enumerate() {
            *slot = unsafe { CGEventSourceKeyState(HID_SYSTEM_STATE, code as u16) };
        }
        Ok(Macos {
            display_id,
            display,
            screen: Screen {
                backend: "macos",
                detail,
                output: Some(format!("display {display_id}")),
                width: display.pixels.0,
                height: display.pixels.1,
                scale: display.scale(),
                monitors,
            },
            source,
            held_keys: Vec::new(),
            held_buttons: Vec::new(),
            clicks: Clicks::default(),
            last_sent: None,
            baseline_keys,
            may_post: false,
            asked_screen: false,
        })
    }

    fn active_displays(main_id: u32) -> Vec<(u32, Display, MonitorInfo)> {
        let mut count: u32 = 0;
        let raw_ids = if unsafe { CGGetActiveDisplayList(0, std::ptr::null_mut(), &mut count) } == 0 && count > 0 {
            let mut ids = vec![0u32; count as usize];
            let mut actual: u32 = 0;
            if unsafe { CGGetActiveDisplayList(count, ids.as_mut_ptr(), &mut actual) } == 0 && actual > 0 {
                ids.truncate(actual as usize);
                ids
            } else {
                vec![main_id]
            }
        } else {
            vec![main_id]
        };
        let mut out = Vec::new();
        for id in raw_ids {
            if let Ok(display) = Self::measure(id) {
                let info = MonitorInfo {
                    name: format!("display {id}"),
                    width: display.pixels.0,
                    height: display.pixels.1,
                    scale: display.scale(),
                    primary: id == main_id,
                };
                out.push((id, display, info));
            }
        }
        out
    }

    fn version() -> String {
        autoreleasepool(|_| unsafe {
            let Some(cls) = AnyClass::get(c"NSProcessInfo") else { return "macOS".into() };
            let info: Retained<AnyObject> = msg_send![cls, processInfo];
            let v: Retained<AnyObject> = msg_send![&*info, operatingSystemVersionString];
            let p: *const c_char = msg_send![&*v, UTF8String];
            if p.is_null() {
                "macOS".into()
            } else {
                format!("macOS {}", CStr::from_ptr(p).to_string_lossy())
            }
        })
    }

    fn measure(id: u32) -> Result<Display, String> {
        unsafe {
            let bounds = CGDisplayBounds(id);
            let mode = CGDisplayCopyDisplayMode(id);
            if mode.is_null() {
                return Err(format!("macOS gives no display mode for display {id}"));
            }
            let pixels = (CGDisplayModeGetPixelWidth(mode) as u32, CGDisplayModeGetPixelHeight(mode) as u32);
            CGDisplayModeRelease(mode);
            if pixels.0 == 0 || pixels.1 == 0 {
                return Err(format!("display {id} has no pixels"));
            }
            Ok(Display {
                origin: (bounds.origin.x, bounds.origin.y),
                points: (bounds.size.width, bounds.size.height),
                pixels,
            })
        }
    }

    fn check_input(&mut self) -> Result<(), String> {
        if self.may_post {
            return Ok(());
        }
        if accessibility(false) || accessibility(true) {
            self.may_post = true;
            return Ok(());
        }
        let app = responsible_app();
        Err(quartz::permission_error("control the mouse and keyboard", "Accessibility", &app, "try again"))
    }

    fn check_screen(&mut self) -> Result<(), String> {
        if unsafe { CGPreflightScreenCaptureAccess() } {
            return Ok(());
        }
        if !self.asked_screen {
            self.asked_screen = true;
            if unsafe { CGRequestScreenCaptureAccess() } {
                return Ok(());
            }
        }
        let app = responsible_app();
        let after = format!("quit and reopen {app} (macOS applies it only to apps started after)");
        Err(quartz::permission_error("record the screen", "Screen Recording", &app, &after))
    }

    fn flags(&self) -> u64 {
        quartz::flags(&self.held_keys)
    }

    fn post(&self, event: CGEventRef, flags: u64) -> Result<(), String> {
        if event.is_null() {
            return Err("macOS made no event".into());
        }
        unsafe {
            CGEventSetFlags(event, flags);
            CGEventPost(HID_EVENT_TAP, event);
            CFRelease(event);
        }
        Ok(())
    }

    fn pointer_points(&self) -> Result<CGPoint, String> {
        unsafe {
            let e = CGEventCreate(std::ptr::null_mut());
            if e.is_null() {
                return Err("macOS could not read the pointer location".into());
            }
            let p = CGEventGetLocation(e);
            CFRelease(e);
            Ok(p)
        }
    }

    fn mouse(&self, kind: u32, at: CGPoint, button: Button, clicks: Option<i64>) -> Result<(), String> {
        let event = unsafe { CGEventCreateMouseEvent(self.source, kind, at, quartz::button_number(button)) };
        if !event.is_null() {
            unsafe {
                if let Some(n) = clicks {
                    CGEventSetIntegerValueField(event, MOUSE_EVENT_CLICK_STATE, n);
                }
                CGEventSetIntegerValueField(event, MOUSE_EVENT_BUTTON_NUMBER, quartz::button_number(button) as i64);
            }
        }
        self.post(event, self.flags())
    }

    fn key(&self, code: u16, down: bool, text: Option<&[u16]>, flags: u64) -> Result<(), String> {
        let event = unsafe { CGEventCreateKeyboardEvent(self.source, code, down) };
        if let (false, Some(units)) = (event.is_null(), text) {
            unsafe { CGEventKeyboardSetUnicodeString(event, units.len(), units.as_ptr()) };
        }
        self.post(event, flags)
    }
}

impl Drop for Macos {
    fn drop(&mut self) {
        unsafe { CFRelease(self.source) };
    }
}

impl Backend for Macos {
    fn screen(&self) -> Screen {
        self.screen.clone()
    }

    fn capture(&mut self) -> Result<RgbaImage, String> {
        self.check_screen()?;
        let (w, h) = (self.display.pixels.0 as usize, self.display.pixels.1 as usize);
        let (image, has_pointer) = match sck_capture(self.display_id, w, h)? {
            Some(image) => (image, true),
            None => {
                let image = unsafe { CGDisplayCreateImage(self.display_id) };
                if image.is_null() {
                    return Err("macOS gave no screenshot of the display".into());
                }
                (Image(image), false)
            }
        };
        let mut img = unsafe { rgba(image.0) }?;
        drop(image);
        if (img.width(), img.height()) != self.display.pixels {
            img =
                image::imageops::resize(&img, self.display.pixels.0, self.display.pixels.1, image::imageops::Triangle);
        }
        if !has_pointer {
            if let Some((x, y)) = self.cursor()? {
                draw_pointer(&mut img, x, y);
            }
        }
        Ok(img)
    }

    fn move_to(&mut self, x: i32, y: i32) -> Result<(), String> {
        self.check_input()?;
        let (px, py) = self.display.to_points(x, y);
        let button = self.held_buttons.first().copied().unwrap_or(Button::Left);
        self.mouse(quartz::move_event(&self.held_buttons), CGPoint { x: px, y: py }, button, None)?;
        self.last_sent = Some(((px, py), Instant::now()));
        Ok(())
    }

    fn move_relative(&mut self, dx: f64, dy: f64) -> Result<(), String> {
        self.check_input()?;
        let at = match self.last_sent {
            Some(((px, py), t)) if t.elapsed() < Duration::from_millis(200) => CGPoint { x: px, y: py },
            _ => self.pointer_points()?,
        };
        let s = self.display.scale().max(1.0);
        let min_x = self.display.origin.0;
        let max_x = self.display.origin.0 + (self.display.points.0 - 1.0).max(0.0);
        let min_y = self.display.origin.1;
        let max_y = self.display.origin.1 + (self.display.points.1 - 1.0).max(0.0);
        let next = CGPoint { x: (at.x + dx / s).clamp(min_x, max_x), y: (at.y + dy / s).clamp(min_y, max_y) };
        let button = self.held_buttons.first().copied().unwrap_or(Button::Left);
        let kind = quartz::move_event(&self.held_buttons);
        let event = unsafe { CGEventCreateMouseEvent(self.source, kind, next, quartz::button_number(button)) };
        if !event.is_null() {
            unsafe {
                CGEventSetIntegerValueField(event, MOUSE_EVENT_BUTTON_NUMBER, quartz::button_number(button) as i64);
                CGEventSetIntegerValueField(event, MOUSE_EVENT_DELTA_X, dx.round() as i64);
                CGEventSetIntegerValueField(event, MOUSE_EVENT_DELTA_Y, dy.round() as i64);
            }
        }
        self.post(event, self.flags())?;
        self.last_sent = Some(((next.x, next.y), Instant::now()));
        Ok(())
    }

    fn button(&mut self, button: Button, down: bool) -> Result<(), String> {
        self.check_input()?;
        let at = match self.last_sent {
            Some(((px, py), t)) if t.elapsed() < Duration::from_millis(200) => CGPoint { x: px, y: py },
            _ => self.pointer_points()?,
        };
        let now = Instant::now();
        let mut clicks = self.clicks.clone();
        let count = if down {
            clicks.press(button, self.display.to_pixels(at.x, at.y), now)
        } else {
            clicks.release(button, now)
        };
        self.mouse(quartz::button_event(button, down), at, button, Some(count))?;
        self.clicks = clicks;
        self.held_buttons.retain(|b| *b != button);
        if down {
            self.held_buttons.push(button);
        }
        Ok(())
    }

    fn scroll(&mut self, dx: i32, dy: i32) -> Result<(), String> {
        self.check_input()?;
        for (vertical, horizontal) in quartz::scroll_events(dx, dy) {
            let event =
                unsafe { CGEventCreateScrollWheelEvent2(self.source, SCROLL_UNIT_LINE, 2, vertical, horizontal, 0) };
            self.post(event, self.flags())?;
        }
        Ok(())
    }

    fn keys(&mut self, keys: &[Keysym], down: bool) -> Result<(), String> {
        quartz::validate_combo(keys)?;
        self.check_input()?;
        for &k in keys {
            match quartz::combo_key(k) {
                Ok(key) if quartz::modifier_flag(k) != 0 => {
                    let mut held = self.held_keys.clone();
                    held.retain(|h| *h != k);
                    if down {
                        held.push(k);
                    }
                    self.key(key.code, down, None, quartz::flags(&held))?;
                    self.held_keys = held;
                }
                Ok(key) => {
                    let flags = self.flags() | if key.shift { quartz::flag::SHIFT } else { 0 };
                    self.key(key.code, down, None, flags)?;
                }
                Err(Some(c)) => {
                    let mut units = [0; 2];
                    let units = c.encode_utf16(&mut units);
                    self.key(0, down, Some(units), self.flags())?;
                }
                Err(None) => return Err(format!("{} has no key on a Mac keyboard", crate::keysym::xkb_name(k))),
            }
        }
        Ok(())
    }

    fn type_text(&mut self, text: &str) -> Result<(), String> {
        self.check_input()?;
        let flags = self.flags();
        for e in quartz::text_events(text) {
            match e {
                TextEvent::Key(code) => {
                    self.key(code, true, None, flags)?;
                    self.key(code, false, None, flags)?;
                }
                TextEvent::Unicode(units) => {
                    self.key(0, true, Some(&units), flags)?;
                    self.key(0, false, Some(&units), flags)?;
                }
            }
        }
        Ok(())
    }

    fn cursor(&mut self) -> Result<Option<(i32, i32)>, String> {
        let p = self.pointer_points()?;
        Ok(Some(self.display.to_pixels(p.x, p.y)))
    }

    fn cursor_tolerance(&self) -> i32 {
        (self.screen.scale.ceil() as i32).max(2)
    }

    fn poll_keybind(&mut self, keybind: &Keybind) -> bool {
        keybind.matches_macos(|code| unsafe { CGEventSourceKeyState(HID_SYSTEM_STATE, code) })
    }

    fn poll_user_key(&mut self, held: &[Keysym]) -> bool {
        let mut ignored = [false; 128];
        for (code, slot) in self.baseline_keys.iter_mut().enumerate() {
            let down = unsafe { CGEventSourceKeyState(HID_SYSTEM_STATE, code as u16) };
            if !down {
                *slot = false;
            }
            ignored[code] = *slot;
        }
        for &k in held.iter().chain(self.held_keys.iter()) {
            if let Some(key) = quartz::key(k) {
                if (key.code as usize) < ignored.len() {
                    ignored[key.code as usize] = true;
                }
            }
        }
        for code in 0..128u16 {
            if !ignored[code as usize] && unsafe { CGEventSourceKeyState(HID_SYSTEM_STATE, code) } {
                return true;
            }
        }
        false
    }

    fn reset_input_monitor(&mut self) {
        self.last_sent = None;
        for (code, slot) in self.baseline_keys.iter_mut().enumerate() {
            *slot = unsafe { CGEventSourceKeyState(HID_SYSTEM_STATE, code as u16) };
        }
    }

    fn sync(&mut self) -> Result<(), String> {
        // Posted events reach the apps a moment later.
        std::thread::sleep(Duration::from_millis(10));
        Ok(())
    }
}
