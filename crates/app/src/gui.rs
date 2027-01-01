use crate::{app::App, calculator::Session, Answer, Notice};
use horizon_compose::{Gfx, Layer};
use std::{
    rc::Rc,
    sync::{mpsc, Arc},
};
use windows::{
    core::{w, Interface, Result, PCWSTR},
    Win32::{
        Foundation::*,
        Graphics::Gdi::ScreenToClient,
        System::{
            LibraryLoader::GetModuleHandleW,
            WinRT::{Composition::ICompositorDesktopInterop, *},
        },
        UI::{HiDpi::*, Input::KeyboardAndMouse::*, WindowsAndMessaging::*},
    },
    UI::Composition::Desktop::DesktopWindowTarget,
};
const RESIZE: u32 = WM_APP + 10;
const CLOSED: u32 = WM_APP + 11;
const CANCEL: u32 = WM_APP + 12;
unsafe extern "system" fn proc(h: HWND, msg: u32, w: WPARAM, l: LPARAM) -> LRESULT {
    unsafe {
        match msg {
            WM_DPICHANGED => {
                let r = *(l.0 as *const RECT);
                let _ = SetWindowPos(h, None, r.left, r.top, r.right - r.left, r.bottom - r.top, SWP_NOACTIVATE | SWP_NOZORDER);
            }
            WM_GETMINMAXINFO => {
                let dpi = GetDpiForWindow(h) as i32;
                (*(l.0 as *mut MINMAXINFO)).ptMinTrackSize = POINT { x: 466 * dpi / 96, y: 640 * dpi / 96 };
            }
            WM_SIZE | WM_CLOSE | WM_CANCELMODE | WM_CAPTURECHANGED => {
                let _ = PostMessageW(
                    Some(h),
                    match msg {
                        WM_CLOSE => CLOSED,
                        WM_SIZE => RESIZE,
                        _ => CANCEL,
                    },
                    WPARAM(0),
                    LPARAM(0),
                );
            }
            _ => return DefWindowProcW(h, msg, w, l),
        }
        LRESULT(0)
    }
}
struct Window {
    h: HWND,
    _target: DesktopWindowTarget,
    layer: Layer,
    app: App,
}
impl Drop for Window {
    fn drop(&mut self) {
        unsafe {
            let _ = DestroyWindow(self.h);
        }
    }
}
impl Window {
    fn create(g: &Rc<Gfx>, app: App, show: bool) -> Result<Self> {
        unsafe {
            let instance: HINSTANCE = GetModuleHandleW(None)?.into();
            let class = w!("QuasarDesktop");
            let wc = WNDCLASSW {
                lpfnWndProc: Some(proc),
                hInstance: instance,
                lpszClassName: class,
                hCursor: LoadCursorW(None, IDC_ARROW)?,
                hIcon: LoadIconW(Some(instance), PCWSTR(std::ptr::without_provenance(1))).or_else(|_| LoadIconW(None, IDI_APPLICATION))?,
                ..Default::default()
            };
            if RegisterClassW(&wc) == 0 && GetLastError() != ERROR_CLASS_ALREADY_EXISTS {
                return Err(windows::core::Error::from_thread());
            }
            let dpi = GetDpiForSystem() as i32;
            let layer = g.layer()?;
            let h = CreateWindowExW(
                WS_EX_NOREDIRECTIONBITMAP,
                class,
                w!("Quasar"),
                WS_OVERLAPPEDWINDOW,
                CW_USEDEFAULT,
                CW_USEDEFAULT,
                816 * dpi / 96,
                (816 * dpi / 96).min(GetSystemMetrics(SM_CYFULLSCREEN)),
                None,
                None,
                Some(instance),
                None,
            )?;
            let target = g.compositor.cast::<ICompositorDesktopInterop>()?.CreateDesktopWindowTarget(h, false)?;
            target.SetRoot(&layer.visual)?;
            let mut win = Self { h, _target: target, layer, app };
            win.paint()?;
            if show {
                let _ = ShowWindow(h, SW_SHOW);
                let _ = SetForegroundWindow(h);
            }
            Ok(win)
        }
    }
    fn scale(&self) -> f32 {
        unsafe { GetDpiForWindow(self.h) as f32 / 96. }
    }
    fn paint(&mut self) -> Result<()> {
        if self.app.dirty == 0 || unsafe { IsIconic(self.h) }.as_bool() {
            return Ok(());
        }
        let mut r = RECT::default();
        unsafe {
            GetClientRect(self.h, &mut r)?;
        }
        let scale = self.scale();
        if r.right > 0 && r.bottom > 0 {
            self.layer.paint(r.right as f32 / scale, r.bottom as f32 / scale, scale, |p| self.app.draw(p))?;
        }
        Ok(())
    }
    fn event(&mut self, g: &Gfx, msg: &MSG) -> bool {
        unsafe {
            let host = self.h.0 as isize;
            let scale = self.scale();
            let app = &mut self.app;
            let mut pt = POINT { x: msg.lParam.0 as i16 as i32, y: (msg.lParam.0 >> 16) as i16 as i32 };
            if matches!(msg.message, WM_MOUSEWHEEL | WM_MOUSEHWHEEL) {
                let _ = ScreenToClient(self.h, &mut pt);
            }
            let (x, y) = (pt.x as f32 / scale, pt.y as f32 / scale);
            let shift = GetKeyState(VK_SHIFT.0 as i32) < 0;
            let touch = GetMessageExtraInfo().0 as u32 & 0xffffff80 == 0xff515780;
            match msg.message {
                RESIZE => app.dirty = 1,
                CANCEL => app.cancel_press(),
                WM_KEYDOWN => return app.key(host, VIRTUAL_KEY(msg.wParam.0 as u16), GetKeyState(VK_CONTROL.0 as i32) < 0, shift),
                WM_CHAR => {
                    if let Some(c) = char::from_u32(msg.wParam.0 as u32) {
                        app.typed(c)
                    }
                }
                WM_MOUSEMOVE => app.motion(g, x, y),
                WM_LBUTTONDOWN => {
                    SetCapture(self.h);
                    app.down(g, x, y, touch, shift);
                }
                WM_LBUTTONUP => {
                    app.up(host, x, y);
                    let _ = ReleaseCapture();
                }
                WM_RBUTTONUP if !touch => app.right(x, y),
                WM_MOUSEWHEEL | WM_MOUSEHWHEEL => app.wheel(x, y, (msg.wParam.0 >> 16) as i16 as i32, shift || msg.message == WM_MOUSEHWHEEL),
                _ => return false,
            }
            true
        }
    }
}
fn queue() -> Result<windows::System::DispatcherQueueController> {
    unsafe {
        let _ = SetProcessDpiAwarenessContext(DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2);
        RoInitialize(RO_INIT_SINGLETHREADED)?;
        CreateDispatcherQueueController(DispatcherQueueOptions { dwSize: size_of::<DispatcherQueueOptions>() as u32, threadType: DQTYPE_THREAD_CURRENT, apartmentType: DQTAT_COM_STA })
    }
}
pub fn run(rx: mpsc::Receiver<Notice>, initial: Option<Arc<Answer>>) -> Result<()> {
    let _queue = queue()?;
    let g = Gfx::new()?;
    let mut windows = vec![Window::create(&g, App::new(initial.as_ref().map(|a| a.query.as_str())), true)?];
    unsafe {
        let timer = SetTimer(None, 0, 32, None);
        if timer == 0 {
            return Err(windows::core::Error::from_thread());
        }
        let mut msg = MSG::default();
        while !windows.is_empty() && GetMessageW(&mut msg, None, 0, 0).0 > 0 {
            if msg.message == WM_TIMER && msg.hwnd.0.is_null() && msg.wParam.0 == timer {
                for notice in rx.try_iter() {
                    match notice {
                        Notice::Open(a) => windows.push(Window::create(&g, App::new(a.as_ref().map(|a| a.query.as_str())), true)?),
                        Notice::Connection(_status) => {}
                    }
                }
                for win in &mut windows {
                    win.app.tick();
                    win.paint()?;
                }
                continue;
            }
            if let Some(i) = windows.iter().position(|v| v.h == msg.hwnd) {
                if msg.message == CLOSED {
                    windows.remove(i);
                    continue;
                }
                let win = &mut windows[i];
                let consumed = win.event(&g, &msg);
                if let Some(copy) = win.app.spawn.take() {
                    let mut app = App::new(None);
                    if copy {
                        Session::graph(&win.app.st).exchange(&mut app.st);
                        app.set_field(app.st.tools.field());
                        app.st.pal = win.app.st.pal;
                    }
                    windows.push(Window::create(&g, app, true)?);
                }
                if consumed {
                    continue;
                }
            }
            let _ = TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
        let _ = KillTimer(None, timer);
    }
    Ok(())
}
#[cfg(test)]
mod tests {
    use super::*;
    use crate::{
        calculator::{problem, Action as A, Mode},
        state::{Act, Field},
    };
    use std::time::{Duration, Instant};
    fn snapshot(g: &Gfx, a: &mut App, name: &str) -> Result<()> {
        use horizon_platform::image::{save_png, Pixels};
        let Some(dir) = std::env::var_os("QUASAR_SNAPSHOTS") else { return Ok(()) };
        let (w, h) = (810, 770);
        let bgra = g.offscreen(w, h, 1., |p| a.draw(p))?;
        save_png(&std::path::PathBuf::from(dir).join(format!("{name}.png")), &Pixels { w, h, bgra })?;
        Ok(())
    }
    #[test]
    fn desktop_editor_graph_and_second_window() -> Result<()> {
        let _queue = queue()?;
        let g = Gfx::new()?;
        if std::env::var_os("QUASAR_SNAPSHOTS").is_some() {
            horizon_core::i18n::set_language(horizon_core::config::Lang::Ru);
        }
        let mut first = Window::create(&g, App::new(None), false)?;
        let mut second = Window::create(&g, App::new(None), false)?;
        let a = &mut first.app;
        for c in "integral".chars() {
            a.typed(c);
        }
        assert_eq!(a.st.draft(problem(0)), "∫(,x,,)");
        for c in "sin(x)".chars() {
            a.typed(c);
        }
        a.key(0, VK_TAB, false, false);
        a.typed('0');
        a.key(0, VK_TAB, false, false);
        a.typed('p');
        a.typed('i');
        assert_eq!(a.st.draft(problem(0)), "∫(sin(x),x,0,π)");
        a.key(0, VK_RETURN, false, false);
        let deadline = Instant::now() + Duration::from_secs(8);
        while a.st.tools.solving() {
            a.tick();
            assert!(Instant::now() < deadline);
            std::thread::sleep(Duration::from_millis(5));
        }
        assert_eq!(a.st.tools.solution.as_ref().unwrap().value, "2");
        first.paint()?;
        let a = &mut first.app;
        assert!(a.out.spots.iter().any(|s| matches!(&s.act,Act::Copy(v) if v.contains("\\int"))));
        if !a.st.pal.dark {
            a.theme();
        }
        snapshot(&g, a, "solution")?;
        a.math_action(A::Mode(Mode::Graph));
        a.key(0, VK_A, true, false);
        for c in "r=3*cos(4fi)".chars() {
            a.typed(c);
        }
        assert_eq!(a.st.draft(Field::Formula(0)), "r=3*cos(4φ)");
        first.paint()?;
        let a = &mut first.app;
        let find = |a: &App, pred: fn(&Act) -> bool| a.out.spots.iter().find(|s| pred(&s.act)).unwrap().r;
        let r = find(a, |s| matches!(s, Act::Math(A::Canvas)));
        a.wheel(r.cx(), r.cy(), 120, false);
        assert_eq!(a.st.tools.zoom, -1);
        let r = find(a, |s| matches!(s, Act::Math(A::Select(0))));
        a.right(r.cx(), r.cy());
        assert!(a.menu.is_some());
        a.key(0, VK_ESCAPE, false, false);
        let b = &mut second.app;
        Session::graph(&a.st).exchange(&mut b.st);
        b.set_field(b.st.tools.field());
        b.math_action(A::Select(1));
        b.math_action(A::TogglePair);
        for c in "3*cos(t)".chars() {
            b.typed(c);
        }
        b.key(0, VK_TAB, false, false);
        for c in "2*sin(t)".chars() {
            b.typed(c);
        }
        assert_eq!(b.st.draft(Field::CurveY(1)), "2*sin(t)");
        assert!(a.st.draft(Field::CurveY(1)).is_empty());
        if b.st.pal.dark {
            b.theme();
        }
        snapshot(&g, b, "graphs")?;
        second.paint()?;
        a.math_action(A::Mode(Mode::Basic));
        for c in "3*4=".chars() {
            a.typed(c);
        }
        assert_eq!(a.st.calculator.result().as_deref(), Some("12"));
        a.math_action(A::Mode(Mode::Scientific));
        for c in "sqrt(25)=".chars() {
            a.typed(c);
        }
        assert_eq!(a.st.tools.answer, Some(5.));
        Ok(())
    }
}

#[test]
fn ode_statement_snapshot() -> Result<()> {
    let Some(dir) = std::env::var_os("QUASAR_SNAPSHOTS") else { return Ok(()) };
    let _queue = queue()?;
    let g = Gfx::new()?;
    horizon_core::i18n::set_language(horizon_core::config::Lang::Ru);
    let mut a = App::new(Some("x'=10*(y-x);y'=x*(28-z)-y;z'=x*y-8*z/3;x(0)=1;y(0)=1;z(0)=1;to=20"));
    if !a.st.pal.dark {
        a.theme();
    }
    let start = std::time::Instant::now();
    while a.st.tools.solving() {
        a.tick();
        assert!(start.elapsed().as_secs() < 10);
        std::thread::sleep(std::time::Duration::from_millis(5));
    }
    for (w, h, scale) in [(720, 900, 1.), (700, 1230, 1.5)] {
        let bgra = g.offscreen(w, h, scale, |p| a.draw(p))?;
        horizon_platform::image::save_png(&std::path::PathBuf::from(&dir).join(format!("lorenz-{w}.png")), &horizon_platform::image::Pixels { w, h, bgra })?;
        a.theme();
    }
    Ok(())
}
