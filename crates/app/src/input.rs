use crate::{
    app::App,
    calculator::{analysis::Command, problem, Action as A, Mode, SLOTS},
    state::*,
    ui::Spot,
};
use horizon_core::{config::LineGesture, edit::Move};
use horizon_platform::clipboard;
use std::time::Instant;
use windows::Win32::UI::Input::KeyboardAndMouse::*;

#[derive(Default)]
pub struct Pointer {
    pub pos: Option<(f32, f32)>,
    pub tip: bool,
    hover: Option<Instant>,
    press: Option<Press>,
    tap: Option<(usize, Instant)>,
}
struct Press {
    spot: Spot,
    x: f32,
    y: f32,
    pan: (f32, f32),
    center: (f64, f64),
    touch: bool,
    time: Instant,
    moved: bool,
}
impl App {
    pub fn key(&mut self, host: isize, k: VIRTUAL_KEY, ctrl: bool, shift: bool) -> bool {
        if k == VK_ESCAPE {
            if self.menu.is_none() && self.st.tools.solving() {
                self.math_action(A::CancelSolve);
            }
            self.menu = None;
            self.dirty = 1;
            return true;
        }
        if ctrl && k == VK_N {
            self.spawn = Some(false);
            return true;
        }
        if self.menu.is_some() {
            return true;
        }
        if self.st.tools.mode == Mode::Basic {
            match k {
                VK_BACK => self.st.calculator.press('\x08'),
                VK_DELETE => self.st.calculator.press('C'),
                VK_RETURN => self.st.calculator.press('='),
                VK_C if ctrl => {
                    if let Some(s) = self.st.calculator.result() {
                        clipboard::write(host, &clipboard::Clip::Text(s));
                    }
                }
                VK_V if ctrl => {
                    if let Some(clipboard::Clip::Text(s)) = clipboard::read(host) {
                        for c in s.chars() {
                            self.st.calculator.press(c);
                        }
                    }
                }
                _ => return false,
            }
            self.dirty = 1;
            return true;
        }
        let Some(f) = self.st.field.or_else(|| self.st.tools.field()) else { return false };
        self.dirty = 1;
        let t = self.st.drafts.entry(f).or_default();
        match k {
            VK_TAB if f == problem(0) && crate::calculator::editor::navigate(t, !shift, true, false) => return true,
            VK_UP | VK_DOWN if !matches!(f, Field::CurveX(_) | Field::CurveY(_)) && self.st.tools.editor.borrow().vertical(f, t, k == VK_DOWN, shift) => return true,
            _ => {}
        }
        if let Some(next) = curve_navigation(Some(f), k, shift) {
            self.set_field(Some(next));
            return true;
        }
        if k == VK_TAB {
            let fields: Vec<_> = self.out.edits.iter().map(|e| e.0).collect();
            if let Some(i) = fields.iter().position(|v| *v == f) {
                let n = fields.len();
                self.set_field(Some(fields[(i + if shift { n - 1 } else { 1 }) % n]));
            }
            return true;
        }
        if k == VK_RETURN {
            match f {
                Field::Problem(..) => self.math_action(A::Solve),
                Field::Scientific => self.math_action(A::Evaluate),
                Field::Bound(i, _) if i >= SLOTS => self.math_action(A::Phase(Command::Apply)),
                _ => {}
            }
            return true;
        }
        if self.edit_key(host, f, k, ctrl, shift) {
            self.edited(f);
        }
        matches!(k, VK_BACK | VK_DELETE | VK_LEFT | VK_RIGHT | VK_HOME | VK_END) || ctrl && matches!(k, VK_A | VK_C | VK_X | VK_V | VK_INSERT)
    }
    pub fn typed(&mut self, c: char) {
        if c.is_control() || self.menu.is_some() {
            return;
        }
        self.dirty = 1;
        if self.st.tools.mode == Mode::Basic {
            self.st.calculator.press(c);
            return;
        }
        if self.st.field.is_none() {
            self.set_field(self.st.tools.field());
        }
        let Some(f) = self.st.field else { return };
        if f == Field::Scientific && c == '=' {
            return self.math_action(crate::calculator::Action::Evaluate);
        }
        if f == Field::Scientific && matches!(c, '+' | '-' | '*' | '/' | '^' | '%' | '!') {
            let input = self.st.drafts.entry(f).or_default();
            if !input.is_empty() && input.selected() == input.text {
                input.go(Move::End, false);
            }
        }

        let input = self.st.drafts.entry(f).or_default();
        let mut buf = [0; 4];
        let key = c.encode_utf8(&mut buf);
        if crate::calculator::editor::applies(f) {
            crate::calculator::editor::insert(input, key);
        } else {
            input.insert(key);
        }

        self.edited(f);
    }
    /// The text of a field is different now.
    fn edit_key(&mut self, host: isize, f: Field, k: VIRTUAL_KEY, ctrl: bool, shift: bool) -> bool {
        let t = self.st.drafts.entry(f).or_default();
        let before = t.text.clone();
        match k {
            VK_LEFT | VK_RIGHT if !ctrl && f == crate::calculator::problem(0) && crate::calculator::editor::navigate(t, k == VK_RIGHT, false, shift) => {}
            VK_BACK | VK_DELETE if f == crate::calculator::problem(0) && crate::calculator::editor::delete(t, k == VK_BACK, ctrl) => {}
            VK_LEFT => t.go(if ctrl { Move::WordLeft } else { Move::Left }, shift),
            VK_RIGHT => t.go(if ctrl { Move::WordRight } else { Move::Right }, shift),
            VK_HOME => t.go(Move::Start, shift),
            VK_END => t.go(Move::End, shift),
            VK_BACK => t.delete(if ctrl { Move::WordLeft } else { Move::Left }),
            VK_DELETE => t.delete(if ctrl { Move::WordRight } else { Move::Right }),
            VK_A if ctrl => t.select_all(),
            VK_C | VK_X | VK_INSERT if ctrl => {
                let s = t.selected();

                if !s.is_empty() {
                    clipboard::write(host, &clipboard::Clip::Text(s));
                    if k == VK_X {
                        t.insert("");
                    }
                }
            }
            VK_V if ctrl => {
                if let Some(clipboard::Clip::Text(s)) = clipboard::read(host) {
                    t.insert(&s);
                }
            }
            _ => return false,
        }

        self.st.drafts[&f].text != before
    }
}
fn curve_navigation(field: Option<Field>, key: VIRTUAL_KEY, shift: bool) -> Option<Field> {
    match (field?, key, shift) {
        (Field::CurveX(i), VK_TAB | VK_RETURN, false) | (Field::CurveX(i), VK_DOWN, _) => Some(Field::CurveY(i)),
        (Field::CurveY(i), VK_TAB | VK_RETURN, true) | (Field::CurveY(i), VK_UP, _) => Some(Field::CurveX(i)),
        _ => None,
    }
}

impl App {
    fn hit(&self, x: f32, y: f32) -> Option<Spot> {
        self.out.spots.iter().rev().find(|s| s.r.contains(x, y)).cloned()
    }
    fn caret(&mut self, g: &horizon_compose::Gfx, f: Field, x: f32, y: f32, select: bool) {
        let Some(&(_, r, size)) = self.out.edits.iter().find(|e| e.0 == f) else { return };
        let t = self.st.drafts.entry(f).or_default();
        let at = self.st.tools.editor.borrow().hit(f, x - r.x, y - r.y).unwrap_or_else(|| g.shared.char_at(&t.text, size, 400, x - r.x));
        t.place(at, select);
    }
    fn slide(&mut self, s: Slide, v: f32) {
        let v = v.clamp(0., 1.);
        match s {
            Slide::Parameter(i) => self.set_parameter(i, v as f64),
            Slide::Trail(i) => self.st.tools.slide_trail(i, v),
        }
    }
    pub fn cancel_press(&mut self) {
        self.pointer.press = None;
    }
    pub fn right(&mut self, x: f32, y: f32) {
        if let Some(Spot { alt: Act::Open(What::Menu(Menu::Curve(i))), .. }) = self.hit(x, y) {
            self.menu = Some((i, x, y));
        } else {
            self.menu = None;
        }
        self.cancel_press();
        self.dirty = 1;
    }
    pub fn down(&mut self, g: &horizon_compose::Gfx, x: f32, y: f32, touch: bool, shift: bool) {
        self.dirty = 1;
        self.cancel_press();
        let Some(spot) = self.hit(x, y) else {
            self.menu = None;
            return;
        };
        if let Act::Field(f) = spot.act {
            self.set_field(Some(f));
            self.caret(g, f, x, y, shift);
        }
        self.pointer.press = Some(Press { spot, x, y, time: Instant::now(), moved: false, touch, center: self.st.tools.center, pan: self.st.tools.pan });
        self.motion(g, x, y);
    }
    pub fn hold(&mut self) {
        if !self.pointer.tip && self.pointer.hover.is_some_and(|t| t.elapsed().as_millis() > 520) {
            self.pointer.tip = true;
            self.dirty = 1;
        }
        if let Some(p) = &self.pointer.press {
            if p.touch && !p.moved && matches!(p.spot.act, Act::Math(A::Select(_))) && self.st.cfg.graphs.line_gesture != LineGesture::DoubleTap && p.time.elapsed().as_millis() >= 550 {
                self.right(p.x, p.y);
            }
        }
    }
    pub fn motion(&mut self, g: &horizon_compose::Gfx, x: f32, y: f32) {
        self.pointer.pos = Some((x, y));
        self.pointer.hover = Some(Instant::now());
        self.pointer.tip = false;
        self.dirty = 1;
        self.st.tools.cursor = self.hit(x, y).filter(|s| matches!(s.act, Act::Math(A::Canvas))).map(|s| ((x - s.r.x) as f64, (y - s.r.y) as f64));
        let Some(p) = self.pointer.press.as_mut() else { return };
        let (dx, dy) = (x - p.x, y - p.y);
        p.moved |= dx.hypot(dy) > 4.;
        let r = p.spot.r;
        match p.spot.act {
            Act::Field(f) if p.moved => self.caret(g, f, x, y, true),
            Act::Slide(s) => {
                let pad = if r.h > 26. { r.h / 2. } else { 0. };
                self.slide(s, (x - r.x - pad) / (r.w - 2. * pad).max(1.));
            }
            Act::Math(A::Canvas) if p.moved => {
                let v = self.st.tools.view(r.w, r.h);
                let scale = v.span / v.size.0;
                self.st.tools.center = (p.center.0 - dx as f64 * scale, p.center.1 + dy as f64 * scale);
            }
            Act::Math(A::ReportBody) => self.st.tools.scroll_report(p.pan.0 - dx, p.pan.1 - dy),
            _ => {}
        }
    }
    pub fn up(&mut self, host: isize, x: f32, y: f32) {
        let Some(p) = self.pointer.press.take() else { return };
        self.dirty = 1;
        let r = p.spot.r;
        if !r.contains(x, y) || p.touch && p.moved {
            return;
        }
        match p.spot.act {
            Act::Math(A::Canvas) if !p.moved => {
                let v = self.st.tools.view(r.w, r.h);
                self.st.phase_click(v.world(((x - r.x) as f64, (y - r.y) as f64)), v.span / v.size.0);
            }
            Act::Math(a) => {
                if let A::Select(i) = a {
                    if p.touch && self.st.cfg.graphs.line_gesture != LineGesture::LongPress {
                        if self.pointer.tap.take().is_some_and(|(j, t)| i == j && t.elapsed().as_millis() < 380) {
                            self.right(x, y);
                            return;
                        }
                        self.pointer.tap = Some((i, Instant::now()));
                    }
                }
                self.math_action(a);
            }
            Act::Calculate(c) => self.st.calculator.press(c),
            Act::Copy(s) => {
                clipboard::write(host, &clipboard::Clip::Text(s));
            }
            Act::None => self.menu = None,
            Act::Theme => self.theme(),
            Act::New => self.spawn = Some(false),
            Act::CopyGraph => self.spawn = Some(true),
            _ => {}
        }
    }
    pub fn wheel(&mut self, x: f32, y: f32, delta: i32, horizontal: bool) {
        let Some(s) = self.hit(x, y) else { return };
        let r = s.r;
        self.dirty = 1;
        match s.act {
            Act::Slide(sl) => self.slide(sl, s.value + delta as f32 / 2400.),
            Act::Math(A::Canvas) if !horizontal => {
                let t = &mut self.st.tools;
                t.wheel += delta;
                let steps = t.wheel / 120;
                t.wheel %= 120;
                let cursor = ((x - r.x) as f64, (y - r.y) as f64);
                let before = t.view(r.w, r.h).world(cursor);
                t.zoom = (t.zoom - steps).clamp(-16, 16);
                let after = t.view(r.w, r.h).world(cursor);
                t.center.0 += before.0 - after.0;
                t.center.1 += before.1 - after.1;
            }
            _ if self.st.tools.mode == Mode::Steps => {
                let t = &mut self.st.tools;
                let (a, b) = t.pan;
                let d = delta as f32 * 0.6;
                if horizontal {
                    t.scroll_report(a + d, b)
                } else {
                    t.scroll_report(a, b - d)
                }
            }
            _ => {}
        }
    }
}
