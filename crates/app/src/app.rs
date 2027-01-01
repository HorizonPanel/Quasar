use crate::{
    calculator::{problem, Action, Mode},
    input::Pointer,
    state::*,
    ui::*,
    views,
};
use horizon_core::{color::Palette, config::Config, rect};
use std::time::{Duration, Instant};
pub enum Tick {
    GraphParameter,
    SolvePoll,
}
pub struct App {
    pub st: State,
    pub dirty: u32,
    pub out: Out,
    pub menu: Option<(usize, f32, f32)>,
    pub pointer: Pointer,
    pub spawn: Option<bool>,
    next: Instant,
}
fn settings() -> Option<std::path::PathBuf> {
    Some(std::path::PathBuf::from(std::env::var_os("LOCALAPPDATA")?).join("Quasar").join("gesture.json"))
}
impl App {
    pub fn new(query: Option<&str>) -> Self {
        let mut cfg = Config::default();
        if let Some(mode) = settings().and_then(|p| std::fs::read(p).ok()).and_then(|s| serde_json::from_slice(&s).ok()) {
            cfg.graphs.line_gesture = mode;
        }
        let mut app = Self { st: State::new(cfg, horizon_platform::util::system_look()), dirty: 1, out: Out::default(), menu: None, pointer: Pointer::default(), spawn: None, next: Instant::now() };
        app.st.tools.detached = true;
        app.math_action(Action::Mode(Mode::Steps));
        if let Some(q) = query {
            app.st.drafts.entry(problem(0)).or_default().set(q);
            app.math_action(Action::Solve);
        }
        app
    }
    pub fn set(&mut self, change: impl FnOnce(&mut Config)) {
        change(&mut self.st.cfg);
        if let Some(p) = settings() {
            let _ = std::fs::create_dir_all(p.parent().unwrap());
            let _ = std::fs::write(p, serde_json::to_vec(&self.st.cfg.graphs.line_gesture).unwrap());
        }
    }
    pub fn after(&mut self, t: Tick, delay: u64) {
        if matches!(t, Tick::GraphParameter) {
            self.next = Instant::now() + Duration::from_millis(delay);
        }
    }
    pub fn tick(&mut self) {
        if self.st.tools.poll_solution() {
            self.dirty = 1;
        }
        if self.st.tools.running.is_some() && Instant::now() >= self.next {
            self.animate_parameter();
        }
        self.hold();
    }
    pub fn set_field(&mut self, f: Option<Field>) {
        self.st.field = f;
        if let Some(f) = f {
            self.st.drafts.entry(f).or_default();
        }
        self.dirty = 1;
    }
    pub fn edited(&mut self, f: Field) {
        self.st.fold_greek(f);
        match f {
            Field::Problem(..) => self.st.tools.invalidate(),
            Field::Formula(i) | Field::CurveX(i) | Field::CurveY(i) => self.st.tools.hidden[i] = false,
            Field::Parameter(_) | Field::SliderEnd(..) => self.st.tools.running = None,
            _ => {}
        }
        self.dirty = 1;
    }
    pub fn theme(&mut self) {
        let s = &mut self.st;
        s.pal = Palette::new(!s.pal.dark, s.accent, s.cfg.look.tint);
    }
    pub fn draw(&mut self, p: &mut horizon_compose::Painter) {
        let r = p.area();
        let mut ui = Ui::new(p, &self.st);
        let c = ui.c;
        ui.p.fill(r, 0., c.solid);
        let mut a = r.inset(16., 14.);
        let mut top = a.cut_top(32.);
        ui.button(top.cut_right(76.), None, if c.dark { "Светлая" } else { "Тёмная" }, Kind::Normal, Act::Theme);
        top.cut_right(6.);
        ui.button(top.cut_right(114.), None, "+ Новое окно", Kind::Normal, Act::New);
        if self.st.tools.mode == Mode::Graph {
            top.cut_right(6.);
            ui.button(top.cut_right(104.), None, "Копировать", Kind::Normal, Act::CopyGraph).tip = Some("Копия графика в отдельном окне".into());
        }
        ui.text("Quasar", top, 20., 650, c.accent);
        a.cut_top(12.);
        views::calculator_panel(&mut ui, a);
        if let Some(caret) = ui.out.caret {
            ui.p.fill(caret, 0., c.accent);
        }
        if let Some((i, x, y)) = self.menu {
            let (w, h) = views::calculator::LINE_MENU_SIZE;
            let b = rect(x.min(r.w - w - 8.).max(8.), y.min(r.h - h - 8.).max(8.), w, h);
            ui.out = Out::default();
            ui.p.fill(r, 0., horizon_core::color::rgb(0).alpha(0.25));
            ui.p.fill(b, 14., c.solid);
            ui.card(b);
            views::calculator::line_menu(&mut ui, i, b);
        }
        if let Some((x, y)) = self.pointer.pos {
            if let Some(s) = ui.out.spots.iter().rev().find(|s| s.r.contains(x, y)) {
                if let Some(g) = s.glow {
                    ui.p.fill(s.r, g, c.text.alpha(0.07));
                }
                if let Some(tip) = s.tip.as_ref().or_else(|| (s.r.w <= 40. && !s.label.is_empty()).then_some(&s.label)).filter(|_| self.pointer.tip) {
                    let w = (ui.p.measure(tip, 12., 400) + 20.).min(r.w - 12.);
                    let b = rect(x.min(r.w - w - 6.), if y > 48. { y - 38. } else { y + 22. }, w, 30.);
                    ui.p.fill(b, 7., c.text);
                    ui.center(tip, b, 12., 400, c.solid);
                }
            }
        }
        self.out = ui.out;
        self.dirty = 0;
    }
}
