//! Widget state lives only for the current Horizon session.
use crate::app::App;
pub mod analysis;
pub mod editor;
pub mod trail;
pub mod transfer;
use crate::state::{Field, State};
use crate::views::topic;
use horizon_compose::painter::LineStyle;
use horizon_core::solver::worked::{self, Domain, Report};
use horizon_core::{
    edit::{Move, TextBox},
    graph::{Plot, Segment, View},
    math::scalar,
};
use std::cell::RefCell;
use std::collections::BTreeMap;
use std::sync::{
    atomic::{AtomicBool, AtomicUsize, Ordering},
    mpsc, Arc,
};
pub use transfer::Transfer;

#[derive(Default, Debug, Clone, Copy, PartialEq)]
pub enum Mode {
    #[default]
    Basic,
    Scientific,
    Graph,
    Steps,
}

#[derive(Clone, Copy)]
pub enum Action {
    Mode(Mode),
    Example(&'static str),
    SolverKey(&'static str),
    LimitSide(&'static str),
    Ode(&'static str, &'static str),
    Keypad,
    Functions,
    Options,
    ReportBody,
    Solve,
    ToGraph(Transfer),
    Axis(usize),
    ClearData,
    ContinueTrail,
    Vectors,
    Equilibria,
    NextRoot,
    Phase(analysis::Command),
    SearchComplex,
    Domain(Domain),
    CancelSolve,
    Details,
    PanMath(f32, f32),
    Insert(&'static str),
    Degrees,
    Evaluate,
    Select(usize),
    TogglePair,
    Line(usize, LineEdit),
    Gestures,
    Gesture(horizon_core::config::LineGesture),
    Canvas,
    Visible,
    Parameter(usize),
    Animate(usize),
    Pan(i8, i8),
    Zoom(i32),
    Reset,
}

pub const EXAMPLES: [&str; 4] = ["y=a*sin(x)", "x^2+y^2=9", "(3*cos(t),2*sin(t))", "r=3*cos(4θ)"];
pub const SLOTS: usize = 8;

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub struct CurveLine {
    pub style: LineStyle,
    pub color: Option<usize>,
    pub width: Option<u8>,
}
#[derive(Clone, Copy)]
pub enum LineEdit {
    Style(LineStyle),
    Width(Option<u8>),
    Color(usize),
    Reset,
}
impl CurveLine {
    pub fn thickness(self, active: bool) -> f32 {
        self.width.map(f32::from).unwrap_or(if active { 2.6 } else { 1.9 })
    }
    pub fn apply(&mut self, edit: LineEdit) {
        match edit {
            LineEdit::Style(style) => self.style = style,
            LineEdit::Width(width) => self.width = width,
            LineEdit::Color(index) => self.color = Some(index),
            LineEdit::Reset => *self = Self::default(),
        }
    }
}

#[derive(PartialEq)]
struct Key {
    source: String,
    view: View,
    vars: [f64; 27],
    range: (f64, f64),
}
struct Cached {
    key: Key,
    lines: Vec<Segment>,
}

#[derive(Default)]
pub struct Tools {
    pub editor: RefCell<editor::Editor>,
    pub detached: bool,

    pub resume: Option<Field>,
    pub mode: Mode,
    pub keypad: bool,
    pub functions: bool,
    pub symbolic: bool,
    pub options: bool,
    pub extent: std::cell::Cell<(f32, f32)>,
    pub solution: Option<Report>,
    pub domain: Domain,
    pub ode: (&'static str, &'static str),
    pub details: bool,
    pub pan: (f32, f32),
    pending: Option<Job>,
    pub degrees: bool,
    pub answer: Option<f64>,
    pub selected: usize,
    pub hidden: [bool; SLOTS],
    pub lines: [CurveLine; SLOTS],
    pub imports: [Option<transfer::Imported>; SLOTS],
    pub transfer_error: Option<&'static str>,
    pub axes: [usize; 2],
    pub no_vectors: bool,
    pub no_roots: bool,
    pub eq_index: usize,
    pub analysis: analysis::Analysis,
    pub phase_notice: Option<&'static str>,
    pub gestures: bool,

    pub paired: [bool; SLOTS],
    greek: BTreeMap<Field, horizon_core::graph::GreekInput>,
    /// Letter index (a = 0), independent of the order in the slider list.
    pub parameter: usize,
    pub center: (f64, f64),
    pub zoom: i32,
    pub wheel: i32,
    pub running: Option<(usize, bool)>,
    pub cursor: Option<(f64, f64)>,
    cache: [RefCell<Option<Cached>>; SLOTS],
}

struct Job {
    cancel: Arc<AtomicBool>,
    result: mpsc::Receiver<Report>,
}
impl Drop for Job {
    fn drop(&mut self) {
        self.cancel.store(true, Ordering::Relaxed)
    }
}
pub fn problem(i: u8) -> Field {
    Field::Problem(horizon_core::solver::Task::Equation, i)
}

fn solver_key(input: &mut TextBox, key: &str) {
    match key {
        "←" | "→" => {
            if !editor::navigate(input, key == "→", false, false) {
                input.go(if key == "→" { Move::Right } else { Move::Left }, false)
            }
        }
        "⌫" => {
            if !editor::delete(input, true, false) {
                input.delete(Move::Left)
            }
        }
        "²" if !input.selected().is_empty() => input.insert(&format!("({})²", input.selected())),
        "AC" => input.set(""),
        ")" if input.selected().is_empty() && input.text.chars().nth(input.caret) == Some(')') => input.go(Move::Right, false),
        _ => {
            if let Some((head, tail)) = key.split_once('|') {
                let selected = input.selected();
                let text = format!("{head}{selected}{tail}");
                if input.len() - selected.chars().count() + text.chars().count() > 2000 {
                    return;
                }
                input.insert(&text);
                if selected.is_empty() {
                    for _ in tail.chars() {
                        input.go(Move::Left, false)
                    }
                }
            } else {
                editor::insert(input, key)
            }
        }
    }
}
impl Tools {
    pub fn scroll_report(&mut self, x: f32, y: f32) {
        let (w, h) = self.extent.get();
        self.pan = (x.clamp(0., w), y.clamp(0., h));
    }
    pub fn invalidate(&mut self) {
        self.pending = None;
        self.solution = None;
        self.transfer_error = None;
        self.extent.set((0., 0.));
        self.details = false;
        self.pan = (0., 0.);
    }
    pub fn ode_selection<'a>(&self, src: &'a str) -> (&'a str, &'a str) {
        let explicit = editor::ode_modes(src);
        if explicit.0 != "auto" || self.ode.0.is_empty() {
            return explicit;
        }
        (self.ode.0, if editor::ode_boundary(src) && !self.ode.1.is_empty() { self.ode.1 } else { "newton" })
    }
    pub fn ode_options(&self, src: &str) -> String {
        if !worked::query::differential(src) || editor::ode_modes(src).0 != "auto" {
            return String::new();
        }
        let (mode, shoot) = self.ode_selection(src);
        match mode {
            "auto" => String::new(),
            "rk4" | "heun" | "midpoint" if shoot != "newton" => format!(";method={mode};shoot={shoot}"),
            _ => format!(";method={mode}"),
        }
    }
    pub fn solving(&self) -> bool {
        self.pending.is_some() || self.analysis.busy()
    }
    fn start(&mut self, fields: [String; 5], imag: Option<[String; 2]>) {
        self.invalidate();
        let (sender, result) = mpsc::channel();
        let cancel = Arc::new(AtomicBool::new(false));
        self.pending = Some(Job { cancel: cancel.clone(), result });
        let domain = self.domain;
        static ACTIVE: AtomicUsize = AtomicUsize::new(0);
        struct Slot;
        impl Drop for Slot {
            fn drop(&mut self) {
                ACTIVE.fetch_sub(1, Ordering::Relaxed);
            }
        }
        if ACTIVE.try_update(Ordering::Relaxed, Ordering::Relaxed, |n| (n < 4).then_some(n + 1)).is_err() {
            return;
        }
        let slot = Slot;
        let _ = std::thread::Builder::new().name("solver".into()).stack_size(8 * 1024 * 1024).spawn(move || {
            let _slot = slot;
            let fields = fields.each_ref().map(String::as_str);
            let report = worked::query::solve(fields, domain, imag.as_ref().map(|b| b.each_ref().map(String::as_str)), cancel);
            let _ = sender.send(report);
        });
    }
    pub fn poll_solution(&mut self) -> bool {
        let changed = self.poll_phase() | self.poll_trails();
        let Some(job) = &self.pending else { return changed };
        self.solution = Some(match job.result.try_recv() {
            Ok(report) => report,
            Err(mpsc::TryRecvError::Empty) => return changed,
            Err(_) => Report { answer: "Solver unavailable. Try again.", ..Default::default() },
        });
        self.pending = None;
        true
    }
}

/// The foreground calculator uses State's normal text editor. Park only its fields
/// when switching windows, leaving unrelated drafts and settings in place.
#[derive(Default)]
pub struct Session {
    pub tools: Tools,
    calculator: horizon_core::calc::Calculator,
    drafts: BTreeMap<Field, TextBox>,
}

fn math_field(f: Field) -> bool {
    matches!(f, Field::Problem(..) | Field::Scientific | Field::Formula(_) | Field::CurveX(_) | Field::CurveY(_) | Field::Bound(..) | Field::Parameter(_) | Field::SliderEnd(..))
}

impl Session {
    #[cfg(test)]
    pub fn draft(&self, field: Field) -> &str {
        self.drafts.get(&field).map_or("", |t| t.text.as_str())
    }

    pub fn graph(st: &State) -> Self {
        let t = &st.tools;
        // Rebuild caches on demand. A copy has its own pointer and editing state.
        let tools = Tools {
            mode: Mode::Graph,
            detached: true,
            resume: st.field.filter(|f| math_field(*f)).or(t.resume),
            selected: t.selected,
            hidden: t.hidden,
            lines: t.lines,
            imports: t.imports.clone(),
            no_vectors: t.no_vectors,
            no_roots: t.no_roots,
            eq_index: t.eq_index,
            analysis: t.analysis.copy(),
            paired: t.paired,
            parameter: t.parameter,
            center: t.center,
            zoom: t.zoom,
            gestures: t.gestures,
            running: t.running,
            ..Default::default()
        };
        let drafts = st.drafts.iter().filter(|(k, _)| math_field(**k) && !matches!(k, Field::Scientific | Field::Problem(..))).map(|(k, v)| (*k, v.clone())).collect();
        Self { tools, drafts, ..Default::default() }
    }

    pub fn exchange(&mut self, st: &mut State) {
        std::mem::swap(&mut self.tools, &mut st.tools);
        std::mem::swap(&mut self.calculator, &mut st.calculator);
        let drafts = st.drafts.extract_if(.., |k, _| math_field(*k)).collect();
        st.drafts.append(&mut self.drafts);
        self.drafts = drafts;
    }
}

impl Tools {
    pub fn field(&self) -> Option<Field> {
        match self.mode {
            Mode::Basic => None,
            Mode::Steps => Some(problem(0)),
            Mode::Scientific => Some(Field::Scientific),
            Mode::Graph if self.imports[self.selected].as_ref().is_some_and(|v| v.samples.is_some()) => None,
            Mode::Graph if self.paired[self.selected] => Some(Field::CurveX(self.selected)),
            Mode::Graph => Some(Field::Formula(self.selected)),
        }
    }
    pub fn view(&self, w: f32, h: f32) -> View {
        let base = self.analysis.extent.map_or(16., |(dx, dy)| 1.18 * dx.max(dy * w as f64 / h.max(1.) as f64));
        View { size: (w as f64, h as f64), center: self.center, span: (base * 2f64.powi(self.zoom)).clamp(1e-7, 1e11) }
    }
    pub fn draw(&self, i: usize, source: &str, plot: &Plot, (view, mut vars, range): (View, [f64; 27], (f64, f64)), paint: impl FnOnce(&[Segment])) {
        for (id, value) in vars.iter_mut().enumerate() {
            if plot.params & (1 << id) == 0 {
                *value = 0.;
            } else if !value.is_finite() {
                return;
            }
        }
        let key = Key { source: source.into(), view, vars, range };
        let mut slot = self.cache[i].borrow_mut();
        if slot.as_ref().is_none_or(|s| s.key != key) {
            let mut effective = Some(range);
            if let Some(v) = self.imported(i, source).filter(|_| plot.uses_range()) {
                if let Some((a, b)) = v.limits {
                    let r = (range.0.max(a), range.1.min(b));
                    effective = (r.0 < r.1).then_some(r)
                }
                if let Some(d) = &v.guard {
                    effective = effective.and_then(|r| Plot::branch(d, v.range.0, r, vars))
                }
            }
            *slot = Some(Cached { key, lines: effective.map_or_else(Vec::new, |r| plot.segments(view, vars, r)) });
        }
        paint(&slot.as_ref().unwrap().lines);
    }
}

impl State {
    pub fn fold_greek(&mut self, field: Field) {
        if field == problem(0) {
            self.tools.editor.borrow_mut().edit(self.drafts.entry(field).or_default())
        }
        if math_field(field) {
            let angle_alias = matches!(field, Field::Scientific | Field::Problem(..));
            self.tools.greek.entry(field).or_default().edit_math(self.drafts.entry(field).or_default(), angle_alias);
        }
    }

    pub fn scientific(&self) -> Option<f64> {
        scalar(self.draft(Field::Scientific), self.tools.degrees, self.tools.answer)
    }
    pub fn graph_source(&self, i: usize) -> std::borrow::Cow<'_, str> {
        use std::borrow::Cow;
        if !self.tools.paired[i] {
            return Cow::Borrowed(self.draft(Field::Formula(i)));
        }
        let (x, y) = (self.draft(Field::CurveX(i)).trim(), self.draft(Field::CurveY(i)).trim());
        if x.is_empty() && y.is_empty() {
            return Cow::Borrowed("");
        }
        Cow::Owned(format!("x(t)={x}; y(t)={y}"))
    }

    pub fn plot_range(&self, i: usize) -> Option<(f64, f64)> {
        let bound = |end: bool| scalar(self.draft(Field::Bound(i, end)), false, None);
        let (lo, hi) = (bound(false)?, bound(true)?);
        (lo < hi && (hi - lo).is_finite()).then_some((lo, hi))
    }
    pub fn slider_range(&self, id: usize) -> Option<(f64, f64)> {
        let bound = |end| scalar(self.draft(Field::SliderEnd(id, end)), false, None);
        let (lo, hi) = (bound(false)?, bound(true)?);
        (lo < hi && (hi - lo).is_finite()).then_some((lo, hi))
    }
    pub fn plot_variables(&self) -> [f64; 27] {
        std::array::from_fn(|i| self.drafts.get(&Field::Parameter(i)).map_or(1., |t| scalar(&t.text, false, None).unwrap_or(f64::NAN)))
    }
}

impl App {
    pub fn set_parameter(&mut self, id: usize, fraction: f64) {
        if let Some((lo, hi)) = self.st.slider_range(id) {
            let v = lo + (hi - lo) * fraction.clamp(0., 1.);
            let precision = (4. - (hi - lo).log10().floor()).clamp(0., 12.) as usize;
            let value = format!("{v:.precision$}");
            self.st.drafts.entry(Field::Parameter(id)).or_default().set(&value);
            self.dirty |= topic::EDIT;
        }
    }

    pub fn animate_parameter(&mut self) {
        let Some((id, back)) = self.st.tools.running.take() else { return };
        if self.st.tools.mode != Mode::Graph {
            return;
        }
        let Some((lo, hi)) = self.st.slider_range(id) else { return };
        let Some(v) = scalar(self.st.draft(Field::Parameter(id)), false, None) else { return };
        let u = (v - lo) / (hi - lo) + if back { -0.005 } else { 0.005 };
        self.set_parameter(id, u);
        self.st.tools.running = Some((id, u >= 1. || (back && u > 0.)));
        self.after(crate::app::Tick::GraphParameter, 40);
    }

    pub fn math_action(&mut self, action: Action) {
        let t = &mut self.st.tools;
        if matches!(action, Action::Mode(_) | Action::Parameter(_)) {
            t.running = None;
        }
        match action {
            Action::Line(i, edit) => t.lines[i].apply(edit),
            Action::Gestures => t.gestures = !t.gestures,
            Action::Gesture(mode) => self.set(|cfg| cfg.graphs.line_gesture = mode),
            Action::Keypad => t.keypad = !t.keypad,
            Action::Functions => {
                (t.functions, t.symbolic) = match (t.functions, t.symbolic) {
                    (false, true) => (true, true),
                    (true, true) => (false, false),
                    (true, false) => (false, true),
                    _ => (true, false),
                }
            }
            Action::Options => {
                t.options = !t.options;
                self.set_field(Some(problem(0)));
            }
            Action::ReportBody => {}
            Action::Ode(key, value) => {
                t.invalidate();
                let input = self.st.drafts.entry(problem(0)).or_default();
                if editor::ode_modes(&input.text).0 != "auto" {
                    t.ode = Default::default();
                    editor::set_ode(input, key, value);
                    self.edited(problem(0));
                } else if key == "shoot" {
                    t.ode.1 = value
                } else {
                    t.ode.0 = value
                }
                self.set_field(Some(problem(0)));
            }
            Action::LimitSide(side) => {
                self.set_field(Some(problem(0)));
                editor::set_side(self.st.drafts.entry(problem(0)).or_default(), side);
                self.edited(problem(0));
            }
            Action::SolverKey(key) => {
                let field = self.st.field.filter(|f| matches!(f, Field::Problem(..))).unwrap_or(problem(0));
                self.set_field(Some(field));
                let input = self.st.drafts.entry(field).or_default();
                let before = input.text.clone();
                solver_key(input, key);
                if input.text != before {
                    self.edited(field);
                }
            }
            Action::Details => {
                t.details = !t.details;
                t.pan = (0., 0.);
            }
            Action::Domain(d) => {
                t.invalidate();
                t.domain = d;
                self.set_field(Some(problem(0)));
            }
            Action::CancelSolve => t.invalidate(),
            Action::PanMath(x, y) => t.pan = (x, y),
            Action::Example(_) | Action::Solve | Action::SearchComplex => {
                if let Action::Example(source) = action {
                    self.st.drafts.insert(problem(0), TextBox::new(source));
                    for i in [1, 2] {
                        self.st.drafts.remove(&problem(i));
                    }
                }
                t.keypad = false;
                let input = |i, default| self.st.drafts.get(&problem(i)).map_or(default, |b| b.text.as_str());
                let imag = matches!(action, Action::SearchComplex).then(|| [input(5, "-10"), input(6, "10")].map(str::to_owned));
                let source = input(0, "");
                let variable = if worked::query::kind(source) == horizon_core::solver::Task::Equation { input(2, "") } else { "" };
                let options = t.ode_options(source);
                let variable = if options.is_empty() { variable } else { options.as_str() };
                t.start([source, input(1, ""), variable, input(3, "-10"), input(4, "10")].map(str::to_owned), imag);
                self.after(crate::app::Tick::SolvePoll, 20);
                self.set_field(Some(problem(0)));
            }
            Action::Animate(id) => {
                t.parameter = id;
                if t.running.is_some() {
                    t.running = None;
                } else {
                    t.running = Some((id, false));
                    self.after(crate::app::Tick::GraphParameter, 40);
                }
            }
            Action::Mode(mode) => {
                if mode != Mode::Graph {
                    t.pause_trails();
                    t.analysis.job = None;
                    t.analysis.region = false
                }
                t.mode = mode;
                if mode == Mode::Steps {
                    for (i, text) in [(3, "-10"), (4, "10"), (5, "-10"), (6, "10")] {
                        self.st.drafts.entry(problem(i)).or_insert_with(|| TextBox::new(text));
                    }
                }
                if mode == Mode::Graph {
                    for (i, hidden) in t.hidden.iter_mut().enumerate() {
                        self.st.drafts.entry(Field::Bound(i, false)).or_insert_with(|| TextBox::new("0"));
                        self.st.drafts.entry(Field::Bound(i, true)).or_insert_with(|| TextBox::new("2π"));
                        if i == 2 && !self.st.drafts.contains_key(&Field::Formula(i)) {
                            t.paired[i] = true;
                            self.st.drafts.insert(Field::CurveX(i), TextBox::new("3*cos(t)"));
                            self.st.drafts.insert(Field::CurveY(i), TextBox::new("2*sin(t)"));
                        }
                        if let Some(example) = EXAMPLES.get(i) {
                            self.st.drafts.entry(Field::Formula(i)).or_insert_with(|| {
                                *hidden = i != 0;
                                TextBox::new(example)
                            });
                        }
                    }
                    for i in 0..26 {
                        self.st.drafts.entry(Field::SliderEnd(i, false)).or_insert_with(|| TextBox::new("-10"));
                        self.st.drafts.entry(Field::SliderEnd(i, true)).or_insert_with(|| TextBox::new("10"));
                        self.st.drafts.entry(Field::Parameter(i)).or_insert_with(|| TextBox::new("1"));
                    }
                }
            }
            Action::ToGraph(kind) => {
                if let Err(e) = transfer::import(&mut self.st, kind) {
                    self.st.tools.transfer_error = Some(e)
                } else {
                    self.set_field(None)
                }
            }
            Action::Axis(i) => t.cycle_axis(i),
            Action::Phase(cmd) => {
                self.st.phase_command(cmd);
                if self.st.tools.analysis.busy() {
                    self.after(crate::app::Tick::SolvePoll, 20);
                }
                self.set_field(None);
            }
            Action::Vectors => t.no_vectors = !t.no_vectors,
            Action::Equilibria => {
                t.no_roots = !t.no_roots;
                t.phase_notice = None
            }
            Action::NextRoot => {
                t.eq_index = t.eq_index.wrapping_add(1);
                t.phase_notice = None
            }
            Action::ContinueTrail => {
                t.toggle_trail();
                if t.trails_running() {
                    self.after(crate::app::Tick::SolvePoll, 20);
                }
            }
            Action::ClearData => {
                let i = t.selected;
                if t.imports[i].as_ref().is_some_and(|v| v.samples.is_some()) {
                    t.imports[i] = None;
                    t.cache[i].replace(None);
                    self.st.drafts.insert(Field::Formula(i), TextBox::default());
                }
            }
            Action::Canvas => return,
            Action::Degrees => t.degrees = !t.degrees,
            Action::Evaluate => {
                if let Some(value) = self.st.scientific() {
                    self.st.tools.answer = Some(value);
                    let input = self.st.drafts.entry(Field::Scientific).or_default();
                    input.set(&value.to_string());
                    input.select_all();
                }
            }
            Action::Insert(key) => {
                let input = self.st.drafts.entry(Field::Scientific).or_default();
                if !input.is_empty() && input.selected() == input.text && matches!(key, "+" | "−" | "×" | "÷" | "^" | "!" | "%" | "^2") {
                    input.go(Move::End, false);
                }
                match key {
                    "C" => input.set(""),
                    "1/x" if !input.is_empty() && input.len() < 500 => input.set(&format!("1/({})", input.text)),
                    "1/x" => input.insert("1/("),
                    "⌫" => input.delete(Move::Left),
                    _ => editor::insert(input, key),
                }
                self.st.fold_greek(Field::Scientific);
            }
            Action::TogglePair => {
                let i = t.selected;
                t.paired[i] = !t.paired[i];
                t.parameter = t.running.map_or(0, |(id, _)| id);
            }
            Action::Select(i) => {
                t.selected = i;
                t.analysis.region = false;
                t.eq_index = 0;
                t.phase_notice = None;
                t.parameter = t.running.map_or(0, |(id, _)| id);
            }
            Action::Visible => t.hidden[t.selected] = !t.hidden[t.selected],
            Action::Parameter(i) => t.parameter = i,
            Action::Pan(dx, dy) => {
                let d = t.view(1., 1.).span / 8.;
                t.center.0 += dx as f64 * d;
                t.center.1 += dy as f64 * d;
            }
            Action::Zoom(delta) => t.zoom = (t.zoom + delta).clamp(-16, 16),
            Action::Reset => {
                t.analysis.extent = None;
                t.zoom = 0;
                t.center = (0., 0.);
            }
        }
        if matches!(action, Action::Mode(_) | Action::Select(_) | Action::TogglePair | Action::Insert(_) | Action::Evaluate | Action::Parameter(_)) {
            self.set_field(self.st.tools.field());
        }
        self.dirty |= topic::VIEW | topic::EDIT;
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn ode_choice_is_local_and_controls_the_solver() {
        let src = "y′′=-y^3;y(0)=0;y(1)=1";
        let a = Tools { ode: ("rk4", "secant"), ..Default::default() };
        let b = Tools::default();
        assert_eq!(b.ode_options(src), "");
        assert_eq!(a.ode_options("x+2"), "");
        assert_eq!(a.ode_options("y′′=-y;y(0)=1;y′(0)=0"), ";method=rk4");
        assert_eq!(a.ode_options("y′=y;method=factor"), "");
        let opts = a.ode_options(src);
        let r = worked::query::solve([src, "", &opts, "", ""], Domain::Auto, None, Default::default());
        assert!(r.approximate && r.steps.iter().any(|s| s.rule == "Shooting by secants"), "{r:?}");
    }
    #[test]
    fn keypad_edits_at_selection_and_inside_templates() {
        let mut input = TextBox::new("x+2");
        input.select_all();
        solver_key(&mut input, "sin(|)");
        assert_eq!(input.text, "sin(x+2)");
        solver_key(&mut input, "AC");
        for key in ["1", "+", "sqrt(|)", "9", ")", "+", "2"] {
            solver_key(&mut input, key)
        }
        assert_eq!(input.text, "1+sqrt(9)+2");
        solver_key(&mut input, "AC");
        for key in ["∑(|,n,1,∞)", "1", "/", "n", "²"] {
            solver_key(&mut input, key)
        }
        assert_eq!(input.text, "∑(1/n²,n,1,∞)");
        let mut tools = Tools::default();
        tools.extent.set((125., 900.));
        tools.scroll_report(-1., 5000.);
        assert_eq!(tools.pan, (0., 900.));
        tools.invalidate();
        assert_eq!(tools.pan, (0., 0.));
    }
    use super::*;
    use horizon_core::config::{Config, Lang};
    use horizon_platform::util::SystemLook;
    #[test]
    fn editing_cancels_the_old_solver_and_a_new_request_can_finish() {
        let mut t = Tools::default();
        t.start(["x^31-x-1=0", "", "x", "0", "1"].map(String::from), None);
        let token = t.pending.as_ref().unwrap().cancel.clone();
        t.invalidate();
        assert!(token.load(Ordering::Relaxed) && !t.solving() && !t.poll_solution());
        t.start(["x=7", "", "x", "0", "1"].map(String::from), None);
        let deadline = std::time::Instant::now() + std::time::Duration::from_secs(5);
        while !t.poll_solution() {
            assert!(std::time::Instant::now() < deadline);
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        assert_eq!(t.solution.unwrap().value, "{7}");
    }
    #[test]
    fn greek_input_is_local_to_calculator_fields() {
        let look = SystemLook { dark: true, transparency: true, animations: true, h24: true, language: Lang::En };
        let mut st = State::new(Config::default(), look);
        for field in [
            Field::Formula(0),
            Field::CurveX(2),
            Field::CurveY(2),
            Field::Bound(2, true),
            Field::Parameter(0),
            Field::SliderEnd(0, true),
            Field::Scientific,
            Field::Problem(horizon_core::solver::Task::Expression, 0),
        ] {
            st.drafts.insert(field, TextBox::new("2pi"));
            st.fold_greek(field);
            assert_eq!(st.draft(field), "2π");
        }
        assert_eq!(st.scientific(), Some(std::f64::consts::TAU));
        st.drafts.insert(Field::Formula(0), TextBox::new("r=cos(3theta+pi/2)+fi"));
        st.fold_greek(Field::Formula(0));
        assert_eq!(st.draft(Field::Formula(0)), "r=cos(3θ+π/2)+φ");
        assert_eq!(Plot::parse(st.draft(Field::Formula(0))).unwrap().params, 0);
        st.drafts.insert(Field::Search, TextBox::new("theta pi"));
        st.fold_greek(Field::Search);
        assert_eq!(st.draft(Field::Search), "theta pi");
    }

    #[test]
    fn graph_copy_keeps_non_calculator_drafts_shared() {
        let look = horizon_platform::util::SystemLook { dark: true, transparency: true, animations: true, h24: true, language: horizon_core::config::Lang::En };
        let mut st = State::new(Default::default(), look);
        st.drafts.insert(Field::Search, TextBox::new("one"));
        st.drafts.insert(Field::Formula(0), TextBox::new("r=cos(3φ)"));
        st.drafts.insert(Field::Scientific, TextBox::new("1+2"));
        st.drafts.insert(problem(0), TextBox::new("lim"));
        st.fold_greek(problem(0));
        let mut copy = Session::graph(&st);
        copy.exchange(&mut st);
        assert_eq!(st.draft(problem(0)), "");
        st.drafts.insert(problem(0), TextBox::new("sum"));
        st.fold_greek(problem(0));
        assert_eq!(st.draft(Field::Formula(0)), "r=cos(3φ)");
        assert_eq!(st.draft(Field::Scientific), "");
        st.drafts.get_mut(&Field::Search).unwrap().set("two");
        st.drafts.get_mut(&Field::Formula(0)).unwrap().set("y=x");
        copy.exchange(&mut st);
        assert_eq!(st.draft(Field::Search), "two");
        assert_eq!(st.draft(Field::Scientific), "1+2");
        assert_eq!(st.draft(Field::Formula(0)), "r=cos(3φ)");
        assert_eq!(copy.draft(Field::Formula(0)), "y=x");
        assert_eq!(copy.draft(problem(0)), "∑(,n,,)");
        assert_eq!(st.draft(problem(0)), "lim(,x,)");
        st.drafts.get_mut(&problem(0)).unwrap().insert("fi+lambda+inf");
        st.fold_greek(problem(0));
        assert_eq!(st.draft(problem(0)), "lim(φ+λ+∞,x,)");
    }

    #[test]
    fn curve_line_settings_are_independent() {
        let mut tools = Tools::default();
        assert_eq!(tools.lines[2].thickness(true), 2.6);
        assert_eq!(tools.lines[2].thickness(false), 1.9);
        tools.lines[2].apply(LineEdit::Style(LineStyle::LongDash));
        tools.lines[2].apply(LineEdit::Color(6));
        tools.lines[2].apply(LineEdit::Width(Some(5)));
        tools.lines[4].apply(LineEdit::Style(LineStyle::Dots));
        tools.selected = 4;
        tools.zoom = 3;
        assert_eq!(tools.lines[2].thickness(false), 5.);
        assert_eq!(tools.lines[2].style, LineStyle::LongDash);
        assert_eq!(tools.lines[2].color, Some(6));
        assert_eq!(tools.lines[4].color, None);
        assert_eq!(tools.lines[4].thickness(true), 2.6);
        tools.lines[2].apply(LineEdit::Reset);
        assert_eq!(tools.lines[2], CurveLine::default());
        assert_eq!(tools.lines[4].style, LineStyle::Dots);
    }

    #[test]
    fn curve_editor_ellipse_and_cache() {
        let mut st = State::new(Config::default(), SystemLook { dark: true, transparency: true, animations: true, h24: true, language: Lang::Ru });
        let i = 4;
        st.tools.selected = i;
        st.tools.mode = Mode::Graph;
        st.tools.paired[i] = true;
        assert_eq!(st.tools.field(), Some(Field::CurveX(i)));
        st.drafts.insert(Field::Bound(i, false), TextBox::new("0"));
        st.drafts.insert(Field::Bound(i, true), TextBox::new("2π"));
        st.drafts.insert(Field::CurveX(i), TextBox::new("3*cos(t)"));
        assert!(Plot::parse(&st.graph_source(i)).is_none());
        let view = View { center: (0., 0.), span: 12., size: (400., 300.) };
        let draw = |st: &State| {
            let s = st.graph_source(i);
            let p = Plot::parse(&s).unwrap();
            assert_eq!(p.params, 0);
            let mut result = Vec::new();
            st.tools.draw(i, &s, &p, (view, [0.; 27], st.plot_range(i).unwrap()), |lines| result.extend_from_slice(lines));
            result
        };
        st.drafts.insert(Field::CurveY(i), TextBox::new("2*sin(t)"));
        let ellipse = draw(&st);
        assert!(!ellipse.is_empty());
        for &p in ellipse.iter().flatten() {
            let (x, y) = view.world(p);
            assert!((x * x / 9. + y * y / 4. - 1.).abs() < 1e-10);
        }
        for source in ["(3*cos(t),2*sin(t))", "x(t)=3*cos(t); y(t)=2*sin(t)"] {
            assert_eq!(ellipse, Plot::parse(source).unwrap().segments(view, [0.; 27], (0., std::f64::consts::TAU)));
        }
        st.drafts.insert(Field::CurveX(i), TextBox::new("4*cos(t)"));
        let wider = draw(&st);
        assert_ne!(wider[0], ellipse[0]);
        st.drafts.insert(Field::CurveY(i), TextBox::new("3*sin(t)"));
        let taller = draw(&st);
        assert_ne!(wider[wider.len() / 4], taller[taller.len() / 4]);
        st.drafts.insert(Field::Bound(i, true), TextBox::new("π"));
        assert!(draw(&st).iter().flatten().all(|&p| view.world(p).1 >= -1e-9));
        st.drafts.insert(Field::CurveY(i), TextBox::new(" "));
        assert!(Plot::parse(&st.graph_source(i)).is_none());
    }
}
