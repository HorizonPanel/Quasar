use crate::calculator::{Action as A, LineEdit, Mode, SLOTS};
use crate::state::*;
use crate::ui::*;
use horizon_compose::painter::LineStyle;
use horizon_core::{
    color::{rgb, Color},
    graph::{Plot, View},
    i18n::tr,
    rect, Rect,
};

pub fn modes(ui: &mut Ui, a: &mut Rect) -> bool {
    let mode = ui.st.tools.mode;
    ui.fitted_segments(
        a.cut_top(34.),
        &[(Mode::Basic, "Basic"), (Mode::Scientific, "Scientific"), (Mode::Graph, "Graphs"), (Mode::Steps, "Steps")].map(|(m, label)| (tr(label).into(), m == mode, Act::Math(A::Mode(m)))),
    );
    a.cut_top(10.);
    match mode {
        Mode::Basic => return false,
        Mode::Scientific => scientific(ui, *a),
        Mode::Graph => graphs(ui, *a),
        Mode::Steps => steps(ui, *a),
    }
    true
}

fn result_text(v: f64) -> String {
    if v.abs() >= 1e13 || (v != 0. && v.abs() < 1e-9) {
        format!("{v:.10e}")
    } else {
        horizon_core::calc::show(v)
    }
}
fn scientific(ui: &mut Ui, mut a: Rect) {
    let (st, c) = (ui.st, ui.c);
    let mut row = a.cut_top(36.);
    let deg = st.tools.degrees;
    ui.button(row.cut_right(63.), None, if deg { "DEG" } else { "RAD" }, Kind::Normal, Act::Math(A::Degrees));
    row.cut_right(6.);
    ui.field(row, Field::Scientific, "sin(π/4) + ln(2)", None, 16.);
    let mut display = a.cut_top(52.);
    if let Some(v) = st.scientific() {
        ui.icon_button(display.cut_right(32.), g::COPY, tr("Copy"), Act::Copy(v.to_string())).tip = Some(tr("Copy").into());
        ui.right(&result_text(v), display, 23., 600, c.text);
    } else if !st.draft(Field::Scientific).is_empty() {
        ui.right(tr("Invalid expression"), display, 14., 500, c.warn);
    } else {
        ui.right("0", display, 23., 600, c.dim)
    }
    let keys = [
        ["sin", "cos", "tan", "ln", "log", "C"],
        ["asin", "acos", "atan", "exp", "√", "⌫"],
        ["sinh", "cosh", "tanh", "∛", "^", "!"],
        ["abs", "round", "(", ")", "%", "÷"],
        ["floor", "π", "7", "8", "9", "×"],
        ["ceil", "e", "4", "5", "6", "−"],
        ["x²", "1/x", "1", "2", "3", "+"],
        ["10ˣ", "eˣ", "Ans", "0", ".", "="],
    ];
    let height = (a.h + 5.) / keys.len() as f32;
    for keys in keys {
        for (r, key) in a.cut_top(height - 5.).columns(6, 5.).into_iter().zip(keys) {
            let insert = match key {
                "sin" => "sin(",
                "cos" => "cos(",
                "tan" => "tan(",
                "asin" => "asin(",
                "acos" => "acos(",
                "atan" => "atan(",
                "sinh" => "sinh(",
                "cosh" => "cosh(",
                "tanh" => "tanh(",
                "ln" => "ln(",
                "log" => "log(",
                "exp" => "exp(",
                "√" => "sqrt(",
                "∛" => "cbrt(",
                "abs" => "abs(",
                "round" => "round(",
                "floor" => "floor(",
                "ceil" => "ceil(",
                "x²" => "^2",
                "10ˣ" => "10^(",
                "eˣ" => "e^(",
                _ => key,
            };
            let (bg, fg) = match key {
                "=" => (c.accent, c.on_accent),
                "C" | "⌫" => (c.track, c.warn),
                _ if key.len() == 1 && (key.as_bytes()[0].is_ascii_digit() || key == ".") => (c.card, c.text),
                _ => (c.track, c.accent),
            };
            ui.p.fill(r, 11., bg);
            ui.center(key, r, if key.len() > 3 { 13. } else { 16. }, 600, fg);
            ui.spot(r, key, 11., Act::Math(if key == "=" { A::Evaluate } else { A::Insert(insert) }));
        }
        a.cut_top(5.);
    }
}

fn palette_color(i: usize, dark: bool) -> Color {
    let palette =
        if dark { [0x68bbff, 0xff9a73, 0x65e5bd, 0xd4a0ff, 0xffcf5a, 0xff80b1, 0x60deef, 0xbadc56] } else { [0x1664ce, 0xc34118, 0x008464, 0x8e40c4, 0xa96a00, 0xd32067, 0x007e99, 0x608309] };
    rgb(palette[i])
}

pub const LINE_MENU_SIZE: (f32, f32) = (310., 258.);
fn sample(ui: &Ui, r: Rect, width: f32, col: Color, style: LineStyle) {
    let y = r.h as f64 / 2.;
    ui.p.segments(r, &[[(0., y), (r.w as f64, y)]], width, col, style);
}

pub fn line_menu(ui: &mut Ui, i: usize, bounds: Rect) {
    let (tools, c) = (&ui.st.tools, ui.c);
    let line = tools.lines[i];
    let col = palette_color(line.color.unwrap_or(i), c.dark);
    let change = |edit| Act::Math(A::Line(i, edit));
    let mut a = bounds.inset(15., 12.);
    let mut title = a.cut_top(30.);
    ui.icon_button(title.cut_right(28.), g::CLOSE, tr("Close"), Act::None);
    sample(ui, title.cut_right(104.).inset(10., 0.), line.thickness(i == tools.selected), col, line.style);
    ui.text(&format!("{} {}", tr("Curve"), i + 1), title, 15., 600, c.text);
    a.cut_top(5.);
    let mut heading = a.cut_top(24.);
    let styles = [(LineStyle::Solid, "Solid line"), (LineStyle::ShortDash, "Short dashes"), (LineStyle::LongDash, "Long dashes"), (LineStyle::Dots, "Dots")];
    ui.text(tr("Line style"), heading.cut_left(110.), 13., 500, c.dim);
    for ((style, name), r) in styles.into_iter().zip(a.cut_top(34.).columns(4, 5.)) {
        let selected = line.style == style;
        if selected {
            ui.right(tr(name), heading, 13., 600, c.text);
        }
        ui.p.fill(r, 10., if selected { c.raised } else { c.track });
        if selected {
            ui.p.stroke(r, 10., 1.4, col);
        }
        sample(ui, r.inset(8., 0.), 2.2, col, style);
        let spot = ui.spot(r, tr(name), 10., change(LineEdit::Style(style)));
        spot.role = Role::Radio(selected);
        spot.tip = Some(tr(name).into());
    }
    a.cut_top(6.);
    let mut widths = a.cut_top(25.);
    ui.text(tr("Line width"), widths.cut_left(120.), 13., 500, c.dim);
    ui.right(&format!("{} px", line.thickness(i == tools.selected)), widths, 12., 500, c.text);
    let mut row = a.cut_top(30.);
    let auto = row.cut_left(68.);
    row.cut_left(5.);
    let choices = std::iter::once((auto, None)).chain(row.columns(6, 4.).into_iter().zip((1..=6).map(Some)));
    for (r, width) in choices {
        let selected = line.width == width;
        let label = width.map_or_else(|| tr("Automatic").to_string(), |w| w.to_string());
        ui.button(r, None, &label, if selected { Kind::Primary } else { Kind::Normal }, change(LineEdit::Width(width))).role = Role::Radio(selected);
    }
    a.cut_top(6.);
    let mut colors = a.cut_top(31.);
    ui.button(colors.cut_right(82.), None, tr("Reset"), Kind::Quiet, change(LineEdit::Reset));
    ui.text(tr("Line color"), colors, 13., 500, c.dim);
    let names = ["Blue", "Orange", "Mint", "Violet", "Gold", "Pink", "Cyan", "Lime"];
    for (j, r) in a.cut_top(34.).columns(names.len(), 1.).into_iter().enumerate() {
        let selected = line.color.unwrap_or(i) == j;
        ui.p.circle(r.cx(), r.cy(), 10., palette_color(j, c.dark));
        if selected {
            ui.p.stroke(r.center(28., 28.), 14., 1.8, c.text);
        }
        let spot = ui.spot(r, tr(names[j]), 15., change(LineEdit::Color(j)));
        spot.role = Role::Radio(selected);
        spot.tip = Some(tr(names[j]).into());
    }
}

fn graphs(ui: &mut Ui, mut a: Rect) {
    let (st, c) = (ui.st, ui.c);
    let t = &st.tools;
    let active = t.selected;
    let color = |i: usize, dark| palette_color(t.lines[i].color.unwrap_or(i), dark);
    let menu = |i| Act::Open(What::Menu(Menu::Curve(i)));
    let vars = st.plot_variables();
    let sources: [_; SLOTS] = std::array::from_fn(|i| st.graph_source(i));
    let plots: [Option<Plot>; SLOTS] =
        std::array::from_fn(|i| if let Some(data) = t.imported(i, &sources[i]).and_then(|v| v.samples.clone()) { Some(Plot::sampled(data)) } else { Plot::parse(&sources[i]) });
    // Keep the pause button available even while an unfinished formula cannot parse.
    let mut mask = t.running.map_or(0, |(id, _)| 1u32 << id);
    use horizon_core::config::LineGesture::*;
    let gestures = [(DoubleTap, "Double tap"), (LongPress, "Long press"), (Both, "Both")];
    let gesture = st.cfg.graphs.line_gesture;
    let hint = tr(match gesture {
        DoubleTap => "Double tap",
        LongPress => "Long press",
        Both => "Double tap or long press",
    });
    let mut markers = a.cut_top(40.);
    let kind = if t.gestures { Kind::Primary } else { Kind::Normal };
    ui.button(markers.cut_right(90.), None, tr("Gestures"), kind, Act::Math(A::Gestures)).tip = Some(tr("Line menu gesture").into());
    markers.cut_right(6.);
    if t.gestures {
        a.cut_top(6.);
        let mut settings = a.cut_top(40.);
        ui.text(tr("Line menu"), settings.cut_left(110.), 13., 600, c.text);
        ui.fitted_segments(settings, &gestures.map(|(g, label)| (tr(label).into(), g == gesture, Act::Math(A::Gesture(g)))));
    }
    for (i, r) in markers.columns(SLOTS, 4.).into_iter().enumerate() {
        let col = color(i, c.dark);
        let source = sources[i].as_ref();
        if i == active {
            ui.p.fill(r, 9., col.alpha(0.17));
            ui.p.stroke(r, 9., 1.2, col)
        } else {
            ui.p.fill(r, 9., c.card)
        }
        let label = format!("{}", i + 1);
        if !source.is_empty() {
            if !t.hidden[i] {
                ui.p.circle(r.cx() - 10., r.cy(), 4., col);
            } else {
                ui.p.stroke(rect(r.cx() - 14., r.cy() - 4., 8., 8.), 4., 1.3, col);
            }
            ui.center(&label, rect(r.cx(), r.y, 16., r.h), 13., 600, c.text);
        } else {
            ui.center("+", r, 16., 500, c.dim)
        }
        let tip = if source.is_empty() { tr("Add curve") } else { source };
        let slot = ui.spot(r, tip, 9., Act::Math(A::Select(i)));
        slot.alt = menu(i);
        slot.tip = Some(format!("{tip}   ·   {}   ·   {hint}", tr("Right-click to style this curve")));
        if let Some(p) = &plots[i] {
            if !t.hidden[i] || i == active {
                mask |= p.params
            }
        }
    }
    a.cut_top(7.);
    let mut row = a.cut_top(36.);
    let current = plots[active].as_ref();
    let label = if t.hidden[active] { tr("Show curve") } else { tr("Hide curve") };
    ui.button(row.cut_right(114.), None, label, Kind::Normal, Act::Math(A::Visible));
    row.cut_right(6.);
    let first_control = ui.out.spots.len();
    let paired = t.paired[active];
    let imported = t.imported(active, &sources[active]);
    let sampled = imported.is_some_and(|v| v.samples.is_some());
    let trail = imported.and_then(|v| v.trail.as_ref());
    if sampled {
        ui.button(row.cut_right(86.), None, tr("Remove"), Kind::Normal, Act::Math(A::ClearData));
        if let Some(tail) = trail {
            let item = imported.unwrap();
            ui.text(&format!("{}   t = {:.4}", item.label, tail.time()), row, 13., 500, color(active, c.dark));
        } else {
            ui.text(&sources[active], row, 13., 500, color(active, c.dark));
        }
    } else {
        let toggle = if paired { tr("One line") } else { "x(t), y(t)" };
        ui.button(row.cut_right(102.), None, toggle, Kind::Normal, Act::Math(A::TogglePair)).tip = Some(tr(if paired { "Single formula" } else { "Enter x(t) and y(t) separately" }).into());
        row.cut_right(6.);
        if paired {
            let mut second = a.cut_top(42.);
            second.cut_top(6.);
            let hint = second.cut_right(228.);
            ui.text("x(t) =", row.cut_left(48.), 14., 600, color(active, c.dark));
            ui.field(row, Field::CurveX(active), "3*cos(t)", None, 15.);
            ui.text("y(t) =", second.cut_left(48.), 14., 600, color(active, c.dark));
            ui.field(second, Field::CurveY(active), "2*sin(t)", None, 15.);
            ui.center("↓ Tab / Enter     ↑ Shift+Tab", hint, 12., 400, c.dim);
        } else {
            ui.field(row, Field::Formula(active), "y = a sin(x)   ·   x² + y² = 9   ·   r = cos(3fi)", None, 15.);
        }
    }
    a.cut_top(5.);
    for spot in &mut ui.out.spots[first_control..] {
        if matches!(spot.act, Act::Field(Field::Formula(_) | Field::CurveX(_) | Field::CurveY(_))) {
            spot.alt = menu(active);
        }
    }
    let mut info = a.cut_top(30.);
    if trail.is_none() && current.as_ref().is_some_and(|p| !p.uses_range()) {
        ui.right(tr("Drag to pan, scroll to zoom"), info.cut_right((info.w * 0.68).min(380.)), 12., 400, c.dim);
    }
    if paired || current.is_some_and(Plot::uses_range) {
        let polar = current.is_some_and(|p| p.kind() == "Polar");
        let angle = if sources[active].contains('φ') { "≤ φ ≤" } else { "≤ θ ≤" };
        let right = info.cut_right(90.);
        ui.field(right, Field::Bound(active, true), "2π", None, 13.);
        ui.center(if polar { angle } else { "≤ t ≤" }, info.cut_right(50.), 13., 500, c.dim);
        ui.field(info.cut_right(90.), Field::Bound(active, false), "0", None, 13.);
        if polar && info.w > 305. {
            ui.right("fi → φ   ·   theta → θ   ·   pi → π", info.cut_right(190.), 12., 400, c.dim);
        }
    }
    let missing = paired && (st.draft(Field::CurveX(active)).trim().is_empty() || st.draft(Field::CurveY(active)).trim().is_empty());
    if let Some(tail) = trail {
        let on = tail.running();
        let label = format!("{} ∞ {}", if on { "☑" } else { "☐" }, tr("Continue trajectory"));
        ui.button(info.cut_left(148.), None, &label, if on { Kind::Primary } else { Kind::Normal }, Act::Math(A::ContinueTrail));
        info.cut_left(7.);
        let duration = tail.duration();
        let value = if (0.001..10000.).contains(&duration) { format!("{duration:.3}") } else { format!("{duration:.1e}") };
        ui.right(&format!("Δt = {value}"), info.cut_right(91.), 12., 600, c.text);
        ui.slider(info, tail.fraction(), None, tr("Visible duration"), Slide::Trail(active));
        ui.p.circle(info.x + info.h * 0.5 + (info.w - info.h) * tail.fraction(), info.cy(), 8., c.on_accent);
        if tail.failed {
            ui.text(tr("Continuation stopped"), a.cut_top(23.), 12., 600, c.warn)
        }
    } else if missing {
        ui.text(tr("Enter both coordinates"), info, 13., 500, c.dim);
    } else if let Some(p) = current {
        let invalid = p.uses_range() && st.plot_range(active).is_none();
        ui.text(
            if invalid {
                tr("Invalid range")
            } else if let Some(v) = imported {
                &v.label
            } else {
                tr(p.kind())
            },
            info,
            13.,
            600,
            if invalid { c.warn } else { color(active, c.dark) },
        );
    } else if !sources[active].is_empty() {
        ui.text(tr("Invalid expression"), info, 13., 600, c.warn);
    } else {
        ui.text("y = x²   ·   x² + y² = a²   ·   (cos(t), sin(t))   ·   r = sin(3fi)   ·   fi → φ   ·   theta → θ   ·   pi → π", info, 12., 400, c.dim);
    }
    a.cut_top(6.);
    let plane = st.active_plane();
    if let Some(p) = plane {
        let mut r = a.cut_top(30.);
        ui.button(r.cut_left(68.), None, tr("Direction field"), if t.no_vectors { Kind::Normal } else { Kind::Primary }, Act::Math(A::Vectors));
        r.cut_left(5.);
        ui.button(r.cut_left(110.), None, tr("Equilibria"), if t.no_roots { Kind::Normal } else { Kind::Primary }, Act::Math(A::Equilibria));
        r.cut_left(6.);
        let roots = &p.model.roots;
        if !t.no_roots && roots.len() > 1 {
            ui.button(r.cut_right(63.), None, &format!("{}/{} ›", t.eq_index % roots.len() + 1, roots.len()), Kind::Normal, Act::Math(A::NextRoot)).tip = Some(tr("Next equilibrium").into());
        }
        let status = if t.no_roots || p.model.scope == "Unique equilibrium" { "Click to add a trajectory" } else { p.model.scope };
        if status == "Local equilibrium search" {
            let [a, b, d, e] = crate::calculator::analysis::display_bounds(p);
            ui.text(&format!("[{a}, {b}] × [{d}, {e}]"), r, 12., 500, c.dim);
        } else {
            ui.text(tr(status), r, 12., 500, c.dim);
        }
        if let Some(err) = t.phase_notice {
            ui.text(tr(err), a.cut_top(24.), 12., 600, c.warn)
        } else if !t.no_roots && !roots.is_empty() {
            let e = &roots[t.eq_index % roots.len()];
            let z = p.axes(e.point);
            let number = |x: f64| {
                if x == 0. {
                    "0".into()
                } else if !(0.001..10000.).contains(&x.abs()) {
                    format!("{x:.2e}")
                } else {
                    format!("{x:.4}").trim_end_matches('0').trim_end_matches('.').to_owned()
                }
            };
            let msg = if let Some(v) = &e.fractions {
                let i = usize::from(p.swap);
                format!("({}, {})   {}    tr J = {}    det J = {}", v[i], v[1 - i], tr(e.kind), v[2], v[3])
            } else {
                format!("≈ ({}, {})   {}    tr J ≈ {}    det J ≈ {}", number(z.0), number(z.1), tr(e.kind), number(e.trace), number(e.determinant))
            };
            let h = ui.p.height(&msg, 13., 500, a.w).ceil().max(23.);
            ui.para(&msg, a.cut_top(h), 13., c.text);
        }
        phase::controls(ui, &mut a, p);
        a.cut_top(5.);
    }
    let controls = a.cut_bottom(30.);
    for (r, (s, action)) in
        controls.columns(7, 5.).into_iter().zip([("−", A::Zoom(1)), ("+", A::Zoom(-1)), ("←", A::Pan(-1, 0)), ("→", A::Pan(1, 0)), ("↑", A::Pan(0, 1)), ("↓", A::Pan(0, -1)), (tr("Reset"), A::Reset)])
    {
        ui.button(r, None, s, Kind::Normal, Act::Math(action));
    }
    a.cut_bottom(7.);
    let params: Vec<usize> = (0..26).filter(|i| mask & (1 << i) != 0).collect();
    if !params.is_empty() {
        let mut row = a.cut_bottom(32.);
        let at = params.iter().position(|&id| id == t.parameter).unwrap_or(0);
        let id = params[at];
        let name = if id == 4 { 'λ' } else { char::from(b'a' + id as u8) }.to_string();
        if params.len() > 1 {
            ui.icon_button(row.cut_left(28.), g::LEFT, tr("Previous parameter"), Act::Math(A::Parameter(params[(at + params.len() - 1) % params.len()])));
            ui.center(&format!("{}/{}", at + 1, params.len()), row.cut_left(42.), 12., 500, c.dim);
            ui.icon_button(row.cut_left(28.), g::RIGHT, tr("Next parameter"), Act::Math(A::Parameter(params[(at + 1) % params.len()])));
        }
        ui.center(&format!("{name} ="), row.cut_left(38.), 14., 600, c.text);
        ui.field(row.cut_left(90.), Field::Parameter(id), "1", None, 14.);
        let (glyph, label) = if t.running.is_some() { (g::PAUSE, tr("Pause animation")) } else { (g::PLAY, tr("Animate parameter")) };
        ui.icon_button(row.cut_left(34.), glyph, label, Act::Math(A::Animate(id))).tip = Some(label.into());
        let w = (row.w * 0.25).min(70.);
        ui.field(row.cut_left(w), Field::SliderEnd(id, false), "-10", None, 12.);
        ui.field(row.cut_right(w), Field::SliderEnd(id, true), "10", None, 12.);
        if let Some((lo, hi)) = st.slider_range(id).filter(|_| vars[id].is_finite()) {
            ui.slider(row.inset(8., 6.), ((vars[id] - lo) / (hi - lo)) as f32, None, &name, Slide::Parameter(id));
        } else {
            ui.center(if vars[id].is_finite() { tr("Invalid range") } else { tr("Invalid expression") }, row, 13., 500, c.warn)
        }
        a.cut_bottom(8.);
    }
    if a.w < 30. || a.h < 30. {
        return;
    }
    ui.p.fill(a, 14., c.well);
    let area = a.inset(6., 6.);
    let view = t.view(area.w, area.h);
    let canvas = ui.spot(area, tr("Drag to pan, scroll to zoom"), 0., Act::Math(A::Canvas));
    canvas.glow = None;
    if plane.is_some() {
        canvas.tip = Some(tr("Click to add a trajectory").into())
    }
    ui.p.clip(area);
    grid(ui, area, view);
    if let Some(p) = plane.filter(|_| !t.no_vectors) {
        let mut lines = vec![];
        let nx = (area.w / 32.).round().clamp(2., 44.) as usize;
        let ny = (area.h / 32.).round().clamp(2., 34.) as usize;
        for i in 0..nx {
            for j in 0..ny {
                let x = (i as f64 + 0.5) * view.size.0 / nx as f64;
                let y = (j as f64 + 0.5) * view.size.1 / ny as f64;
                let Some((u, v)) = p.velocity(view.world((x, y))) else { continue };
                let length = u.hypot(v);
                if length <= 1e-14 {
                    continue;
                }
                let (dx, dy) = (u / length, -v / length);
                let b = (x + 8. * dx, y + 8. * dy);
                lines.push([(x - 8. * dx, y - 8. * dy), b]);
                for s in [-1., 1.] {
                    lines.push([b, (b.0 - 4.5 * dx + 2.7 * s * dy, b.1 - 4.5 * dy - 2.7 * s * dx)])
                }
            }
        }
        ui.p.segments(area, &lines, 1.2, c.dim.alpha(0.52), LineStyle::Solid);
    }
    let mut trace = None;
    let mut distance = 18.;
    for (i, p) in plots.iter().enumerate() {
        let Some(p) = p else { continue };
        if t.hidden[i] {
            continue;
        }
        let range = if p.uses_range() {
            let Some(range) = st.plot_range(i) else { continue };
            range
        } else {
            (0., 0.)
        };
        t.draw(i, &sources[i], p, (view, vars, range), |lines| {
            if let Some((x, y)) = t.cursor {
                for &[a, b] in lines {
                    let (dx, dy) = (b.0 - a.0, b.1 - a.1);
                    let u = (((x - a.0) * dx + (y - a.1) * dy) / (dx * dx + dy * dy).max(1e-16)).clamp(0., 1.);
                    let q = (a.0 + u * dx, a.1 + u * dy);
                    let d = (q.0 - x).hypot(q.1 - y);
                    if d < distance {
                        distance = d;
                        trace = Some((q, color(i, c.dark)));
                    }
                }
            }
            let line = t.lines[i];
            ui.p.segments(area, lines, line.thickness(i == active), color(i, c.dark), line.style);
            if t.imported(i, &sources[i]).is_some_and(|v| v.phase) {
                let arrows = crate::calculator::transfer::arrows(lines);
                ui.p.segments(area, &arrows, 1.9, color(i, c.dark), LineStyle::Solid);
                if let Some(&start) = t.imported(i, &sources[i]).and_then(|v| v.samples.as_ref()).and_then(|v| v.first()) {
                    let (x, y) = view.to_screen(start);
                    if (0.0..view.size.0).contains(&x) && (0.0..view.size.1).contains(&y) {
                        ui.p.circle(area.x + x as f32, area.y + y as f32, 4., color(i, c.dark));
                    }
                }
            }
        });
    }
    if let Some(p) = plane {
        phase::draw(ui, area, view, p)
    }
    if let Some(p) = plane.filter(|_| !t.no_roots) {
        for (i, e) in p.model.roots.iter().enumerate() {
            let pos = view.to_screen(p.axes(e.point));
            if pos.0 < 0. || pos.1 < 0. || pos.0 > view.size.0 || pos.1 > view.size.1 {
                continue;
            }
            let (x, y) = (area.x + pos.0 as f32, area.y + pos.1 as f32);
            let col = match e.kind {
                "Attracting focus" | "Attracting node" => rgb(0x12b380),
                "Repelling focus" | "Repelling node" | "Unstable saddle" | "Unstable equilibrium" => rgb(0xf26546),
                "Stable center" | "Stable Hamiltonian center" => c.accent,
                _ => c.warn,
            };
            ui.p.circle(x, y, 6., c.solid);
            ui.p.circle(x, y, 4., col);
            if i == t.eq_index % p.model.roots.len() {
                ui.p.stroke(rect(x - 8., y - 8., 16., 16.), 8., 1.6, col)
            }
            if t.cursor.is_some_and(|q| (q.0 - pos.0).hypot(q.1 - pos.1) < 9.) {
                trace = None
            }
        }
    }
    if let Some((p, col)) = trace {
        let (x, y) = view.world(p);
        let text = format!("({x:.5}, {y:.5})");
        let (cx, cy) = (area.x + p.0 as f32, area.y + p.1 as f32);
        let w = (ui.p.measure(&text, 12., 600) + 22.).min(area.w);
        let r = rect((cx - w / 2.).clamp(area.x, (area.right() - w).max(area.x)), if cy > area.y + 38. { cy - 36. } else { cy + 9. }, w, 26.);
        ui.p.circle(cx, cy, 5., col);
        ui.p.fill(r, 9., c.solid);
        ui.p.stroke(r, 9., 1., col);
        ui.center(&text, r, 12., 600, c.text);
    }
    ui.p.unclip();
}

fn grid(ui: &Ui, a: Rect, v: View) {
    let target = v.span * 70. / v.size.0;
    let power = 10f64.powf(target.log10().floor());
    let step = power
        * if target / power < 1.5 {
            1.
        } else if target / power < 3.5 {
            2.
        } else if target / power < 7.5 {
            5.
        } else {
            10.
        };
    let (ox, oy) = v.to_screen((0., 0.));
    let (left, top) = v.world((0., 0.));
    let c = ui.c;
    for vertical in [true, false] {
        let min = if vertical { left } else { v.world((0., v.size.1)).1 };
        let max = if vertical { left + v.span } else { top };
        let start = (min / step).ceil() as i64;
        for i in start..start + 64 {
            let value = i as f64 * step;
            if value > max {
                break;
            }
            let (x, y) = v.to_screen((value, value));
            let x = a.x + x as f32;
            let y = a.y + y as f32;
            let line = if vertical { rect(x, a.y, 1., a.h) } else { rect(a.x, y, a.w, 1.) };
            ui.p.fill(line, 0., c.text.alpha(if i == 0 { 0.46 } else { 0.10 }));
            if i == 0 && !vertical {
                continue;
            }
            let label = if vertical { rect(x - 30., a.y + (oy as f32 + 2.).clamp(0., a.h - 16.), 60., 16.) } else { rect(a.x + (ox as f32 + 4.).clamp(0., (a.w - 55.).max(0.)), y - 8., 54., 16.) };
            let text = horizon_core::calc::show(value);
            if vertical {
                ui.center(&text, label, 10.5, 400, c.dim)
            } else {
                ui.text(&text, label, 10.5, 400, c.dim)
            }
        }
    }
}

fn keypad(ui: &mut Ui, mut a: Rect) {
    let more = ui.st.tools.functions;
    let left = if ui.st.tools.symbolic && more {
        [
            [("′", "′"), ("y′", "y′=|"), ("y″", "y′′=|"), ("{…}", "system(|,)")],
            [("x", "x"), ("y", "y"), ("z", "z"), ("t", "t")],
            [("(", "("), (")", ")"), ("=", "="), (";", ";")],
            [("sin", "sin(|)"), ("cos", "cos(|)"), ("exp", "exp(|)"), ("xʸ", "^")],
            [("123", ""), ("y₀", "y(0)=|"), ("y′₀", "y′(0)=|"), (",", ",")],
        ]
    } else if ui.st.tools.symbolic {
        [
            [("d/dx", "diff(|,x)"), ("∫dx", "primitive(|,x)"), ("∇", "gradient(|,x,y)"), ("≈", "numeric(|)")],
            [("a=b", "system(|,)"), ("det", "det((|,),(,))"), ("f(x)", "analyze(|,x)"), ("≡", "simplify(|,x)")],
            [("<", "<"), (">", ">"), ("≤", "≤"), ("≥", "≥")],
            [("Tₙ", "taylor(|,x,0)"), ("Lₙ", "laurent(|,x,0)"), ("Res", "residue(|,x,0)"), ("y″", "ode2(|,x)")],
            [("y′…", ""), ("x", "x"), (",", ","), ("exact", "exact(|)")],
        ]
    } else if more {
        [
            [("asin", "asin(|)"), ("acos", "acos(|)"), ("atan", "atan(|)"), ("abs", "abs(|)")],
            [("sinh", "sinh(|)"), ("cosh", "cosh(|)"), ("tanh", "tanh(|)"), ("∛", "cbrt(|)")],
            [("log", "log(|)"), ("exp", "exp(|)"), ("λ", "λ"), (",", ",")],
            [("a", "a"), ("b", "b"), ("y", "y"), ("z", "z")],
            [("∇…", ""), ("!", "!"), ("%", "%"), (";", ";")],
        ]
    } else {
        [
            [("sin", "sin(|)"), ("cos", "cos(|)"), ("tan", "tan(|)"), ("ln", "ln(|)")],
            [("√", "sqrt(|)"), ("x²", "²"), ("xʸ", "^"), ("π", "π")],
            [("∫", "∫(|,x,,)"), ("∑", "∑(|,n,,)"), ("e", "e"), ("i", "i")],
            [("(", "("), (")", ")"), ("x", "x"), ("=", "=")],
            [("ƒ…", ""), ("n", "n"), ("∞", "∞"), ("lim", "lim(|,x,)")],
        ]
    };
    let right = [
        [("7", "7"), ("8", "8"), ("9", "9"), ("÷", "/")],
        [("4", "4"), ("5", "5"), ("6", "6"), ("×", "*")],
        [("1", "1"), ("2", "2"), ("3", "3"), ("−", "-")],
        [("0", "0"), (".", "."), ("⌫", "⌫"), ("+", "+")],
        [("AC", "AC"), ("←", "←"), ("→", "→"), ("↵", "solve")],
    ];
    let height = (a.h + 4.) / 5.;
    for (l, r) in left.into_iter().zip(right) {
        let row = a.cut_top(height - 4.);
        for (area, (label, key)) in row.columns(8, 4.).into_iter().zip(l.into_iter().chain(r)) {
            let action = match key {
                "" => A::Functions,
                "solve" => A::Solve,
                _ => A::SolverKey(key),
            };
            ui.button(area, None, label, if key == "solve" { Kind::Primary } else { Kind::Normal }, Act::Math(action));
        }
        a.cut_top(4.);
    }
}
fn steps(ui: &mut Ui, mut a: Rect) {
    use crate::calculator::problem;
    use horizon_core::solver::{
        worked::{self, query, Domain::*},
        Task,
    };
    let tools = &ui.st.tools;
    let src = ui.st.draft(problem(0));
    let equation = src.trim().is_empty() || query::kind(src) == Task::Equation;
    let height = if crate::calculator::editor::structured(src) {
        100.
    } else if src.contains(['/', '÷']) {
        64.
    } else {
        42.
    };
    let mut row = a.cut_top(height);
    let (label, action) = if tools.solving() { ("Cancel", A::CancelSolve) } else { ("Solve", A::Solve) };
    ui.button(row.cut_right(92.).inset(0., (height - 42.) / 2.), None, tr(label), Kind::Primary, Act::Math(action));
    row.cut_right(4.);
    let keyboard = row.cut_right(40.).inset(0., (height - 42.) / 2.);
    if tools.keypad {
        ui.p.fill(keyboard, 12., ui.c.accent.alpha(0.18));
    }
    ui.icon_button(keyboard, g::KEYBOARD, tr("Math keyboard"), Act::Math(A::Keypad)).tip = Some(tr("Math keyboard").into());
    row.cut_right(4.);
    ui.field(row, problem(0), tr("Expression, equation, ∫, ∑ or lim"), None, 16.);
    a.cut_top(6.);
    let mut row = a.cut_top(32.);
    let options = row.cut_right(38.);
    if tools.options || !ui.st.draft(problem(1)).is_empty() || !ui.st.draft(problem(2)).is_empty() {
        ui.p.fill(options, 10., ui.c.accent.alpha(0.18));
    }
    ui.icon_button(options, g::SETTINGS, tr("Parameters and bounds"), Act::Math(A::Options)).tip = Some(tr("Parameters and bounds").into());
    row.cut_right(6.);
    if query::differential(src) {
        let (mode, shoot) = tools.ode_selection(src);
        let numeric = matches!(mode, "rk4" | "midpoint" | "heun" | "dp54");
        ui.fitted_segments(
            row,
            &[("auto", "Auto", mode == "auto"), ("exact", "Exact", mode != "auto" && !numeric), ("rk4", "Numerical", numeric)]
                .map(|(m, label, on)| (tr(label).into(), on, Act::Math(A::Ode("method", m)))),
        );
        if mode != "auto" {
            a.cut_top(5.);
            let boundary = shoot != "newton" || crate::calculator::editor::ode_boundary(src);
            let mut methods = if numeric { vec![("rk4", "RK4"), ("midpoint", "Midpoint"), ("heun", "Heun")] } else { vec![("matrix", "Matrix"), ("factor", "Factor"), ("riccati", "Riccati")] };
            if numeric && !boundary {
                methods.push(("dp54", "DP5(4)"))
            }
            let buttons = methods.into_iter().map(|(m, label)| (tr(label).into(), mode == m, Act::Math(A::Ode("method", m)))).collect::<Vec<_>>();
            ui.fitted_segments(a.cut_top(32.), &buttons);
            if numeric && boundary {
                a.cut_top(5.);
                let mut r = a.cut_top(32.);
                ui.text(tr("Shooting"), r.cut_left(82.), 13., 500, ui.c.dim);
                ui.fitted_segments(r, &[("newton", "Newton"), ("secant", "Secant"), ("bisect", "Bisection")].map(|(m, label)| (tr(label).into(), shoot == m, Act::Math(A::Ode("shoot", m)))));
            }
        }
    } else if equation {
        ui.fitted_segments(row, &[(Auto, "Auto"), (Real, "Only ℝ"), (Complex, "ℂ")].map(|(d, label)| (tr(label).into(), tools.domain == d, Act::Math(A::Domain(d)))));
    } else {
        let label = match query::kind(src) {
            Task::Series => "Series",
            Task::Integral => "Integral",
            Task::Limit => "Function limit",
            _ if query::differential(src) => "Differential equations",
            _ => "Expression",
        };
        if let Some(side) = crate::calculator::editor::side(src) {
            ui.fitted_segments(row, &[("", "Two-sided"), ("-", "From left"), ("+", "From right")].map(|(s, label)| (tr(label).into(), side == s, Act::Math(A::LimitSide(s)))));
        } else {
            ui.text(tr(label), row, 14., 600, ui.c.dim);
        }
    }
    a.cut_top(6.);
    if tools.options {
        let mut row = a.cut_top(32.);
        if equation {
            ui.text(tr("Variable"), row.cut_left(84.), 13., 500, ui.c.dim);
            ui.field(row.cut_left(60.), problem(2), tr("Auto"), None, 14.);
            row.cut_left(6.);
        }
        ui.field(row, problem(1), tr("Parameters: a=2; b=3"), None, 14.);
        a.cut_top(6.);
    }
    if equation && (tools.options || tools.domain == Complex) {
        let complex = tools.domain == Complex;
        let mut row = a.cut_top(32.);
        if complex && !tools.solving() {
            ui.button(row.cut_right(110.), None, tr("Search in ℂ"), Kind::Normal, Act::Math(A::SearchComplex)).tip = Some(tr("Try a numerical search only if exact methods fail").into());
            row.cut_right(5.);
        }
        for (i, mut col) in row.columns(if complex { 2 } else { 1 }, 6.).into_iter().enumerate() {
            let name = if !complex {
                tr("Numerical search on ℝ")
            } else if i == 0 {
                "Re"
            } else {
                "Im"
            };
            ui.center(name, col.cut_left(if complex { 28. } else { 160. }), 13., 500, ui.c.dim);
            let f = 3 + 2 * i as u8;
            ui.field(col.cut_left((col.w - 14.) / 2.), problem(f), "-10", None, 13.);
            ui.center("…", col.cut_left(14.), 13., 500, ui.c.dim);
            ui.field(col, problem(f + 1), "10", None, 13.);
        }
        a.cut_top(6.);
    }
    if tools.keypad {
        let h = (a.h - 44.).clamp(110., 196.);
        keypad(ui, a.cut_bottom(h));
        a.cut_bottom(6.);
    }
    if tools.solving() {
        ui.center(tr("Solving…"), a, 16., 500, ui.c.accent);
        return;
    }
    if let Some(s) = &tools.solution {
        if let Some(g) = &s.ode {
            use crate::calculator::Transfer::*;
            let mut r = a.cut_top(32.);
            if !g.tracks.is_empty() {
                ui.button(r.cut_left(108.), None, tr("To graph"), Kind::Normal, Act::Math(A::ToGraph(Time))).tip = Some(tr("Plot components over time").into());
            }
            if g.names.len() > 1 {
                let [x, y] = tools.axes(g.names.len());
                r.cut_left(4.);
                ui.button(r.cut_left(76.), None, tr("Phase"), Kind::Normal, Act::Math(A::ToGraph(Phase))).tip = Some(tr("Phase portrait").into());
                for (i, k) in [x, y].into_iter().enumerate() {
                    r.cut_left(3.);
                    ui.button(r.cut_left(44.), None, &g.names[k], Kind::Normal, Act::Math(A::Axis(i))).tip = Some(tr(if i == 0 { "Horizontal coordinate" } else { "Vertical coordinate" }).into());
                }
                r.cut_left(4.);
                if g.tracks.len() > 1 || matches!(g.tracks.first(),Some(worked::OdeTrack::Exact(expr,_)) if expr.iter().any(|e|e.contains("C_"))) {
                    ui.button(r.cut_left(r.w.min(124.)), None, tr("Family"), Kind::Normal, Act::Math(A::ToGraph(Family))).tip = Some(tr("Vary initial conditions").into());
                }
            }
            if let Some(err) = tools.transfer_error {
                ui.text(tr(err), a.cut_top(24.), 12., 500, ui.c.warn)
            }
            a.cut_top(5.);
        }
        typeset::report(ui, a, s);
        return;
    }
    if a.h < 40. {
        return;
    }
    ui.text(tr("Examples"), a.cut_top(30.), 15., 600, ui.c.text);
    for (title, value) in [("Expression", "sqrt(3²+4²)+sin(π/2)"), ("Equation", "x^4-5*x^2-6=0"), ("Integral", "∫(x²,x,0,3)"), ("Series", "∑(1/n²,n,1,∞)"), ("Function limit", "lim(sin(x)/x,x,0)")]
    {
        if a.h < 44. {
            break;
        }
        let mut r = a.cut_top(40.);
        ui.p.fill(r, 10., ui.c.card);
        ui.spot(r, value, 10., Act::Math(A::Example(value)));
        r.cut_left(12.);
        ui.text(tr(title), r.cut_left(110.), 13., 500, ui.c.dim);
        ui.text(value, r, 15., 500, ui.c.text);
        a.cut_top(4.);
    }
    if a.h >= 44. {
        ui.para(tr("Use ; to assign parameters, for example a*x=6; a=2"), a, 13., ui.c.dim);
    }
}
mod phase;
mod typeset;

#[cfg(test)]
mod tests {
    use super::*;
    use horizon_compose::Gfx;
    use horizon_core::{
        config::{Config, Lang},
        edit::TextBox,
    };
    use horizon_platform::util::SystemLook;
    use windows::Win32::System::WinRT::*;

    #[test]
    fn solver_offscreen() -> windows::core::Result<()> {
        use horizon_core::solver::{worked, Task};
        use horizon_platform::image::{save_png, Pixels};
        unsafe { RoInitialize(RO_INIT_SINGLETHREADED)? };
        let _queue =
            unsafe { CreateDispatcherQueueController(DispatcherQueueOptions { dwSize: size_of::<DispatcherQueueOptions>() as u32, threadType: DQTYPE_THREAD_CURRENT, apartmentType: DQTAT_COM_STA })? };
        let gfx = Gfx::new()?;
        let dir = std::env::var_os("HORIZON_SOLVER_SNAPSHOTS").map(std::path::PathBuf::from);
        if dir.is_some() {
            horizon_core::i18n::set_language(Lang::Ru)
        }
        for dark in [true, false] {
            let mut st = State::new(Config::default(), SystemLook { dark, transparency: true, animations: true, h24: true, language: Lang::Ru });
            st.pal = horizon_core::color::Palette::new(dark, st.accent, st.cfg.look.tint);
            st.tools.mode = Mode::Steps;
            for (id, task, source, step) in [
                ("editor", Task::Expression, "", 0),
                ("keyboard", Task::Expression, "sqrt(3²+4²)+sin(π/2)", 0),
                ("isolate", Task::Equation, "2*sqrt(3*x+1)+4=10", 1),
                ("change-var", Task::Integral, "x*exp(x^2)", 1),
                ("by-parts", Task::Integral, "x^2*exp(-x)", 1),
                ("telescoping", Task::Series, "1/n-1/(n+2)", 1),
                ("ode-coefficients", Task::Expression, "y′′′-y′′=x^2*e^x", 6),
                ("ode-coefficients-answer", Task::Expression, "y′′′-y′′=x^2*e^x", 100),
                ("ode-vector", Task::Expression, "y′-e^x=y", 5),
                ("ode-exp", Task::Expression, "y′-e^x=y", 0),
                ("ode-choice", Task::Expression, "y′′=-y^3;y(0)=0;y(1)=1", 0),
                ("ode-exact", Task::Expression, "y′=1+y^2;y(0)=0", 0),
                ("ode-keys", Task::Expression, "y′′+y=0;y(0)=1;y′(0)=0", 0),
                ("ode-system", Task::Expression, "x′=y;y′=-x;x(0)=1;y(0)=0", 100),
                ("ode-steps", Task::Expression, "y′′-2*y′+y=0", 2),
                ("symbolic-keys", Task::Expression, "diff(sin(x^2),x)", 0),
                ("primitive", Task::Expression, "primitive(exp(2*x)*cos(3*x),x)", 0),
                ("ferrari", Task::Equation, "x^4-x-1=0", 3),
                ("stolz", Task::Limit, "lim(sum(k^2,k,1,n)/n^3,n,∞)", 0),
                ("roots-exact", Task::Equation, "exact(x^5-x-1=0)", 0),
                ("system", Task::Expression, "system(x+y=5,2*x-y=1)", 1),
                ("raabe", Task::Series, "(2*n)!/(4^n*(n!)^2*n)", 0),
                ("functional", Task::Series, "(1-2*x)^n/n", 6),
                ("compare", Task::Series, "ln(1+1/n)-1/n", 1),
                ("complex", Task::Equation, "x^4-5*x^2-6=0", 8),
                ("plane", Task::Equation, "exp(x)=x", 1),
                ("nested", Task::Equation, "sqrt((x+1)/(2+1/(x+3)))=x", 0),
                ("cases", Task::Equation, "a*x+b=0", 1),
                ("integral", Task::Integral, "1/x^2", 0),
                ("series", Task::Series, "(-1)^(n+1)/n", 0),
                ("alternating", Task::Series, "(-1)^n", 0),
                ("exponent", Task::Limit, "lim(cos(sin(x))^(1/2),x,0)", 0),
                ("limit", Task::Limit, "lim(sin(x)/x,x,0)", 0),
                ("power", Task::Limit, "lim(cos(sin(x))^(1/arcsin(x)^2),x,0)", 0),
                ("power-log", Task::Limit, "lim(cos(sin(x))^(1/arcsin(x)^2),x,0)", 4),
                ("power-series", Task::Limit, "lim(cos(sin(x))^(1/arcsin(x)^2),x,0)", 9),
                ("difference", Task::Limit, "lim(sqrt(x^2+x)-x,x,∞)", 2),
                ("zero-product", Task::Limit, "lim(x*ln(x),x,0+)", 2),
                ("zero-power", Task::Limit, "lim(x^(1/ln(x)),x,0+)", 3),
                ("infinite-power", Task::Limit, "lim(x^(1/x),x,∞)", 3),
                ("signed", Task::Limit, "lim((2+sin(x))^(1/x),x,0+)", 100),
                ("combine", Task::Limit, "lim((1+x)^(1/x)-exp(1),x,0)", 100),
                ("power-result", Task::Limit, "lim(cos(sin(x))^(1/arcsin(x)^2),x,0)", 100),
                ("hopital", Task::Limit, "lim((sin(x)-x)/x^3,x,0)", 4),
                ("taylor", Task::Limit, "lim((sin(x)-x+x^3/6)/x^5,x,0)", 4),
                ("equivalent", Task::Limit, "lim(ln(1+tan(x))/sin(3*x),x,0)", 2),
                ("bounds", Task::Integral, "sin(x)", 0),
                ("sum", Task::Series, "i^2", 0),
                ("quadratic", Task::Equation, "x^2+2*x-5=0", 3),
            ] {
                st.tools.keypad = matches!(id, "editor" | "keyboard" | "nested" | "symbolic-keys" | "ode-keys");
                st.tools.functions = id == "keyboard" || id == "ode-keys";
                st.tools.symbolic = id == "symbolic-keys" || id == "ode-keys";
                let (_, _, from, to) = task.example();
                st.tools.domain = if id == "plane" { worked::Domain::Complex } else { worked::Domain::Auto };
                let height = 550.;
                st.tools.pan = (0., step as f32 * 64.);
                let query = match task {
                    Task::Integral if id == "change-var" => format!("integral({source},x,0,1)"),
                    Task::Integral if id == "by-parts" => format!("integral({source},x,0,∞)"),
                    Task::Integral if id == "bounds" => format!("integral({source},x,0,π)"),
                    Task::Series if id == "sum" => format!("sum({source},i,1,10)"),
                    Task::Series if id == "alternating" => format!("∑({source},n,0,∞)"),
                    Task::Integral => format!("∫({source},x,1,∞)"),
                    Task::Series => format!("∑({source},n,1,∞)"),
                    _ => source.to_string(),
                };
                let mut input = TextBox::new(&query);
                st.field = Some(crate::calculator::problem(0));
                if matches!(id, "limit" | "sum" | "bounds") {
                    input.place(input.len() - 1, false);
                }
                st.drafts.insert(crate::calculator::problem(0), input);
                st.tools.ode = match id {
                    "ode-choice" => ("rk4", "secant"),
                    "ode-exact" => ("riccati", "newton"),
                    _ => Default::default(),
                };
                let options = st.tools.ode_options(&query);
                st.tools.solution = (!query.is_empty()).then(|| worked::query::solve([&query, "", &options, from, to], st.tools.domain, (id == "plane").then_some(["-10", "10"]), Default::default()));
                for scale in [1., 1.5, 2.] {
                    for width in [410., 624., 910.] {
                        let (w, h) = ((width * scale) as u32, (height * scale) as u32);

                        let bgra = gfx.offscreen(w, h, scale, |p| {
                            let mut ui = Ui::new(p, &st);
                            let mut area = ui.p.area();
                            ui.p.fill(area, 0., ui.c.solid);
                            modes(&mut ui, &mut area);
                            if id.starts_with("power") {
                                let f = crate::calculator::problem(0);
                                let editor = st.tools.editor.borrow();
                                let r = ui.out.edits.iter().find(|e| e.0 == f).unwrap().1;
                                let base = editor.point(f, query.find("cos").unwrap());
                                let num = editor.point(f, query.find('1').unwrap());
                                let den = editor.point(f, query.find("arcsin").unwrap());
                                let end = editor.point(f, query.find('2').unwrap() + 1);
                                assert!(num.1 < den.1 && den.1 < base.1 && end.0 > den.0);
                                assert!(num.1 >= 4. && end.0 < r.w, "{width} {scale} {num:?} {end:?} {r:?}");
                                assert_eq!(st.tools.solution.as_ref().unwrap().value, "exp(-1/2)");
                            }
                            if matches!(id, "limit" | "sum" | "bounds") {
                                let f = crate::calculator::problem(0);
                                let editor = st.tools.editor.borrow();
                                let t = &st.drafts[&f];
                                let mut probe = t.clone();
                                for _ in 0..4 {
                                    assert!(crate::calculator::editor::navigate(&mut probe, true, true, false));
                                    for at in [probe.anchor, probe.caret] {
                                        let (u, v) = editor.point(f, at);
                                        assert_eq!(editor.hit(f, u, v), Some(at), "{id} {width} {scale}");
                                    }
                                }
                                if id == "bounds" {
                                    let mut probe = t.clone();
                                    assert!(editor.vertical(f, &mut probe, true, false));
                                    assert!(probe.caret < t.caret);
                                }
                            }
                            assert_eq!(ui.out.spots.iter().any(|s| matches!(s.act, Act::Math(A::SearchComplex))), id == "plane");
                            if id == "editor" {
                                assert!(ui.out.spots.iter().any(|s| matches!(s.act, Act::Math(A::Example(_)))));
                            } else {
                                assert!(ui.out.spots.iter().filter(|s| matches!(s.act, Act::Copy(_))).count() >= 3);
                                assert!(ui.out.spots.iter().any(|s| matches!(s.act, Act::Math(A::ReportBody))));
                            }
                            assert_eq!(ui.out.spots.iter().any(|s| matches!(s.act, Act::Math(A::SolverKey(_)))), st.tools.keypad);
                            assert!(ui.out.spots.iter().all(|s| s.r.right() <= width + 1. && s.r.bottom() <= 551.), "{id} {width}");
                        })?;
                        if let Some(dir) = &dir {
                            save_png(&dir.join(format!("{id}-{dark}-{width}-{scale}.png")), &Pixels { w, h, bgra })?;
                        }
                    }
                }
            }
            use crate::calculator::transfer::{import, Transfer};
            for (id, source, kind) in [
                ("ode-lorenz", "x'=10*(y-x);y'=x*(28-z)-y;z'=x*y-8*z/3;x(0)=1;y(0)=1;z(0)=1;to=20", Transfer::Phase),
                ("ode-phase", "x'=y;y'=-x;x(0)=2;y(0)=0", Transfer::Family),
                ("ode-cycle", "x'=y;y'=(1-x^2)*y-x", Transfer::Phase),
                ("ode-duffing", "x'=y;y'=x-x^3", Transfer::Phase),
                ("ode-region", "x'=y;y'=x-x^3", Transfer::Phase),
                ("ode-click", "y''+sin(y)=0", Transfer::Phase),
                ("ode-saddle", "x'=x;y'=-y;x(0)=1;y(0)=1", Transfer::Phase),
                ("ode-damped", "x'=y;y'=-x-y/3;x(0)=2;y(0)=0;to=12", Transfer::Family),
                ("ode-trajectory", "y'=y;y(0)=1;to=1", Transfer::Time),
                ("ode-constant", "y'-e^x=y", Transfer::Time),
            ] {
                st.tools = Default::default();
                st.drafts.clear();
                st.field = None;
                st.tools.solution = Some(worked::query::solve([source, "", "", "", ""], worked::Domain::Auto, None, Default::default()));
                if id == "ode-lorenz" {
                    st.tools.cycle_axis(1)
                }
                import(&mut st, kind).unwrap();

                use crate::calculator::analysis::Command;
                if id == "ode-lorenz" {
                    st.tools.toggle_trail();
                    let start = std::time::Instant::now();
                    while !st.tools.poll_solution() {
                        assert!(start.elapsed().as_secs() < 5);
                        std::thread::sleep(std::time::Duration::from_millis(5))
                    }
                    assert!(st.tools.imports[0].as_ref().unwrap().trail.as_ref().unwrap().time() > 20.);
                }
                if id == "ode-cycle" {
                    st.phase_command(Command::Cycles);
                    let start = std::time::Instant::now();
                    while st.tools.analysis.busy() {
                        st.tools.poll_solution();
                        assert!(start.elapsed().as_secs() < 8);
                        std::thread::sleep(std::time::Duration::from_millis(5))
                    }
                    assert!(!st.active_plane().unwrap().model.cycles.as_ref().unwrap().is_empty());
                    st.tools.analysis.nullclines = true;
                    assert!(st.tools.analysis.cycles);
                }
                if id == "ode-duffing" || id == "ode-region" {
                    st.tools.analysis.nullclines = true;
                    st.tools.analysis.separatrices = true;
                    st.tools.zoom = -1;
                    if id == "ode-region" {
                        st.phase_command(Command::Region)
                    }
                }
                if id == "ode-click" {
                    st.phase_click((2., 0.), 0.01);
                    st.phase_click((1., 1.), 0.01);
                    assert_eq!(st.tools.selected, 2)
                }
                let height = if id == "ode-lorenz" { 830. } else { 550. };
                if id == "ode-saddle" {
                    st.tools.zoom = -1;
                    st.tools.center = (0., 0.)
                }

                for scale in [1., 1.5, 2.] {
                    for width in [410., 624., 910.] {
                        let (w, h) = ((width * scale) as u32, (height * scale) as u32);

                        let bgra = gfx.offscreen(w, h, scale, |p| {
                            let mut ui = Ui::new(p, &st);
                            let mut area = ui.p.area();
                            ui.p.fill(area, 0., ui.c.solid);
                            modes(&mut ui, &mut area);
                            assert!(ui.out.spots.iter().any(|s| matches!(s.act, Act::Math(A::Canvas))));
                        })?;
                        if let Some(dir) = &dir {
                            save_png(&dir.join(format!("{id}-{dark}-{width}-{scale}.png")), &Pixels { w, h, bgra })?
                        }
                    }
                }
            }
        }
        if dir.is_some() {
            horizon_core::i18n::set_language(Lang::En)
        }
        Ok(())
    }

    #[test]
    fn curve_styles_offscreen() -> windows::core::Result<()> {
        unsafe { RoInitialize(RO_INIT_SINGLETHREADED)? };
        let _queue =
            unsafe { CreateDispatcherQueueController(DispatcherQueueOptions { dwSize: size_of::<DispatcherQueueOptions>() as u32, threadType: DQTYPE_THREAD_CURRENT, apartmentType: DQTAT_COM_STA })? };
        let gfx = Gfx::new()?;
        let styles = [LineStyle::Solid, LineStyle::ShortDash, LineStyle::LongDash, LineStyle::Dots];
        for span in [12., 24.] {
            let view = View { size: (360., 220.), center: (0., 0.), span };
            for src in ["y=0", "y=sin(x)", "r=3*cos(4φ)", "(3*cos(t),2*sin(t))", "x²+y²=4", "1/x"] {
                let lines = Plot::parse(src).unwrap().segments(view, [0.; 27], (0., std::f64::consts::TAU));
                let mut ink = Vec::new();
                for style in styles {
                    let bytes = gfx.offscreen(360, 220, 1., |p| p.segments(p.area(), &lines, 3., Color::WHITE, style))?;
                    let coverage = bytes.chunks_exact(4).map(|p| p[3] as u64).sum::<u64>();
                    assert!(coverage > 0, "{src} {style:?}");
                    assert!(!ink.contains(&coverage), "{src} {style:?}");
                    ink.push(coverage);
                    if src == "1/x" {
                        for y in 85..135 {
                            assert_eq!(bytes[(y * 360 + 180) * 4 + 3], 0, "{style:?}");
                        }
                    }
                }
                if src == "y=0" {
                    assert!(ink[0] > ink[2] && ink[2] > ink[1] && ink[1] > ink[3], "{ink:?}");
                }
            }
        }
        // Thickness is specified in device-independent units and follows display DPI.
        for scale in [1., 1.5] {
            let draw = |width, col| {
                gfx.offscreen(180, 60, scale, |p| {
                    let r = p.area();
                    p.segments(r, &[[(5., r.h as f64 / 2.), (r.w as f64 - 5., r.h as f64 / 2.)]], width, col, LineStyle::Solid);
                })
            };
            let narrow = draw(2., rgb(0xff0000))?;
            let wide = draw(6., rgb(0x0000ff))?;
            let center = (30 * 180 + 90) * 4;
            assert_eq!(&narrow[center..center + 4], &[0, 0, 255, 255]);
            assert_eq!(&wide[center..center + 4], &[255, 0, 0, 255]);
            let thickness = |image: &[u8]| (0..60).map(|row| image[(row * 180 + 90) * 4 + 3] as f32 / 255.).sum::<f32>();
            assert!((thickness(&narrow) - 2. * scale).abs() < 0.1);
            assert!((thickness(&wide) - 6. * scale).abs() < 0.1);
        }
        let mut st = State::new(Config::default(), SystemLook { dark: true, transparency: true, animations: true, h24: true, language: Lang::Ru });

        st.tools.selected = 2;
        st.drafts.insert(Field::Formula(2), TextBox::new("x²"));
        for pair in [false, true] {
            st.tools.paired[2] = pair;
            st.tools.gestures = pair;
            if pair {
                st.drafts.insert(Field::CurveX(2), TextBox::new("3*cos(t)"));
                st.drafts.insert(Field::CurveY(2), TextBox::new("2*sin(t)"));
            }
            gfx.offscreen(654, 560, 1., |p| {
                let mut ui = Ui::new(p, &st);
                let area = ui.p.area();
                graphs(&mut ui, area);
                assert_eq!(ui.out.spots.iter().filter(|s| matches!(s.act, Act::Math(A::Gesture(_)))).count(), if pair { 3 } else { 0 });
                let mut count = 0;
                for s in &ui.out.spots {
                    if let Act::Math(A::Select(i)) = s.act {
                        assert!(s.r.w >= 40. && s.r.h >= 40.);
                        assert!(matches!(s.alt,Act::Open(What::Menu(Menu::Curve(j))) if i==j));
                    }
                    if matches!(s.act, Act::Field(Field::Formula(_) | Field::CurveX(_) | Field::CurveY(_))) {
                        assert!(matches!(s.alt, Act::Open(What::Menu(Menu::Curve(2)))));
                        count += 1;
                    }
                }
                assert_eq!(count, if pair { 2 } else { 1 });
            })?;
        }
        let (w, h) = LINE_MENU_SIZE;
        gfx.offscreen(w as u32, h as u32, 1., |p| {
            let mut ui = Ui::new(p, &st);
            line_menu(&mut ui, 2, rect(0., 0., w, h));
            let edits = ui.out.spots.iter().filter(|s| matches!(s.act, Act::Math(A::Line(2, _)))).count();
            assert_eq!(edits, 4 + 7 + 8 + 1);
            assert!(ui.out.spots.iter().all(|s| s.r.right() <= w && s.r.bottom() <= h));
        })?;
        Ok(())
    }
}
