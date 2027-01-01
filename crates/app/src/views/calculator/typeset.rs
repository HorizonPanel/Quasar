use super::*;
use horizon_core::solver::worked::notation::Math;
enum Ink {
    Label(String, f32),
    Line(f32, f32),
    Heading(&'static str),
}
#[derive(Default)]
struct Layout {
    w: f32,
    up: f32,
    down: f32,
    ink: Vec<(f32, f32, Ink)>,
}
impl Layout {
    fn h(&self) -> f32 {
        self.up + self.down
    }
    fn insert(&mut self, child: Self, x: f32, y: f32) {
        self.w = self.w.max(x + child.w);
        self.up = self.up.max(child.up - y);
        self.down = self.down.max(child.down + y);
        self.ink.extend(child.ink.into_iter().map(|(u, v, i)| (u + x, v + y, i)));
    }
    fn line(&mut self, x: f32, y: f32, w: f32, h: f32) {
        self.ink.push((x, y, Ink::Line(w, h)))
    }
    fn label(ui: &Ui, s: &str, size: f32) -> Self {
        let (w, h) = ui.p.shared().measure(s, size, 400, None);
        Self { w, up: h / 2., down: h / 2., ink: vec![(0., 0., Ink::Label(s.into(), size))] }
    }
    fn build(ui: &Ui, m: &Math, size: f32) -> Self {
        let mut r = Self::default();
        match m {
            Math::Text(s) => {
                let name = match s.as_str() {
                    "asin" => "arcsin",
                    "acos" => "arccos",
                    "atan" => "arctan",
                    _ => s,
                };
                return Self::label(ui, name, size);
            }
            Math::Sections(parts) => {
                let mut top = 0.;
                for row in section_rows(ui, parts, size, f32::INFINITY) {
                    let y = top + row.up;
                    top += row.h() + 4.;
                    r.insert(row, 0., y);
                }
            }
            Math::Cases(items) => {
                let rows: Vec<_> = items.iter().map(|m| Self::build(ui, m, size)).collect();
                let h = rows.iter().map(|r| r.h() + 4.).sum::<f32>() - 4.;
                let mut top = -h / 2.;
                // Draw both halves relative to the measured rows, independent of font bearings.
                let half = h / 2.;
                let w = (half / 3.).min(size * 0.5);
                for sign in [-1., 1.] {
                    let mut prev = (0., 0.);
                    for i in 1..=12 {
                        let angle = std::f32::consts::FRAC_PI_2 * i as f32 / 12.;
                        let next = (w * angle.sin(), sign * w * (1. - angle.cos()));
                        for (x, y, dir) in [(0., 0., 1.), (2. * w, sign * half, -1.)] {
                            r.line(x + dir * prev.0, y + dir * prev.1, dir * (next.0 - prev.0), dir * (next.1 - prev.1));
                        }
                        prev = next;
                    }
                    r.line(w, sign * w, 0., sign * (half - 2. * w));
                }
                let x = 2. * w + 9.;
                let equal = items
                    .iter()
                    .map(|m| match m {
                        Math::Row(parts) => parts.iter().take_while(|m| !matches!(m,Math::Text(s) if s=="="||s=="⇒")).map(|m| Self::build(ui, m, size).w).sum::<f32>(),
                        _ => 0.,
                    })
                    .collect::<Vec<_>>();
                let align = equal.iter().copied().fold(0., f32::max);
                for (line, offset) in rows.into_iter().zip(equal) {
                    let y = top + line.up;
                    top += line.h() + 4.;
                    r.insert(line, x + align - offset, y);
                }
            }
            Math::Row(items) => {
                for m in items {
                    r.insert(Self::build(ui, m, size), r.w, 0.)
                }
            }
            Math::Matrix(rows) => {
                let mut widths = vec![0f32; rows.first().map_or(0, Vec::len)];
                let mut height = 0.;
                let mut layouts = vec![];
                for row in rows {
                    let cells = row.iter().map(|m| Self::build(ui, m, size)).collect::<Vec<_>>();
                    let mut up = 0f32;
                    let mut down = 0f32;
                    for (w, cell) in widths.iter_mut().zip(&cells) {
                        *w = (*w).max(cell.w);
                        up = up.max(cell.up);
                        down = down.max(cell.down)
                    }
                    layouts.push((cells, height + up));
                    height += up + down + 1.;
                }
                let half = height / 2.;
                r.up = half + 2.;
                r.down = half + 2.;
                r.w = widths.iter().sum::<f32>() + 12. * widths.len() as f32 + 6.;
                for (cells, y) in layouts {
                    let mut x = 9.;
                    for (cell, w) in cells.into_iter().zip(&widths) {
                        let left = x + (w - cell.w) / 2.;
                        r.insert(cell, left, y - half);
                        x += w + 12.;
                    }
                }
                for (x, sign) in [(2., 1.), (r.w - 2., -1.)] {
                    let mut prev = (x + sign * 5., -half);
                    for i in 1..=16 {
                        let angle = std::f32::consts::PI * i as f32 / 16.;
                        let next = (x + sign * 5. * (1. - angle.sin()), -half * angle.cos());
                        r.line(prev.0, prev.1, next.0 - prev.0, next.1 - prev.1);
                        prev = next
                    }
                }
            }
            Math::Group(a) => {
                let inner = Self::build(ui, a, size);
                let height = (inner.h() * 0.84).max(size);
                let y = (inner.down - inner.up) / 2.;
                r.insert(Self::label(ui, "(", height), 0., y);
                r.insert(inner, r.w, 0.);
                r.insert(Self::label(ui, ")", height), r.w, y);
            }
            Math::Root(a) => {
                let inner = Self::build(ui, a, size);
                let bottom = inner.down - 2.;
                let top = -inner.up - 1.;
                let w = size * 0.8;
                r.line(0., 2., w * 0.26, -2.);
                r.line(w * 0.26, 0., w * 0.34, bottom);
                r.line(w * 0.6, bottom, w * 0.4, top - bottom);
                r.line(w, top, inner.w + 4., 0.);
                r.insert(inner, w + 2., 0.);
                r.up += 3.;
                r.w += 4.;
            }
            Math::Fraction(a, b) => {
                let size = (size * 0.91).max(12.);
                let a = Self::build(ui, a, size);
                let b = Self::build(ui, b, size);
                let w = a.w.max(b.w) + 6.;
                r.line(1., 0., w - 2., 0.);
                let (x, y) = ((w - a.w) / 2., -a.down - 1.);
                r.insert(a, x, y);
                let (x, y) = ((w - b.w) / 2., b.up + 1.);
                r.insert(b, x, y);
                r.w = w;
            }
            Math::Script(a, b, low) => {
                if let (Math::Script(base, sub, true), false) = (a.as_ref(), *low) {
                    r = Self::build(ui, base, size);
                    let x = r.w + 1.;
                    let size = (size * 0.72).max(11.);
                    let prime = matches!(b.as_ref(),Math::Text(s) if s.starts_with('′'));
                    let upper = Self::build(ui, b, if prime { size * 1.35 } else { size });
                    let lower = Self::build(ui, sub, size);
                    let y = if prime { 1. } else { upper.down + 1. };
                    r.insert(upper, x, -y);
                    let y = lower.up * 0.82;
                    r.insert(lower, x, y);
                    return r;
                }
                r = Self::build(ui, a, size);
                let exp = Self::build(ui, b, (size * 0.72).max(11.));
                if *low && matches!(a.as_ref(),Math::Text(s) if s=="lim") {
                    let w = r.w.max(exp.w);
                    let x = (w - r.w) * 0.5;
                    let u = (w - exp.w) * 0.5;
                    let y = r.down + exp.up;
                    let mut op = Self::default();
                    op.insert(r, x, 0.);
                    op.insert(exp, u, y);
                    return op;
                }
                let y = if *low { r.down * 0.6 + exp.up * 0.35 } else { -(r.up * 0.65 + exp.down * 0.35).max(exp.down + 1.) };
                r.insert(exp, r.w + 1., y);
            }
        }
        r
    }
    fn draw(&self, ui: &Ui, x: f32, top: f32, color: Color) {
        for (u, v, ink) in &self.ink {
            let (x, y) = (x + u, top + self.up + v);
            match ink {
                Ink::Heading(s) => ui.text(s, rect(x, y - 10., ui.p.measure(s, 13., 600) + 4., 20.), 13., 600, ui.c.accent),
                Ink::Label(s, size) => ui.text(s, rect(x, y - size, *size * 2. + ui.p.measure(s, *size, 400), size * 2.), *size, 400, color),
                Ink::Line(w, h) => ui.p.segments(rect(x, y, 1., 1.), &[[(0., 0.), (*w as f64, *h as f64)]], 1.3, color, LineStyle::Solid),
            }
        }
    }
}
fn section_rows(ui: &Ui, parts: &[(&'static str, Math)], size: f32, width: f32) -> Vec<Layout> {
    let mut rows = vec![];
    for (key, body) in parts {
        let title = tr(key);
        rows.push(Layout { w: ui.p.measure(title, 13., 600), up: if rows.is_empty() { 9. } else { 16. }, down: 9., ink: vec![(0., 0., Ink::Heading(title))] });
        rows.extend(wrap(ui, body, size, width));
    }
    rows
}
fn wrap(ui: &Ui, m: &Math, size: f32, width: f32) -> Vec<Layout> {
    if let Math::Sections(parts) = m {
        return section_rows(ui, parts, size, width);
    }
    if let Math::Row(items) = m {
        if let [Math::Sections(parts)] = items.as_slice() {
            return section_rows(ui, parts, size, width);
        }
    }
    let Math::Row(items) = m else { return vec![Layout::build(ui, m, size)] };
    let mut rows = vec![];
    let mut r = Layout::default();
    let mut part = Layout::default();
    // Keep the real and imaginary parts of each set member together.
    let set = items.iter().any(|m| matches!(m, Math::Text(s) if s == "{"));
    for item in items {
        let separator = matches!(item,Math::Text(s) if matches!(s.as_str(),","|";"));
        if separator {
            part.insert(Layout::build(ui, item, size), part.w, 0.)
        }
        if (separator || !set && matches!(item,Math::Text(s) if matches!(s.as_str(),"="|"⇔"|"⇒"|"+"|"-"))) && part.w > 0. {
            if r.w > 0. && r.w + part.w > width {
                rows.push(std::mem::take(&mut r))
            }
            r.insert(std::mem::take(&mut part), r.w, 0.);
        }
        if !separator {
            part.insert(Layout::build(ui, item, size), part.w, 0.);
        }
    }
    if r.w > 0. && r.w + part.w > width {
        rows.push(std::mem::take(&mut r))
    }
    r.insert(part, r.w, 0.);
    rows.push(r);
    rows
}
pub(super) fn report(ui: &mut Ui, mut a: Rect, s: &horizon_core::solver::worked::Report) {
    let c = ui.c;
    let tools = &ui.st.tools;
    let mut bar = a.cut_top(30.);
    ui.button(bar.cut_right(66.), None, "LaTeX", Kind::Normal, Act::Copy(s.copy(true))).tip = Some(tr("Copy solution as LaTeX").into());
    ui.icon_button(bar.cut_right(36.), g::COPY, tr("Copy solution"), Act::Copy(s.copy(false))).tip = Some(tr("Copy solution").into());
    if s.steps.iter().any(|s| !s.children.is_empty()) {
        let label = if tools.details { "Hide calculations" } else { "Show calculations" };
        ui.button(bar.cut_right(36.), None, if tools.details { "−" } else { "+" }, Kind::Quiet, Act::Math(A::Details)).tip = Some(tr(label).into());
    }
    ui.text(tr("Step-by-step solution"), bar, 15., 600, c.text);
    a.cut_top(6.);
    if a.h < 36. {
        return;
    }
    ui.p.fill(a, 14., c.card);
    let mut page = a.inset(6., 4.);
    let mut nav = page.cut_right(28.);
    ui.spot(page, tr("Step-by-step solution"), 0., Act::Math(A::ReportBody)).glow = None;
    let left = page.x + 36.;
    let width = page.w - 44.;
    let mut y = 0.;
    let mut max_w = width;
    let mut blocks = vec![];
    let mut complex = false;
    let steps = s.steps.iter().enumerate().flat_map(|(i, step)| std::iter::once((Some(i + 1), step)).chain(step.children.iter().filter(|_| tools.details).map(|child| (None, child))));
    for (number, step) in steps {
        let is_complex = step.domain == horizon_core::solver::worked::Domain::Complex;
        let transition = is_complex && !complex;
        complex |= is_complex;
        blocks.push((number, tr(step.rule), step.formula(), transition, false));
    }
    if s.steps.last().is_some_and(|last| last.rule == s.answer && last.children.is_empty()) {
        if let Some(last) = blocks.last_mut() {
            last.4 = true
        }
    } else {
        blocks.push((None, tr(s.answer), Math::read(s.value.clone()), false, true));
    }
    let mut lines = vec![];
    for (number, title, formula, transition, answer) in blocks {
        let top = y;
        let h = ui.p.height(title, 14., 400, width - 36.).ceil().max(28.);
        y += h + 6.;
        let rows = wrap(ui, &formula, if answer { 19. } else { 17. }, width);
        for r in &rows {
            max_w = max_w.max(r.w);
            y += r.h() + 4.;
        }
        y += 10.;
        lines.push((top, y, h, number, title, formula, rows, transition, answer));
    }
    let (dx, dy) = ((max_w - width).max(0.), (y - page.h).max(0.));
    tools.extent.set((dx, dy));
    let (px, py) = (tools.pan.0.clamp(0., dx), tools.pan.1.clamp(0., dy));
    ui.p.clip(page);
    for (top, end, h, number, title, formula, rows, transition, answer) in lines {
        if end < py || top > py + page.h {
            continue;
        }
        let top = page.y + top - py;
        let end = page.y + end - py;
        if transition || answer {
            ui.p.fill(rect(page.x, top, page.w, end - top - 2.), 9., c.accent.alpha(0.10));
        }
        if let Some(i) = number {
            ui.p.circle(page.x + 16., top + 19., 12., c.track);
            ui.center(&i.to_string(), rect(page.x + 2., top + 5., 28., 28.), 12., 600, c.accent);
        }
        let title_y = top + 5. + ((h - ui.p.height(title, 14., 400, width - 36.)) / 2.).max(0.);
        ui.para(title, rect(left, title_y, width - 36., h), 14., if transition || answer { c.accent } else { c.dim });
        if top + 5. >= page.y && top + 33. <= page.bottom() {
            let button = rect(page.right() - 38., top + 5., 36., 28.);
            ui.center("TeX", button, 12., 500, c.dim);
            ui.spot(button, tr("Copy formula as LaTeX"), 8., Act::Copy(formula.tex())).tip = Some(tr("Copy formula as LaTeX").into());
        }
        let mut y = top + h + 6.;
        ui.p.clip(rect(left, page.y, width, page.h));
        for row in rows {
            row.draw(ui, left - px.min((row.w - width).max(0.)), y, c.text);
            y += row.h() + 4.;
        }
        ui.p.unclip();
        if !answer {
            ui.p.fill(rect(left, end - 1., width, 1.), 0., c.line);
        }
    }
    ui.p.unclip();
    let jump = (page.h * 0.75).max(30.);
    let stride = width * 0.8;
    let size = (nav.h / 4.).min(28.);
    if dy > 0. {
        let up = nav.cut_top(size);
        let down = nav.cut_bottom(size);
        if py > 0. {
            ui.button(up, None, "↑", Kind::Quiet, Act::Math(A::PanMath(px, (py - jump).max(0.))));
        }
        if py < dy {
            ui.button(down, None, "↓", Kind::Quiet, Act::Math(A::PanMath(px, (py + jump).min(dy))));
        }
    }
    if dx > 0. {
        let back = nav.cut_top(size);
        let next = nav.cut_bottom(size);
        if px > 0. {
            ui.button(back, None, "←", Kind::Quiet, Act::Math(A::PanMath((px - stride).max(0.), py)));
        }
        if px < dx {
            ui.button(next, None, "→", Kind::Quiet, Act::Math(A::PanMath((px + stride).min(dx), py)));
        }
    }
    if dy > 0. && nav.h > 12. {
        let thumb = (nav.h * page.h / (dy + page.h)).max(12.);
        ui.p.fill(rect(nav.cx() - 2., nav.y + (nav.h - thumb) * py / dy, 4., thumb), 2., c.faint);
    }
}
