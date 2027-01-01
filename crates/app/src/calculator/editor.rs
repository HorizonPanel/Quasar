//! Structured editing over character ranges in the original clipboard syntax.
//! A field's paint pass records the actual caret stops used by pointer input.
use crate::{state::Field, ui::Ui};
use horizon_core::{
    edit::{Move, TextBox},
    rect, Rect,
};
use std::collections::BTreeMap;
use std::ops::Range;

#[derive(Default)]
pub struct Editor {
    hits: BTreeMap<Field, Vec<Stop>>,
    pending: bool,
}
#[derive(Clone, Copy)]
struct Stop {
    at: usize,
    x: f32,
    y: f32,
    h: f32,
}
#[derive(Clone, Copy, PartialEq)]
enum Kind {
    Integral,
    Sum,
    Limit,
}
struct Form {
    kind: Kind,
    slots: Vec<Range<usize>>,
    end: usize,
}
impl Form {
    fn read(chars: &[char]) -> Option<Self> {
        let open = chars.iter().position(|&v| v == '(')?;
        let name = chars[..open].iter().collect::<String>();
        let kind = match name.trim() {
            "∫" | "integral" | "int" => Kind::Integral,
            "∑" | "sum" | "Σ" | "series" => Kind::Sum,
            "lim" | "limit" => Kind::Limit,
            _ => return None,
        };
        let mut depth = 0;
        let mut commas = vec![];
        let mut semis = vec![];
        for (i, &c) in chars.iter().enumerate().skip(open + 1) {
            match c {
                '(' => depth += 1,
                ')' if depth == 0 => {
                    let mut start = open + 1;
                    let mut slots = vec![];
                    for pos in (if semis.is_empty() { commas } else { semis }).into_iter().chain([i]) {
                        slots.push(start..pos);
                        start = pos + 1;
                    }
                    if slots.len() != if kind == Kind::Limit { 3 } else { 4 } {
                        return None;
                    }
                    return Some(Self { kind, slots, end: i + 1 });
                }
                ')' => depth -= 1,
                ',' if depth == 0 => commas.push(i),
                ';' if depth == 0 => semis.push(i),
                _ => (),
            }
        }
        // While typing sin( or editing a parenthesis, the closing delimiter
        // belongs to the template. Preserve its trailing slots until balanced.
        if chars.last() == Some(&')') {
            let count = if kind == Kind::Limit { 2 } else { 3 };
            let mut end = chars.len() - 1;
            let mut slots = Vec::new();
            for _ in 0..count {
                let pos = chars[open + 1..end].iter().rposition(|c| matches!(c, ',' | ';'))? + open + 1;
                slots.push(pos + 1..end);
                end = pos;
            }
            slots.push(open + 1..end);
            slots.reverse();
            return Some(Self { kind, slots, end: chars.len() });
        }
        None
    }
    fn current(&self, caret: usize) -> Option<usize> {
        self.slots.iter().position(|s| caret >= s.start && caret <= s.end)
    }
    fn order(&self) -> &'static [usize] {
        match self.kind {
            Kind::Integral => &[0, 2, 3, 1],
            Kind::Sum => &[0, 1, 2, 3],
            Kind::Limit => &[0, 1, 2],
        }
    }
}
pub fn side(src: &str) -> Option<&'static str> {
    let c = src.chars().collect::<Vec<_>>();
    let f = Form::read(&c)?;
    if f.kind != Kind::Limit {
        return None;
    }
    let target = &c[f.slots[2].clone()];
    if target.last() == Some(&'∞') {
        return None;
    }
    Some(match target.last() {
        Some('+' | '⁺') => "+",
        Some('⁻') => "-",
        Some('-') if target.len() > 1 => "-",
        _ => "",
    })
}
pub fn set_side(t: &mut TextBox, s: &str) {
    let Some(prev) = side(&t.text) else { return };
    let form = Form::read(&t.text.chars().collect::<Vec<_>>()).unwrap();
    let end = form.slots[2].end;
    t.place(end - prev.len(), false);
    t.place(end, true);
    t.insert(if s == "-" {
        "⁻"
    } else if s == "+" {
        "⁺"
    } else {
        ""
    });
    if end == form.slots[2].start + prev.len() {
        t.place(form.slots[2].start, false)
    }
}
pub fn structured(src: &str) -> bool {
    Form::read(&src.chars().collect::<Vec<_>>()).is_some()
}
pub fn applies(f: Field) -> bool {
    matches!(f, Field::Problem(_, 0) | Field::Scientific | Field::Formula(_) | Field::CurveX(_) | Field::CurveY(_))
}
/// Only direct keystrokes build fractions. Pasted expressions keep their precedence.
pub fn insert(t: &mut TextBox, key: &str) {
    if matches!(key, "/" | "÷") && t.anchor == t.caret && t.len() <= 1997 {
        let prefix: Vec<_> = t.text.chars().take(t.caret).collect();
        if let Some(power) = prefix.iter().rposition(|&c| c == '^') {
            let top = &prefix[power + 1..];
            let atom = match top {
                ['-' | '−' | '+', rest @ ..] => rest,
                _ => top,
            };
            if !atom.is_empty() && atom.iter().all(|c| c.is_alphanumeric() || matches!(c, '.' | 'π' | '∞')) {
                let numerator = top.iter().collect::<String>();
                t.place(power + 1, true);
                t.insert(&format!("({numerator}/)"));
                t.go(Move::Left, false);
                return;
            }
        }
    }
    t.insert(key);
}
impl Editor {
    pub fn edit(&mut self, field: &mut TextBox) {
        // TextBox positions count Unicode scalars. Each alias maps one-to-one
        // so pasting or editing a derivative preserves both selection ends.
        if field.text.contains(['\'', '`', '’']) {
            field.text = field.text.replace(['\'', '`', '’'], "′");
        }
        let s = field.text.as_str();
        // The template already supplied the opening delimiter of "lim(".
        if self.pending && s == "lim((,x,)" && field.caret == 5 {
            field.set("lim(,x,)");
            field.place(4, false);
            self.pending = false;
            return;
        }
        // "lim" commits immediately; accept the two remaining letters of "limit".
        if self.pending && s == "lim(it,x,)" && field.caret == 6 {
            field.set("lim(,x,)");
            field.place(4, false);
            self.pending = true;
            return;
        }
        if self.pending && s != "lim(i,x,)" {
            self.pending = false
        }
        let (template, pos) = match s {
            "integral" | "∫" => ("∫(,x,,)", 2),
            "sum" | "∑" | "Σ" => ("∑(,n,,)", 2),
            "lim" | "limit" => {
                self.pending = s == "lim";
                ("lim(,x,)", 4)
            }
            _ => return,
        };
        field.set(template);
        field.place(pos, false);
    }
    pub fn hit(&self, f: Field, x: f32, y: f32) -> Option<usize> {
        self.hits
            .get(&f)?
            .iter()
            .min_by(|a, b| {
                let dist = |p: &Stop| (p.x - x).abs() + 2. * ((p.y - y).abs() - p.h * 0.36).max(0.);
                dist(a).total_cmp(&dist(b))
            })
            .map(|p| p.at)
    }
    pub fn vertical(&self, f: Field, t: &mut TextBox, down: bool, select: bool) -> bool {
        let Some(stops) = self.hits.get(&f) else { return false };
        let Some(here) = stops.iter().find(|p| p.at == t.caret) else { return false };
        let target = stops.iter().filter(|p| if down { p.y > here.y + 3. } else { p.y < here.y - 3. }).min_by(|a, b| {
            let dist = |p: &Stop| (p.x - here.x).abs() + (p.y - here.y).abs();
            dist(a).total_cmp(&dist(b))
        });
        if let Some(s) = target {
            t.place(s.at, select);
            true
        } else {
            false
        }
    }
}
pub fn navigate(t: &mut TextBox, forward: bool, tab: bool, select: bool) -> bool {
    let Some(form) = Form::read(&t.text.chars().collect::<Vec<_>>()) else { return false };
    let order = form.order();
    let dest = if let Some(current) = form.current(t.caret) {
        let slot = &form.slots[current];
        if !tab && (t.caret != if forward { slot.end } else { slot.start } || (!select && t.anchor != t.caret)) {
            return false;
        }
        let i = order.iter().position(|v| *v == current).unwrap();
        if !tab && ((forward && i + 1 == order.len()) || (!forward && i == 0)) {
            t.place(if forward { form.end } else { 0 }, select);
            return true;
        }
        order[(i + if forward { 1 } else { order.len() - 1 }) % order.len()]
    } else if tab || t.caret == 0 && forward || t.caret == form.end && !forward {
        if forward {
            order[0]
        } else {
            *order.last().unwrap()
        }
    } else {
        return false;
    };
    let r = &form.slots[dest];
    if tab {
        t.place(r.start, false);
        t.place(r.end, true)
    } else {
        t.place(if forward { r.start } else { r.end }, select)
    }
    true
}
pub fn delete(t: &mut TextBox, back: bool, word: bool) -> bool {
    let Some(form) = Form::read(&t.text.chars().collect::<Vec<_>>()) else { return false };
    if t.anchor != t.caret {
        return false;
    }
    if let Some(i) = form.current(t.caret) {
        let r = &form.slots[i];
        if t.caret == if back { r.start } else { r.end } {
            if back && i == 0 && r.is_empty() && form.slots[2..].iter().all(Range::is_empty) {
                t.place(0, false);
                t.place(form.end, true);
                t.insert("");
            } else {
                navigate(t, !back, false, false);
            }
            return true;
        }
        if word {
            let at = t.caret;
            t.go(if back { Move::WordLeft } else { Move::WordRight }, true);
            t.caret = t.caret.clamp(r.start, r.end);
            t.anchor = at;
            t.insert("");
            return true;
        }
    } else if t.caret == form.end && back || t.caret == 0 && !back {
        t.place(0, false);
        t.place(form.end, true);
        return true;
    }
    false
}

#[derive(Default)]
struct Boxed {
    w: f32,
    up: f32,
    down: f32,
    stops: Vec<Stop>,
    labels: Vec<(f32, f32, f32, String)>,
    bars: Vec<Rect>,
    slots: Vec<(Range<usize>, Rect)>,
}
impl Boxed {
    fn text(ui: &Ui, s: &str, size: f32) -> Self {
        Self { w: ui.p.measure(s, size, 400), up: size * 0.68, down: size * 0.68, labels: vec![(0., 0., size, s.into())], ..Default::default() }
    }
    fn add(&mut self, child: Self, x: f32, y: f32) {
        self.w = self.w.max(x + child.w);
        self.up = self.up.max(child.up - y);
        self.down = self.down.max(child.down + y);
        self.labels.extend(child.labels.into_iter().map(|(a, b, size, s)| (x + a, y + b, size, s)));
        self.stops.extend(child.stops.into_iter().map(|p| Stop { x: x + p.x, y: y + p.y, ..p }));
        self.bars.extend(child.bars.into_iter().map(|r| r.offset(x, y)));
        self.slots.extend(child.slots.into_iter().map(|(s, r)| (s, r.offset(x, y))));
    }
    fn push(&mut self, child: Self) {
        self.add(child, self.w, 0.)
    }
    fn stop(&mut self, at: usize, h: f32) {
        self.stops.push(Stop { at, x: self.w, y: 0., h })
    }
    fn slot(ui: &Ui, c: &[char], r: Range<usize>, size: f32) -> Self {
        let mut out = Self::default();
        let body = Self::expr(ui, c, r.clone(), size, 0);
        let width = (body.w + 12.).max(26.);
        let h = body.up.max(body.down).max(11.) + 2.;
        out.slots.push((r, rect(0., -h, width, 2. * h)));
        out.add(body, 6., 0.);
        out.w = width;
        out.up = h;
        out.down = h;
        out
    }
    fn expr(ui: &Ui, c: &[char], r: Range<usize>, size: f32, depth: u8) -> Self {
        let mut out = Self::default();
        if r.is_empty() {
            out.stop(r.start, size);
            out.up = size * 0.65;
            out.down = out.up;
            out.w = 12.;
            out.bars.push(rect(0., size * 0.45, 12., 1.));
            return out;
        }
        if depth < 12 {
            let mut level = 0i32;
            let mut best = None;
            let mut priority = 5;
            for i in r.clone() {
                match c[i] {
                    '(' => level += 1,
                    ')' => level -= 1,
                    op if level == 0 => {
                        let rank = match op {
                            '=' | '+' | '-' | '−' | ';' | ',' => 1,
                            '*' | '·' | '×' | '/' | '÷' => 2,
                            '^' => 3,
                            _ => continue,
                        };
                        if rank <= priority && !(rank == 3 && priority == 3) && !(i > r.start && matches!(c[i - 1], '^' | '/' | '*') && matches!(op, '-' | '+')) {
                            best = Some(i);
                            priority = rank;
                        }
                    }
                    _ => (),
                }
            }
            if let Some(i) = best {
                let op = c[i];
                let reduced = (size * 0.85).max(10.);
                if matches!(op, '/' | '÷') && i > r.start {
                    let a = Self::expr(ui, c, r.start..i, reduced, depth + 1);
                    let b = Self::expr(ui, c, i + 1..r.end, reduced, depth + 1);
                    let w = a.w.max(b.w) + 8.;
                    let (x, y) = ((w - a.w) / 2., -a.down - 2.);
                    out.add(a, x, y);
                    let (x, y) = ((w - b.w) / 2., b.up + 2.);
                    out.add(b, x, y);
                    out.bars.push(rect(1., -0.6, w - 2., 1.2));
                    out.w = w;
                    return out;
                }
                if i > r.start {
                    out.push(Self::expr(ui, c, r.start..i, size, depth + 1));
                } else {
                    out.stop(i, size)
                }
                if op == '^' {
                    let b = Self::expr(ui, c, i + 1..r.end, (size * 0.72).max(10.), depth + 1);
                    let lift = (size * 0.53).max(b.down + size * 0.08);
                    out.add(b, out.w + 1., -lift)
                } else {
                    out.push(Self::text(ui, &if op == '*' { '·' } else { op }.to_string(), size));
                    if i + 1 < r.end {
                        out.push(Self::expr(ui, c, i + 1..r.end, size, depth + 1))
                    } else {
                        out.stop(r.end, size)
                    }
                }
                return out;
            }
            if level > 0 {
                // Render powers and fractions even before a group has been closed.
                if let Some(i) = r.clone().find(|&i| c[i] == '(') {
                    for j in r.start..=i {
                        out.stop(j, size);
                        out.push(Self::text(ui, &c[j].to_string(), size));
                    }
                    out.push(Self::expr(ui, c, i + 1..r.end, size, depth + 1));
                    return out;
                }
            }
            if c[r.start].is_ascii_alphabetic() && c[r.end - 1] == ')' && level == 0 {
                let name_len = c[r.clone()].iter().take_while(|ch| ch.is_ascii_alphabetic()).count();
                let open = r.start + name_len;
                if c[open] == '(' && open + 2 < r.end {
                    for i in r.start..=open {
                        out.stop(i, size);
                        out.push(Self::text(ui, &c[i].to_string(), size));
                    }
                    out.push(Self::expr(ui, c, open + 1..r.end - 1, size, depth + 1));
                    out.push(Self::text(ui, ")", size));
                    out.stop(r.end, size);
                    return out;
                }
            }
            if c[r.start] == '(' && c[r.end - 1] == ')' && r.len() > 2 && level == 0 {
                out.stop(r.start, size);
                out.push(Self::text(ui, "(", size));
                out.push(Self::expr(ui, c, r.start + 1..r.end - 1, size, depth + 1));
                out.push(Self::text(ui, ")", size));
                out.stop(r.end, size);
                return out;
            }
        }
        for i in r.clone() {
            out.stop(i, size);
            out.push(Self::text(ui, &c[i].to_string(), size));
        }
        out.stop(r.end, size);
        out
    }
}

impl Boxed {
    fn form(ui: &Ui, c: &[char], f: Form) -> Self {
        let mut out = Self::default();
        out.stop(0, 20.);
        let slot = |i: usize, size| Self::slot(ui, c, f.slots[i].clone(), size);
        let mut limits = Self::default();
        if f.kind == Kind::Limit {
            limits.push(slot(1, 14.));
            limits.push(Self::text(ui, "→", 17.));
            limits.push(slot(2, 14.));
            let label = Self::text(ui, "lim", 21.);
            let center = (limits.w - label.w) / 2.;
            out.add(label, center, -7.);
            out.add(limits, 0., 20.);
        } else {
            if f.kind == Kind::Sum {
                limits.push(slot(1, 14.));
                limits.push(Self::text(ui, "=", 14.));
            }
            limits.push(slot(2, 14.));
            let top = slot(3, 14.);
            let label = Self::text(ui, if f.kind == Kind::Sum { "∑" } else { "∫" }, 27.);
            let w = limits.w.max(top.w).max(label.w);
            let x = (w - label.w) / 2.;
            out.add(label, x, 0.);
            let x = (w - top.w) / 2.;
            let y = -16. - top.down;
            out.add(top, x, y);
            let x = (w - limits.w) / 2.;
            let y = 16. + limits.up;
            out.add(limits, x, y);
        }
        out.w += 8.;
        out.push(slot(0, 19.));
        if f.kind == Kind::Integral {
            out.push(Self::text(ui, " d", 18.));
            out.push(slot(1, 17.));
        }
        out.w += 3.;
        out.stop(f.end, 19.);
        if f.end < c.len() {
            out.push(Self::expr(ui, c, f.end..c.len(), 16., 0))
        }
        out
    }
}
pub fn draw(ui: &mut Ui, a: Rect, f: Field, size: f32) -> bool {
    if !applies(f) {
        return false;
    }
    let mut editor = ui.st.tools.editor.borrow_mut();
    editor.hits.remove(&f);
    let Some(t) = ui.st.drafts.get(&f) else { return false };
    if t.is_empty() || a.h < 16. || a.w < 8. {
        return false;
    }
    let chars = t.text.chars().collect::<Vec<_>>();
    let form = if f == super::problem(0) { Form::read(&chars) } else { None };
    if form.is_none() && !t.text.contains(['^', '/', '÷']) {
        return false;
    }
    let on = ui.st.field == Some(f);
    let mut layout = if let Some(form) = form { Boxed::form(ui, &chars, form) } else { Boxed::expr(ui, &chars, 0..chars.len(), size, 0) };
    let scale = ((a.h - 3.) / (layout.up + layout.down)).clamp(0.55, 1.);
    let cursor = layout.stops.iter().find(|p| p.at == t.caret).copied();
    let shift = if on { cursor.map_or(0., |p| (p.x * scale - a.w + 4.).max(0.)) } else { 0. };
    let x = a.x - shift;
    let mut y = a.cy() + (layout.up - layout.down) * scale * 0.5;
    if let Some(p) = cursor.filter(|_| on) {
        let middle = y + p.y * scale;
        y += middle.clamp(a.y + 8., a.bottom() - 8.) - middle;
    }
    let area = |r: Rect| rect(x + r.x * scale, y + r.y * scale, r.w * scale, r.h * scale);
    ui.out.edits.push((f, a, size));
    ui.p.clip(a);
    for (r, box_) in layout.slots {
        let active = on && (r.contains(&t.caret) || r.end == t.caret);
        ui.p.fill(area(box_), 5., if active { ui.c.accent.alpha(0.18) } else { ui.c.track });
        if active || r.is_empty() {
            ui.p.stroke(area(box_), 5., 1., if active { ui.c.accent } else { ui.c.dim });
        }
    }
    let (lo, hi) = t.selection();
    if on && lo != hi {
        if lo == 0 && hi == chars.len() {
            ui.p.fill(area(rect(0., -layout.up, layout.w, layout.up + layout.down)), 5., ui.c.accent.alpha(0.30))
        } else {
            for pair in layout.stops.windows(2) {
                let (p, q) = (pair[0], pair[1]);
                if lo <= p.at && p.at < hi && p.y == q.y && q.x > p.x {
                    ui.p.fill(area(rect(p.x, p.y - p.h * 0.64, q.x - p.x, p.h * 1.28)), 1., ui.c.accent.alpha(0.4))
                }
            }
        }
    }
    for line in layout.bars {
        ui.p.fill(area(line), 0., ui.c.text);
    }
    for (u, v, sz, label) in layout.labels {
        ui.text(&label, area(rect(u, v - sz, ui.p.measure(&label, sz, 400) + 12., sz * 2.)), sz * scale, 400, ui.c.text)
    }
    ui.p.unclip();
    if let Some(p) = cursor.filter(|_| on) {
        let height = (p.h * scale * 1.15).min(a.h);
        ui.out.caret = Some(rect(x + p.x * scale, (y + p.y * scale - height / 2.).clamp(a.y, a.bottom() - height), 1.6, height));
    }
    for p in &mut layout.stops {
        p.x = p.x * scale - shift;
        p.y = y - a.y + p.y * scale;
        p.h *= scale;
    }
    editor.hits.insert(f, layout.stops);
    true
}

#[cfg(test)]
impl Editor {
    pub fn point(&self, f: Field, at: usize) -> (f32, f32) {
        let s = self.hits[&f].iter().find(|s| s.at == at).unwrap();
        (s.x, s.y)
    }
}
#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn fractional_power_input() {
        for (src, expected) in [("x^1/2", "x^(1/2)"), ("x^-3/4", "x^(-3/4)"), ("x^a/b", "x^(a/b)"), ("(x^2)/3", "(x^2)/3"), ("x^(1/2)", "x^(1/2)")] {
            let mut t = TextBox::default();
            for c in src.chars() {
                insert(&mut t, &c.to_string());
            }
            assert_eq!(t.text, expected);
        }
    }
    #[test]
    fn primes_keep_selection() {
        let mut editor = Editor::default();
        let mut t = TextBox::new("x`=y;y'=-x");
        t.place(1, false);
        t.place(2, true);
        editor.edit(&mut t);
        assert_eq!(t.text, "x′=y;y′=-x");
        assert_eq!(t.selected(), "′");
        t.insert("′′");
        t.delete(Move::Left);
        assert_eq!(t.text, "x′=y;y′=-x");
    }
    #[test]
    fn direct_input() {
        let mut editor = Editor::default();
        for (name, result) in [("integral", "∫(,x,,)"), ("sum", "∑(,n,,)"), ("lim", "lim(,x,)"), ("limit", "lim(,x,)")] {
            let mut t = TextBox::default();
            for c in name.chars() {
                t.insert(&c.to_string());
                editor.edit(&mut t)
            }
            assert_eq!(t.text, result);
            assert!(delete(&mut t, true, false));
            assert!(t.is_empty());
        }
        let mut t = TextBox::new("integral");
        editor.edit(&mut t);
        t.insert("sin(");
        assert!(structured(&t.text));
        t.insert("x)");
        assert!(navigate(&mut t, true, true, false));
        t.insert("0");
        assert!(navigate(&mut t, true, true, false));
        t.insert("π");
        assert_eq!(t.text, "∫(sin(x),x,0,π)");
        navigate(&mut t, false, true, false);
        assert_eq!(t.selected(), "0");
        t.insert("-1");
        assert_eq!(t.text, "∫(sin(x),x,-1,π)");
        t.set("sum(i^2,n,1,10)");
        navigate(&mut t, true, true, false);
        assert_eq!(t.selected(), "i^2");
        navigate(&mut t, true, true, false);
        t.insert("i");
        assert_eq!(t.text, "sum(i^2,i,1,10)");
        t.set("limit(1/x,x,0)");
        set_side(&mut t, "-");
        assert_eq!(t.text, "limit(1/x,x,0⁻)");
        set_side(&mut t, "+");
        assert_eq!(t.text, "limit(1/x,x,0⁺)");
        set_side(&mut t, "");
        assert_eq!(t.text, "limit(1/x,x,0)");
    }
    #[test]
    fn names() {
        let mut input = horizon_core::graph::GreekInput::default();
        let mut t = TextBox::default();
        for c in "sin+sinh+integral+inf+pi+lambda+theta+infinite+lambda_test".chars() {
            t.insert(&c.to_string());
            input.edited(&mut t)
        }
        assert_eq!(t.text, "sin+sinh+integral+∞+π+λ+θ+infinite+lambda_test");
    }
}

fn ode_body(src: &str) -> (&str, &str) {
    let s = src.trim();
    for (name, mode) in [("numeric(", "rk4"), ("exact(", "exact")] {
        if let Some(inner) = s.strip_prefix(name).and_then(|v| v.strip_suffix(')')) {
            return (inner, mode);
        }
    }
    (s, "auto")
}
pub fn ode_boundary(src: &str) -> bool {
    let mut point = None;
    for left in src.split([';', ',', '\n']).filter_map(|s| s.split_once('=').map(|p| p.0.trim())) {
        let Some(arg) = left.strip_suffix(')').and_then(|s| s.rsplit_once('(')).map(|p| p.1.trim()) else { continue };
        if arg.chars().any(|c| c.is_ascii_digit()) && point.replace(arg).is_some_and(|p| p != arg) {
            return true;
        }
    }
    false
}
pub fn ode_modes(src: &str) -> (&str, &str) {
    let (body, mut mode) = ode_body(src);
    let mut shooting = "newton";
    for token in body.split(';').map(str::trim) {
        if let Some((key, value)) = token.split_once('=') {
            match key.trim() {
                "method" => mode = value.trim(),
                "shoot" => {
                    shooting = value.trim();
                    if mode == "auto" {
                        mode = "rk4"
                    }
                }

                _ => {}
            }
        }
    }
    (mode, shooting)
}
pub fn set_ode(t: &mut TextBox, key: &str, value: &str) {
    let (body, _) = ode_body(&t.text);
    let (method, shoot) = ode_modes(&t.text);
    let method = if key == "method" { value } else { method };
    let shoot = if key == "shoot" { value } else { shoot };
    let mut parts = body.split(';').filter(|v| !matches!(v.split_once('=').map(|p| p.0.trim()), Some("method" | "shoot"))).collect::<Vec<_>>().join(";");
    if method != "auto" {
        parts.push_str(&format!(";method={method}"))
    }
    if matches!(method, "rk4" | "heun" | "midpoint") && shoot != "newton" {
        parts.push_str(&format!(";shoot={shoot}"))
    }
    let caret = t.caret.min(parts.chars().count());
    t.place(0, false);
    t.place(t.len(), true);
    t.insert(&parts);
    t.place(caret, false);
}
#[test]
fn ode_choice() {
    let mut t = TextBox::new("x′=y;y′=-x;x(0)=1;y(1)=2");
    let original = t.text.clone();
    t.place(3, false);
    set_ode(&mut t, "method", "midpoint");
    set_ode(&mut t, "shoot", "secant");
    assert_eq!(ode_modes(&t.text), ("midpoint", "secant"));
    assert_eq!(t.caret, 3);
    set_ode(&mut t, "method", "auto");
    assert_eq!(t.text, original)
}
