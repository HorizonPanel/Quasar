//! Curves in Cartesian coordinates. Polar angles are in radians.
use crate::edit::TextBox;
use crate::math::Formula;
use std::borrow::Cow;
const X: usize = 23;
const Y: usize = 24;
const T: usize = 19;
const THETA: usize = 26;
pub type Point = (f64, f64);
pub type Segment = [Point; 2];

fn name_suffix(c: char) -> bool {
    c == '_' || (c.is_alphanumeric() && !matches!(c, '²' | '³'))
}

/// Match whole names, allowing numeric coefficients (4theta, 2pi).
/// Report positions in the original text, in characters like TextBox.
fn greek_text(text: &str, angle_alias: bool, mut folded: impl FnMut(usize, &'static str, char)) -> Cow<'_, str> {
    let polar = text.split_once('=').is_some_and(|(lhs, _)| lhs.trim().eq_ignore_ascii_case("r"));
    let mut result = String::new();
    let mut start = 0;
    for (pos, (offset, first)) in text.char_indices().enumerate() {
        let (name, symbol) = match first {
            'f' if polar || angle_alias => ("fi", 'φ'),
            't' => ("theta", 'θ'),
            'p' => ("pi", 'π'),
            'l' => ("lambda", 'λ'),
            'i' => ("inf", '∞'),
            _ => continue,
        };
        let Some(rest) = text[offset..].strip_prefix(name) else { continue };
        if text[..offset].chars().next_back().is_some_and(|c| c.is_alphabetic() || c == '_') || rest.chars().next().is_some_and(name_suffix) {
            continue;
        }
        folded(pos, name, symbol);
        result.push_str(&text[start..offset]);
        result.push(symbol);
        start = offset + name.len();
    }
    if start == 0 {
        return Cow::Borrowed(text);
    }
    result.push_str(&text[start..]);
    Cow::Owned(result)
}

#[derive(Default)]
pub struct GreekInput {
    // A just-completed token can still turn into a longer name on the next key.
    pending: Option<(usize, &'static str, char)>,
}

pub type PolarInput = GreekInput;

impl GreekInput {
    pub fn edited(&mut self, field: &mut TextBox) {
        self.edit_math(field, false)
    }
    pub fn edit_math(&mut self, field: &mut TextBox, angle_alias: bool) {
        if let Some((pos, name, symbol)) = self.pending.take() {
            let mut chars = field.text.char_indices().skip(pos);
            if let Some((byte, c)) = chars.next() {
                let extra = name.len() - 1;
                if c == symbol && chars.next().is_some_and(|(_, c)| name_suffix(c)) && field.len() + extra <= 2000 {
                    field.text.replace_range(byte..byte + symbol.len_utf8(), name);
                    field.caret += extra * usize::from(field.caret > pos);
                    field.anchor += extra * usize::from(field.anchor > pos);
                }
            }
        }
        let (caret, anchor) = (field.caret, field.anchor);
        let text = greek_text(&field.text, angle_alias, |pos, name, symbol| {
            let removed = |at: usize| at.saturating_sub(pos + 1).min(name.len() - 1);
            field.caret -= removed(caret);
            field.anchor -= removed(anchor);
            if caret == pos + name.len() && caret == anchor {
                self.pending = Some((field.caret - 1, name, symbol));
            }
        });
        if let Cow::Owned(new) = text {
            field.text = new
        }
    }
}

enum Curve {
    Explicit(Formula, bool),
    Implicit(Formula),
    Pair(Formula, Formula),
    Polar(Formula),
    Samples(std::sync::Arc<[Point]>),
}
struct Restriction {
    difference: Formula,
    inclusive: bool,
}
impl Restriction {
    fn accepts(&self, variables: &[f64; 27]) -> bool {
        let v = self.difference.eval(variables);
        v < 0. || (self.inclusive && v == 0.)
    }
}

pub struct Plot {
    curve: Curve,
    restrictions: Vec<Restriction>,
    pub params: u32,
}
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct View {
    pub center: Point,
    pub span: f64,
    pub size: Point,
}

impl View {
    pub fn to_screen(&self, (x, y): Point) -> Point {
        let scale = self.size.0 / self.span;
        (self.size.0 / 2. + (x - self.center.0) * scale, self.size.1 / 2. - (y - self.center.1) * scale)
    }
    pub fn world(&self, (x, y): Point) -> Point {
        let scale = self.span / self.size.0;
        (self.center.0 + (x - self.size.0 / 2.) * scale, self.center.1 - (y - self.size.1 / 2.) * scale)
    }
}

impl Plot {
    pub fn parse(text: &str) -> Option<Self> {
        let text = greek_text(text, false, |_, _, _| {});
        let mut parts = text.split('{');
        let mut plot = Self::curve(parts.next()?)?;
        for part in parts {
            let rule = part.trim().strip_suffix('}')?.replace('≤', "<=").replace('≥', ">=");
            let mut sides = rule.split(['<', '>']);
            let mut left = sides.next()?;
            let ops = rule.chars().filter(|c| matches!(c, '<' | '>'));
            let before = plot.restrictions.len();
            for (op, right) in ops.zip(sides) {
                if plot.restrictions.len() >= 8 {
                    return None;
                }
                let inclusive = right.starts_with('=');
                let right = right.strip_prefix('=').unwrap_or(right);
                let (a, b) = if op == '<' { (left, right) } else { (right, left) };
                let difference = Formula::parse(&format!("({a})-({b})"), false, None)?;
                let mut free = difference.variables & !(1 << X | 1 << Y);
                if plot.uses_range() {
                    free &= !(1 << T | 1 << THETA);
                }
                if free & (1 << THETA) != 0 {
                    return None;
                }
                plot.params |= free;
                plot.restrictions.push(Restriction { difference, inclusive });
                left = right;
            }
            if before == plot.restrictions.len() {
                return None;
            }
        }
        Some(plot)
    }

    fn curve(text: &str) -> Option<Self> {
        let text = text.trim().to_ascii_lowercase();
        let s = text.trim();
        let parse = |s: &str| Formula::parse(s, false, None);
        let pair = |a: &str, b: &str| {
            let (a, b) = (parse(a)?, parse(b)?);
            let params = (a.variables | b.variables) & !(1 << T);
            if params & (1 << THETA | 1 << X | 1 << Y) != 0 {
                return None;
            }
            Some(Self { curve: Curve::Pair(a, b), restrictions: vec![], params })
        };
        if let Some((x, y)) = s.split_once(';') {
            let component = |s: &str, axis: &str| match s.split_once('=') {
                Some((lhs, rhs)) if lhs.trim() == axis || lhs.trim() == format!("{axis}(t)") => Some(rhs.trim().to_owned()),
                None => Some(s.trim().to_owned()),
                _ => None,
            };
            return pair(&component(x, "x")?, &component(y, "y")?);
        }
        if let Some(inner) = s.strip_prefix('(').and_then(|s| s.strip_suffix(')')) {
            let mut depth = 0;
            for (i, c) in inner.char_indices() {
                match c {
                    '(' => depth += 1,
                    ')' => depth -= 1,
                    ',' if depth == 0 => return pair(&inner[..i], &inner[i + 1..]),
                    _ => {}
                }
            }
        }
        let (lhs, rhs) = s.split_once('=').unwrap_or(("y", s));
        let f = parse(rhs)?;
        let (curve, params) = match lhs.trim() {
            "r" => {
                if f.variables & (1 << X | 1 << Y) != 0 {
                    return None;
                }
                let params = f.variables & !(1 << THETA | 1 << T);
                (Curve::Polar(f), params)
            }
            "y" | "f(x)" if f.variables & (1 << Y) == 0 => (Curve::Explicit(f, false), 0),
            "x" if f.variables & (1 << X) == 0 => (Curve::Explicit(f, true), 0),
            _ => {
                let f = parse(&format!("({lhs})-({rhs})"))?;
                (Curve::Implicit(f), 0)
            }
        };
        let params = match &curve {
            Curve::Explicit(f, _) | Curve::Implicit(f) => f.variables & !(1 << X | 1 << Y),
            _ => params,
        };
        if params & (1 << THETA) != 0 {
            return None;
        }
        Some(Self { curve, restrictions: vec![], params })
    }
    pub fn sampled(data: std::sync::Arc<[Point]>) -> Self {
        Self { curve: Curve::Samples(data), restrictions: vec![], params: 0 }
    }
    // Clip a parametric solution to the connected denominator branch
    // through its initial point. Scan outwards even after zooming the
    // parameter range past an earlier sign change.
    pub fn branch(denominator: &str, origin: f64, range: Point, mut vars: [f64; 27]) -> Option<Point> {
        let f = Formula::parse(denominator, false, None)?;
        vars[T] = origin;
        let z = f.eval(&vars);
        if !z.is_finite() || z == 0. {
            return None;
        }
        let mut edge = |end: f64| {
            let mut last = origin;
            for k in 1..=4096 {
                vars[T] = origin + (end - origin) * (k as f64 / 4096.);
                let value = f.eval(&vars);
                if !value.is_finite() || value == 0. || value.signum() != z.signum() {
                    break;
                }
                last = vars[T];
            }
            last
        };
        let lo = range.0.max(edge(range.0.min(origin)));
        let hi = range.1.min(edge(range.1.max(origin)));
        (lo < hi).then_some((lo, hi))
    }
    pub fn uses_range(&self) -> bool {
        matches!(self.curve, Curve::Pair(..) | Curve::Polar(_))
    }
    pub fn kind(&self) -> &'static str {
        match self.curve {
            Curve::Samples(_) => "Numerical trajectory",
            Curve::Pair(..) => "Parametric",
            Curve::Polar(_) => "Polar",
            Curve::Explicit(..) => "Explicit",
            Curve::Implicit(_) => "Implicit",
        }
    }
    pub fn segments(&self, view: View, mut vars: [f64; 27], range: Point) -> Vec<Segment> {
        let (w, h) = view.size;
        if w <= 0. || h <= 0. || view.span <= 0. {
            return vec![];
        }
        if let Curve::Samples(data) = &self.curve {
            return data.windows(2).filter_map(|p| clip([view.to_screen(p[0]), view.to_screen(p[1])], w, h)).collect();
        }
        if let Curve::Implicit(f) = &self.curve {
            return contours(view, |p| {
                vars[X] = p.0;
                vars[Y] = p.1;
                if self.restrictions.iter().all(|r| r.accepts(&vars)) {
                    f.eval(&vars)
                } else {
                    f64::NAN
                }
            });
        }
        let mut sample = |u: f64| {
            let p = match &self.curve {
                Curve::Explicit(f, false) => {
                    vars[X] = view.world((w * u, 0.)).0;
                    (vars[X], f.eval(&vars))
                }
                Curve::Explicit(f, true) => {
                    vars[Y] = view.world((0., h * u)).1;
                    (f.eval(&vars), vars[Y])
                }
                curve => {
                    let t = range.0 + (range.1 - range.0) * u;
                    vars[T] = t;
                    vars[THETA] = t;
                    match curve {
                        Curve::Polar(f) => {
                            let r = f.eval(&vars);
                            (r * t.cos(), r * t.sin())
                        }
                        Curve::Pair(x, y) => (x.eval(&vars), y.eval(&vars)),
                        _ => unreachable!(),
                    }
                }
            };
            if !self.restrictions.is_empty() {
                vars[X] = p.0;
                vars[Y] = p.1;
                if !self.restrictions.iter().all(|r| r.accepts(&vars)) {
                    return (f64::NAN, f64::NAN);
                }
            }
            view.to_screen(p)
        };
        let count = (w * if self.uses_range() { 4. } else { 2. }).clamp(512., 4096.) as usize;
        let mut out = Vec::new();
        let mut a = sample(0.);
        for i in 1..=count {
            let b = sample(i as f64 / count as f64);
            // Reject poles and jumps. A steep straight line still passes the midpoint test.
            if (a.0 - b.0).abs().max((a.1 - b.1).abs()) > 6. {
                let m = sample((i as f64 - 0.5) / count as f64);
                if !((m.0 - (a.0 + b.0) * 0.5).abs() < 2. && (m.1 - (a.1 + b.1) * 0.5).abs() < 2.) {
                    a = b;
                    continue;
                }
            }
            if let Some(line) = clip([a, b], w, h) {
                out.push(line)
            }
            a = b;
        }
        out
    }
}

fn clip([a, b]: Segment, w: f64, h: f64) -> Option<Segment> {
    let (dx, dy) = (b.0 - a.0, b.1 - a.1);
    if !dx.is_finite() || !dy.is_finite() || dx.abs().max(dy.abs()) > 1e10 {
        return None;
    }
    let (mut lo, mut hi) = (0.0_f64, 1.0_f64);
    for (p, q) in [(-dx, a.0), (dx, w - a.0), (-dy, a.1), (dy, h - a.1)] {
        if p < 0. {
            lo = lo.max(q / p)
        } else if p > 0. {
            hi = hi.min(q / p)
        } else if q < 0. {
            return None;
        }
    }
    // Preserve shared vertices exactly so the stroke pattern continues across samples.
    (lo <= hi).then_some([if lo == 0. { a } else { (a.0 + lo * dx, a.1 + lo * dy) }, if hi == 1. { b } else { (a.0 + hi * dx, a.1 + hi * dy) }])
}

// Marching squares with a center sample to disambiguate saddle cells.
pub fn contours(view: View, mut eval: impl FnMut(Point) -> f64) -> Vec<Segment> {
    let (w, h) = view.size;
    let (nx, ny) = ((w / 3.).ceil().clamp(2., 300.) as usize, (h / 3.).ceil().clamp(2., 220.) as usize);
    let at = |i: usize, j: usize| (w * i as f64 / nx as f64, h * j as f64 / ny as f64);
    let mut previous = vec![0.; nx + 1];
    let mut row = previous.clone();
    let mut lines = Vec::new();
    for j in 0..=ny {
        for (i, v) in row.iter_mut().enumerate() {
            *v = eval(view.world(at(i, j)))
        }
        if j > 0 {
            for i in 1..=nx {
                let p = [at(i - 1, j - 1), at(i, j - 1), at(i, j), at(i - 1, j)];
                let v = [previous[i - 1], previous[i], row[i], row[i - 1]];
                if !v.iter().all(|n| n.is_finite()) {
                    continue;
                }
                let mut cuts = [(0., 0.); 4];
                let mut n = 0;
                for k in 0..4 {
                    let l = (k + 1) % 4;
                    if (v[k] < 0.) == (v[l] < 0.) {
                        continue;
                    }
                    let u = v[k] / (v[k] - v[l]);
                    let q = (p[k].0 + u * (p[l].0 - p[k].0), p[k].1 + u * (p[l].1 - p[k].1));
                    if eval(view.world(q)).abs() <= v[k].abs().max(v[l].abs()) {
                        cuts[n] = q;
                        n += 1;
                    }
                }
                if n == 4 {
                    let mid = ((p[0].0 + p[2].0) * 0.5, (p[0].1 + p[2].1) * 0.5);
                    if (eval(view.world(mid)) < 0.) != (v[0] < 0.) {
                        cuts.rotate_left(1)
                    }
                    lines.push([cuts[2], cuts[3]]);
                }
                if n == 2 || n == 4 {
                    lines.push([cuts[0], cuts[1]])
                }
            }
        }
        std::mem::swap(&mut previous, &mut row);
    }
    join_contours(lines)
}

// Marching squares emits edges in scan order. Follow each contour instead,
// otherwise every cell starts a new dash. Never add an edge between paths.
fn join_contours(lines: Vec<Segment>) -> Vec<Segment> {
    use std::collections::HashMap;
    let key = |(x, y): Point| ((x * 1e7).round() as i64, (y * 1e7).round() as i64);
    let mut edges = HashMap::<_, Vec<(usize, usize)>>::new();
    for (i, line) in lines.iter().enumerate() {
        for (end, &p) in line.iter().enumerate() {
            edges.entry(key(p)).or_default().push((i, end));
        }
    }
    let mut used = vec![false; lines.len()];
    let mut paths = Vec::with_capacity(lines.len());
    // Start at open ends before walking closed loops.
    for open in [true, false] {
        for (i, line) in lines.iter().enumerate() {
            if used[i] {
                continue;
            }
            let mut p = if !open || edges[&key(line[0])].len() == 1 {
                line[0]
            } else if edges[&key(line[1])].len() == 1 {
                line[1]
            } else {
                continue;
            };
            while let Some(&(j, end)) = edges[&key(p)].iter().find(|(j, _)| !used[*j]) {
                used[j] = true;
                let next = lines[j][1 - end];
                paths.push([p, next]);
                p = next;
            }
        }
    }
    paths
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::f64::consts::TAU;
    const V: View = View { size: (400., 300.), span: 12., center: (0., 0.) };
    #[test]
    fn polar_fi_typing_paste_and_deletion() {
        use crate::edit::Move;
        let mut input = GreekInput::default();
        let mut text = TextBox::new("r=3*cos(4)");
        text.go(Move::Left, false);
        for c in ["f", "i"] {
            text.insert(c);
            input.edited(&mut text);
        }
        assert_eq!(text.text, "r=3*cos(4φ)");
        assert_eq!((text.caret, text.anchor), (10, 10));
        text.delete(Move::Left);
        input.edited(&mut text);
        assert_eq!(text.text, "r=3*cos(4)");
        assert_eq!(text.caret, 9);
        text.insert("fi+π+fi");
        input.edited(&mut text);
        assert_eq!(text.text, "r=3*cos(4φ+π+φ)");
        assert_eq!((text.caret, text.anchor), (14, 14));
        text.select_all();
        text.insert("r = sin(fi) + cos(4fi)");
        input.edited(&mut text);
        assert_eq!(text.text, "r = sin(φ) + cos(4φ)");
        assert_eq!(text.caret, text.len());
        text.set("r=fi+fi");
        text.anchor = 2;
        input.edited(&mut text);
        assert_eq!(text.selected(), "φ+φ");
        text.place(2, false);
        text.delete(Move::Right);
        input.edited(&mut text);
        assert_eq!(text.text, "r=+φ");
        assert_eq!(text.caret, 2);
    }
    #[test]
    fn greek_aliases_preserve_positions() {
        use crate::edit::Move;
        let mut input = GreekInput::default();
        let mut field = TextBox::new("r=cos()+φ");
        field.place(6, false);
        for c in "4theta+pi".chars() {
            field.insert(&c.to_string());
            input.edited(&mut field);
        }
        assert_eq!(field.text, "r=cos(4θ+π)+φ");
        assert_eq!((field.caret, field.anchor), (10, 10));
        field.delete(Move::Left);
        field.delete(Move::Left);
        field.delete(Move::Left);
        input.edited(&mut field);
        assert_eq!(field.text, "r=cos(4)+φ");
        assert_eq!(field.caret, 7);
        field.set("r=theta+2pi+fi+pi²");
        field.anchor = 2;
        input.edited(&mut field);
        assert_eq!(field.selected(), "θ+2π+φ+π²");
        assert_eq!(field.caret, field.len());
        field.set("theta+pi");
        field.caret = 4;
        input.edited(&mut field);
        assert_eq!((field.caret, field.anchor), (1, 3));
        assert_eq!(field.selected(), "+π");
    }

    #[test]
    fn greek_aliases_respect_names() {
        for source in ["r=filter+profit+fi2+fi_name+afi+_fi", "y=fi", "x(t)=fi; y(t)=t", "r=thetas+theta2+a_theta+pilot+spin+pi_2"] {
            let mut field = TextBox::new(source);
            GreekInput::default().edited(&mut field);
            assert_eq!(field.text, source);
            let mut input = GreekInput::default();
            let mut typed = TextBox::default();
            for c in source.chars() {
                typed.insert(&c.to_string());
                input.edited(&mut typed);
            }
            assert_eq!(typed.text, source);
            assert_eq!(typed.caret, typed.len());
        }
    }
    #[test]
    fn polar_aliases_are_identical() {
        let sample = |s: &str| {
            let p = Plot::parse(s).unwrap();
            assert_eq!(p.params, 0);
            let lines = p.segments(V, [0.; 27], (0., TAU));
            assert!(!lines.is_empty());
            lines
        };
        let expected = sample("r=3*cos(4θ)");
        for angle in ["fi", "φ", "theta"] {
            assert_eq!(sample(&format!("r=3*cos(4{angle})")), expected);
        }
        assert_eq!(Plot::parse("r=a*cos(4fi)").unwrap().params, 1);
    }
    #[test]
    fn curve_paths_are_continuous_at_different_scales() {
        for span in [10., 16., 30.] {
            let view = View { span, ..V };
            for s in ["y=sin(x)", "r=3*cos(4φ)", "(3*cos(t),2*sin(t))", "x²+y²=4"] {
                let segments = Plot::parse(s).unwrap().segments(view, [0.; 27], (0., TAU));
                assert!(segments.len() > 50);
                let breaks = segments.windows(2).filter(|pair| pair[0][1] != pair[1][0]).count();
                assert_eq!(breaks, 0, "{s} at {span}");
            }
            let segments = Plot::parse("1/x").unwrap().segments(view, [0.; 27], (0., TAU));
            assert!(segments.iter().all(|[a, b]| (a.0 - view.size.0 / 2.) * (b.0 - view.size.0 / 2.) > 0.));
            assert_eq!(segments.windows(2).filter(|pair| pair[0][1] != pair[1][0]).count(), 1);
        }
    }

    #[test]
    fn circles() {
        for s in ["x^2+y^2=a^2", "(a*cos(t),a*sin(t))", "x=a*cos(t);y=a*sin(t)", "x(t) = a cos(t); y(t) = a sin(t)", "r=a"] {
            let curve = Plot::parse(s).unwrap();
            assert_eq!(curve.params, 1);
            let seg = curve.segments(V, [2.; 27], (0., TAU));
            assert!(seg.len() > 100, "{s}");
            for p in seg.into_iter().flatten() {
                let (x, y) = V.world(p);
                assert!((x.hypot(y) - 2.).abs() < 0.005)
            }
        }
    }
    #[test]
    fn limits_and_shared_parameters() {
        for s in ["y=x² {-a ≤ x <= a} {y<3}", "x²+y²=4 {x>-a} {x<a}", "(cos(t),sin(t)) {0<=t<pi}", "r=1 {θ<=π}"] {
            let plot = Plot::parse(s).unwrap();
            let lines = plot.segments(V, [1.; 27], (0., TAU));
            assert!(!lines.is_empty(), "{s}");
            for q in lines.into_iter().flatten() {
                let (x, y) = V.world(q);
                assert!(x.abs() <= 1.00001, "{s}");
                if plot.uses_range() {
                    assert!(y >= -0.00001, "{s}")
                }
            }
        }
        for bad in ["x{bad}", "x{a<}", "x{0<x", "x{}", "x{a==x}"] {
            assert!(Plot::parse(bad).is_none())
        }
    }
    #[test]
    fn shifted_view_and_parameter_interval() {
        let view = View { center: (3., -4.), ..V };
        let (x, y) = view.world(view.to_screen((2., -3.)));
        assert!((x - 2.).abs() < 1e-10 && (y + 3.).abs() < 1e-10);
        let curve = Plot::parse("(t,a*t)").unwrap();
        let lines = curve.segments(view, [-2.; 27], (1., 3.));
        assert!(!lines.is_empty());
        for q in lines.into_iter().flatten() {
            let (x, y) = view.world(q);
            assert!((1. - 1e-9..=3. + 1e-9).contains(&x) && (y + 2. * x).abs() < 1e-9);
        }
    }
    #[test]
    fn explicit_and_poles() {
        for s in ["y=1/x", "1/(x-0.031)", "x=1/y"] {
            for [a, b] in Plot::parse(s).unwrap().segments(V, [0.; 27], (0., TAU)) {
                assert!((a.0 - b.0).abs() < 150. && (a.1 - b.1).abs() < 150.);
            }
        }
        assert_eq!(Plot::parse("y=a sin(bx)+c").unwrap().params, 7);
        assert_eq!(Plot::parse("r=a*cos(3θ)").unwrap().params, 1);
        assert!(Plot::parse("y=sin(").is_none());
        assert!(Plot::parse("r=x").is_none());
        assert!(Plot::parse("(t,y)").is_none());
    }
}
