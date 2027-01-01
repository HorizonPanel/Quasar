//! Worked solutions from the same bounded expression grammar as the graph editor.
//! Convergence decisions are structural. Samples are used only for labelled root estimates.
use crate::math::{scalar, Formula, Op};
pub mod worked;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Task {
    #[default]
    Equation,
    Expression,
    Integral,
    Series,
    Limit,
}

impl Task {
    pub fn variable(self) -> &'static str {
        if self == Self::Series {
            "n"
        } else {
            "x"
        }
    }
    pub fn example(self) -> (&'static str, &'static str, &'static str, &'static str) {
        match self {
            Self::Equation => ("x² - 5x + a = 0", "a=6", "-10", "10"),
            Self::Expression => ("sqrt(a² + b²) + sin(π/2)", "a=3; b=4", "", ""),
            Self::Integral => ("1/x^p", "p=2", "1", "∞"),
            Self::Series => ("(-1)^(n+1)/n^p", "p=1", "1", "∞"),
            Self::Limit => ("sin(x)/x", "", "0", ""),
        }
    }
}

#[derive(Default, Debug)]
pub struct Solution {
    pub steps: Vec<(&'static str, String)>,
    pub answer: &'static str,
    pub value: String,
}
impl Solution {
    fn step(&mut self, label: &'static str, s: impl Into<String>) {
        self.steps.push((label, s.into()));
    }
    fn finish(&mut self, label: &'static str, s: impl Into<String>) {
        self.answer = label;
        self.value = s.into();
    }
}
type Check<T> = Result<T, &'static str>;
const INVALID: &str = "Invalid expression";
const UNKNOWN: &str = "Convergence not established";
const BOUNDS: &str = "Invalid range";
const DOMAIN: &str = "Outside the real domain";
const PARAM: &str = "Check parameter values";
const APPROX: &str = "Approximate roots";
fn num(v: f64) -> String {
    if v == 0. {
        return "0".into();
    }
    if v.abs() < 1e-8 || v.abs() > 1e12 {
        return format!("{v:.9e}");
    }
    let s = format!("{v:.10}");
    let s = s.trim_end_matches('0').trim_end_matches('.');
    if s.parse::<f64>().is_ok_and(|n| n.fract() == 0. && n != v) {
        v.to_string()
    } else {
        s.into()
    }
}
fn letter(i: usize) -> char {
    if i == 4 {
        return 'λ';
    }
    (b'a' + i as u8) as char
}
fn index(s: &str) -> Check<usize> {
    if matches!(s.trim(), "λ" | "lambda") {
        return Ok(4);
    }
    let s = s.trim().as_bytes();
    if s.len() == 1 && s[0].is_ascii_lowercase() && s[0] != b'e' {
        Ok((s[0] - b'a') as usize)
    } else {
        Err(PARAM)
    }
}
fn bound(s: &str) -> Check<f64> {
    match s.trim() {
        "∞" | "inf" | "+inf" | "+∞" => Ok(f64::INFINITY),
        "-∞" | "-inf" => Ok(f64::NEG_INFINITY),
        s => scalar(s, false, None).ok_or(BOUNDS),
    }
}

enum Expr {
    Num(f64),
    Var,
    Unary(&'static str, Box<Expr>),
    Binary(char, Box<Expr>, Box<Expr>),
}
use Expr::*;
impl Expr {
    fn build(f: &Formula, values: &[Option<f64>; 27], out: &mut Solution) -> Check<Self> {
        let mut stack = Vec::new();
        for op in &f.code {
            let (expr, calculation) = match *op {
                Op::Number(v) => (Num(v), None),
                Op::Variable(i) => (values[i].map_or(Var, Num), None),
                Op::Unary(fun, name) => {
                    let a = stack.pop().ok_or(INVALID)?;
                    match a {
                        Num(v) => {
                            let input = match name {
                                "!" | "%" => format!("({}){name}", num(v)),
                                _ => format!("{name}({})", num(v)),
                            };
                            (Num(fun(v)), Some(input))
                        }
                        _ => (Unary(name, Box::new(a)), None),
                    }
                }
                Op::Binary(fun, op) => {
                    let b = stack.pop().ok_or(INVALID)?;
                    let a = stack.pop().ok_or(INVALID)?;
                    match (a, b) {
                        (Num(x), Num(y)) => (Num(fun(x, y)), Some(format!("({}) {op} ({})", num(x), num(y)))),
                        (_, Num(0.)) if op == '/' => return Err(DOMAIN),
                        (x, y) => (Binary(op, Box::new(x), Box::new(y)), None),
                    }
                }
            };
            if let Num(v) = expr {
                if !v.is_finite() {
                    return Err(DOMAIN);
                }
                if let Some(input) = calculation {
                    out.step("Evaluate the operation", format!("{input} ≈ {}", num(v)));
                }
            }
            stack.push(expr);
        }
        stack.pop().ok_or(INVALID)
    }
    fn poly(&self) -> Option<Vec<f64>> {
        let p = match self {
            Num(c) => vec![*c],
            Var => vec![0., 1.],
            Unary("-" | "%", x) => scale(x.poly()?, if matches!(self, Unary("-", _)) { -1. } else { 0.01 }),
            Binary(op, a, b) => {
                let (x, y) = (a.poly()?, b.poly()?);
                match op {
                    '+' | '-' => {
                        let mut p = x;
                        p.resize(p.len().max(y.len()), 0.);
                        for (i, c) in y.iter().enumerate() {
                            p[i] += if *op == '+' { *c } else { -c }
                        }
                        p
                    }
                    '*' => mul(&x, &y)?,
                    '/' if y.len() == 1 && y[0] != 0. => scale(x, 1. / y[0]),
                    '^' if y.len() == 1 && y[0].fract() == 0. && (0.0..=32.).contains(&y[0]) => {
                        let mut p = vec![1.];
                        for _ in 0..y[0] as usize {
                            p = mul(&p, &x)?
                        }
                        p
                    }
                    _ => return None,
                }
            }
            _ => return None,
        };
        let mut p = p;
        while p.len() > 1 && p.last() == Some(&0.) {
            p.pop();
        }
        p.iter().all(|v| v.is_finite()).then_some(p)
    }
}
fn scale(mut p: Vec<f64>, s: f64) -> Vec<f64> {
    for c in &mut p {
        *c *= s;
    }
    p
}
fn mul(x: &[f64], y: &[f64]) -> Option<Vec<f64>> {
    if x.len() + y.len() > 34 {
        return None;
    }
    let mut p = vec![0.; x.len() + y.len() - 1];
    for (i, a) in x.iter().enumerate() {
        for (j, b) in y.iter().enumerate() {
            p[i + j] += a * b;
        }
    }
    Some(p)
}
fn polynomial(p: &[f64], x: char) -> String {
    let mut s = String::new();
    for (i, &c) in p.iter().enumerate().rev() {
        if c == 0. {
            continue;
        }
        if c < 0. {
            s.push_str(" − ")
        } else if !s.is_empty() {
            s.push_str(" + ")
        }
        if i == 0 || c.abs() != 1. {
            s.push_str(&num(c.abs()))
        }
        if i > 0 {
            s.push(x)
        }
        if i > 1 {
            s.push_str(&format!("^{i}"))
        }
    }
    if s.is_empty() {
        "0".into()
    } else {
        s.trim().into()
    }
}

pub fn solve(task: Task, source: &str, params: &str, variable: &str, from: &str, to: &str) -> Solution {
    if task == Task::Limit {
        let report = worked::run(task, [source, params, variable, from, to], Default::default(), Default::default());
        return Solution { answer: report.answer, value: report.value, steps: report.steps.iter().map(|s| (s.rule, s.formula().plain())).collect() };
    }
    let mut out = Solution::default();
    if let Err(message) = work(&mut out, task, source, params, variable, from, to) {
        out.finish(message, "");
    }
    out
}
fn work(out: &mut Solution, task: Task, source: &str, params: &str, variable: &str, from: &str, to: &str) -> Check<()> {
    let mut id = index(variable)?;
    let mut values = [None; 27];
    let mut assignments = vec![];
    for pair in params.split(';').map(str::trim).filter(|s| !s.is_empty()) {
        let (key, value) = pair.split_once('=').ok_or(PARAM)?;
        let i = index(key)?;
        if values[i].is_some() || (task != Task::Expression && i == id) {
            return Err(PARAM);
        }
        let v = scalar(value, false, None).ok_or(PARAM)?;
        values[i] = Some(v);
        assignments.push(format!("{} ≈ {}", letter(i), num(v)));
    }
    if !assignments.is_empty() {
        out.step("Substitute parameters", assignments.join(", "))
    }
    let source = source.trim();
    let text = if task == Task::Equation {
        let (a, b) = source.split_once('=').unwrap_or((source, "0"));
        let difference = format!("({a})-({b})");
        out.step("Move all terms to the left", format!("{difference} = 0"));
        difference
    } else {
        source.into()
    };
    let f = Formula::parse(&text, false, None).ok_or(INVALID)?;
    let free: Vec<_> = (0..27).filter(|i| f.variables & (1 << i) != 0 && values[*i].is_none()).collect();
    if task == Task::Expression && free.len() == 1 {
        id = free[0]
    }
    if matches!(task, Task::Integral | Task::Series) && free.len() == 2 && free.contains(&id) {
        let p = *free.iter().find(|&&i| i != id).ok_or(PARAM)?;
        if p < 26 && symbolic_test(out, task, source, letter(id), letter(p), bound(from)?, bound(to)?)? {
            return Ok(());
        }
    }
    if matches!(task, Task::Equation | Task::Expression) && free.iter().any(|&i| i != id) && !free.contains(&26) {
        if let Some(p) = symbolic_poly(&f, &values) {
            return symbolic_answer(out, p, task, letter(id));
        }
    }
    if id >= 26 || free.iter().any(|&i| i != id) {
        out.step("Assign values to the free parameters", free.iter().filter(|&&i| i != id).map(|&i| letter(i).to_string()).collect::<Vec<_>>().join(", "));
        return Err(PARAM);
    }
    let tree = Expr::build(&f, &values, out)?;
    let x = letter(id);
    match task {
        Task::Expression => {
            if let Num(v) = tree {
                out.finish("Result", num(v))
            } else if let Some(p) = tree.poly() {
                out.step("Expand and collect like terms", polynomial(&p, x));
                out.finish("Result", polynomial(&p, x))
            } else {
                return Err(PARAM);
            }
        }
        Task::Equation => {
            let mut vars = values.map(|v| v.unwrap_or_default());
            equation(out, &tree, x, from, to, |v| {
                vars[id] = v;
                f.eval(&vars)
            })?;
        }
        Task::Limit => return Err(INVALID),
        Task::Integral | Task::Series => {
            let (lo, hi) = (bound(from)?, bound(to)?);
            if lo >= hi || task == Task::Series && (!lo.is_finite() || lo.fract() != 0. || lo < 0. || hi != f64::INFINITY) {
                return Err(BOUNDS);
            }
            convergence(out, task, &tree, x, lo, hi)?;
        }
    }
    Ok(())
}

fn equation(out: &mut Solution, expr: &Expr, x: char, from: &str, to: &str, mut eval: impl FnMut(f64) -> f64) -> Check<()> {
    let mut exact = true;
    let mut roots = vec![];
    if let Some(p) = expr.poly() {
        out.step("Expand and collect like terms", format!("{} = 0", polynomial(&p, x)));
        match p.as_slice() {
            [c] => {
                out.finish(if *c == 0. { "All real numbers" } else { "No real roots" }, format!("{} = 0", num(*c)));
                return Ok(());
            }
            [b, a] => {
                let v = -b / a;
                out.step("Isolate the variable", format!("{}·{x} = {}", num(*a), num(-b)));
                out.step("Divide by the coefficient", format!("{x} = {} / ({}) ≈ {}", num(-b), num(*a), num(v)));
                roots.push(v);
            }
            [c, b, a] => {
                let d = b * b - 4. * a * c;
                if !d.is_finite() {
                    return Err(DOMAIN);
                }
                out.step("Compute the discriminant", format!("D = b² − 4ac = ({})² − 4·({})·({}) ≈ {}", num(*b), num(*a), num(*c), num(d)));
                if d < 0. {
                    out.finish("No real roots", "D < 0");
                    return Ok(());
                }
                out.step("Use the quadratic formula", format!("{x} = ({} ± √{}) / (2·({}))", num(-b), num(d), num(*a)));
                if d == 0. {
                    roots.push(-b / (2. * a))
                } else {
                    let q = -0.5 * (b + d.sqrt().copysign(*b));
                    roots.extend([q / a, c / q]);
                }
            }
            _ => exact = false,
        }
    } else {
        exact = false
    }
    if !exact {
        let (lo, hi) = (bound(from)?, bound(to)?);
        if lo >= hi || !(hi - lo).is_finite() {
            return Err(BOUNDS);
        }
        if let Some(p) = expr.poly() {
            let critical = derivative(&p);
            out.step("Find stationary points", format!("f′({x}) = {} = 0", polynomial(&critical, x)));
            let candidates = polynomial_roots(&critical, lo, hi);
            let mut points = vec![lo];
            points.extend(candidates);
            points.push(hi);
            out.step("Split into monotone intervals", points.iter().map(|&v| num(v)).collect::<Vec<_>>().join(" ; "));
            roots = bracketed(&p, &points);
            out.step("Check stationary points and bisect sign changes", format!("{} ∈ [{}, {}]", x, num(lo), num(hi)));
        } else {
            let mut report = worked::Report::default();
            let f = std::cell::RefCell::new(&mut eval);
            worked::search::scan(&mut report, lo, hi, |v| f.borrow_mut()(v), &mut |v| (f.borrow_mut()(v), 0.));
            roots = report.interval;
            for step in report.steps {
                out.step(step.rule, step.after.plain());
            }
        }
        out.step("Numerical search may miss roots", "|f(x)| ≤ 10⁻⁸");
        if roots.is_empty() {
            return Err("No root located in this interval");
        }
    }
    roots.sort_by(f64::total_cmp);
    let mut answers = vec![];
    for v in roots {
        let error = eval(v).abs();
        if !v.is_finite() || !error.is_finite() || error > 1e-8 {
            return Err("Unable to verify the result");
        }
        if answers.len() < 8 {
            out.step("Check by substitution", format!("{x} ≈ {}   ·   |L − R| ≈ {}", num(v), num(error)))
        }
        answers.push(num(v));
    }
    out.finish(if exact { "Real roots" } else { APPROX }, format!("{x} ≈ {}", answers.join(", ")));
    Ok(())
}

fn derivative(p: &[f64]) -> Vec<f64> {
    p.iter().enumerate().skip(1).map(|(i, c)| *c * i as f64).collect()
}
fn polynomial_roots(p: &[f64], lo: f64, hi: f64) -> Vec<f64> {
    if p.len() <= 1 {
        return vec![];
    }
    if p.len() == 2 {
        let r = -p[0] / p[1];
        return if r > lo && r < hi { vec![r] } else { vec![] };
    }
    let mut points = vec![lo];
    points.extend(polynomial_roots(&derivative(p), lo, hi));
    points.push(hi);
    bracketed(p, &points).into_iter().filter(|v| *v > lo && *v < hi).collect()
}
fn bracketed(p: &[f64], points: &[f64]) -> Vec<f64> {
    let value = |x: f64| p.iter().rev().fold(0., |y, c| y * x + c);
    let at = |x: f64| {
        let v = value(x);
        let norm = p.iter().rev().fold(0., |y, c| y * x.abs() + c.abs());
        if v.is_finite() && norm.is_finite() && v.abs() <= norm * 4. * p.len() as f64 * f64::EPSILON {
            0.
        } else {
            v
        }
    };
    let mut roots = Vec::new();
    for (i, &x) in points.iter().enumerate() {
        let a = at(x);
        if a == 0. {
            roots.push(x);
            continue;
        }
        let Some(&next) = points.get(i + 1) else { break };
        let b = at(next);
        if !a.is_finite() || !b.is_finite() || b == 0. || a.is_sign_negative() == b.is_sign_negative() {
            continue;
        }
        let (mut l, mut r) = (x, next);
        for _ in 0..80 {
            let m = l + (r - l) / 2.;
            let v = value(m);
            if v == 0. {
                l = m;
                r = m;
                break;
            }
            if v.is_sign_negative() == a.is_sign_negative() {
                l = m
            } else {
                r = m
            }
        }
        roots.push(l + (r - l) / 2.);
    }
    roots
}

// A product c · x^p · ln(x)^l · exp(kx) · (x!)^f, optionally alternating.
// Match only forms whose domain and sign can be justified on the requested tail.
#[derive(Clone, Copy, Default)]
struct Product {
    p: f64,
    l: f64,
    k: f64,
    f: f64,
    alternating: bool,
}
impl Product {
    fn combine(self, b: Self, d: f64) -> Self {
        Self { p: self.p + d * b.p, l: self.l + d * b.l, k: self.k + d * b.k, f: self.f + d * b.f, alternating: self.alternating ^ b.alternating }
    }
}
impl Expr {
    fn product(&self, series: bool, lo: f64) -> Option<Product> {
        let one = Product::default();
        let sub = |x: &Expr| x.product(series, lo);
        let form = match self {
            Num(c) if *c != 0. => one,
            Var => Product { p: 1., ..one },
            Unary("-" | "%" | "abs", a) => {
                let mut p = sub(a)?;
                if matches!(self, Unary("abs", _)) {
                    p.alternating = false
                }
                p
            }
            Unary("ln" | "log", a) if matches!(**a, Var) && lo > 1. => Product { l: 1., ..one },
            Unary("!", a) if series && matches!(**a, Var) => Product { f: 1., ..one },
            Unary("exp", a) => {
                let p = a.poly()?;
                if p.len() != 2 {
                    return None;
                }
                Product { k: p[1], ..one }
            }
            Unary("sqrt", a) if matches!(**a, Var) => Product { p: 0.5, ..one },
            Binary('*', a, b) => sub(a)?.combine(sub(b)?, 1.),
            Binary('/', a, b) => sub(a)?.combine(sub(b)?, -1.),
            Binary('^', a, b) => match (&**a, &**b) {
                (Var, Num(p)) => Product { p: *p, ..one },
                (Unary("ln" | "log", z), Num(l)) if matches!(**z, Var) && lo > 1. => Product { l: *l, ..one },
                (Unary("!", z), Num(f)) if series && matches!(**z, Var) => Product { f: *f, ..one },
                (Num(base), _) if *base != 0. => {
                    let p = b.poly()?;
                    if p.len() != 2 {
                        return None;
                    }
                    if *base < 0. && (!series || p.iter().any(|v| v.fract() != 0.)) {
                        return None;
                    }
                    Product { k: base.abs().ln() * p[1], alternating: *base < 0. && p[1] % 2. != 0., ..one }
                }
                _ => return None,
            },
            _ => return None,
        };
        [form.p, form.k, form.f, form.l].iter().all(|v| v.is_finite()).then_some(form)
    }
}
fn convergence(out: &mut Solution, task: Task, e: &Expr, x: char, lo: f64, hi: f64) -> Check<()> {
    let series = task == Task::Series;
    let yes = "Absolutely convergent";
    let no = "Divergent";
    let conditional = "Conditionally convergent";
    let infinity = hi == f64::INFINITY;
    if series {
        out.step("Inspect the endpoints", format!("{x} = {}, {}, …", num(lo), num(lo + 1.)));
        if let Binary('^', a, b) = e {
            if matches!((&**a, &**b), (Num(-1.), Var)) {
                out.step("Compare even and odd terms", "a₂ₖ = 1,   a₂ₖ₊₁ = −1");
                out.step("Convergence requires terms to tend to zero", "|aₙ| = 1");
                out.finish(no, "aₙ ↛ 0");
                return Ok(());
            }
        }
    } else {
        out.step("Inspect the endpoints", format!("∫  ·  {x} ∈ [{}, {}{}", num(lo), num(hi), if infinity { ")" } else { "]" }));
    }
    if let Some(p) = e.poly() {
        if p == [0.] {
            out.finish(yes, "0");
            return Ok(());
        }
        if series || infinity || !lo.is_finite() {
            out.step("Inspect the leading term", format!("{}·{x}^{}", num(*p.last().unwrap()), p.len() - 1));
            out.finish(no, if series { "aₙ ↛ 0" } else { "|F| → ∞" });
        } else {
            let mut anti = vec![0.];
            anti.extend(p.iter().enumerate().map(|(i, c)| c / (i + 1) as f64));
            let eval = |v: f64| anti.iter().rev().fold(0., |a, c| a * v + c);
            let area = eval(hi) - eval(lo);
            if !area.is_finite() {
                return Err(DOMAIN);
            }
            out.step("Find an antiderivative", format!("F({x}) = {}", polynomial(&anti, x)));
            out.finish(yes, format!("F({}) − F({}) ≈ {}", num(hi), num(lo), num(area)));
        }
        return Ok(());
    }
    if let Binary('/', a, b) = e {
        if !series && matches!((&**a,&**b),(Unary("sin",v),Var) if matches!(**v,Var)) && lo >= 0. {
            out.step("Remove the singularity at zero", "lim sin(x)/x = 1");
            if infinity {
                out.step("Apply Dirichlet's test", "|∫ sin(x) dx| ≤ 2,   1/x ↓ 0");
                out.step("Absolute integral diverges", "∫[kπ,(k+1)π] |sin(x)|/x dx ≥ 2/((k+1)π)");
                out.finish(conditional, if lo == 0. { "π/2" } else { "" });
            } else {
                out.finish(yes, "")
            }
            return Ok(());
        }
        if let (Some(p), Some(q)) = (a.poly(), b.poly()) {
            if !series && p.len() == 1 && p[0] != 0. && q.len() == 3 {
                let d = q[1] * q[1] - 4. * q[0] * q[2];
                if d >= 0. && d.is_finite() {
                    for root in [(-q[1] + d.sqrt()) / (2. * q[2]), (-q[1] - d.sqrt()) / (2. * q[2])] {
                        if root.is_finite() && lo <= root && root <= hi {
                            out.step("Find the pole", format!("{} = 0 ⇒ {x} ≈ {}", polynomial(&q, x), num(root)));
                            out.step("Test integrability near zero", if d == 0. { "∫₀¹ du/u² → ∞" } else { "∫₀¹ du/u → ∞" });
                            out.finish(no, "");
                            return Ok(());
                        }
                    }
                }
            }
            if !series && p.len() == 1 && q.len() == 3 && q[0] > 0. && q[1] == 0. && q[2] > 0. {
                let (s, k) = (p[0] / (q[0] * q[2]).sqrt(), (q[2] / q[0]).sqrt());
                let area = s * ((hi * k).atan() - (lo * k).atan());
                if !area.is_finite() {
                    return Err(DOMAIN);
                }
                out.step("Find an antiderivative", format!("F({x}) ≈ {} · atan({}·{x})", num(s), num(k)));
                out.finish(yes, format!("F(b) − F(a) ≈ {}", num(area)));
                return Ok(());
            }
            if lo >= 0. && q[0] != 0. && q.iter().all(|c| *c == 0. || c.signum() == q[0].signum()) {
                out.step("Exclude poles on the interval", format!("|{}| ≥ {}", polynomial(&q, x), num(q[0].abs())));
                if p == [0.] || !infinity {
                    out.finish(yes, "");
                    return Ok(());
                }
                let d = p.len() as i32 - q.len() as i32;
                out.step("Compare the leading powers", format!("{} − {} = {d}", p.len() - 1, q.len() - 1));
                out.finish(if d < -1 { yes } else { no }, format!("{x}^{d}  ·  {d} {} −1", if d < -1 { "<" } else { "≥" }));
                return Ok(());
            }
        }
    }
    if !series {
        if let Binary('/', a, b) = e {
            if let (Some(p), Some(q)) = (a.poly(), b.poly()) {
                if let [b, a] = q.as_slice() {
                    let root = -b / a;
                    if root.is_finite() && lo <= root && root <= hi && p.len() == 1 && p[0] != 0. {
                        out.step("Find the pole", format!("{x} = {} ∈ [{}, {}]", num(root), num(lo), num(hi)));
                        out.step("Test integrability near zero", "∫₀¹ du/u → ∞");
                        out.finish(no, "");
                        return Ok(());
                    }
                }
            }
        }
    }
    if let Unary(name, arg) = e {
        if !series && lo.is_finite() && hi.is_finite() && matches!(*name, "sin" | "cos" | "exp" | "abs" | "sinh" | "cosh" | "atan") && arg.poly().is_some() {
            out.step("Continuous on a closed interval", format!("[{}, {}]", num(lo), num(hi)));
            out.finish(yes, "");
            return Ok(());
        }
    }
    if lo < 0. {
        return Err(UNKNOWN);
    }
    if series && lo == 0. && !matches!(e,Binary('^',a,b) if matches!(**a,Num(v) if v!=0.) && matches!(**b,Var)) {
        return Err(UNKNOWN);
    }
    let m = e.product(series, lo).ok_or(UNKNOWN)?;
    let Product { p, l, k, f, alternating } = m;
    if !series && lo == 0. {
        out.step("Test integrability near zero", format!("∫₀¹ {x}^p d{x}  ·  p = {}  ·  p > −1 ?", num(p)));
        if p <= -1. {
            out.finish(no, "p ≤ −1");
            return Ok(());
        }
    }
    if !infinity {
        out.finish(yes, "");
        return Ok(());
    }
    if series && (f != 0. || k != 0.) {
        out.step("Apply the ratio test", format!("|a(n+1)/a(n)| ∼ exp({}) · (n+1)^{}", num(k), num(f)));
        let decay = if f != 0. { f < 0. } else { k < 0. };
        out.finish(if decay { yes } else { no }, if decay { "L < 1" } else { "L > 1" });
        return Ok(());
    }
    if !series && k != 0. {
        out.step("Compare exponential growth", format!("exp({}·{x}) · {x}^{}", num(k), num(p)));
        out.finish(if k < 0. { yes } else { no }, if k < 0. { "k < 0" } else { "k > 0" });
        return Ok(());
    }
    out.step("Apply the power test at infinity", format!("|f({x})| = C · {x}^({}) · ln({x})^({})", num(p), num(l)));
    let converges = p < -1. || p == -1. && l < -1.;
    if p == -1. && l != 0. {
        out.step("Use the logarithmic integral test", format!("u = ln({x})  →  ∫ u^({}) du", num(l)));
    }
    let (base, comparison) = if p == -1. && l != 0. { (format!("ln({x})"), l) } else { (x.to_string(), p) };
    let reason = format!("{base}^({0})  ·  {0} {1} −1", num(comparison), if converges { "<" } else { "≥" });
    if alternating && !converges && (p < 0. || p == 0. && l < 0.) {
        out.step("The absolute series diverges", reason);
        out.step("Use the alternating series test", "|aₙ| ↓ 0");
        out.finish(conditional, "");
    } else {
        out.finish(if converges { yes } else { no }, reason)
    }
    Ok(())
}

fn symbolic_test(out: &mut Solution, task: Task, source: &str, x: char, p: char, lo: f64, hi: f64) -> Check<bool> {
    if lo >= hi || task == Task::Series && (lo.fract() != 0. || hi != f64::INFINITY) {
        return Err(BOUNDS);
    }
    let s: String = source.chars().filter(|c| !c.is_whitespace()).collect();
    if lo < 0. || task == Task::Series && lo < 1. {
        return Ok(false);
    }
    let tail = hi == f64::INFINITY;
    if s == format!("1/{x}^{p}") || s == format!("{x}^(-{p})") || s == format!("1/({x}^{p})") {
        if tail {
            out.step("Apply the power test at infinity", format!("−{p} < −1  ⇔  {p} > 1"))
        }
        if lo == 0. {
            out.step("Test integrability near zero", format!("−{p} > −1  ⇔  {p} < 1"))
        }
        if lo == 0. && tail {
            out.finish("Divergent", format!("∀ {p} ∈ ℝ"))
        } else if !tail && lo > 0. {
            out.finish("Absolutely convergent", format!("∀ {p} ∈ ℝ"))
        } else {
            out.finish("Convergence condition", format!("{p} {} 1", if tail { ">" } else { "<" }))
        }
        return Ok(true);
    }
    if task == Task::Series && (s == format!("(-1)^{x}/{x}^{p}") || s == format!("(-1)^({x}+1)/{x}^{p}")) {
        out.step("Use the alternating series test", format!("1/{x}^{p} ↓ 0  ⇔  {p} > 0"));
        out.step("Absolutely convergent", format!("{p} > 1"));
        out.step("Conditionally convergent", format!("0 < {p} ≤ 1"));
        out.step("Divergent", format!("{p} ≤ 0"));
        out.finish("Convergence condition", format!("{p} > 0"));
        return Ok(true);
    }
    if task == Task::Series && s == format!("{p}^{x}") {
        out.step("Geometric series", format!("q = {p},   |q| < 1"));
        out.finish("Convergence condition", format!("−1 < {p} < 1"));
        return Ok(true);
    }
    Ok(false)
}

// A monomial key is the sorted list of its variables, including repetitions.
// Bound the intermediate expansions as well as the size of the input.
type Poly = std::collections::BTreeMap<String, f64>;
fn times(a: &Poly, b: &Poly) -> Option<Poly> {
    let mut p = Poly::new();
    if a.len() * b.len() > 512 {
        return None;
    }
    for (x, r) in a {
        for (y, s) in b {
            if x.len() + y.len() > 24 {
                return None;
            }
            let mut key = [x.as_bytes(), y.as_bytes()].concat();
            key.sort_unstable();
            *p.entry(String::from_utf8(key).ok()?).or_default() += r * s;
        }
    }
    Some(p)
}
fn symbolic_poly(f: &Formula, values: &[Option<f64>; 27]) -> Option<Poly> {
    let mut stack: Vec<Poly> = vec![];
    let constant = |v| Poly::from([(String::new(), v)]);
    for op in &f.code {
        let mut p = match *op {
            Op::Number(v) => constant(v),
            Op::Variable(i) => values[i].map_or_else(|| Poly::from([(letter(i).to_string(), 1.)]), constant),
            Op::Unary(fun, name) => {
                let mut a = stack.pop()?;
                if !matches!(name, "-" | "%") && a.keys().any(|s| !s.is_empty()) {
                    return None;
                }
                if a.is_empty() {
                    a = constant(0.)
                }
                for c in a.values_mut() {
                    *c = fun(*c)
                }
                a
            }
            Op::Binary(_, op) => {
                let b = stack.pop()?;
                let mut a = stack.pop()?;
                match op {
                    '+' | '-' => {
                        for (k, v) in b {
                            *a.entry(k).or_default() += if op == '+' { v } else { -v };
                        }
                        a
                    }
                    '*' => times(&a, &b)?,
                    '/' if b.len() == 1 => {
                        let v = *b.get("")?;
                        if v == 0. {
                            return None;
                        }
                        for c in a.values_mut() {
                            *c /= v
                        }
                        a
                    }
                    '^' if b.keys().all(|s| s.is_empty()) => {
                        let n = b.get("").copied().unwrap_or_default();
                        if !(0.0..=24.).contains(&n) || n.fract() != 0. {
                            return None;
                        }
                        let mut result = constant(1.);
                        for _ in 0..n as usize {
                            result = times(&result, &a)?
                        }
                        result
                    }
                    _ => return None,
                }
            }
        };
        p.retain(|_, v| *v != 0.);
        if p.len() > 48 || p.values().any(|v| !v.is_finite()) {
            return None;
        }
        stack.push(p);
    }
    stack.pop()
}
fn pretty(p: &Poly) -> String {
    let mut s = String::new();
    for (key, v) in p.iter().rev() {
        if *v < 0. {
            s.push_str(" − ")
        } else if !s.is_empty() {
            s.push_str(" + ")
        }
        if v.abs() != 1. || key.is_empty() {
            s.push_str(&num(v.abs()))
        }
        let mut chars = key.chars().peekable();
        while let Some(c) = chars.next() {
            s.push(c);
            let mut n = 1;
            while chars.peek() == Some(&c) {
                chars.next();
                n += 1;
            }
            if n > 1 {
                s.push_str(&format!("^{n}"))
            }
        }
    }
    if s.is_empty() {
        "0".into()
    } else {
        s.trim().into()
    }
}
fn symbolic_answer(out: &mut Solution, p: Poly, task: Task, x: char) -> Check<()> {
    out.step("Expand and collect like terms", pretty(&p));
    if task == Task::Expression {
        out.finish("Result", pretty(&p));
        return Ok(());
    }
    let mut by_degree = [Poly::new(), Poly::new(), Poly::new()];
    for (key, v) in p {
        let degree = key.matches(x).count();
        by_degree.get_mut(degree).ok_or(PARAM)?.insert(key.replace(x, ""), v);
    }
    let [c, b, a] = by_degree.map(|q| pretty(&q));
    let linear = |b: &str, c: &str| format!("{b} ≠ 0  ⇒  {x} = −({c}) / ({b})");
    let constant = |c: &str| format!("({c}) = 0 ⇒ {x} ∈ ℝ;   ({c}) ≠ 0 ⇒ ∅");
    if a != "0" {
        out.step("Compute the discriminant", format!("D = ({b})² − 4·({a})·({c})"));
        out.step("Use the quadratic formula", format!("({a}) ≠ 0, D ≥ 0 ⇒ {x} = (−({b}) ± √D) / (2·({a}))"));
        out.step("No real roots", format!("({a}) ≠ 0, D < 0"));
        if by_constant(&a) {
            out.finish("Real roots", format!("D ≥ 0: {x} = (−({b}) ± √D) / (2·({a}))"));
            return Ok(());
        }
        out.step("Zero leading coefficient", format!("{a} = 0"));
    }
    if b != "0" {
        out.step("Isolate the variable", format!("({b})·{x} = −({c})"));
        out.step("Divide by the coefficient", linear(&b, &c));
        if !by_constant(&b) {
            out.step("Zero leading coefficient", format!("({b}) = 0 ⇒ {}", constant(&c)))
        }
    } else {
        out.step("Check the constant term", constant(&c))
    }
    out.finish("Parameter cases", "");
    Ok(())
}
fn by_constant(s: &str) -> bool {
    s.replace('−', "-").replace(' ', "").parse::<f64>().is_ok()
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn critical_points_and_poles() {
        let s = solve(Task::Equation, "(x-1)^2*(x+3)=0", "", "x", "-5", "5");
        assert_eq!(s.value, "x ≈ -3, 1", "{s:?}");
        assert_eq!(solve(Task::Integral, "1/(x-1)^2", "", "x", "0", "2").answer, "Divergent");
        assert_eq!(solve(Task::Integral, "sin(x)", "", "x", "0", "π").answer, "Absolutely convergent");
        assert_eq!(solve(Task::Series, "0.5^n", "", "n", "0", "∞").answer, "Absolutely convergent");
    }
    #[test]
    fn symbolic_cases() {
        assert_eq!(solve(Task::Series, "1/n^p", "", "n", "1", "∞").value, "p > 1");
        assert_eq!(solve(Task::Integral, "1/x^p", "", "x", "0", "1").value, "p < 1");
        assert_eq!(solve(Task::Integral, "1/x^p", "", "x", "0", "∞").answer, "Divergent");
        assert_eq!(solve(Task::Series, "(-1)^n/n^p", "", "n", "1", "∞").value, "p > 0");
        let s = solve(Task::Equation, "a*x+b=c", "", "x", "-5", "5");
        assert_eq!(s.answer, "Parameter cases");
        assert!(s.steps.iter().any(|(_, v)| v.contains("a ≠ 0")));
        assert_eq!(solve(Task::Expression, "(a+b)^2-2ab", "", "x", "", "").value, "b^2 + a^2");
    }
    #[test]
    fn equations_and_expressions() {
        for (text, args, want) in [("x²-5x+a=0", "a=6", "x ≈ 2, 3"), ("2(x-1)=6", "", "x ≈ 4"), ("x²=0", "", "x ≈ 0"), ("x^3-x=0", "", "x ≈ -1, 0, 1")] {
            let s = solve(Task::Equation, text, args, "x", "-10", "10");
            assert_eq!(s.value, want, "{s:?}");
        }
        let calc = |s, p| solve(Task::Expression, s, p, "x", "", "");
        assert_eq!(calc("sqrt(a²+b²)+sin(π/2)", "a=3; b=4").value, "6");
        assert_eq!(calc("(a+1)^2", "").value, "a^2 + 2a + 1");
        assert_eq!(calc("sqrt(-1)", "").answer, DOMAIN);
        assert_eq!(calc("a+b", "a=3;a=2").answer, PARAM);
        assert_eq!(solve(Task::Equation, "x^2+1=0", "", "x", "-1", "1").answer, "No real roots");
    }
    #[test]
    fn series_tests() {
        for start in ["0", "1"] {
            let s = solve(Task::Series, "(-1)^n", "", "n", start, "∞");
            assert_eq!(s.answer, "Divergent");
            assert_eq!(s.value, "aₙ ↛ 0");
            assert!(s.steps.iter().any(|(_, v)| v == "|aₙ| = 1"));
        }
        let geometric = solve(Task::Series, "(1/2)^n", "", "n", "0", "∞");
        assert_eq!(geometric.answer, "Absolutely convergent");
        assert!(!geometric.steps.iter().any(|(label, _)| *label == "Test integrability near zero"));
        for (text, answer) in [
            ("1/n", "Divergent"),
            ("(-1)^(n+1)/n", "Conditionally convergent"),
            ("1/n²", "Absolutely convergent"),
            ("n^2/2^n", "Absolutely convergent"),
            ("(-2)^n", "Divergent"),
            ("2^n/n!", "Absolutely convergent"),
            ("1/(n^2+1)", "Absolutely convergent"),
            ("sin(n)", UNKNOWN),
        ] {
            let s = solve(Task::Series, text, "", "n", "1", "∞");
            assert_eq!(s.answer, answer, "{text} {s:?}");
        }
        assert_eq!(solve(Task::Series, "1/(n*ln(n)^2)", "", "n", "2", "∞").answer, "Absolutely convergent");
    }
    #[test]
    fn integral_tests() {
        for (s, lo, hi, want) in [
            ("1/x", "0", "1", "Divergent"),
            ("1/sqrt(x)", "0", "1", "Absolutely convergent"),
            ("1/x²", "1", "∞", "Absolutely convergent"),
            ("1/x²", "0", "∞", "Divergent"),
            ("exp(-x)", "0", "∞", "Absolutely convergent"),
            ("sin(x)/x", "0", "∞", "Conditionally convergent"),
            ("1/(x-1)", "0", "2", "Divergent"),
        ] {
            let result = solve(Task::Integral, s, "", "x", lo, hi);
            assert_eq!(result.answer, want, "{s} {result:?}");
        }
        assert_eq!(solve(Task::Integral, "x^2", "", "x", "0", "3").value, "F(3) − F(0) ≈ 9");
    }
}
