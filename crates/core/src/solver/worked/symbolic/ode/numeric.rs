//! Bounded real IVP integration and two-point shooting. A converged
//! boundary residual alone does not establish accuracy on the interval.
use super::*;
use engine::Line;
mod adaptive;
pub use adaptive::Continuation;
pub mod phase;
type Vector = Vec<f64>;
type Path = Vec<Vector>;

fn finite(x: f64) -> Option<f64> {
    (x.is_finite() && x.abs() < 1e100).then_some(x)
}
fn number(q: &Q) -> Option<f64> {
    finite(q.to_f64()?)
}
#[derive(Debug, Clone)]
enum Expr {
    Constant(f64),
    Time,
    State(usize),
    Unary(&'static str, Box<Self>),
    Binary(char, Box<Self>, Box<Self>),
}
impl Expr {
    fn build(t: &Term, p: &Problem, jets: &[Jet]) -> Option<Self> {
        Some(match t {
            Num(c) => Self::Constant(number(c)?),
            Symbol(v) if v == &p.x => Self::Time,
            Symbol(v) => match v.as_str() {
                "e" => Self::Constant(std::f64::consts::E),
                "π" => Self::Constant(std::f64::consts::PI),
                "tau" => Self::Constant(std::f64::consts::TAU),
                _ => Self::State(jets.iter().position(|k| &p.names[k] == v)?),
            },
            Fun(f, u) => Self::Unary(f, Box::new(Self::build(u, p, jets)?)),
            Bin(op, u, v) => Self::Binary(*op, Box::new(Self::build(u, p, jets)?), Box::new(Self::build(v, p, jets)?)),
        })
    }
    fn eval(&self, t: f64, y: &[f64]) -> Option<f64> {
        finite(match self {
            Self::Constant(v) => *v,
            Self::Time => t,
            Self::State(i) => y[*i],
            Self::Unary(f, u) => {
                let a = u.eval(t, y)?;
                match *f {
                    "-" => -a,
                    "sin" => a.sin(),
                    "cos" => a.cos(),
                    "tan" if a.cos().abs() > 1e-12 => a.tan(),
                    "exp" => a.exp(),
                    "ln" => a.ln(),
                    "sqrt" => a.sqrt(),
                    "abs" => a.abs(),
                    "atan" => a.atan(),
                    "asin" => a.asin(),
                    "acos" => a.acos(),
                    "sinh" => a.sinh(),
                    "cosh" => a.cosh(),
                    "tanh" => a.tanh(),
                    _ => return None,
                }
            }
            Self::Binary(op, u, v) => {
                let a = u.eval(t, y)?;
                let b = v.eval(t, y)?;
                match op {
                    '+' => a + b,
                    '-' => a - b,
                    '*' => a * b,
                    '/' if b != 0. => a / b,
                    '^' if a != 0. || b > 0. => a.powf(b),
                    _ => return None,
                }
            }
        })
    }
}

// Separate a constant multiple of one highest derivative. Never evaluate
// an implicit or nonlinear occurrence as a known state component.
pub(super) fn isolate(t: &Term, names: &[&String]) -> Option<(Option<usize>, Q, Term)> {
    match t {
        Symbol(v) if names.contains(&v) => Some((names.iter().position(|k| *k == v), q(1), Num(q(0)))),
        Fun("-", a) => {
            let (i, c, z) = isolate(a, names)?;
            Some((i, -c, fun("-", z)))
        }
        Bin(op, a, b) => {
            let (i, c, u) = isolate(a, names)?;
            let (j, d, v) = isolate(b, names)?;
            if i.is_some() && j.is_some() && i != j {
                return None;
            }
            let lead = match op {
                _ if i.is_none() && j.is_none() => q(0),
                '+' => c + d,
                '-' => c - d,
                '*' if j.is_none() => c * v.constant()?,
                '*' if i.is_none() => d * u.constant()?,
                '/' if j.is_none() => {
                    let z = v.constant()?;
                    if z.is_zero() {
                        return None;
                    }
                    c / z
                }
                _ => return None,
            };
            Some((i.or(j), lead, bin(*op, u, v)))
        }
        _ => Some((None, q(0), t.clone())),
    }
}
#[derive(Debug, Clone)]
struct Flow {
    field: Vec<Expr>,
    a: f64,
    b: f64,
    init: Vector,
    free: Vec<usize>,
    right: Vec<(usize, f64)>,
    method: String,
}
fn shifted(y: &[f64], k: &[f64], h: f64) -> Vector {
    y.iter().zip(k).map(|(v, s)| v + h * s).collect()
}
fn norm(x: &[f64]) -> f64 {
    x.iter().map(|z| z.abs()).fold(0., f64::max)
}
fn gauss(mut m: Path, mut rhs: Vector) -> Option<Vector> {
    for j in 0..rhs.len() {
        let k = (j..rhs.len()).max_by(|&a, &b| m[a][j].abs().total_cmp(&m[b][j].abs()))?;
        m.swap(j, k);
        rhs.swap(j, k);
        let pivot = m[j][j];
        if pivot.abs() < 1e-12 * norm(&m[j]).max(1.) {
            return None;
        }
        for z in &mut m[j] {
            *z /= pivot
        }
        rhs[j] /= pivot;
        for i in 0..rhs.len() {
            if i == j {
                continue;
            }
            let c = m[i][j];
            for l in j..rhs.len() {
                m[i][l] -= c * m[j][l]
            }
            rhs[i] = finite(rhs[i] - c * rhs[j])?;
        }
    }
    Some(rhs)
}
impl Flow {
    fn step(&self, t: f64, y: &[f64], h: f64) -> Option<Vector> {
        let f = |t, y: &[f64]| self.field.iter().map(|v| v.eval(t, y)).collect::<Option<Vector>>();
        let k = f(t, y)?;
        if self.method == "heun" {
            let l = f(t + h, &shifted(y, &k, h))?;
            return Some(shifted(&shifted(y, &k, h / 2.), &l, h / 2.));
        }
        let l = f(t + h / 2., &shifted(y, &k, h / 2.))?;
        if self.method == "midpoint" {
            return Some(shifted(y, &l, h));
        }
        let m = f(t + h / 2., &shifted(y, &l, h / 2.))?;
        let r = f(t + h, &shifted(y, &m, h))?;
        (0..y.len()).map(|i| finite(y[i] + h * (k[i] + 2. * l[i] + 2. * m[i] + r[i]) / 6.)).collect()
    }
    fn integrate(&self, n: usize, s: &[f64]) -> Option<Path> {
        if self.free.len() != s.len() {
            return None;
        }
        let mut y = self.init.clone();
        for (&i, &z) in self.free.iter().zip(s) {
            y[i] = z
        }
        let h = (self.b - self.a) / n as f64;
        if h == 0. || self.a + h == self.a || self.b - h == self.b {
            return None;
        }
        let mut path = vec![y.clone()];
        for i in 0..n {
            if stopped() {
                return None;
            }
            y = self.step(self.a + i as f64 * h, &y, h)?;
            if y.iter().any(|v| finite(*v).is_none()) {
                return None;
            }
            path.push(y.clone());
        }
        for f in &self.field {
            f.eval(self.b, &y)?;
        }
        Some(path)
    }
    fn residual(&self, n: usize, s: &[f64]) -> Option<Vector> {
        let path = self.integrate(n, s)?;
        self.right.iter().map(|(i, b)| finite(path[n][*i] - b)).collect()
    }
    fn shoot(&self, n: usize, method: &str, mut s: Vector) -> Option<(Vector, usize)> {
        if self.free.is_empty() {
            return Some((vec![], 0));
        }
        if method != "newton" {
            let [mut a, mut b] = s.as_slice() else { return None };
            let mut u = self.residual(n, &[a])?[0];
            let mut v = self.residual(n, &[b])?[0];
            for iter in 0..60 {
                if u.abs() < 1e-9 {
                    return Some((vec![a], iter));
                }
                if v.abs() < 1e-9 {
                    return Some((vec![b], iter));
                }
                let c = if method == "bisect" {
                    if u.signum() == v.signum() {
                        return None;
                    }
                    (a + b) / 2.
                } else {
                    finite(b - v * (b - a) / (v - u))?
                };
                let w = self.residual(n, &[c])?[0];
                if method == "bisect" && u.signum() != w.signum() {
                    b = c;
                    v = w
                } else {
                    if method == "bisect" {
                        a = c;
                        u = w
                    } else {
                        a = b;
                        u = v;
                        b = c;
                        v = w
                    }
                }
            }
            return None;
        }
        for iter in 0..16 {
            let r = self.residual(n, &s)?;
            if norm(&r) < 1e-9 {
                return Some((s, iter));
            }
            let mut jac = vec![vec![0.; s.len()]; s.len()];
            for j in 0..s.len() {
                let h = 1e-6 * (1. + s[j].abs());
                let mut z = s.clone();
                z[j] += h;
                let shifted = self.residual(n, &z)?;
                for i in 0..s.len() {
                    jac[i][j] = (shifted[i] - r[i]) / h
                }
            }
            let delta = gauss(jac, r.clone())?;
            s = (0..10).find_map(|k| {
                let trial = shifted(&s, &delta, -0.5_f64.powi(k));
                (norm(&self.residual(n, &trial)?) < norm(&r)).then_some(trial)
            })?;
        }
        None
    }
}

fn fmt(x: f64) -> String {
    if x == 0. {
        "0".into()
    } else if !(1e-5..1e7).contains(&x.abs()) {
        format!("{x:.6e}")
    } else {
        format!("{x:.8}").trim_end_matches('0').trim_end_matches('.').into()
    }
}
fn vector(v: &[f64]) -> String {
    v.iter().map(|&z| fmt(z)).collect::<Vec<_>>().join(", ")
}
pub(super) fn solve(p: &Problem, lines: &mut Vec<Line>) -> Option<Solution> {
    let jets = p.order.iter().flat_map(|(&v, &k)| (0..k).map(move |j| (v, j))).collect::<Vec<_>>();
    let top = p.order.iter().map(|(&v, &k)| (v, k)).collect::<Vec<_>>();
    let names = top.iter().map(|k| &p.names[k]).collect::<Vec<_>>();
    let mut rhs = BTreeMap::new();
    for row in &p.rows {
        let (i, c, r) = isolate(row, &names)?;
        if c.is_zero() {
            return None;
        }
        let expr = Expr::Binary('/', Box::new(Expr::build(&r, p, &jets)?), Box::new(Expr::Constant(number(&(-c))?)));
        if rhs.insert(top[i?], expr).is_some() {
            return None;
        }
    }
    let mut field = vec![];
    let mut init = vec![0.; jets.len()];
    let mut free = vec![];
    let mut right = vec![];
    for (i, &key) in jets.iter().enumerate() {
        let next = (key.0, key.1 + 1);
        field.push(if let Some(e) = rhs.remove(&next) { e } else { Expr::State(jets.iter().position(|k| *k == next)?) });
        if let Some(v) = p.initial.get(&key) {
            init[i] = number(v)?
        } else {
            free.push(i)
        }
        if let Some(v) = p.boundary.get(&key) {
            right.push((i, number(v)?))
        }
    }
    if free.len() != right.len() {
        return None;
    }
    let a = number(&p.origin)?;
    let b = number(&p.end.clone().unwrap_or_else(|| &p.origin + q(1)))?;
    let flow = Flow { field, a, b, init, free, right, method: p.method.clone() };
    lines.push(("Choose a state vector", format!("{}: {} → {}, Y=({}), Y′=F({},Y)", p.x, fmt(a), fmt(b), jets.iter().copied().map(label).collect::<Vec<_>>().join(", "), p.x)));
    let mut guess = if p.guesses.is_empty() {
        if p.shoot == "newton" {
            vec![0.; flow.free.len()]
        } else {
            vec![-1., 1.]
        }
    } else {
        p.guesses.iter().map(number).collect::<Option<Vector>>()?
    };
    if !flow.free.is_empty() {
        lines.push((
            "Impose the boundary values",
            format!(
                "s=({}), R(s)=({})",
                flow.free.iter().map(|&i| format!("{}({})", label(jets[i]), p.origin)).collect::<Vec<_>>().join(", "),
                p.boundary.iter().map(|(jet, c)| format!("{}({})-({c})", label(*jet), fmt(b))).collect::<Vec<_>>().join(", ")
            ),
        ));
        let update = match p.shoot.as_str() {
            "bisect" => "c=(a+b)/2, R(a)·R(b)≤0",
            "secant" => "c=b-R(b)·(b-a)/(R(b)-R(a))",
            _ => "J·Δ=-R, s←s+α·Δ, 0<α≤1",
        };
        lines.push((
            match p.shoot.as_str() {
                "bisect" => "Shooting by bisection",
                "secant" => "Shooting by secants",
                _ => "Shooting by damped Newton",
            },
            format!("({}), {update}", vector(&guess)),
        ));
    }
    let base = lines.len();
    if p.method == "dp54" {
        return adaptive::solve(&flow, &jets, lines);
    }
    if matches!(p.method.as_str(), "rk4" | "auto") {
        lines.push(("Classical Runge–Kutta integration", "k₁=F(t,Y), k₂=F(t+h/2,Y+h·k₁/2)".into()));
        lines.push(("Classical Runge–Kutta integration", "k₃=F(t+h/2,Y+h·k₂/2), k₄=F(t+h,Y+h·k₃)".into()));
    }
    lines.push(match p.method.as_str() {
        "heun" => ("Heun integration", "k=F(t,Y), Y₊=Y+h·(k+F(t+h,Y+h·k))/2".into()),
        "midpoint" => ("Explicit midpoint integration", "k=F(t,Y), Y₊=Y+h·F(t+h/2,Y+h·k/2)".into()),
        _ => ("Classical Runge–Kutta integration", "Y₊=Y+h·(k₁+2·k₂+2·k₃+k₄)/6".into()),
    });
    let mut previous: Option<Path> = None;
    let mut stable = false;
    let mut iterations = 0;
    const MAX_LEVEL: u32 = 12;
    for level in 4..=MAX_LEVEL {
        let n = 1usize << level;
        if stopped() {
            return None;
        }
        // A coarse explicit step can overflow even on a bounded solution.
        // Discard the whole attempt, including any provisional shooting seed.
        // Only consecutive successful grids can establish convergence.
        let attempt = flow.shoot(n, &p.shoot, guess.clone()).and_then(|(s, it)| {
            let path = flow.integrate(n, &s)?;
            Some((s, it, path))
        });
        let Some((s, it, path)) = attempt else {
            if stopped() {
                return None;
            }
            if level == MAX_LEVEL {
                break;
            }
            previous = None;
            stable = false;
            lines.push(("Retry on a finer grid", format!("N={n} → {}, h={} → {}", 2 * n, fmt((b - a) / n as f64), fmt((b - a) / (2 * n) as f64))));
            continue;
        };
        iterations += it;
        if p.shoot == "newton" {
            guess = s.clone()
        }
        if let Some(coarse) = previous {
            let mut delta = 0_f64;
            for (u, v) in coarse.iter().flatten().zip(path.iter().step_by(2).flatten()) {
                delta = delta.max((u - v).abs() / (1. + v.abs()));
            }
            if stable && delta <= 1e-6 {
                // A non-dyadic step catches forcing that aliases all
                // successive halvings. Compare at the five output nodes.
                let extra = n + 4;
                // This grid is not nested. Never skip an undefined node
                // here by moving to a different set of sample times.
                let other = flow.integrate(extra, &s)?;
                let cross = (0..=4).flat_map(|i| path[i * n / 4].iter().zip(&other[i * extra / 4])).map(|(u, v)| (u - v).abs() / (1. + v.abs())).fold(0., f64::max);
                if cross > 1e-6 {
                    previous = Some(path);
                    stable = false;
                    continue;
                }
                if !flow.free.is_empty() {
                    let r = norm(&flow.residual(n, &s)?);
                    if r >= 1e-9 {
                        return None;
                    }
                    lines.push(("Verify the boundary residual", format!("s≈({}), k={iterations}, max|R|≈{}<10^(-9)", vector(&s), fmt(r))));
                }
                lines.push(("Compare successive grids at shared nodes", format!("N={}, {}, {n}, max |ΔY|/(1+|Y|)≈{}≤10^(-6)", n / 4, n / 2, fmt(delta))));
                lines.push(("Check a second step size", format!("N={extra}, max |ΔY|/(1+|Y|)≈{}≤10^(-6)", fmt(cross))));
                for k in 0..=4 {
                    let t = a + (b - a) * k as f64 / 4.;
                    lines.push(("Sample the numerical trajectory", format!("Y({})≈({})", fmt(t), vector(&path[n * k / 4]))));
                }
                let path_last = path[n].clone();
                return Some(Solution {
                    answer: jets.iter().enumerate().map(|(i, &jet)| format!("{}({})≈{}", label(jet), fmt(b), fmt(path[n][i]))).collect::<Vec<_>>().join(", "),
                    track: Some(OdeTrack::Samples(path, flow.free.is_empty().then(|| Continuation::new(&flow, &path_last, (b - a) / n as f64)))),
                });
            }
            stable = delta <= 1e-6;
        }
        previous = Some(path)
    }
    if p.method == "auto" && flow.free.is_empty() && !stopped() {
        lines.truncate(base);
        return adaptive::solve(&flow, &jets, lines);
    }
    None
}
