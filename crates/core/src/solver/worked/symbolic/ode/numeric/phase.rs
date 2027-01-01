//! Autonomous planar systems. All coordinates here are in solver order.
//! Axis permutation is a display concern and leaves the spectrum invariant.
use super::*;
use crate::graph::Point;
mod orbits;

#[derive(Debug)]
pub struct Equilibrium {
    pub point: Point,
    pub exact: bool,
    pub fractions: Option<[String; 4]>,
    pub trace: f64,
    pub determinant: f64,
    pub kind: &'static str,
    pub analysis: String,
}
#[derive(Debug)]
pub struct Phase {
    problem: Problem,
    pub bounds: [f64; 4],
    pub branches: Vec<orbits::Branch>,
    pub cycles: Option<Vec<orbits::Cycle>>,
    flow: Flow,
    jac: Option<[Expr; 4]>,
    pub names: [String; 2],
    pub roots: Vec<Equilibrium>,
    pub scope: &'static str,
}

fn autonomous(e: &Expr) -> bool {
    match e {
        Expr::Time => false,
        Expr::Unary(_, u) => autonomous(u),
        Expr::Binary(_, u, v) => autonomous(u) && autonomous(v),
        _ => true,
    }
}
fn kind(tr: i8, det: i8, disc: i8, linear: bool) -> &'static str {
    if det < 0 {
        return "Unstable saddle";
    }
    if det == 0 {
        return if tr > 0 { "Unstable equilibrium" } else { "Linearization inconclusive" };
    }
    if tr == 0 {
        return if linear { "Stable center" } else { "Linearization inconclusive" };
    }
    match (tr < 0, disc < 0) {
        (true, true) => "Attracting focus",
        (false, true) => "Repelling focus",
        (true, false) => "Attracting node",
        (false, false) => "Repelling node",
    }
}
fn exact_sign(v: &Q) -> i8 {
    if v.is_zero() {
        0
    } else if v.is_positive() {
        1
    } else {
        -1
    }
}
fn sign(v: f64, scale: f64) -> i8 {
    if v.abs() <= 1e-8 * scale.max(1.) {
        0
    } else if v > 0. {
        1
    } else {
        -1
    }
}
fn rational(z: f64) -> Option<Q> {
    for n in 1..=64 {
        let k = z * n as f64;
        if (k - k.round()).abs() < 1e-8 {
            return Some(q(k.round() as i64) / q(n));
        }
    }
    None
}
type Polynomial = BTreeMap<Vec<usize>, Q>;
fn polynomial_at(poly: &Polynomial, point: &[Q; 2]) -> [Q; 3] {
    let mut row = [q(0), q(0), q(0)];
    for (factors, c) in poly {
        row[0] += factors.iter().fold(c.clone(), |v, &i| v * &point[i]);
        for (k, &axis) in factors.iter().enumerate() {
            row[axis + 1] += factors.iter().enumerate().filter(|(i, _)| *i != k).fold(c.clone(), |v, (_, &i)| v * &point[i])
        }
    }
    row
}
fn exact_root(pos: [Q; 2], j: [Q; 4], linear: bool) -> Option<Equilibrium> {
    let tr = &j[0] + &j[3];
    let det = &j[0] * &j[3] - &j[1] * &j[2];
    let disc = &tr * &tr - q(4) * &det;
    let analysis = format!("P=({}, {}), tr J={tr}, det J={det}, Δ={disc}", pos[0], pos[1]);
    Some(Equilibrium {
        analysis,
        point: (number(&pos[0])?, number(&pos[1])?),
        exact: true,
        fractions: Some([pos[0].to_string(), pos[1].to_string(), tr.to_string(), det.to_string()]),
        trace: number(&tr)?,
        determinant: number(&det)?,
        kind: kind(exact_sign(&tr), exact_sign(&det), exact_sign(&disc), linear),
    })
}
impl Phase {
    pub(in crate::solver::worked::symbolic::ode) fn build(p: &Problem) -> Option<Self> {
        Self::region(p, [-8., 8., -8., 8.])
    }
    pub fn explore(&self, bounds: [f64; 4], cycles: bool, cancel: Arc<AtomicBool>) -> Option<Self> {
        if !bounds.iter().all(|v| v.is_finite() && v.abs() <= 1e9) || bounds[1] - bounds[0] < 1e-8 || bounds[3] - bounds[2] < 1e-8 {
            return None;
        }
        let old = LIMIT.with_borrow_mut(|s| s.replace((Instant::now() + Duration::from_secs(4), cancel)));
        let result = Self::region(&self.problem, bounds).map(|mut p| {
            if cycles {
                p.cycles = Some(p.find_cycles())
            }
            p
        });
        LIMIT.with_borrow_mut(|s| *s = old);
        result
    }
    fn region(p: &Problem, bounds: [f64; 4]) -> Option<Self> {
        let mut m = Self::equilibria(p, bounds)?;
        m.branches = m.branches();
        Some(m)
    }
    fn equilibria(p: &Problem, bounds: [f64; 4]) -> Option<Self> {
        if p.order.values().sum::<usize>() != 2 || stopped() {
            return None;
        }
        let jets = p.order.iter().flat_map(|(&v, &k)| (0..k).map(move |j| (v, j))).collect::<Vec<_>>();
        let top = p.order.iter().map(|(&v, &k)| (v, k)).collect::<Vec<_>>();
        let highest = top.iter().map(|k| &p.names[k]).collect::<Vec<_>>();
        let vars = jets.iter().map(|j| p.names[j].clone()).collect::<Vec<_>>();
        let mut rows = BTreeMap::new();
        for row in &p.rows {
            let (i, c, r) = isolate(row, &highest)?;
            if c.is_zero() {
                return None;
            }
            let term = bin('/', r, Num(-c));
            if rows.insert(top[i?], term).is_some() {
                return None;
            }
        }
        let mut terms = vec![];
        for &(v, n) in &jets {
            let k = (v, n + 1);
            let u = rows.remove(&k).unwrap_or_else(|| Symbol(p.names[&k].clone()));
            terms.push(u)
        }
        let compile = |t: &Term| Expr::build(t, p, &jets);
        let field = terms.iter().map(compile).collect::<Option<Vec<_>>>()?;
        if !field.iter().all(autonomous) {
            return None;
        }
        let derivative = |i: usize, j: usize| compile(&diff(&terms[i], &vars[j], &mut 128)?);
        let jac = (|| Some([derivative(0, 0)?, derivative(0, 1)?, derivative(1, 0)?, derivative(1, 1)?]))();
        let method = match p.method.as_str() {
            "heun" | "midpoint" => p.method.clone(),
            _ => "rk4".into(),
        };
        let flow = Flow { field, a: 0., b: 1., init: vec![], right: vec![], free: vec![], method };
        let mut model = Self { problem: p.clone(), bounds, branches: vec![], cycles: None, flow, jac, names: [label(jets[0]), label(jets[1])], roots: vec![], scope: "Local equilibrium search" };
        if let (Some(a), Some(b)) = (linear::affine(&terms[0], &vars), linear::affine(&terms[1], &vars)) {
            let d = &a[0] * &b[1] - &a[1] * &b[0];
            let x = &a[1] * &b[2] - &b[1] * &a[2];
            let y = &b[0] * &a[2] - &a[0] * &b[2];
            model.scope = if !d.is_zero() {
                model.roots.push(exact_root([x / &d, y / &d], [a[0].clone(), a[1].clone(), b[0].clone(), b[1].clone()], true)?);
                if orbits::inside(bounds, model.roots[0].point) {
                    "Unique equilibrium"
                } else {
                    model.roots.clear();
                    "No equilibria in this region"
                }
            } else if !x.is_zero() || !y.is_zero() || (a[..2].iter().chain(&b[..2]).all(Zero::is_zero) && (!a[2].is_zero() || !b[2].is_zero())) {
                "No equilibria"
            } else {
                let line = if a[0].is_zero() && a[1].is_zero() { &b } else { &a };
                let values = [bounds[0], bounds[1]]
                    .map(|x| [bounds[2], bounds[3]].map(|y| number(&line[0]).unwrap_or(f64::NAN) * x + number(&line[1]).unwrap_or(f64::NAN) * y + number(&line[2]).unwrap_or(f64::NAN)));
                if values.iter().flatten().all(|z| *z > 0.) || values.iter().flatten().all(|z| *z < 0.) {
                    "No equilibria in this region"
                } else {
                    "Continuum of equilibria"
                }
            };
            return Some(model);
        }
        let polys = terms.iter().map(|u| normal::monomials(u, &vars)).collect::<Option<Vec<_>>>();
        // For a smooth divergence-free field (−g,f) is locally a
        // gradient. A definite Hessian gives a strict energy extremum.
        let smooth = terms.iter().all(|t| {
            let mut guards = vec![];
            conditions(t, true, &mut guards).is_some() && guards.is_empty()
        });
        let conservative = smooth
            && (|| {
                let div = bin('+', diff(&terms[0], &vars[0], &mut 128)?, diff(&terms[1], &vars[1], &mut 128)?);
                normal::reduce(&div, &p.x)
            })() == Some(Num(q(0)));
        let started = Instant::now();
        let seeds = |a: f64, b: f64| [0., 1., -1., 2., -2., 4., -4., 6., -6., 8., -8.].map(|u| a + (b - a) * ((u + 8.) / 16.));
        for x in seeds(bounds[0], bounds[1]) {
            for y in seeds(bounds[2], bounds[3]) {
                if stopped() || started.elapsed() > Duration::from_millis(100) || model.roots.len() >= 24 {
                    return Some(model);
                }
                let Some(z) = model.newton((x, y)) else { continue };
                if model.roots.iter().any(|e| (e.point.0 - z.0).hypot(e.point.1 - z.1) < 1e-5) {
                    continue;
                }
                let Some([a, b, c, d]) = model.jacobian(z) else { continue };
                let tr = a + d;
                let det = a * d - b * c;
                let scale = a.abs().max(b.abs()).max(c.abs()).max(d.abs());
                if !det.is_finite() || !tr.is_finite() {
                    continue;
                }
                let exact = (|| {
                    let pos = [rational(z.0)?, rational(z.1)?];
                    let at_point = |t: &Term| primitive::endpoint(&primitive::endpoint(t, &vars[0], &pos[0])?, &vars[1], &pos[1])?.constant();
                    let row = |i: usize| {
                        if let Some(p) = &polys {
                            return Some(polynomial_at(&p[i], &pos));
                        }
                        if !smooth {
                            return None;
                        }
                        let t = &terms[i];
                        Some([at_point(t)?, at_point(&diff(t, &vars[0], &mut 128)?)?, at_point(&diff(t, &vars[1], &mut 128)?)?])
                    };
                    let [f, a, b] = row(0)?;
                    let [g, c, d] = row(1)?;
                    if !f.is_zero() || !g.is_zero() {
                        return None;
                    }
                    exact_root(pos, [a, b, c, d], false)
                })();
                if let Some(mut e) = exact {
                    if conservative && e.determinant > 0. && e.trace == 0. {
                        e.kind = "Stable Hamiltonian center";
                        e.analysis.push_str(", div F=0, H_x=-g, H_y=f, det Hess(H)>0")
                    }
                    model.roots.push(e)
                } else if sign(det, scale * scale) != 0 {
                    let class = kind(sign(tr, scale), sign(det, scale * scale), sign(tr * tr - 4. * det, scale * scale), false);
                    let analysis = format!("P≈({}, {}), tr J≈{}, det J≈{}, Δ≈{}", fmt(z.0), fmt(z.1), fmt(tr), fmt(det), fmt(tr * tr - 4. * det));
                    model.roots.push(Equilibrium { analysis, point: z, exact: false, fractions: None, trace: tr, determinant: det, kind: class })
                }
            }
        }
        Some(model)
    }
    pub fn velocity(&self, z: Point) -> Option<Point> {
        let v = [z.0, z.1];
        Some((self.flow.field[0].eval(0., &v)?, self.flow.field[1].eval(0., &v)?))
    }
    fn jacobian(&self, z: Point) -> Option<[f64; 4]> {
        let j = self.jac.as_ref()?;
        let f = |i: usize| j[i].eval(0., &[z.0, z.1]);
        Some([f(0)?, f(1)?, f(2)?, f(3)?])
    }
    fn newton(&self, mut z: Point) -> Option<Point> {
        for _ in 0..28 {
            let (f, g) = self.velocity(z)?;
            if f == 0. && g == 0. {
                return Some(z);
            }
            let [a, b, c, d] = self.jacobian(z)?;
            let det = a * d - b * c;
            if !det.is_finite() || det == 0. {
                return None;
            }
            let step = ((b * g - d * f) / det, (c * f - a * g) / det);
            if f.abs().max(g.abs()) < 1e-10 && step.0.hypot(step.1) < 1e-10 {
                return Some(z);
            }
            z = (0..8).find_map(|k| {
                let alpha = 0.5f64.powi(k);
                let u = (z.0 + alpha * step.0, z.1 + alpha * step.1);
                if !orbits::inside(self.bounds, u) {
                    return None;
                }
                let h = self.velocity(u)?;
                (h.0.hypot(h.1) < f.hypot(g)).then_some(u)
            })?;
        }
        None
    }
    // Step doubling for an interactive preview. Keep only accepted
    // endpoints and stop at an invalid stage or the work limit.
    pub fn path(&self, start: Point, duration: f64) -> (Vec<Point>, f64) {
        self.path_until(start, duration, Instant::now() + Duration::from_millis(20))
    }
    pub(in crate::solver::worked::symbolic::ode) fn path_until(&self, start: Point, duration: f64, deadline: Instant) -> (Vec<Point>, f64) {
        let (points, times) = self.integrated_path(start, duration, deadline);
        (points, *times.last().unwrap())
    }
    pub fn preview(&self, start: Point, duration: f64) -> Option<(Vec<Point>, Vec<f64>, Continuation)> {
        let (points, times) = self.integrated_path(start, duration, Instant::now() + Duration::from_millis(20));
        if points.len() < 2 {
            return None;
        }
        let mut flow = self.flow.clone();
        flow.b = *times.last()?;
        let &(x, y) = points.last()?;
        let cursor = Continuation::new(&flow, &[x, y], flow.b - times[times.len() - 2]);
        Some((points, times, cursor))
    }
    fn integrated_path(&self, start: Point, duration: f64, deadline: Instant) -> (Vec<Point>, Vec<f64>) {
        let mut times = vec![0.];
        let mut points = vec![start];
        let mut y = [start.0, start.1];
        let mut time = 0.;
        let mut h = duration / 128.;
        for _ in 0..2048 {
            if time >= duration || Instant::now() >= deadline || h < 1e-10 {
                break;
            }
            h = h.min(duration - time);
            let step = |v: &[f64], h: f64| self.flow.step(0., v, h);
            let trial = (|| {
                let full = step(&y, h)?;
                let half = step(&y, h / 2.)?;
                let refined = step(&half, h / 2.)?;
                let err = (0..2).map(|i| (full[i] - refined[i]).abs() / (1. + refined[i].abs())).fold(0., f64::max);
                Some((refined, err))
            })();
            let Some((v, error)) = trial else {
                h /= 2.;
                continue;
            };
            if error > 1e-7 {
                h /= 2.;
                continue;
            }
            if v.iter().any(|z| !z.is_finite() || z.abs() > 1e10) {
                break;
            }
            y = [v[0], v[1]];
            points.push((y[0], y[1]));
            time += h;
            times.push(time);
            if error < 1e-9 {
                h = (2. * h).min(duration / 128.)
            }
        }
        (points, times)
    }
}
