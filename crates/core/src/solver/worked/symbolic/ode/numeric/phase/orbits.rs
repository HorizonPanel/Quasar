//! Numerical phase-plane geometry. All paths use the original state
//! coordinates; swapping plot axes is exclusively a rendering operation.
use super::*;

#[derive(Debug)]
pub struct Branch {
    pub stable: bool,
    pub points: Vec<Point>,
}
#[derive(Debug)]
pub struct Cycle {
    pub points: Vec<Point>,
    pub period: f64,
    pub log_multiplier: f64,
    pub residual: f64,
}
struct Return {
    end: f64,
    time: f64,
    divergence: f64,
    path: Vec<Point>,
}
fn add(a: Point, v: Point, h: f64) -> Point {
    (a.0 + h * v.0, a.1 + h * v.1)
}
fn dist(a: Point, b: Point) -> f64 {
    (a.0 - b.0).hypot(a.1 - b.1)
}
fn norm(a: Point) -> f64 {
    a.0.hypot(a.1)
}
fn rk4(f: &impl Fn(Point) -> Option<Point>, z: Point, h: f64) -> Option<Point> {
    let a = f(z)?;
    let b = f(add(z, a, h / 2.))?;
    let c = f(add(z, b, h / 2.))?;
    let d = f(add(z, c, h))?;
    let v = (a.0 + 2. * (b.0 + c.0) + d.0, a.1 + 2. * (b.1 + c.1) + d.1);
    let z = add(z, v, h / 6.);
    (z.0.is_finite() && z.1.is_finite()).then_some(z)
}
pub(super) fn inside(b: [f64; 4], p: Point) -> bool {
    (b[0]..=b[1]).contains(&p.0) && (b[2]..=b[3]).contains(&p.1)
}
impl Phase {
    fn span(&self) -> f64 {
        (self.bounds[1] - self.bounds[0]).min(self.bounds[3] - self.bounds[2])
    }
    pub(super) fn branches(&self) -> Vec<Branch> {
        let mut result = vec![];
        let step = self.span() / 400.;
        for root in self.roots.iter().filter(|e| e.determinant < 0.) {
            let Some([a, b, c, d]) = self.jacobian(root.point) else { continue };
            let delta = (root.trace * root.trace - 4. * root.determinant).sqrt();
            // The product recovers the small eigenvalue without cancellation.
            let big = (root.trace + delta.copysign(root.trace)) / 2.;
            for lambda in [big, root.determinant / big] {
                let u = (b, lambda - a);
                let v = (lambda - d, c);
                let dir = if norm(u) > norm(v) { u } else { v };
                if !norm(dir).is_finite() || norm(dir) == 0. {
                    continue;
                }
                let stable = lambda < 0.;
                let unit = |p| {
                    let v = self.velocity(p)?;
                    let len = norm(v);
                    (len > 1e-15).then(|| (v.0 / len, v.1 / len))
                };
                for side in [-1., 1.] {
                    if stopped() {
                        return result;
                    }
                    let mut z = add(root.point, dir, side * step * 0.001 / norm(dir));
                    let mut points = vec![root.point];
                    for i in 0..1800 {
                        if (i % 32 == 0 && stopped()) || !inside(self.bounds, z) {
                            break;
                        }
                        points.push(z);
                        let near = self.roots.iter().map(|r| dist(z, r.point)).fold(f64::INFINITY, f64::min);
                        if near < step * 1e-5 {
                            break;
                        }
                        // Stop at a returning saddle before accumulated error
                        // sends a homoclinic orbit down a different branch.
                        if i > 40 && near < step * 0.08 {
                            if self.roots.iter().any(|r| r.determinant < 0. && dist(z, r.point) < step * 0.08) {
                                break;
                            }
                        }
                        // Normalizing changes only the parametrization. The
                        // stable manifold must be traced in negative time.
                        let h = step.min(near * 0.25).copysign(lambda);
                        let Some(next) = rk4(&unit, z, h) else { break };
                        if dist(z, next) < 0.2 * h.abs() {
                            break;
                        }
                        z = next;
                    }
                    if stable {
                        points.reverse()
                    }
                    if points.len() > 2 {
                        result.push(Branch { stable, points })
                    }
                }
            }
        }
        result
    }
    // First same-direction return to the right half of a horizontal
    // section through a stationary point. Either time orientation works.
    fn section(&self, center: Point, r: f64, h: f64, full: bool) -> Option<Return> {
        let start = add(center, (1., 0.), r);
        if r <= 0. || !inside(self.bounds, start) {
            return None;
        }
        let f = |z| self.velocity(z);
        let divergence = |z| {
            let [a, _, _, d] = self.jacobian(z)?;
            Some(a + d)
        };
        let init = f(start)?;
        if init.1.abs() <= 1e-6 * norm(init) {
            return None;
        }
        let sign = (h * init.1).signum();
        let mut prev = start;
        let mut integral = 0.;
        let mut path = vec![];
        if full {
            path.push(start)
        }
        let mut opposite = false;
        for i in 0..4096 {
            if i % 16 == 0 && stopped() {
                return None;
            }
            let next = rk4(&f, prev, h)?;
            if !inside(self.bounds, next) || dist(prev, next) > 0.2 * self.span() {
                return None;
            }
            if next.0 < center.0 {
                opposite = true
            }
            if (prev.1 - center.1) * sign < 0. && (next.1 - center.1) * sign >= 0. && next.0 > center.0 {
                if !opposite || i < 24 {
                    return None;
                }
                let (mut lo, mut hi) = (0., 1.);
                for _ in 0..30 {
                    let mid = (lo + hi) / 2.;
                    let p = rk4(&f, prev, h * mid)?;
                    if (p.1 - center.1) * sign < 0. {
                        lo = mid
                    } else {
                        hi = mid
                    }
                }
                let end = rk4(&f, prev, h * hi)?;
                let v = f(end)?;
                if v.1 * init.1 <= 0. || v.1.abs() <= 1e-6 * norm(v) {
                    return None;
                }
                if full {
                    integral += h * hi * (divergence(prev)? + divergence(end)?) / 2.;
                    path.push(end);
                    if h < 0. {
                        path.reverse();
                        integral = -integral
                    }
                }
                return Some(Return { end: end.0 - center.0, time: (i as f64 + hi) * h.abs(), divergence: integral, path });
            }
            if full {
                integral += h * (divergence(prev)? + divergence(next)?) / 2.;
                path.push(next)
            }
            prev = next
        }
        None
    }
    fn confirm(&self, c: Point, r: f64, h: f64) -> Option<Cycle> {
        let coarse = self.section(c, r, h, true)?;
        let fine = self.section(c, r, h / 2., true)?;
        let residual = (fine.end - r).abs();
        if residual > 1e-6 * r || (coarse.end - r).abs() > 1e-5 * r || (coarse.time - fine.time).abs() > 1e-4 * fine.time {
            return None;
        }
        // Liouville's formula gives the nontrivial Floquet multiplier.
        // A center has an identity return map and must not be reported.
        let log = fine.divergence;
        if !log.is_finite() || log.abs() < 1e-3 || (log - coarse.divergence).abs() > 0.02 * log.abs() {
            return None;
        }
        let eps = 0.001 * r;
        for s in [-1., 1.] {
            let trial = r + s * eps;
            let drift = self.section(c, trial, h / 2., false)?.end - trial;
            if drift.abs() <= 4. * residual || drift.signum() != s * (log * h).signum() {
                return None;
            }
        }
        Some(Cycle { points: fine.path, period: fine.time, log_multiplier: log, residual })
    }
    pub(super) fn find_cycles(&self) -> Vec<Cycle> {
        let mut cycles = vec![];
        if self.jac.is_none() {
            return cycles;
        }
        for e in self.roots.iter().filter(|e| e.determinant > 0.) {
            let c = e.point;
            let size = self.bounds[1] - c.0;
            if size <= 0. {
                continue;
            }
            let omega = e.determinant.sqrt();
            let dt = 0.025 / omega;
            for h in [dt, -dt] {
                let mut prev: Option<(f64, f64)> = None;
                // Quadratic spacing samples small and large radii.
                for k in 1..=28 {
                    if stopped() || cycles.len() >= 8 {
                        return cycles;
                    }
                    let r = size * (k as f64 / 28.).powi(2);
                    let Some(ret) = self.section(c, r, h, false) else {
                        prev = None;
                        continue;
                    };
                    let g = ret.end - r;
                    if let Some((mut l, mut gl)) = prev {
                        if g * gl <= 0. && (g - gl).abs() > 1e-7 * r {
                            let mut u = r;
                            for _ in 0..27 {
                                let m = (l + u) / 2.;
                                let Some(rv) = self.section(c, m, h, false) else { break };
                                let gm = rv.end - m;
                                if gm * gl <= 0. {
                                    u = m
                                } else {
                                    l = m;
                                    gl = gm
                                }
                            }
                            if let Some(cycle) = self.confirm(c, (l + u) / 2., h) {
                                if !cycles.iter().any(|v: &Cycle| (v.period - cycle.period).abs() < 1e-3 * cycle.period && v.points.iter().any(|&p| dist(p, cycle.points[0]) < 0.002 * r)) {
                                    cycles.push(cycle)
                                }
                            }
                        }
                    }
                    prev = Some((r, g))
                }
            }
        }
        cycles
    }
}
