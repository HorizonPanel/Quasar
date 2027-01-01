//! Explicitly requested, bounded multi-start Newton search. Dual numbers
//! evaluate each side and its complex derivative in the same pass.
use super::*;
use num_complex::Complex64 as C;
#[derive(Clone, Copy)]
struct Jet {
    v: C,
    d: C,
}

fn supported(f: &Formula) -> bool {
    f.code.iter().all(|op| match op {
        Op::Unary(_, name) => matches!(*name, "-" | "%" | "exp" | "ln" | "log" | "sqrt" | "sin" | "cos" | "tan" | "sinh" | "cosh" | "tanh"),
        Op::Binary(_, op) => matches!(op, '+' | '-' | '*' | '/' | '^'),
        _ => true,
    })
}
fn eval(f: &Formula, vars: &[C; 27], id: usize, z: C) -> Option<Jet> {
    let mut stack = [Jet { v: C::ZERO, d: C::ZERO }; 128];
    let mut n = 0usize;
    for op in &f.code {
        let item = match *op {
            Op::Number(v) => Jet { v: C::from(v), d: C::ZERO },
            Op::Variable(i) => {
                if i == id {
                    Jet { v: z, d: C::ONE }
                } else {
                    Jet { v: vars[i], d: C::ZERO }
                }
            }
            Op::Unary(_, name) => {
                n -= 1;
                let Jet { v: a, d } = stack[n];
                let (v, g) = match name {
                    "-" => (-a, -C::ONE),
                    "%" => (a / 100., C::ONE / 100.),
                    "sin" => (a.sin(), a.cos()),
                    "cos" => (a.cos(), -a.sin()),
                    "tan" if a.cos().norm() > 1e-12 => (a.tan(), C::ONE / a.cos().powi(2)),
                    "sinh" => (a.sinh(), a.cosh()),
                    "cosh" => (a.cosh(), a.sinh()),
                    "tanh" if a.cosh().norm() > 1e-12 => (a.tanh(), C::ONE / a.cosh().powi(2)),
                    "exp" if a.re > -700. => (a.exp(), a.exp()),
                    "ln" | "log" | "sqrt" if a.im == 0. && a.re <= 0. => return None,
                    "ln" => (a.ln(), C::ONE / a),
                    "log" => (a.ln() / std::f64::consts::LN_10, C::ONE / (a * std::f64::consts::LN_10)),
                    "sqrt" => (a.sqrt(), C::ONE / (2. * a.sqrt())),
                    _ => return None,
                };
                Jet { v, d: d * g }
            }
            Op::Binary(_, op) => {
                n -= 2;
                let Jet { v: a, d: u } = stack[n];
                let Jet { v: b, d: w } = stack[n + 1];
                let (v, d) = match op {
                    '+' => (a + b, u + w),
                    '-' => (a - b, u - w),
                    '*' => (a * b, u * b + a * w),
                    '/' if b.norm() > 1e-14 => (a / b, (u - (a / b) * w) / b),
                    '^' if w == C::ZERO && b.im == 0. && b.re.fract() == 0. && b.re.abs() <= 256. => {
                        let k = b.re as i32;
                        if k == 0 {
                            (C::ONE, C::ZERO)
                        } else {
                            (a.powi(k), b * a.powi(k - 1) * u)
                        }
                    }
                    '^' if a.im != 0. || a.re > 0. => {
                        let h = b * a.ln();
                        if h.re < -700. {
                            return None;
                        }
                        let v = h.exp();
                        (v, v * (w * a.ln() + b * u / a))
                    }
                    _ => return None,
                };
                Jet { v, d }
            }
        };
        if !item.v.is_finite() || !item.d.is_finite() {
            return None;
        }
        stack[n] = item;
        n += 1;
    }
    Some(stack[0])
}
fn fmt(z: C) -> String {
    let number = |x: f64| {
        if x == 0. {
            "0".into()
        } else if x.abs() < 1e-8 {
            format!("{x:.8e}")
        } else {
            format!("{x:.12}").trim_end_matches('0').trim_end_matches('.').into()
        }
    };
    if z.im == 0. {
        return number(z.re);
    }
    let i = if z.im.abs() == 1. { "i".into() } else { format!("{}i", number(z.im.abs())) };
    let sign = if z.im < 0. {
        "-"
    } else if z.re == 0. {
        ""
    } else {
        "+"
    };
    format!("{}{sign}{i}", if z.re == 0. { String::new() } else { number(z.re) })
}
pub(super) fn search(out: &mut Report, l: &Formula, r: &Formula, id: usize, vars: &[C; 27], bounds: [&str; 4]) -> Result<(), &'static str> {
    let [a, b, c, d] = bounds;
    let (a, b, c, d) = (bound(a)?, bound(b)?, bound(c)?, bound(d)?);
    if a >= b || c >= d || ![b - a, d - c].iter().all(|v| v.is_finite()) {
        return Err(super::super::BOUNDS);
    }
    if !supported(l) || !supported(r) {
        out.finish(Status::Unknown, "Complex derivative unavailable", "?");
        return Ok(());
    }
    let inside = |z: C| z.re >= a && z.re <= b && z.im >= c && z.im <= d;
    let evaluate = |z: C| {
        let p = eval(l, vars, id, z)?;
        let q = eval(r, vars, id, z)?;
        let diff = p.v - q.v;
        let err = diff.norm() / p.v.norm().max(q.v.norm()).max(1.);
        let slope = p.d - q.d;
        if slope.norm() == 0. || !err.is_finite() {
            return None;
        }
        let step = diff / slope;
        step.is_finite().then_some((step, err, diff.norm()))
    };
    let variable = (b'a' + id as u8) as char;
    let assignment = if variable == 'z' { String::new() } else { format!("z={variable}, ") };
    out.step("Complex search rectangle", format!("{assignment}{a}≤Re(z)≤{b}, {c}≤Im(z)≤{d}"));
    out.step("Damped complex Newton iteration", "z_(n+1)=z_n-λ·f(z_n)/f′(z_n), 0<λ≤1");
    let mut roots = Vec::<C>::new();
    let mut count = 0;
    let grid = 24;
    'seeds: for j in 0..=grid {
        for i in 0..=grid {
            if stopped() || roots.len() >= 128 {
                break 'seeds;
            }
            let mut z = C::new(a + (b - a) * (i as f64 / grid as f64), c + (d - c) * (j as f64 / grid as f64));
            count += 1;
            let mut trace = vec![];
            for k in 0..60 {
                if stopped() {
                    break 'seeds;
                }
                let Some((step, err, residual)) = evaluate(z) else { break };
                if roots.is_empty() && k < 3 {
                    trace.push(format!("z_{k}≈{}", fmt(z)));
                }
                if step.norm() <= 2e-13 * (1. + z.norm()) && err <= 1e-12 {
                    // Only snap roundoff to an axis if the original equation also passes there.
                    for axis in [C::new(z.re, 0.), C::new(0., z.im)] {
                        if inside(axis) && (axis - z).norm() < 1e-13 && evaluate(axis).is_some_and(|(s, e, _)| s.norm() < 1e-14 && e < 1e-14) {
                            z = axis;
                        }
                    }
                    if inside(z) && !roots.iter().any(|v| (*v - z).norm() < 1e-11 * (1. + z.norm())) {
                        for t in trace {
                            out.step("Damped complex Newton iteration", t)
                        }
                        roots.push(z);
                        out.check(format!("z≈{}, ε≈{err:.3e}, |Δz|≤2·10^(-13)(1+|z|)", fmt(z)));
                    }
                    break;
                }
                let mut factor = 1.;
                let mut next = None;
                for _ in 0..10 {
                    let trial = z - factor * step;
                    if inside(trial) && evaluate(trial).is_some_and(|(_, _, e)| e < residual) {
                        next = Some(trial);
                        break;
                    }
                    factor *= 0.5;
                }
                let Some(v) = next else { break };
                z = v;
            }
        }
    }
    roots.sort_by(|u, v| u.re.total_cmp(&v.re).then(u.im.total_cmp(&v.im)));
    out.step("Starting points tested", format!("N={count}/625"));
    if roots.len() >= 128 {
        out.step("Search interrupted; remaining region unverified", "N=128")
    }
    out.approximate = true;
    out.complex = roots.into_iter().map(fmt).collect();
    if out.complex.is_empty() {
        out.finish(Status::NotFound, "No roots found; completeness unknown", "?")
    } else {
        out.finish(Status::Partial, "Numerical candidates; completeness unknown", format!("≈ {{{}}}", out.complex.join(", ")))
    }
    Ok(())
}
