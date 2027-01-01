use super::*;
use num_complex::Complex64 as C;

pub(in crate::solver) fn scan(out: &mut Report, lo: f64, hi: f64, mut f: impl FnMut(f64) -> f64, check: &mut impl FnMut(f64) -> (f64, f64)) {
    out.step("Subdivide and bisect sign changes", format!("[{lo}, {hi}]"));
    let mut stack = vec![(lo, hi, f(lo), f(hi), 0)];
    let mut first = true;
    let mut budget = 65536;
    while let Some((a, b, u, v, d)) = stack.pop() {
        if stopped() || budget == 0 || out.interval.len() >= 1024 {
            out.step("Search interrupted; remaining region unverified", format!("[{a}, {hi}]"));
            break;
        }
        budget -= 1;
        let m = a.midpoint(b);
        let w = f(m);
        if u == 0. && v == 0. && w == 0. {
            continue;
        }
        let turn = w.abs() < u.abs().min(v.abs());
        let curved = (u * 0.5 + v * 0.5 - w).abs() > 0.05 * u.abs().max(v.abs());
        if a < m && m < b && (d < 6 || d < 15 && (turn || curved || u.signum() != v.signum() || !w.is_finite())) {
            stack.push((m, b, w, v, d + 1));
            stack.push((a, m, u, w, d + 1));
            continue;
        }
        // A tangency need not change sign. Localise the minimum of |f|,
        // but only submit an actual floating-point zero, never just a small value.
        let mut pivot = m;
        if turn && u.signum() == v.signum() && w.signum() == u.signum() {
            let (mut l, mut r) = (a, b);
            for _ in 0..80 {
                let (s, t) = (l + (r - l) / 3., r - (r - l) / 3.);
                if s <= l || t >= r {
                    break;
                }
                let (fs, ft) = (f(s).abs(), f(t).abs());
                if !fs.is_finite() || !ft.is_finite() {
                    break;
                }
                if fs < ft {
                    r = t
                } else {
                    l = s
                }
            }
            if f(l.midpoint(r)) == 0. {
                pivot = l.midpoint(r)
            }
        }
        let w = f(pivot);
        for (mut l, mut r, mut fl, fr) in [(a, pivot, u, w), (pivot, b, w, v)] {
            if !fl.is_finite() || !fr.is_finite() {
                continue;
            }
            let mut trace = vec![];
            if fl == 0. {
                r = l;
            } else if fr == 0. {
                l = r;
            } else if fl.signum() == fr.signum() {
                continue;
            }
            let initial = fl.abs().min(fr.abs());
            for i in 0..100 {
                let mid = l.midpoint(r);
                if mid == l || mid == r {
                    break;
                }
                let fm = f(mid);
                if !fm.is_finite() {
                    l = f64::NAN;
                    break;
                }
                if first && i < 3 {
                    trace.push(format!("[{l}, {r}], f({mid})≈{fm:.5e}"))
                }
                if fm == 0. {
                    l = mid;
                    r = mid;
                    break;
                }
                if fm.signum() == fl.signum() {
                    l = mid;
                    fl = fm
                } else {
                    r = mid
                }
            }
            let z = l.midpoint(r);
            if !z.is_finite() || r - l > 1e-14 * (1. + z.abs()) || out.interval.last() == Some(&z) {
                continue;
            }
            let (left, right) = check(z);
            let residual = (left - right).abs() / left.abs().max(right.abs()).max(1.);
            if !residual.is_finite() || residual > 1e-11 || f(z).abs() > initial {
                continue;
            }
            for line in trace {
                out.step("Keep the half containing a sign change", line);
            }
            if first {
                out.check(format!("Δx≤10^(-14)(1+|x|), ε≈{residual:.3e}≤10^(-11)"));
                first = false
            }
            out.interval.push(z);
        }
    }
    out.approximate = true;
    let values = out.interval.iter().map(|z| z.to_string()).collect::<Vec<_>>();
    out.roots = values.clone();
    if values.is_empty() {
        out.finish(Status::NotFound, "No roots found; completeness unknown", "?")
    } else {
        out.finish(Status::Partial, "Numerical candidates; completeness unknown", format!("≈ {}", values.join(", ")))
    }
}

pub(super) fn isolate(p: &[Q], refine: bool) -> Option<Vec<(Q, Q)>> {
    let mut seq = vec![p.to_vec(), derivative(p)];
    while seq.last()?.len() > 1 {
        if stopped() {
            return None;
        }
        let (_, r) = divide(&seq[seq.len() - 2], seq.last()?)?;
        if r.iter().all(Zero::is_zero) {
            return None;
        }
        seq.push(r.into_iter().map(|a| -a).collect())
    }
    let changes = |x: &Q| {
        let mut last = 0;
        let mut n = 0;
        for f in &seq {
            let v = at(f, x);
            if v.is_zero() {
                continue;
            }
            let sign = if v.is_negative() { -1 } else { 1 };
            if last != 0 && last != sign {
                n += 1
            }
            last = sign;
        }
        n
    };
    let radius = q(1) + (p.iter().map(|a| a.abs()).max()? / p.last()?.abs()).ceil();
    let mut stack = vec![(-&radius, radius.clone(), changes(&(-&radius)), changes(&radius))];
    let mut roots = vec![];
    while let Some((a, b, i, j)) = stack.pop() {
        if stopped() {
            return None;
        }
        if i == j {
            continue;
        }
        if i - j == 1 && (!refine || (&b - &a) * q(10000000000000) < q(1)) {
            roots.push((a, b));
            continue;
        }
        let m = (&a + &b) / q(2);
        let k = changes(&m);
        stack.push((m.clone(), b, k, j));
        stack.push((a, m, i, k));
    }
    Some(roots)
}
fn aberth(p: &[Q]) -> Option<Vec<C>> {
    let n = p.len() - 1;
    let mut a = p.iter().map(|v| (v / p.last()?).to_f64()).collect::<Option<Vec<_>>>()?;
    let scale = (0..n).map(|k| a[k].abs().powf(1. / (n - k) as f64)).fold(0., f64::max);
    for (i, c) in a.iter_mut().enumerate() {
        *c /= scale.powi((n - i) as i32)
    }
    let mut z = (0..n).map(|k| C::from_polar(1.3, std::f64::consts::TAU * (k as f64 + 0.27) / n as f64)).collect::<Vec<_>>();
    for _ in 0..200 {
        if stopped() {
            return None;
        }
        let prev = z.clone();
        let mut err = 0_f64;
        for (i, &x) in prev.iter().enumerate() {
            let (mut y, mut dy) = (C::ZERO, C::ZERO);
            for &c in a.iter().rev() {
                dy = dy * x + y;
                y = y * x + c
            }
            let sum = prev.iter().enumerate().filter(|(k, _)| *k != i).map(|(_, v)| 1. / (x - v)).sum::<C>();
            let h = y / (dy - y * sum);
            if !h.is_finite() {
                return None;
            }
            z[i] -= h;
            err = err.max(h.norm());
        }
        if err < 1e-14 {
            for x in &mut z {
                *x *= scale;
            }
            return Some(z);
        }
    }
    None
}
// Exact Rouché test on a disk in the complex plane. Use L1 upper bounds and
// max norm lower bounds for the Taylor coefficients, avoiding square roots.
fn certified(p: &[Q], z: C, r: &Q) -> Option<bool> {
    let x = Q::from_float(z.re)?;
    let y = Q::from_float(z.im)?;
    let mut t = vec![(q(0), q(0)); p.len()];
    for (i, c) in p.iter().rev().enumerate() {
        if stopped() {
            return None;
        }
        for j in (0..=i).rev() {
            let (a, b) = &t[j];
            let mut u = a * &x - b * &y;
            let mut v = a * &y + b * &x;
            if j > 0 {
                u += &t[j - 1].0;
                v += &t[j - 1].1
            } else {
                u += c
            }
            t[j] = (u, v)
        }
    }
    let mut sum = q(0);
    for (j, (a, b)) in t.iter().enumerate().rev() {
        sum *= r;
        if j != 1 {
            sum += a.abs() + b.abs()
        }
    }
    Some(t[1].0.abs().max(t[1].1.abs()) * r > sum)
}

pub(super) fn polynomial(out: &mut Report, p: &[Q], domain: Domain) -> Option<()> {
    let intervals = isolate(p, true)?;
    out.step("Count real roots by Sturm sign variations", format!("N={}", intervals.len()));
    let mut real = vec![];
    for (a, b) in &intervals {
        let v = ((a + b) / q(2)).to_f64()?;
        out.check(format!("({a}, {b}], x≈{v}"));
        real.push(format!("≈{v}"));
    }
    out.approximate = true;
    if domain != Domain::Complex {
        out.roots(real.clone(), false)
    }
    if domain == Domain::Real || domain == Domain::Auto && intervals.len() == p.len() - 1 {
        return Some(());
    }
    out.enter_complex();
    out.step("Refine all polynomial roots with scaled Aberth iteration", format!("deg={}", p.len() - 1));
    let mut values = vec![];
    let radius = 1e-10;
    if let Some(z) = aberth(p) {
        for (j, &v) in z.iter().enumerate() {
            if z.iter().enumerate().any(|(i, w)| i != j && (v - w).norm() < 4. * radius)
                || !z.iter().any(|w| (w - v.conj()).norm() < radius * 0.5)
                || certified(p, v, &Q::from_float(radius)?) != Some(true)
            {
                break;
            }
            let s = if v.im.abs() < radius * 0.25 { format!("≈{}", v.re) } else { format!("≈{}{:+}i", v.re, v.im) };
            out.check(format!("z{s}, r=10^(-10)"));
            values.push(s)
        }
    }
    if values.len() == p.len() - 1 {
        out.step("Disjoint disks each contain one root by Rouché's theorem", format!("N={}", values.len()));
        out.roots(values, true)
    } else {
        out.finish(Status::Partial, "Completeness over ℂ is unknown", real.join(", "))
    }
    Some(())
}

pub(super) fn algebraic(out: &mut Report, p: &[Q], x: &str) -> Option<()> {
    if p.len() < 2 {
        return None;
    }
    let common = gcd(p.to_vec(), derivative(p))?;
    let squarefree = divide(p, &common)?.0;
    let intervals = isolate(&squarefree, false)?;
    let name = show(&squarefree, x);
    out.step("Count real roots by Sturm sign variations", format!("P({x})={name}, N={}", intervals.len()));
    let mut values = vec![];
    for (i, (a, b)) in intervals.into_iter().enumerate() {
        let v = format!("RootOf({name},{})", i + 1);
        out.step("Isolate exactly one real root", format!("{v}∈({a},{b}]"));
        values.push(v)
    }
    out.roots(values, false);
    Some(())
}
