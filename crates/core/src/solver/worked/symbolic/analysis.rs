use super::*;
use engine::Line;
use limits::series::Local;
fn regular(t: &Term, local: &Local, meromorphic: bool) -> bool {
    if stopped() {
        return false;
    }
    let defined = |a: &Term| local.series(a).and_then(|s| s.value());
    match t {
        Num(_) | Symbol(_) => true,
        Fun("-", u) => regular(u, local, meromorphic),
        Fun("sin" | "cos" | "exp" | "tan" | "atan", u) => regular(u, local, false),
        Fun("ln" | "sqrt", u) => regular(u, local, false) && defined(u).is_some_and(|v| v.is_positive()),
        Bin('^', a, _) => t.power().is_some_and(|(_, n)| regular(a, local, meromorphic) && (n > 0 || meromorphic || defined(a).is_some_and(|v| !v.is_zero()))),
        Bin(k, u, v) => regular(u, local, meromorphic) && regular(v, local, meromorphic) && (*k != '/' || meromorphic || defined(v).is_some_and(|c| !c.is_zero())),
        _ => false,
    }
}
pub(super) fn expand(t: &Term, x: &str, name: &str, a: Q, lines: &mut Vec<Line>) -> Option<String> {
    let local = Local { x, a: &a, side: "", inf: None };
    if !regular(t, &local, name != "taylor") {
        return None;
    }
    let s = local.series(t)?;
    if name == "taylor" && s.order < 0 {
        return None;
    }
    let expansion = s.describe();
    lines.push(("Substitute the inner function", format!("h={x}-({a})")));
    lines.push(("Expand in powers of the local variable", format!("{t}={expansion}")));
    if name != "residue" {
        return Some(expansion);
    }
    let c = if s.order > -1 { q(0) } else { s.c.get((-1 - s.order) as usize)?.clone() };
    lines.push(("Read the coefficient of the simple pole", format!("c_(-1)={c}")));
    Some(c.to_string())
}
pub(super) fn analyze(t: &Term, x: &str, lines: &mut Vec<Line>) -> Option<String> {
    let p = t.poly(x)?;
    if p.len() < 2 {
        return None;
    }
    let mut answer = vec![];
    let mut d = p.clone();
    for n in 1..=2 {
        d = derivative(&d);
        if d.is_empty() {
            break;
        }
        let label = if n == 1 { "f′" } else { "f″" };
        lines.push(("Find the derivative", format!("{label}({x})={}", show(&d, x))));
        if d.iter().all(Zero::is_zero) {
            break;
        }
        let mut z = signs::roots(d.clone())?;
        z.sort();
        z.dedup();
        let mut previous = None;
        for i in 0..=z.len() {
            let lo = i.checked_sub(1).map(|j| &z[j]);
            let hi = z.get(i);
            let v = sample(lo, hi);
            let c = at(&d, &v);
            let sign = if c.is_positive() { ">" } else { "<" };
            let range = interval(lo, hi, false, false);
            lines.push(("Determine the sign between successive critical points", format!("{range}, {label}({v})={c}{sign}0")));
            if n == 1 {
                answer.push(format!("f{} {range}", if c.is_positive() { "↑" } else { "↓" }))
            }
            if let (Some(before), Some(point)) = (previous, lo) {
                if before != c.is_positive() {
                    let kind = if n == 2 {
                        "f″=0"
                    } else if before {
                        "max"
                    } else {
                        "min"
                    };
                    let xy = format!("({point}, {})", at(&p, point));
                    lines.push((if n == 1 { "Locate a local extremum by a sign change" } else { "Locate an inflection by a sign change" }, xy.clone()));
                    answer.push(format!("{kind} {xy}"));
                }
            }
            previous = Some(c.is_positive());
        }
    }
    Some(answer.join(", "))
}
pub(super) fn ode(t: &Term, x: &str, lines: &mut Vec<Line>) -> Option<String> {
    let p = t.poly(x)?;
    let [c, b, a] = p.as_slice() else { return None };
    lines.push(("Form the characteristic polynomial", format!("({a})y″+({b})y′+({c})y=0, {}=0", show(&p, "r"))));
    let h = -b / (q(2) * a);
    let v = &h * &h - c / a;
    lines.push(("Complete the square", format!("(r-({h}))^2={v}")));
    let w = sqrt_exact(&v.abs()).map_or_else(|| format!("√({})", v.abs()), |q| q.to_string());
    let value = if v.is_negative() {
        format!("exp(({h})·{x})·(C_1·cos(({w})·{x})+C_2·sin(({w})·{x}))")
    } else if v.is_zero() {
        format!("(C_1+C_2·{x})·exp(({h})·{x})")
    } else {
        format!("C_1·exp((({h})+({w}))·{x})+C_2·exp((({h})-({w}))·{x})")
    };
    lines.push(("Use a fundamental pair of solutions", format!("y={value}")));
    Some(value)
}

pub(super) fn contour(t: &Term, x: &str, center: Q, radius: Q, lines: &mut Vec<Line>) -> Option<String> {
    if !radius.is_positive() {
        return None;
    }
    let (n, d) = t.split('/')?;
    let (p, r) = (n.poly(x)?, d.poly(x)?);
    let mut roots = signs::roots(r.clone())?;
    roots.sort();
    roots.dedup();
    if roots.len() + 1 != r.len() || r.len() < 2 {
        return None;
    }
    let dr = derivative(&r);
    let mut total = q(0);
    lines.push(("Identify the positively oriented circle", format!("|{x}-({center})|={radius}")));
    for z in roots {
        let distance = (&z - &center).abs();
        if distance == radius {
            return None;
        }
        let inside = distance < radius;
        lines.push(("Check the position of each pole", format!("{x}={z}, {distance}{}{radius}", if inside { "<" } else { ">" })));
        if inside {
            let slope = at(&dr, &z);
            if slope.is_zero() {
                return None;
            }
            let c = at(&p, &z) / slope;
            lines.push(("Compute the residue at a simple pole", format!("P({z})/Q′({z})={c}")));
            total += c;
        }
    }
    lines.push(("Apply the residue theorem", format!("∮ f({x})d{x}=2πi·({total})")));
    Some(if total.is_zero() { "0".into() } else { format!("({})·πi", q(2) * total) })
}

// Fourier coefficients of the periodic extension on (-π,π).  Repeated
// integration by parts terminates once a derivative is constant.
pub(super) fn fourier(t: &Term, x: &str, lines: &mut Vec<Line>) -> Option<String> {
    let mut p = t.poly(x)?;
    if p.len() > 10 {
        return None;
    }
    let mut a = vec![];
    let mut b = vec![];
    let mut mean = vec![];
    for (i, c) in p.iter().enumerate().step_by(2) {
        if !c.is_zero() {
            mean.push(format!("({})·π^{i}", c / q(i as i64 + 1)))
        }
    }
    lines.push(("Use the real Fourier basis", format!("-π<{x}<π, n≥1, f=a_0/2+∑(a_n·cos(n{x})+b_n·sin(n{x}))")));
    lines.push(("Evaluate the endpoints", format!("a_0/2=1/(2π)·∫_(-π)^π ({t})d{x}")));
    for j in 0..p.len() - 1 {
        let mut jump = vec![];
        for (i, c) in p.iter().enumerate().skip(1).step_by(2) {
            if !c.is_zero() {
                jump.push(format!("({})·π^{}", q(2) * c, i - 1))
            }
        }
        if !jump.is_empty() {
            let delta = jump.join("+");
            lines.push(("Integrate by parts and lower the degree", format!("g={}, (g(π)-g(-π))/π={delta}", show(&p, x))));
            let sign = if j % 4 == 0 || j % 4 == 3 { "-" } else { "" };
            let value = format!("{sign}(-1)^n·({delta})/n^{}", j + 1);
            if j % 2 == 0 {
                b.push(value)
            } else {
                a.push(value)
            }
        }
        p = derivative(&p);
    }
    let combine = |v: Vec<String>| if v.is_empty() { "0".into() } else { v.join("+").replace("+-", "-") };
    Some(format!("a_0/2={}, a_n={}, b_n={}", combine(mean), combine(a), combine(b)))
}
