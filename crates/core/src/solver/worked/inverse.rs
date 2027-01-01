//! Exact inverse images. Keep the integer index free, even when the search
//! box contains only a few members of a family.
use super::*;
use Term::*;

fn affine(p: &[Q], value: &str) -> String {
    let mut s = value.to_string();
    if !p[0].is_zero() {
        s.push_str(&format!("-({})", p[0]));
    }
    if !p[1].is_one() {
        s = format!("({s})/({})", p[1]);
    }
    s
}
fn shifted(base: &str, offset: &str) -> String {
    if offset == "0" {
        base.into()
    } else {
        format!("{base}+{offset}")
    }
}
fn image(name: &str, c: &Q, complex: bool) -> Option<Vec<String>> {
    let zero = c.is_zero();
    let unit = c.abs().is_one();
    let neg = c.is_negative();
    let mut result = vec![];
    match name {
        "exp" => {
            if zero || neg && !complex {
                return Some(result);
            }
            let real = if unit { "0".into() } else { format!("ln({})", c.abs()) };
            result.push(if complex { shifted(if neg { "(2k+1)πi" } else { "2kπi" }, &real) } else { real });
        }
        "ln" | "log" => result.push(if zero {
            "1".into()
        } else if name == "ln" {
            format!("exp({c})")
        } else {
            format!("10^({c})")
        }),
        "sin" | "cos" => {
            let sin = name == "sin";
            if c.abs() > q(1) {
                if complex {
                    let phase = match (sin, neg) {
                        (true, false) => "π/2",
                        (true, true) => "-π/2",
                        (false, true) => "π",
                        _ => "0",
                    };
                    let d = c * c - q(1);
                    result.push(format!("{}±i·ln({}+√({d}))", shifted("2kπ", phase), c.abs()));
                }
            } else if zero {
                result.push(if sin { "kπ" } else { "kπ+π/2" }.into());
            } else if unit {
                result.push(
                    match (sin, neg) {
                        (true, false) => "2kπ+π/2",
                        (true, true) => "2kπ-π/2",
                        (false, true) => "2kπ+π",
                        _ => "2kπ",
                    }
                    .into(),
                );
            } else {
                let angle = if c.abs() * q(2) == q(1) {
                    match (sin, neg) {
                        (true, false) => "π/6",
                        (true, true) => "-π/6",
                        (false, true) => "2π/3",
                        _ => "π/3",
                    }
                    .into()
                } else {
                    format!("a{name}({c})")
                };
                if sin {
                    result.extend([format!("2kπ+({angle})"), format!("(2k+1)π-({angle})")])
                } else {
                    result.push(format!("2kπ±{angle}"))
                }
            }
        }
        "tan" => result.push(if zero {
            "kπ".into()
        } else if unit {
            if neg { "kπ-π/4" } else { "kπ+π/4" }.into()
        } else {
            format!("kπ+atan({c})")
        }),
        "sinh" => {
            let v = if zero { "0".into() } else { format!("ln({c}+√({}))", c * c + q(1)) };
            if complex {
                if zero {
                    result.push("kπi".into())
                } else {
                    result.extend([format!("2kπi+{v}"), format!("(2k+1)πi-{v}")]);
                }
            } else {
                result.push(v)
            }
        }
        "cosh" => {
            if c >= &q(1) || complex && c <= &q(-1) {
                let v = if unit { "0".into() } else { format!("ln({}+√({}))", c.abs(), c * c - q(1)) };
                let period = if neg { "(2k+1)πi" } else { "2kπi" };
                result.push(if complex {
                    if unit {
                        period.into()
                    } else {
                        format!("{period}±{v}")
                    }
                } else if unit {
                    v
                } else {
                    format!("±{v}")
                });
            } else if complex {
                result.push(format!("i(2kπ±acos({c}))"))
            }
        }
        "tanh" => {
            if !unit && (complex || c.abs() < q(1)) {
                let ratio = (q(1) + c) / (q(1) - c);
                let value = if zero { "0".into() } else { format!("ln({})/2", ratio.abs()) };
                result.push(if complex { shifted(if ratio.is_negative() { "(k+1/2)πi" } else { "kπi" }, &value) } else { value })
            }
        }
        _ => return None,
    }
    Some(result)
}

fn replace(t: &Term, f: &Term) -> Term {
    if t == f {
        return Symbol("#".into());
    }
    match t {
        Bin(op, a, b) => bin(*op, replace(a, f), replace(b, f)),
        Fun(name, a) => Fun(name, Box::new(replace(a, f))),
        _ => t.clone(),
    }
}
fn inner(t: &Term) -> Option<&Term> {
    match t {
        Fun("-", a) => inner(a),
        Fun(_, _) => Some(t),
        Bin(_, a, b) => inner(a).or_else(|| inner(b)),
        _ => None,
    }
}
fn family(out: &mut Report, name: &str, p: &[Q], values: &[Q], x: &str, complex: bool) -> Option<()> {
    let mut lines = vec![];
    for c in values {
        let rhs = image(name, c, complex)?;
        let rule = match name {
            "ln" | "log" => "Invert the principal logarithm",
            "exp" if complex => "Use the principal argument and every period",
            "exp" => "The real exponential is positive and strictly increasing",
            "sin" | "cos" | "tan" => "Use symmetry and all periods",
            _ => "Write the hyperbolic function in exponentials",
        };
        let arg = show(p, x);
        let converted = if rhs.is_empty() { "∅".into() } else { rhs.iter().map(|v| format!("{arg}={v}")).collect::<Vec<_>>().join("; ") };
        out.change(rule, Some(format!("{name}({arg})={c}")), Relation::Equivalent, converted);
        for v in rhs {
            let z = affine(p, &v);
            let line = format!("{x}={z}");
            if !lines.contains(&line) {
                lines.push(line);
            }
        }
    }
    let label = if complex { "Complex roots" } else { "Real roots" };
    let mut result = if lines.is_empty() { "∅".into() } else { lines.join("; ") };
    if !lines.is_empty() && (matches!(name, "sin" | "cos" | "tan") || complex && matches!(name, "exp" | "sinh" | "cosh" | "tanh")) {
        result.push_str(", k∈ℤ")
    }
    out.step(label, &result);
    out.finish(if lines.is_empty() { Status::Empty } else { Status::Complete }, label, result);
    Some(())
}
fn intersection(out: &mut Report, name: &str, p: &[Q], values: &[Q], bounds: (&str, &str)) -> Option<()> {
    use std::f64::consts::PI;
    let (a, b) = (bound(bounds.0).ok()?, bound(bounds.1).ok()?);
    if a >= b {
        return None;
    }
    let m = p[1].to_f64()?;
    let h = p[0].to_f64()?;
    let mut list = vec![];
    for v in values {
        let c = v.to_f64()?;
        let (offsets, period) = match name {
            "tan" => (vec![c.atan()], PI),
            "sin" if v.abs() <= q(1) => (if v.abs().is_one() { vec![c.asin()] } else { vec![c.asin(), PI - c.asin()] }, 2. * PI),
            "cos" if v.abs() <= q(1) => (if v.abs().is_one() { vec![c.acos()] } else { vec![c.acos(), -c.acos()] }, 2. * PI),
            _ => continue,
        };
        for offset in offsets {
            let start = (offset - h) / m;
            let step = period / m.abs();
            let lo = ((a - start) / step - 1e-12).ceil();
            let hi = ((b - start) / step + 1e-12).floor();
            if !lo.is_finite() || !hi.is_finite() || lo.abs() > 1e12 || hi.abs() > 1e12 || hi - lo > 4095. {
                return None;
            }
            for j in lo as i64..=hi as i64 {
                list.push(start + step * j as f64)
            }
        }
    }
    list.sort_by(f64::total_cmp);
    out.step("Intersection with the search interval", format!("N={}, [{},{}]", list.len(), bounds.0, bounds.1));
    out.interval = list;
    Some(())
}
pub(super) fn solve(out: &mut Report, l: &Term, r: &Term, x: &str, domain: Domain, bounds: (&str, &str)) -> Option<()> {
    for (a, b) in [(l, r), (r, l)] {
        if let (Some((numerator, denominator)), Some(value)) = (a.split('/'), b.constant()) {
            if value.is_zero() && numerator.constant().is_some_and(|c| !c.is_zero()) && denominator.poly(x).is_none() {
                out.step("Exclude denominator zeros before multiplying", format!("{denominator}≠0"));
                out.step("A zero fraction requires a zero numerator", format!("{numerator}≠0"));
                out.finish(Status::Empty, "No solutions", "∅");
                return Some(());
            }
        }
        if let (Some((base, arg)), Some(c)) = (a.split('^'), b.constant()) {
            if let (Some(base), Some(p)) = (base.constant(), arg.poly(x)) {
                if domain != Domain::Real && base.is_positive() && !base.is_one() && p.len() == 2 {
                    if c.is_zero() {
                        out.finish(Status::Empty, "No solutions", "∅");
                        return Some(());
                    }
                    out.change("Use a real logarithm for the positive base", Some(format!("{a}={b}")), Relation::Equivalent, format!("exp(({arg})ln({base}))={c}"));
                    if domain == Domain::Auto {
                        let real = if c.is_negative() {
                            "∅".into()
                        } else {
                            let y = (-32..=32).find(|j| base.pow(*j) == c).map_or_else(|| format!("ln({c})/ln({base})"), |j| j.to_string());
                            format!("{x}={}", affine(&p, &y))
                        };
                        out.step("Real roots", real);
                        out.enter_complex();
                    }
                    let y = image("exp", &c, true)?.pop()?;
                    out.step("Use the principal argument and every period", format!("({arg})ln({base})={y}"));
                    let z = affine(&p, &format!("({y})/ln({base})"));
                    out.finish(Status::Complete, "Complex roots", format!("{x}={z}, k∈ℤ"));
                    return Some(());
                }
            }
        }
    }
    if let (Some(a), Some(b)) = (l.fun("exp"), r.fun("exp")) {
        let p = combine(a.poly(x)?, b.poly(x)?, '-')?;
        if p.len() == 1 {
            if p[0].is_zero() {
                out.finish(Status::All, "Identity", if domain == Domain::Real { "ℝ" } else { "ℂ" })
            } else {
                out.step("Divide by the nonzero exponential", format!("exp({})≠1", p[0]));
                out.finish(Status::Empty, "No solutions", "∅")
            }
            return Some(());
        }
        if p.len() != 2 {
            return None;
        }
        out.change("Divide by the nonzero exponential", Some(format!("{l}={r}")), Relation::Equivalent, format!("exp({})=1", show(&p, x)));
        if domain != Domain::Complex {
            family(out, "exp", &p, &[q(1)], x, false)?;
        }
        if domain != Domain::Real {
            out.enter_complex();
            family(out, "exp", &p, &[q(1)], x, true)?;
        }
        return Some(());
    }
    let diff = bin('-', l.clone(), r.clone());
    let f = inner(&diff)?;
    let Fun(name, arg) = f else { return None };
    let p = arg.poly(x)?;
    if p.len() != 2 {
        return None;
    }
    let reduced = replace(&diff, f).poly("#")?;
    let mut values = quad(&reduced)?;
    values.dedup();
    // Existing homogeneous rules also count intersections with the real interval.
    if p[0].is_zero() && (l == f || r == f) {
        if *name == "exp" || *name == "ln" && domain != Domain::Complex {
            return None;
        }
    }
    if domain != Domain::Complex
        && matches!(*name, "sin" | "cos" | "tan")
        && p[0].is_zero()
        && values == [q(0)]
        && [(l, r), (r, l)].iter().any(|(a, b)| b.constant() == Some(q(0)) && (*a == f || a.power().is_some_and(|(base, n)| base == f && n > 0)))
    {
        return None;
    }
    for v in &values {
        image(name, v, false)?;
    }
    if l != f && r != f {
        let t = if x == "t" { "u" } else { "t" };
        out.step("Substitute the repeated function", format!("{t}={f}, {}=0", show(&reduced, t)));
        out.step("Undo the substitution", values.iter().map(|v| format!("{f}={v}")).collect::<Vec<_>>().join("; "));
    }
    if domain != Domain::Complex {
        family(out, name, &p, &values, x, false)?;
    }
    if domain != Domain::Complex && matches!(*name, "sin" | "cos" | "tan") {
        intersection(out, name, &p, &values, bounds);
    }
    let more = match *name {
        "sin" | "cos" => values.iter().any(|c| c.abs() > q(1)),
        "sinh" | "cosh" | "tanh" | "exp" => true,
        _ => false,
    };
    if domain == Domain::Complex || domain == Domain::Auto && more {
        out.enter_complex();
        family(out, name, &p, &values, x, true)?;
    }
    Some(())
}
