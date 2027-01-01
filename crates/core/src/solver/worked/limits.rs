use super::super::{BOUNDS, INVALID, PARAM};
use super::*;
mod chain;
pub(super) mod exact;
mod hopital;
pub(super) mod series;
use series::{Local, Work};

fn advanced(out: &mut Report, local: &Local<'_>, n: &Term, d: &Term) -> Option<()> {
    let mut work = Work::default();
    let num = local.expand(n, &mut work, 0);
    let den = local.expand(d, &mut work, 0);
    let ratio = num.as_ref().zip(den.as_ref()).and_then(|(a, b)| a.div(b));
    if work.cancellation || ratio.is_none() {
        if let Some((steps, value)) = local.hopital(n, d) {
            out.step("Choose a local variable", local.substitution());
            for (name, formula) in steps {
                out.step(name, formula)
            }
            answer(out, value);
            return Some(());
        }
    }
    let (a, b, r) = (num?, den?, ratio?);
    let power = r.order;
    if power <= 0 {
        r.first()?;
    }
    out.step("Choose a local variable", local.substitution());
    if work.cancellation {
        out.step("Cancellation requires Taylor expansion", format!("f={n}, g={d}"));
        out.step("Expand the numerator with remainder", format!("f={}", a.describe()));
        out.step("Expand the denominator with remainder", format!("g={}", b.describe()));
    } else {
        let mut seen = std::collections::BTreeSet::new();
        for rule in work.rules {
            if seen.insert(rule.clone()) {
                out.step("Check the inner limit and use the local equivalent", rule)
            }
        }
    }
    out.step("Check the denominator near the point", format!("({d})∼({})·h^({})≠0", b.first()?, b.order));
    if work.cancellation || r.first().is_none() {
        out.step("Divide the local expansions", format!("({n})/({d})={}", r.describe()));
    } else {
        let coeff = r.first()?;
        let main = if power == 0 { coeff.to_string() } else { format!("({coeff})·h^({power})") };
        out.step("Compare the leading powers", format!("({n})/({d})∼{main}"));
    }
    if let Some(v) = r.value() {
        answer(out, v.to_string());
        return Some(());
    }
    let negative = r.first()?.is_negative();
    let right = sign(negative);
    let left = sign(negative ^ (power % 2 != 0));
    if let Some(neg) = local.inf {
        answer(out, if neg { left } else { right });
        return Some(());
    }
    if local.side != "+" {
        out.step("Left-hand limit", format!("h→0⁻ ⇒ {left}"))
    }
    if local.side != "-" {
        out.step("Right-hand limit", format!("h→0⁺ ⇒ {right}"))
    }
    if local.side.is_empty() && left != right {
        out.finish(Status::Empty, "Limit does not exist", format!("{left}≠{right}"))
    } else {
        answer(out, if local.side == "-" { left } else { right })
    }
    Some(())
}
fn direction(point: &str, side: &str) -> Result<(&'static str, &'static str), &'static str> {
    match side {
        "" | "both" if !point.is_empty() => Ok(("", "")),
        "+" | "right" | "⁺" => Ok(("+", "⁺")),
        "-" | "left" | "⁻" => Ok(("-", "⁻")),
        _ => Err(BOUNDS),
    }
}
fn leading(mut p: P, a: &Q) -> Option<(i32, Q)> {
    for i in 0..=32 {
        let v = at(&p, a);
        if !v.is_zero() {
            return Some((i, v));
        }
        if p.len() == 1 {
            break;
        }
        p = divide(&p, &[-a, q(1)])?.0;
    }
    None
}
fn sign(negative: bool) -> &'static str {
    if negative {
        "−∞"
    } else {
        "+∞"
    }
}
fn answer(out: &mut Report, value: impl Into<String>) {
    out.finish(Status::Complete, "Function limit", value)
}
fn unknown(out: &mut Report) {
    out.finish(Status::Unknown, "No applicable limit rule", "?")
}
pub(super) fn solve(out: &mut Report, [src, params, x, point, side]: [&str; 5]) -> Result<(), &'static str> {
    let id = index(x)?;
    let (point, side) = if side.is_empty() && point.ends_with(['+', '-', '⁺', '⁻']) { point.split_at(point.char_indices().last().unwrap().0) } else { (point, side) };
    let (side, suffix) = direction(point, side)?;
    let inf = match point {
        "∞" | "inf" | "+∞" | "+inf" => Some(false),
        "-∞" | "-inf" | "−∞" => Some(true),
        _ => None,
    };
    if inf.is_some() && !side.is_empty() {
        return Err(BOUNDS);
    }
    let point = match inf {
        Some(true) => "-∞",
        Some(false) => "∞",
        _ => point,
    };
    out.step("Original problem", format!("lim_({x}→{point}{suffix}) ({src})"));
    let (_, values, mask) = query::bindings(params, 1 << id).ok_or(PARAM)?;
    if inf == Some(false) && exact::stolz(out, src, x, &values, mask).is_some() {
        return Ok(());
    }
    let f = Formula::exact(src).ok_or(INVALID)?;
    if f.variables & !mask != 0 {
        return Err(PARAM);
    }
    if !params.is_empty() {
        out.step("Substitute parameters", params)
    }
    let term = Term::parse(&f, &values).ok_or(INVALID)?;
    let a = if inf.is_none() {
        let g = Formula::exact(point).ok_or(BOUNDS)?;
        if g.variables & !(mask & !(1 << id)) != 0 {
            return Err(BOUNDS);
        }
        let Some(v) = Term::parse(&g, &values).and_then(|v| v.constant()) else {
            unknown(out);
            return Ok(());
        };
        v
    } else {
        q(0)
    };
    if inf.is_none() && a.is_zero() && side == "+" && exact::puiseux(out, &term, x).is_some() {
        return Ok(());
    }
    if let Some((u, v)) = term.split('*') {
        for (factor, osc) in [(u, v), (v, u)] {
            let Term::Fun("sin" | "cos", arg) = osc else { continue };
            let Some((p, d)) = arg.split('/') else { continue };
            if p.poly(x).is_none() || !d.poly(x).is_some_and(|p| p.iter().any(|c| !c.is_zero())) {
                continue;
            }
            // A nonzero polynomial has isolated zeros, so this bounded
            // factor is defined in a deleted neighbourhood on either side.
            let local = Local { x, a: &a, inf, side };
            if let Some(s) = local.series(factor).filter(|s| s.value().is_some_and(|c| c.is_zero())) {
                out.step("Squeeze a bounded numerator", format!("{d}≠0, |{osc}|≤1"));
                out.step("Expand the vanishing factor", format!("{}={}", factor, s.describe()));
                out.step("Use the squeeze theorem", format!("0≤|{term}|≤|{factor}|→0"));
                answer(out, "0");
                return Ok(());
            }
        }
    }
    let one = Term::Num(q(1));
    let (n, d) = term.split('/').unwrap_or((&term, &one));
    if d.poly(x).is_none() || n.poly(x).is_none() {
        let local = Local { x, a: &a, inf, side };
        if chain::solve(out, &local, &term) {
            return Ok(());
        }
        if stopped() {
            return Ok(());
        }
    }
    let Some(den) = d.poly(x) else {
        unknown(out);
        return Ok(());
    };
    if den.iter().all(Zero::is_zero) {
        return Err(INVALID);
    }
    if let Some(arg) = n.fun("sin").and_then(|v| v.poly(x)) {
        if inf.is_some() && den.len() > 1 {
            out.step("Squeeze a bounded numerator", format!("|sin({})|≤1, |{d}|→∞", show(&arg, x)));
            answer(out, "0");
            return Ok(());
        }
        if inf.is_none() && at(&arg, &a).is_zero() && !arg.iter().all(Zero::is_zero) {
            if let (Some((u, b)), Some((v, c))) = (leading(arg.clone(), &a), leading(den.clone(), &a)) {
                if u >= v {
                    out.step("Use the standard sine limit", "lim_(u→0) sin(u)/u=1");
                    out.step("Compare orders of vanishing", format!("m={u}, n={v}"));
                    answer(out, if u > v { "0".into() } else { (b / c).to_string() });
                    return Ok(());
                }
            }
        }
        if inf.is_some() && arg.len() > 1 && den.len() == 1 {
            out.step("Different subsequences have different limits", "sin(u)=±1, u=2πk±π/2");
            out.finish(Status::Empty, "Limit does not exist", "∄");
            return Ok(());
        }
    }
    let Some(num) = n.poly(x) else {
        unknown(out);
        return Ok(());
    };
    if num.iter().all(Zero::is_zero) {
        out.step("Check the constant term", "0=0");
        answer(out, "0");
        return Ok(());
    }
    if let Some(negative) = inf {
        let power = num.len() as i32 - den.len() as i32;
        let ratio = num.last().unwrap() / den.last().unwrap();
        out.step("Compare the leading powers", format!("({n})/({d}) ∼ ({ratio})·{x}^({power})"));
        answer(
            out,
            if power < 0 {
                "0".into()
            } else if power == 0 {
                ratio.to_string()
            } else {
                sign(ratio.is_negative() ^ (negative && power % 2 != 0)).into()
            },
        );
        return Ok(());
    }
    let (Some((m, b)), Some((k, c))) = (leading(num, &a), leading(den, &a)) else {
        unknown(out);
        return Ok(());
    };
    let ratio = &b / &c;
    if k == 0 {
        out.step("Substitute at a point of continuity", format!("{x}={a}, {d}≠0"));
    } else {
        out.step("Compare orders of vanishing", format!("m={m}, n={k}, ({n})/({d}) ∼ ({ratio})·({x}-({a}))^({})", m - k));
    }
    if m >= k {
        answer(out, if m > k { "0".into() } else { ratio.to_string() });
        return Ok(());
    }
    let right = sign(ratio.is_negative());
    let left = sign(ratio.is_negative() ^ ((k - m) % 2 != 0));
    if side != "+" {
        out.step("Left-hand limit", format!("{x}→{a}⁻ ⇒ {left}"))
    }
    if side != "-" {
        out.step("Right-hand limit", format!("{x}→{a}⁺ ⇒ {right}"))
    }
    if side.is_empty() && left != right {
        out.finish(Status::Empty, "Limit does not exist", format!("{left}≠{right}"))
    } else {
        answer(out, if side == "-" { left } else { right })
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn scenarios() {
        let run = |s| query::solve([s, "", "", "-10", "10"], Domain::Auto, None, Default::default());
        for (s, value) in [
            ("integral(sin(2*i),i,0,π/2)", "1"),
            ("∫(sin(x),x,0,π)", "2"),
            ("∑(i²,i,1,10)", "385"),
            ("i²", "-1"),
            ("i²;i=5", "25"),
            ("lim(sin(x)/x,x,0)", "1"),
            ("lim(1/x,x,0-)", "−∞"),
            ("lim(1/x,x,0⁻)", "−∞"),
            ("lim(1/x,x,0⁺)", "+∞"),
            ("lim(λ/x,x,-∞);λ=2", "0"),
            ("lim(x^2,x,-∞)", "+∞"),
            ("lim(i²,i,5)", "25"),
            ("lim(1/(x-2)^2,x,2)", "+∞"),
            ("lim(sin(3*x)/x,x,0)", "3"),
            ("lim(sin(x)/x,x,∞)", "0"),
            ("limit(1/x,x,0,right)", "+∞"),
            ("lim(1/x,x,∞)", "0"),
            ("lim((x²-1)/(x-1),x,1)", "2"),
            ("lim(1/i,i,-∞)", "0"),
            ("λ²; λ=3", "9"),
            ("λ+1=4", "{3}"),
            ("x=i", "{i}"),
            ("solve(i=2,i)", "{2}"),
        ] {
            assert_eq!(run(s).value, value, "{s}");
        }
        assert_eq!(run("lim(1/x,x,0)").answer, "Limit does not exist");
        assert_eq!(run("lim(exp(x)/x,x,0)").status, Status::Empty);
        assert_eq!(run("lim(exp(1/x),x,0)").status, Status::Unknown);
    }
}

#[cfg(test)]
mod symbolic_tests {
    use super::*;
    fn run(s: &str) -> Report {
        query::solve([s, "", "", "-10", "10"], Domain::Auto, None, Default::default())
    }
    #[test]
    fn composed_equivalents() {
        for (src, want) in [
            ("lim(tan(sin(3*x))/x,x,0)", "3"),
            ("lim(tan(sqrt(x))/sqrt(x),x,0+)", "1"),
            ("lim((1-cos(abs(x)))/abs(x)^2,x,0)", "1/2"),
            ("lim(ln(1+exp(-x))/exp(-x),x,∞)", "1"),
            ("lim(sin(x^20)/x^20,x,0)", "1"),
            ("lim(asin((x-2)/(x+1))/(x-2),x,2)", "1/3"),
            ("lim(arctan(ln(1+x^2))/x^2,x,0)", "1"),
            ("lim((1-cos(sin(2*x)))/x^2,x,0)", "2"),
            ("lim(ln(1+tan(x))/sin(3*x),x,0)", "1/3"),
            ("lim((exp(sin(x))-1)/tan(x),x,0)", "1"),
            ("lim((e^(2*x)-1)/x,x,0)", "2"),
            ("lim(((1+sin(x))^(3/2)-1)/x,x,0)", "3/2"),
            ("lim((sqrt(1+x)-1)/x,x,0)", "1/2"),
            ("lim(((1+x)^a-1)/x,x,0);a=-3", "-3"),
            ("lim(x*ln(1+2/x),x,∞)", "2"),
            ("lim((1-cos(1/x))*x^2,x,-∞)", "1/2"),
            ("lim(tan(x)/x^2,x,0-)", "−∞"),
            ("lim(ln(1+x)/x^2,x,0+)", "+∞"),
        ] {
            let r = run(src);
            assert_eq!(r.value, want, "{src} {r:?}");
            assert!(!r.approximate);
        }
    }
    #[test]
    fn derivatives_and_cancellation() {
        for (src, want, count) in [
            ("lim((sin(x)-x)/x^3,x,0)", "-1/6", 3),
            ("lim((exp(x)-1-x)/x^2,x,0)", "1/2", 2),
            ("lim(ln(x)/x,x,∞)", "0", 1),
            ("lim(ln(x)/ln(2*x),x,∞)", "1", 1),
            ("lim(x*ln(x),x,0+)", "0", 1),
            ("lim(x^2/exp(x),x,∞)", "0", 2),
        ] {
            let r = run(src);
            assert_eq!(r.value, want, "{src} {r:?}");
            assert_eq!(r.steps.iter().filter(|s| s.rule == "Apply L'Hopital's rule").count(), count, "{src} {r:?}");
        }
        for (src, want) in [
            ("lim((sin(x)-x+x^3/6)/x^5,x,0)", "1/120"),
            ("lim((atan(x)-x+x^3/3)/x^5,x,0)", "1/5"),
            ("lim((asin(x)-x-x^3/6)/x^5,x,0)", "3/40"),
            ("lim((cos(x)-1+x^2/2-x^4/24)/x^6,x,0)", "-1/720"),
            ("lim((tan(x)-x-x^3/3)/x^5,x,0)", "2/15"),
        ] {
            let r = run(src);
            assert_eq!(r.value, want, "{src} {r:?}");
            assert!(r.steps.iter().any(|s| s.rule == "Cancellation requires Taylor expansion"));
        }
    }
    #[test]
    fn refuses_unproven_steps() {
        for s in ["lim(tan(sqrt(x))/sqrt(x),x,0-)", "lim(ln(-x)/x,x,∞)", "lim(ln(x)/x,x,-∞)", "lim(asin(1+x)/x,x,0)", "lim(sin(x)/(x-x),x,0)", "lim((sin(x)-x)/(x-x),x,0)", "lim(tan(1/x),x,0)"] {
            let r = run(s);
            assert!(!matches!(r.status, Status::Complete | Status::Empty), "{s} {r:?}");
            assert!(!r.steps.iter().any(|s| s.rule == "Apply L'Hopital's rule"));
        }
    }
}
