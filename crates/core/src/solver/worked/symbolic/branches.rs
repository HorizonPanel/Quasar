//! Split a problem into exact subgoals. Commit only after every branch
//! has been solved. Polynomial substitution is valid over both R and C.
use super::*;
fn replace(t: &Term, u: &Term, z: &Term) -> Term {
    if t == u {
        return z.clone();
    }
    match t {
        Bin(k, a, b) => bin(*k, replace(a, u, z), replace(b, u, z)),
        Fun(n, a) => fun(n, replace(a, u, z)),
        _ => t.clone(),
    }
}
fn collect<'a>(t: &'a Term, terms: &mut Vec<&'a Term>) {
    if let Bin(_, a, b) = t {
        terms.push(t);
        collect(a, terms);
        collect(b, terms)
    }
}
pub(super) fn substitute(t: &Term, x: &str, domain: Domain) -> Option<Report> {
    let mut terms = vec![];
    collect(t, &mut terms);
    let z = if x == "t" { "u" } else { "t" };
    let mut seen = std::collections::HashSet::new();
    for &u in &terms {
        if stopped() || seen.len() >= 12 {
            break;
        }
        if terms.iter().filter(|v| **v == u).count() < 2 || !seen.insert(u) {
            continue;
        }
        let Some(p) = u.poly(x).filter(|p| p.len() == 3) else { continue };
        let Some(reduced) = replace(t, u, &Symbol(z.into())).poly(z) else { continue };
        let Some(mut vals) = quad(&reduced) else { continue };
        vals.sort();
        vals.dedup();
        let mut out = Report { domain: if domain == Domain::Complex { Domain::Complex } else { Domain::Real }, ..Default::default() };
        out.step("Substitute a repeated expression", format!("{z}={u}, {}=0", show(&reduced, z)));
        let mut real = vec![];
        let mut complex = vec![];
        for v in vals {
            if !at(&reduced, &v).is_zero() {
                return None;
            }
            out.step("Undo the substitution", format!("{z}={v}, {u}={v}"));
            let mut sub = p.clone();
            sub[0] -= &v;
            rules::split(&mut out, &sub, x, &mut real, &mut complex, 1)?;
            out.check(format!("{}=0", at(&reduced, &v)));
        }
        rules::finish(&mut out, domain, real, complex);
        return Some(out);
    }
    None
}
fn affine_abs(t: &Term, x: &str, points: &mut Vec<Q>) -> Option<()> {
    match t {
        Fun("abs", a) => {
            let p = a.poly(x)?;
            if p.len() != 2 {
                return None;
            }
            points.push(-&p[0] / &p[1]);
        }
        Bin('+' | '-', a, b) => {
            affine_abs(a, x, points)?;
            affine_abs(b, x, points)?;
        }
        Bin('*', a, b) if a.constant().is_some() => affine_abs(b, x, points)?,
        Bin('*', a, b) if b.constant().is_some() => affine_abs(a, x, points)?,
        _ => {
            if t.poly(x)?.len() > 2 {
                return None;
            }
        }
    }
    Some(())
}
fn unfold(t: &Term, x: &str, v: &Q) -> Option<Term> {
    Some(match t {
        Fun("abs", a) => {
            if at(&a.poly(x)?, v).is_negative() {
                Fun("-", a.clone())
            } else {
                *a.clone()
            }
        }
        Bin(k, a, b) => bin(*k, unfold(a, x, v)?, unfold(b, x, v)?),
        _ => t.clone(),
    })
}
fn absolute(t: &Term, x: &str) -> Option<Report> {
    let mut points = vec![];
    affine_abs(t, x, &mut points)?;
    if !(2..=12).contains(&points.len()) {
        return None;
    }
    points.sort();
    points.dedup();
    let mut out = Report { domain: Domain::Real, ..Default::default() };
    let mut roots = vec![];
    for i in 0..=points.len() {
        let lo = i.checked_sub(1).map(|j| &points[j]);
        let hi = points.get(i);
        let v = super::sample(lo, hi);
        let p = unfold(t, x, &v)?.poly(x)?;
        let interval = super::interval(lo, hi, true, true);
        out.step("Resolve absolute values on a sign interval", format!("{x}∈{interval}, {}=0", show(&p, x)));
        if p.len() == 1 {
            if p[0].is_zero() {
                return None;
            }
            continue;
        }
        let r = -&p[0] / &p[1];
        if lo.is_some_and(|l| &r < l) || hi.is_some_and(|h| &r > h) {
            continue;
        }
        if !at(&unfold(t, x, &r)?.poly(x)?, &r).is_zero() {
            return None;
        }
        out.check(format!("{x}={r}, {}=0", show(&unfold(t, x, &r)?.poly(x)?, x)));
        roots.push(r.to_string())
    }
    out.roots(roots, false);
    Some(out)
}
fn logarithms(a: &Term, b: &Term, x: &str) -> Option<Report> {
    let Bin(op @ ('+' | '-'), u, v) = a else { return None };
    let (u, v) = (u.fun("ln")?, v.fun("ln")?);
    let k = if b.constant() == Some(q(0)) { q(1) } else { b.fun("ln")?.constant()? };
    if !k.is_positive() {
        return None;
    }
    let (p, d) = (u.poly(x)?, v.poly(x)?);
    let poly = if *op == '+' { combine(multiply(&p, &d)?, vec![k.clone()], '-')? } else { combine(p.clone(), multiply(&d, std::slice::from_ref(&k))?, '-')? };
    let mut out = Report { domain: Domain::Real, ..Default::default() };
    out.step("Both logarithm arguments must be positive", format!("{u}>0, {v}>0, {k}>0"));
    out.step("Combine logarithms on their domain", format!("{}=0", show(&poly, x)));
    let mut roots = vec![];
    for z in quad(&poly)? {
        let (l, r) = (at(&p, &z), at(&d, &z));
        out.check(format!("{x}={z}, {u}={l}, {v}={r}"));
        if l.is_positive() && r.is_positive() {
            roots.push(z.to_string())
        }
    }
    out.roots(roots, false);
    Some(out)
}
fn unique(t: &Term, x: &str) -> Option<Report> {
    // Sum of increasing terms with a strictly positive derivative.
    let Bin('-', lhs, rhs) = t else { return None };
    let (a, b) = lhs.split('+')?;
    let (e, p) = if let Some(e) = exponential(a) { (e, b.poly(x)?) } else { (exponential(b)?, a.poly(x)?) };
    let h = e.poly(x)?;
    if h.len() != 2 || !h[1].is_positive() {
        return None;
    }
    let dp = derivative(&p);
    if dp.iter().enumerate().any(|(i, c)| c.is_negative() || i % 2 != 0 && !c.is_zero()) {
        return None;
    }
    let v = -&h[0] / &h[1];
    let c = rhs.constant()?;
    if at(&p, &v) + q(1) != c {
        return None;
    }
    let mut out = Report { domain: Domain::Real, ..Default::default() };
    out.step("Prove strict monotonicity", format!("f′({x})={}+({})·exp({e})>0", show(&dp, x), h[1]));
    out.check(format!("{x}={v}, exp(0)=1, {}+1={c}", at(&p, &v)));
    out.roots(vec![v.to_string()], false);
    Some(out)
}
pub(in crate::solver::worked) fn solve(l: &Term, r: &Term, x: &str, domain: Domain) -> Option<Report> {
    let t = bin('-', l.clone(), r.clone());
    if let Some(p) = substitute(&t, x, domain) {
        return Some(p);
    }
    if let Some(proof) = lambert(l, r, x, domain).or_else(|| lambert(r, l, x, domain)) {
        return Some(proof);
    }
    if domain == Domain::Complex {
        return None;
    }
    let mut proof = harmonic(l, r, x).or_else(|| harmonic(r, l, x)).or_else(|| absolute(&t, x)).or_else(|| logarithms(l, r, x)).or_else(|| logarithms(r, l, x)).or_else(|| unique(&t, x))?;
    proof.real_only(domain);
    Some(proof)
}

fn exponential(t: &Term) -> Option<&Term> {
    if let Some((Symbol(s), v)) = t.split('^') {
        if s == "e" {
            return Some(v);
        }
    }
    t.fun("exp")
}
fn lambert(l: &Term, r: &Term, x: &str, domain: Domain) -> Option<Report> {
    let (a, b) = l.split('*')?;
    let (arg, f) = if let Some(u) = exponential(a) { (u, b) } else { (exponential(b)?, a) };
    let p = arg.poly(x)?;
    let [h, k] = p.as_slice() else { return None };
    if f.poly(x)?.len() != 2 {
        return None;
    }
    let scale = normal::ratio(arg, f)?;
    if scale.is_zero() {
        return None;
    }
    let c = r.constant()? * scale;
    if c.is_zero() {
        return None;
    }
    let mut out = Report { domain: if domain == Domain::Complex { Domain::Complex } else { Domain::Real }, ..Default::default() };
    out.step("Reduce to the defining equation of Lambert W", format!("u={arg}, u·exp(u)={c}"));
    let undo = |j: &str| format!("(W_({j})({c})-({h}))/({k})");
    if domain == Domain::Complex {
        out.step("Undo the substitution", format!("u=W_k({c}), k∈ℤ"));
        out.finish(Status::Complete, "Complex roots", format!("{} , k∈ℤ", undo("k")));
    } else {
        let mut roots = vec![];
        if c.is_positive() {
            out.step("Select the real branches of Lambert W", format!("{c}>0, u=W_0({c})"));
            roots.push(undo("0"));
        } else if &c * q(3) >= q(-1) {
            out.step("Select the real branches of Lambert W", format!("e<3, -1/e<{c}<0, k∈{{-1,0}}"));
            roots.extend([undo("-1"), undo("0")]);
        } else if &c * q(2) <= q(-1) {
            out.step("Select the real branches of Lambert W", format!("e>2, {c}<-1/e≤u·exp(u)"));
        } else {
            return None;
        }
        out.roots(roots, false);
        out.real_only(domain);
    }
    Some(out)
}
fn harmonic(l: &Term, r: &Term, x: &str) -> Option<Report> {
    let Bin(op @ ('+' | '-'), u, v) = l else { return None };
    fn scaled(t: &Term) -> Option<(Q, &Term)> {
        if let Some((a, b)) = t.split('*') {
            if let Some(c) = a.constant() {
                return Some((c, b));
            }
            return Some((b.constant()?, a));
        }
        Some((q(1), t))
    }
    let (a, s) = scaled(u)?;
    let (mut b, c) = scaled(v)?;
    if *op == '-' {
        b = -b
    }
    let (a, b, s, c) = if s.fun("sin").is_some() { (a, b, s, c) } else { (b, a, c, s) };
    let arg = s.fun("sin")?;
    if c.fun("cos")? != arg || a.is_zero() || b.is_zero() {
        return None;
    }
    let p = arg.poly(x)?;
    let [h, k] = p.as_slice() else { return None };
    let d = r.constant()?;
    let radius = &a * &a + &b * &b;
    let phi = format!("atan({})", b / &a);
    let mut out = Report { domain: Domain::Real, ..Default::default() };
    let sign = if a.is_positive() { "" } else { "-" };
    out.step("Combine harmonics of the same frequency", format!("φ={phi}, {l}={sign}√({radius})·sin({arg}+φ)"));
    out.step("Check the range of sine", format!("|sin({arg}+φ)|≤1, ({d})²={}", &d * &d));
    if &d * &d > radius {
        out.roots(vec![], false)
    } else {
        let angle = format!("asin(({})/√({radius}))", if a.is_positive() { d } else { -d });
        out.step("Undo the substitution", format!("{arg}+φ=(-1)^n·{angle}+π·n, n∈ℤ"));
        out.finish(Status::Complete, "Real roots", format!("{x}=((-1)^n·{angle}+π·n-({h})-{phi})/({k}), n∈ℤ"));
    }
    Some(out)
}
