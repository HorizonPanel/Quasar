use super::*;
use std::collections::BTreeMap;
// Sorted monomials keep cancellations exact before we decide which cases exist.
type Poly = BTreeMap<String, Q>;
fn product(a: &Poly, b: &Poly) -> Option<Poly> {
    if a.len() * b.len() > 512 || stopped() {
        return None;
    }
    let mut p = Poly::new();
    for (u, c) in a {
        for (v, d) in b {
            let mut key = format!("{u}{v}").into_bytes();
            if key.len() > 48 {
                return None;
            }
            key.sort_unstable();
            *p.entry(String::from_utf8(key).ok()?).or_default() += c * d;
        }
    }
    limited(p)
}
fn limited(mut p: Poly) -> Option<Poly> {
    p.retain(|_, v| !v.is_zero());
    (p.len() <= 128 && p.values().all(|v| v.numer().bits() + v.denom().bits() <= 1024)).then_some(p)
}
fn expand(t: &Term) -> Option<Poly> {
    use Term::*;
    let one = || Poly::from([(String::new(), q(1))]);
    match t {
        Num(c) => limited(Poly::from([(String::new(), c.clone())])),
        Symbol(x) => Some(Poly::from([(x.clone(), q(1))])),
        Fun("-", a) => Some(expand(a)?.into_iter().map(|(k, c)| (k, -c)).collect()),
        Bin(op, a, b) => {
            let mut p = expand(a)?;
            match op {
                '+' | '-' => {
                    for (k, v) in expand(b)? {
                        *p.entry(k).or_default() += if *op == '+' { v } else { -v }
                    }
                    limited(p)
                }
                '*' => product(&p, &expand(b)?),
                '/' => {
                    let d = b.constant()?;
                    if d.is_zero() {
                        return None;
                    }
                    for v in p.values_mut() {
                        *v /= &d
                    }
                    limited(p)
                }
                '^' => {
                    let (_, n) = t.power()?;
                    if !(1..=24).contains(&n) {
                        return None;
                    }
                    (0..n).try_fold(one(), |acc, _| product(&acc, &p))
                }
                _ => None,
            }
        }
        _ => None,
    }
}
fn show_coeff(p: &Poly) -> String {
    let mut s = String::new();
    for (m, v) in p.iter().rev() {
        if v.is_negative() {
            s.push('-')
        } else if !s.is_empty() {
            s.push('+')
        }
        if m.is_empty() || !v.abs().is_one() {
            s.push_str(&v.abs().to_string())
        }
        let mut letters = m.chars().peekable();
        while let Some(c) = letters.next() {
            s.push(c);
            let mut n = 1;
            while letters.peek() == Some(&c) {
                letters.next();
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
        s
    }
}
pub(super) fn solve(out: &mut Report, l: &Term, r: &Term, x: &str, domain: Domain) -> Option<()> {
    let p = expand(&bin('-', l.clone(), r.clone()))?;
    let mut parts = [Poly::new(), Poly::new(), Poly::new()];
    for (key, v) in &p {
        parts.get_mut(key.matches(x).count())?.insert(key.replace(x, ""), v.clone());
    }
    let constant = |i: usize| parts[i].keys().all(String::is_empty);
    if (0..3).all(constant) {
        let mut coeff = parts.map(|p| p.get("").cloned().unwrap_or_default()).to_vec();
        while coeff.len() > 1 && coeff.last()?.is_zero() {
            coeff.pop();
        }
        return rules::polynomial(out, coeff, x, domain);
    }
    let [c, b, a] = parts.each_ref().map(show_coeff);
    out.step("Expand and collect like terms", format!("{}=0", show_coeff(&p)));
    let mut cases = vec![];
    let mut prefix = String::new();
    let mut add = |out: &mut Report, label, condition: String, result: String| {
        let line = format!("{condition} ⇒ {result}");
        out.step(label, &line);
        cases.push(line);
    };
    if a != "0" {
        out.step("Compute the discriminant", format!("D=({b})²-4·({a})·({c})"));
        let roots = format!("{x}=(-({b})±√(D))/(2·({a}))");
        if domain == Domain::Complex {
            add(out, "Use the quadratic formula", format!("{a} ≠ 0"), roots);
        } else {
            add(out, "Use the quadratic formula", format!("{a} ≠ 0, D>0"), roots);
            add(out, "Multiplicity", format!("{a} ≠ 0, D=0"), format!("{x}=-({b})/(2·({a})), m=2"));
            add(out, "No real roots", format!("{a} ≠ 0, D<0"), "∅".into());
        }
        prefix = format!("{a}=0, ");
    }
    if a == "0" || !constant(2) {
        if b != "0" {
            add(out, "Divide by the coefficient", format!("{prefix}{b} ≠ 0"), format!("{x}=-({c})/({b})"));
            prefix.push_str(&format!("{b}=0, "));
        }
        if b == "0" || !constant(1) {
            let space = if domain == Domain::Complex { "ℂ" } else { "ℝ" };
            add(out, "Check the constant term", format!("{prefix}{c}=0"), format!("{x}∈{space}"));
            add(out, "Check the constant term", format!("{prefix}{c}≠0"), "∅".into());
        }
    }
    out.finish(Status::Complete, "Parameter cases", cases.join("; "));
    out.real_only(domain);
    Some(())
}
