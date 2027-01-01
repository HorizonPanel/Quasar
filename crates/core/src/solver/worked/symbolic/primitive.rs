//! Candidate antiderivatives are accepted only after an exact derivative
//! check in the rational function ring, including any change of variable.
use super::*;
use engine::{Line, Measure, Queue};
impl Measure for Term {
    fn weight(&self) -> (usize, usize) {
        (engine::size(self), self.to_string().len())
    }
}
fn scale(c: Q, f: Term) -> Term {
    if c.is_one() {
        f
    } else {
        bin('*', Num(c), f)
    }
}
fn pow(a: Term, n: i64) -> Term {
    bin('^', a, Num(q(n)))
}
fn log(t: Term) -> Term {
    fun("ln", fun("abs", t))
}
fn candidates(t: &Term, x: &str, queue: &mut Queue<Term>) {
    if stopped() || queue.seen.len() >= engine::STATES {
        return;
    }
    let mut put = |f: Term, u: &Term| queue.push(f, None, vec![("Substitute the inner function", format!("u={u}"))], 0);
    match t {
        Fun(name, a) => {
            let u = *a.clone();
            match *name {
                "exp" | "sinh" | "cosh" | "sin" | "cos" => {
                    let other = match *name {
                        "sin" => "cos",
                        "cos" => "sin",
                        "sinh" => "cosh",
                        "cosh" => "sinh",
                        _ => "exp",
                    };
                    put(fun(other, u), a)
                }
                "ln" => put(bin('-', bin('*', u.clone(), t.clone()), u), a),
                "tan" => put(log(fun("cos", u)), a),
                _ => (),
            }
            candidates(a, x, queue);
        }
        Bin(op, a, b) => {
            if *op == '/' {
                put(log(*b.clone()), b);
                if let Some((u, v)) = b.split('+') {
                    for (c, z) in [(u, v), (v, u)] {
                        if c.constant() == Some(q(1)) {
                            if let Some((s, 2)) = z.power() {
                                put(fun("atan", s.clone()), s)
                            }
                        }
                    }
                }
                if let Some((base, n)) = b.power().filter(|(_, n)| (2..=16).contains(n)) {
                    put(bin('/', Num(q(1)), pow(base.clone(), (n - 1) as i64)), base);
                }
            }
            if *op == '^' {
                if let Some((base, n)) = t.power().filter(|(_, n)| (-16..=15).contains(n)) {
                    let f = if n == -1 { log(base.clone()) } else { pow(base.clone(), n as i64 + 1) };
                    put(f, base)
                } else if matches!(a.as_ref(),Symbol(s)if s=="e") {
                    put(t.clone(), b)
                }
            }
            candidates(a, x, queue);
            candidates(b, x, queue);
        }
        Symbol(s) if s == x => put(pow(t.clone(), 2), t),
        _ => (),
    }
}
fn slope(t: &Term, x: &str) -> Option<Q> {
    let p = t.poly(x)?;
    (p.len() == 2).then(|| p[1].clone())
}
fn parts(t: &Term, x: &str, queue: &mut Queue<Term>) -> Option<()> {
    let (a, b) = t.split('*')?;
    for (w, f) in [(a, b), (b, a)] {
        let Fun(name @ ("exp" | "sin" | "cos"), u) = f else { continue };
        let Some(k) = slope(u, x) else { continue };
        if let Some(mut p) = w.poly(x) {
            let mut pieces = vec![];
            let mut steps = vec![];
            let mut name = *name;
            while !p.iter().all(Zero::is_zero) {
                if stopped() || pieces.len() >= engine::DEPTH {
                    return None;
                }
                let c = q(if name == "sin" { -1 } else { 1 }) / &k;
                name = match name {
                    "sin" => "cos",
                    "cos" => "sin",
                    _ => "exp",
                };
                let v = scale(c.clone(), Fun(name, u.clone()));
                steps.push(("Integrate by parts and lower the degree", format!("∫u dv=uv-∫v du, u={}, v={v}", show(&p, x))));
                pieces.push(bin('*', routes::poly_term(&p, x), v));
                p = derivative(&p).into_iter().map(|z| -z * &c).collect();
            }
            queue.push(pieces.into_iter().reduce(|l, r| bin('+', l, r))?, None, steps, 2);
        } else if let Some(z) = w.fun("exp").filter(|_| *name != "exp") {
            let h = slope(z, x)?;
            let other = if *name == "sin" { "cos" } else { "sin" };
            let sign = if *name == "sin" { -k.clone() } else { k.clone() };
            let rhs = bin('*', w.clone(), bin('+', scale(h.clone(), f.clone()), scale(sign.clone(), Fun(other, u.clone()))));
            let factor = &h * &h + &k * &k;
            let g = Fun(other, u.clone());
            let steps = vec![
                ("Integrate by parts and lower the degree", format!("I=∫{t}d{x}, J=∫{w}·{g}d{x}")),
                ("Integrate by parts and lower the degree", format!("({h})I={w}·{f}+({sign})J")),
                ("Integrate by parts and lower the degree", format!("({h})J={w}·{g}-({sign})I")),
                ("Integrate by parts twice and solve for the integral", format!("({h})²+({k})²={factor}>0")),
                ("Undo the substitution", format!("({factor})I={rhs}")),
            ];
            queue.push(scale(factor.recip(), rhs), None, steps, 1);
        }
    }
    Some(())
}
fn special(t: &Term, queue: &mut Queue<Term>) {
    if stopped() || queue.seen.len() >= engine::STATES {
        return;
    }
    match t {
        Fun(name @ ("sin" | "cos" | "exp"), a) => {
            let label = match *name {
                "sin" => "Si",
                "cos" => "Ci",
                _ => "Ei",
            };
            if let Some((u, 2)) = a.fun("-").and_then(Term::power).filter(|_| *name == "exp") {
                let coeff = bin('/', fun("sqrt", Symbol("π".into())), Num(q(2)));
                let candidate = bin('*', coeff, fun("erf", u.clone()));
                queue.push(candidate, None, vec![("Use the derivative of a special function", format!("erf′(u)=2·exp(-u^2)/√π, u={u}"))], 100)
            }
            if a.as_ref() != &Num(q(0)) && a.constant().is_none() {
                queue.push(Fun(label, a.clone()), None, vec![("Use the derivative of a special function", format!("{label}′(u)={name}(u)/u, u={a}"))], 100);
            }
            special(a, queue);
        }
        Bin(_, u, v) => {
            special(u, queue);
            special(v, queue)
        }
        Fun(_, u) => special(u, queue),
        _ => (),
    }
}
fn partial_fractions(t: &Term, x: &str, queue: &mut Queue<Term>) -> Option<()> {
    let (u, v) = t.split('/')?;
    let (p, d) = (u.poly(x)?, v.poly(x)?);
    if !(3..=9).contains(&d.len()) {
        return None;
    }
    let mut roots = signs::roots(d.clone())?;
    roots.sort();
    roots.dedup();
    if roots.len() + 1 != d.len() {
        return None;
    }
    let dp = derivative(&d);
    let (quot, rem) = divide(&p, &d)?;
    let mut pieces = vec![];
    let mut steps = vec![];
    if !quot.iter().all(Zero::is_zero) {
        let f = std::iter::once(q(0)).chain(quot.iter().enumerate().map(|(i, c)| c / q(i as i64 + 1))).collect();
        pieces.push(routes::poly_term(&f, x));
        steps.push(("Divide the polynomials on the original domain", format!("{}={}+({})/({v})", t, show(&quot, x), show(&rem, x))));
    }
    for root in roots {
        let slope = at(&dp, &root);
        if slope.is_zero() {
            return None;
        }
        let k = at(&rem, &root) / &slope;
        if !k.is_zero() {
            steps.push(("Decompose into partial fractions", format!("r={root}, Q′(r)={slope}≠0, A=P(r)/Q′(r)={k}")));
            pieces.push(scale(k, log(bin('-', Symbol(x.into()), Num(root)))));
        }
    }
    queue.push(pieces.into_iter().reduce(|l, r| bin('+', l, r))?, None, steps, 1);
    Some(())
}
fn search(t: &Term, x: &str, budget: &mut usize, depth: usize) -> Option<(Term, Vec<Line>)> {
    if stopped() || depth > engine::DEPTH {
        return None;
    }
    *budget = budget.checked_sub(1)?;
    let mut queue = Queue::default();
    if let Some(p) = t.poly(x) {
        let f = std::iter::once(q(0)).chain(p.iter().enumerate().map(|(i, c)| c / q(i as i64 + 1))).collect();
        let v = routes::poly_term(&f, x);
        queue.push(v.clone(), None, vec![("Find an antiderivative", format!("F({x})={v}"))], 0)
    } else {
        parts(t, x, &mut queue);
        partial_fractions(t, x, &mut queue);
        candidates(t, x, &mut queue);
        special(t, &mut queue);
        if let Bin(op @ ('+' | '-'), a, b) = t {
            let mut split = || {
                let (l, mut lines) = search(a, x, budget, depth + 1)?;
                let (r, trail) = search(b, x, budget, depth + 1)?;
                lines.extend(trail);
                let sum = bin(*op, l, r);
                lines.push(("Use linearity of the integral", format!("F({x})={sum}")));
                Some((sum, lines))
            };
            if let Some((f, steps)) = split() {
                queue.push(f, None, steps, 0)
            }
        }
    }
    while let Some(node) = queue.next() {
        *budget = budget.checked_sub(1)?;
        let mut lines = node.lines;
        let f = node.goal;
        let Some(d) = diff(&f, x, &mut 160) else { continue };
        let Some(c) = normal::ratio(t, &d).or_else(|| (t == &Num(q(0)) && d == Num(q(0))).then(|| q(1))) else { continue };
        let candidate = scale(c.clone(), f.clone());
        let Some(check) = diff(&candidate, x, &mut 160) else { continue };
        if engine::size(&check) > engine::SIZE || normal::reduce(&bin('-', check, t.clone()), x) != Some(Num(q(0))) {
            continue;
        }
        if !c.is_one() {
            lines.push(("Match the derivative up to a constant", format!("({f})′={d}, {t}=({c})·({d})")))
        }
        lines.push(("Check by differentiation", format!("({candidate})′={t}")));
        return Some((candidate, lines));
    }
    None
}
pub(super) fn find(t: &Term, x: &str, lines: &mut Vec<Line>) -> Option<Term> {
    let mut budget = engine::STATES;
    let (f, trail) = search(t, x, &mut budget, 0)?;
    lines.extend(trail);
    Some(f)
}

pub(super) fn endpoint(t: &Term, x: &str, v: &Q) -> Option<Term> {
    if stopped() {
        return None;
    }
    let r = match t {
        Symbol(s) if s == x => Num(v.clone()),
        Fun(n, a) => {
            let u = endpoint(a, x, v)?;
            match (*n, u.constant()) {
                ("sin" | "Si" | "erf" | "atan", Some(c)) if c.is_zero() => Num(q(0)),
                ("exp" | "cos", Some(c)) if c.is_zero() => Num(q(1)),
                ("exp", Some(c)) if c.is_one() => Symbol("e".into()),
                ("abs", Some(c)) => Num(c.abs()),
                ("ln", Some(c)) if c.is_one() => Num(q(0)),
                _ => fun(n, u),
            }
        }
        Bin(op, a, b) => bin(*op, endpoint(a, x, v)?, endpoint(b, x, v)?),
        _ => t.clone(),
    };
    Some(r.constant().map(Num).unwrap_or(r))
}
pub(in crate::solver::worked) fn definite(t: &Term, x: &str, a: &Q, b: &Q) -> Option<(Vec<Line>, Report)> {
    // Use FTC only when both the integrand and the verified primitive have
    // no unresolved restrictions anywhere on the integration interval.
    let mut guards = vec![];
    conditions(t, false, &mut guards)?;
    if !guards.is_empty() {
        return None;
    }
    let mut lines = vec![];
    let f = find(t, x, &mut lines)?;
    conditions(&f, true, &mut guards)?;
    if !guards.is_empty() {
        return None;
    }
    let z = bin('-', endpoint(&f, x, b)?, endpoint(&f, x, a)?);
    let value = normal::reduce(&z, x).unwrap_or(z);
    lines.push(("Evaluate the endpoints", format!("F({b})-F({a})={value}")));
    let mut report = Report { domain: Domain::Real, ..Default::default() };
    report.finish(Status::Complete, "Absolutely convergent", show_result(&value, x));
    Some((lines, report))
}
