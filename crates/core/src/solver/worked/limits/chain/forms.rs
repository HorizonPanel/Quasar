//! Exact reductions of indeterminate forms. The leading term is used only
//! with products, quotients and integer powers. Differences require an identity
//! or an expansion that tracks cancellation.
use super::*;

pub(super) fn exponential(t: &Term) -> Option<&Term> {
    match t {
        Fun("exp", a) => Some(a),
        Bin('^', a, b) if matches!(a.as_ref(),Symbol(s) if s=="e") => Some(b),
        _ => None,
    }
}

// c h^p L^(m/2), L=-ln|h| -> +infinity. The first nonzero power of h
// dominates every fixed logarithmic power.
struct Scale {
    c: Q,
    p: i32,
    m: i32,
}
impl Scale {
    fn checked(self) -> Option<Self> {
        (self.p.unsigned_abs() <= 512 && self.m.unsigned_abs() <= 64 && !self.c.is_zero() && self.c.numer().bits() + self.c.denom().bits() <= 2048).then_some(self)
    }
    fn small(&self) -> bool {
        self.p > 0 || self.p == 0 && self.m < 0
    }
    fn large(&self) -> bool {
        self.p < 0 || self.p == 0 && self.m > 0
    }
    fn minus(&self, left: bool) -> bool {
        self.c.is_negative() ^ (left && self.p % 2 != 0)
    }
    fn negative(&self, l: &Local<'_>) -> Option<bool> {
        if self.p % 2 != 0 && l.inf.is_none() && l.side.is_empty() {
            return None;
        }
        Some(self.minus(l.inf.unwrap_or(l.side == "-")))
    }
    fn formula(&self) -> String {
        let mut s = format!("({})", self.c);
        if self.p != 0 {
            s.push_str(&format!("·h^({})", self.p))
        }
        if self.m != 0 {
            s.push_str(&format!("·L^({})", q(i64::from(self.m)) / q(2)))
        }
        s
    }
}
fn scale(l: &Local<'_>, t: &Term, steps: &mut Vec<Line>, depth: u8) -> Option<Scale> {
    if stopped() || depth > 32 {
        return None;
    }
    if let Some(v) = l.series(t) {
        return Scale { c: v.first()?.clone(), p: v.order, m: 0 }.checked();
    }
    let sub = |u: &Term, s: &mut Vec<Line>| scale(l, u, s, depth + 1);
    let r = match t {
        Fun("ln", a) => {
            let v = sub(a, steps)?;
            if v.negative(l)? || v.p == 0 {
                return None;
            }
            steps.push(("Compare the logarithm with the local variable", format!("{a}∼{}>0, ln({a})∼({})·L", v.formula(), -v.p)));
            Scale { c: q(-i64::from(v.p)), p: 0, m: 2 }
        }
        Fun("sqrt", a) => {
            let v = sub(a, steps)?;
            if v.p != 0 || v.m % 2 != 0 || !v.c.is_positive() {
                return None;
            }
            steps.push(("Check positivity near the limit", format!("{a}∼{}>0", v.formula())));
            Scale { c: sqrt_exact(&v.c)?, p: 0, m: v.m / 2 }
        }
        Fun("-", a) => {
            let v = sub(a, steps)?;
            Scale { c: -v.c, ..v }
        }
        Bin(op @ ('*' | '/'), a, b) => {
            let u = sub(a, steps)?;
            let v = sub(b, steps)?;
            if *op == '*' {
                Scale { c: u.c * v.c, p: u.p + v.p, m: u.m + v.m }
            } else {
                Scale { c: u.c / v.c, p: u.p - v.p, m: u.m - v.m }
            }
        }
        Bin('^', a, b) => {
            let n = b.constant()?;
            if !n.is_integer() {
                return None;
            }
            let k = n.to_integer().to_i32()?;
            if k.unsigned_abs() > 32 {
                return None;
            }
            let v = sub(a, steps)?;
            Scale { c: v.c.pow(k), p: v.p * k, m: v.m * k }
        }
        _ => return None,
    };
    r.checked()
}

#[derive(Clone, Copy, PartialEq)]
enum End {
    Zero,
    Infinite(Option<bool>),
}
fn end(l: &Local<'_>, t: &Term) -> Option<End> {
    if let Some(v) = scale(l, t, &mut vec![], 0) {
        if v.small() {
            return Some(End::Zero);
        }
        if v.large() {
            return Some(End::Infinite(v.negative(l)));
        }
        return None;
    }
    if let Some(u) = exponential(t) {
        let s = scale(l, u, &mut vec![], 0)?;
        if !s.large() {
            return None;
        }
        return Some(if s.negative(l)? { End::Zero } else { End::Infinite(Some(false)) });
    }
    None
}
pub(super) fn power_form(l: &Local<'_>, base: &Term, power: &Term) -> Option<Line> {
    if end(l, power)? != End::Zero {
        return None;
    }
    let (a, kind) = match end(l, base)? {
        End::Zero => ("0⁺", "0^0"),
        End::Infinite(Some(false)) => ("+∞", "∞^0"),
        _ => return None,
    };
    Some(("Identify the indeterminate power", format!("{base}→{a}, {power}→0, {kind}")))
}
fn square(t: &Term) -> Term {
    t.fun("sqrt").cloned().unwrap_or_else(|| bin('^', t.clone(), Num(q(2))))
}
fn difference(l: &Local<'_>, t: &Term, a: &Term, b: &Term) -> Option<(Term, Vec<Line>)> {
    let (End::Infinite(u), End::Infinite(v)) = (end(l, a)?, end(l, b)?) else { return None };
    if u != v {
        return None;
    }
    if u.is_none() && scale(l, a, &mut vec![], 0)?.minus(false) != scale(l, b, &mut vec![], 0)?.minus(false) {
        return None;
    }
    let mut steps = vec![("Check the indeterminate form", format!("|{a}|→∞, |{b}|→∞, ∞−∞"))];
    let (label, next) = if let (Some(x), Some(y)) = (a.fun("ln"), b.fun("ln")) {
        steps.push(("Check positivity near the limit", format!("{x}>0, {y}>0")));
        ("Combine logarithms of positive arguments", fun("ln", quotient(x.clone(), y.clone())))
    } else if a.fun("sqrt").is_some() || b.fun("sqrt").is_some() {
        let sum = bin('+', a.clone(), b.clone());
        if !matches!(u, Some(false)) {
            return None;
        }
        steps.push(("Check the conjugate is nonzero", format!("{sum}→+∞")));
        ("Multiply by the conjugate", quotient(bin('-', square(a), square(b)), sum))
    } else if let (Some(x), Some(y)) = (exponential(a), exponential(b)) {
        ("Factor out a common exponential", product(b.clone(), bin('-', fun("exp", bin('-', x.clone(), y.clone())), one())))
    } else {
        let unit = one();
        let (p, r) = a.split('/').unwrap_or((a, &unit));
        let (s, d) = b.split('/').unwrap_or((b, &unit));
        if r == &unit && d == &unit {
            return None;
        }
        scale(l, r, &mut vec![], 0)?;
        scale(l, d, &mut vec![], 0)?;
        steps.push(("Check the denominator near the point", format!("{r}≠0, {d}≠0")));
        ("Use a common denominator", quotient(bin('-', product(p.clone(), d.clone()), product(s.clone(), r.clone())), product(r.clone(), d.clone())))
    };
    steps.push((label, format!("{t}={next}")));
    Some((next, steps))
}
fn product_form(l: &Local<'_>, t: &Term, a: &Term, b: &Term) -> Option<(Term, Vec<Line>)> {
    let (small, large) = match (end(l, a)?, end(l, b)?) {
        (End::Zero, End::Infinite(_)) => (a, b),
        (End::Infinite(_), End::Zero) => (b, a),
        _ => return None,
    };
    let mut steps = vec![("Check the indeterminate form", format!("{small}→0, |{large}|→∞, 0·∞"))];
    let (name, v) = if let (Some(x), Some(y)) = (exponential(a), exponential(b)) {
        ("Add exponents with a common base", fun("exp", bin('+', x.clone(), y.clone())))
    } else {
        // A nonzero leading term proves the reciprocal exists near the point.
        let (n, d) = if exponential(small).is_some() { (small, large) } else { (large, small) };
        steps.push(("Check the denominator near the point", format!("{d}≠0")));
        ("Rewrite a product as a quotient", quotient(n.clone(), quotient(one(), d.clone())))
    };
    steps.push((name, format!("{t}={v}")));
    Some((v, steps))
}
pub(super) fn reduce(l: &Local<'_>, t: &Term) -> Option<(Term, Vec<Line>)> {
    match t {
        Bin('-', a, b) if a == b && matches!(end(l, a), Some(End::Infinite(_))) => Some((Num(q(0)), vec![("Cancel identical expressions on their domain", format!("|{a}|→∞, {t}=0"))])),
        Bin('/', a, b) => {
            let simplified = if a == b {
                one()
            } else {
                let (u, v) = a.split('*')?;
                if u == b.as_ref() {
                    v.clone()
                } else if v == b.as_ref() {
                    u.clone()
                } else {
                    return None;
                }
            };
            // Cancel on the punctured neighbourhood, not merely at samples.
            let mut steps = vec![("Choose a local variable", l.substitution())];
            let mut rules = vec![];
            if let Some(s) = scale(l, b, &mut rules, 0) {
                if !rules.is_empty() {
                    steps.push(("Set the logarithmic scale", "L=-ln(|h|)→+∞".into()));
                    steps.extend(rules);
                }
                steps.push(("Check the denominator near the point", format!("{b}∼{}≠0", s.formula())));
            } else {
                exponential(b)?;
                end(l, b)?;
                steps.push(("Check the denominator near the point", format!("{b}>0")));
            }
            steps.push(("Cancel the common nonzero factor", format!("{t}={simplified}")));
            Some((simplified, steps))
        }
        Bin('-', a, b) => difference(l, t, a, b),
        Bin('*', a, b) => product_form(l, t, a, b),
        _ => None,
    }
}

fn signed(out: &mut Report, l: &Local<'_>, v: &Scale) {
    let left = sign(v.minus(true));
    let right = sign(v.minus(false));
    if let Some(neg) = l.inf {
        answer(out, if neg { left } else { right });
        return;
    }
    if l.side != "+" {
        out.step("Left-hand limit", format!("h→0⁻ ⇒ {left}"))
    }
    if l.side != "-" {
        out.step("Right-hand limit", format!("h→0⁺ ⇒ {right}"))
    }
    if l.side.is_empty() && left != right {
        out.finish(Status::Empty, "Limit does not exist", format!("{left}≠{right}"))
    } else {
        answer(out, if l.side == "-" { left } else { right })
    }
}
type Proof = (Report, Option<Finite>);
fn exact(mut out: Report, value: Q) -> Proof {
    answer(&mut out, value.to_string());
    (out, Some(Finite::rational(value)))
}
fn growth(l: &Local<'_>, a: &Term, b: &Term, invert: bool) -> Option<Proof> {
    let exponent = exponential(a)?;
    let pole = l.series(exponent)?;
    if pole.order >= 0 {
        return None;
    }
    let s = scale(l, exponent, &mut vec![], 0)?;
    let decay = s.negative(l)? ^ invert;
    let mut out = Report::default();
    out.step("Choose a local variable", l.substitution());
    let mut rules = vec![];
    let factor = scale(l, b, &mut rules, 0)?;
    if !rules.is_empty() {
        out.step("Set the logarithmic scale", "L=-ln(|h|)→+∞");
        for (rule, line) in rules {
            out.step(rule, line)
        }
    }
    out.step("Compare the leading powers", format!("{exponent}∼{}, {b}∼{}", s.formula(), factor.formula()));
    let exp = if invert { format!("exp(-({exponent}))") } else { a.to_string() };
    out.step("Exponential growth dominates powers and logarithms", format!("ln(|{b}|)=O(1+|ln(|h|)|), |{exponent}|/|ln(|h|)|→∞"));
    out.step("Determine the direction of the exponent", format!("ln(|{exp}·{b}|)→{}", sign(decay)));
    if decay {
        return Some(exact(out, q(0)));
    }
    signed(&mut out, l, &factor);
    Some((out, None))
}
// Compare divergent terms only when their leading difference is nonzero.
// Cancellation is left to the exact rewrites and the full series engine.
fn compare(l: &Local<'_>, a: &Term, b: &Term) -> Option<Proof> {
    let (End::Infinite(u), End::Infinite(v)) = (end(l, a)?, end(l, b)?) else { return None };
    if u != v {
        return None;
    }
    let mut out = Report::default();
    out.step("Choose a local variable", l.substitution());
    if let (Some(x), Some(y)) = (exponential(a), exponential(b)) {
        let gap = bin('-', x.clone(), y.clone());
        let delta = scale(l, &gap, &mut vec![], 0)?;
        if delta.small() || delta.m != 0 {
            return None;
        }
        out.step("Factor out a common exponential", format!("{a}-{b}={b}·(exp({gap})-1)"));
        out.step("Separate the exponential arguments", format!("{gap}∼{}, |{gap}|≥c>0, {b}→+∞", delta.formula()));
        signed(&mut out, l, &delta);
        return Some((out, None));
    }
    let mut rules = vec![];
    let av = scale(l, a, &mut rules, 0)?;
    let bv = scale(l, b, &mut rules, 0)?;
    if rules.is_empty() {
        return None;
    }
    let (p, m, c) = match (av.p, -av.m).cmp(&(bv.p, -bv.m)) {
        std::cmp::Ordering::Less => (av.p, av.m, av.c.clone()),
        std::cmp::Ordering::Greater => (bv.p, bv.m, -&bv.c),
        std::cmp::Ordering::Equal => (av.p, av.m, &av.c - &bv.c),
    };
    let diff = Scale { p, m, c }.checked()?;
    out.step("Set the logarithmic scale", "L=-ln(|h|)→+∞");
    for (name, line) in rules {
        out.step(name, line)
    }
    out.step("Compare powers and logarithms", format!("{a}∼{}, {b}∼{}, {a}-{b}∼{}", av.formula(), bv.formula(), diff.formula()));
    signed(&mut out, l, &diff);
    Some((out, None))
}
pub(super) fn finish(l: &Local<'_>, t: &Term) -> Option<Proof> {
    let mut out = Report::default();
    if let Some((a, b)) = t.split('-') {
        if let Some(v) = compare(l, a, b) {
            return Some(v);
        }
    }
    if let Some(a) = t.fun("ln") {
        let v = l.series(a)?;
        if let Some(r) = v.value().filter(|v| v.is_positive()) {
            out.step("Use continuity of the logarithm", format!("{a}→{r}>0, ln({a})→ln({r})"));
            if r.is_one() {
                return Some(exact(out, q(0)));
            }
            answer(&mut out, format!("ln({r})"));
            return Some((out, None));
        }
    }
    if let Some((a, b)) = t.split('*') {
        if let Some(v) = growth(l, a, b, false).or_else(|| growth(l, b, a, false)) {
            return Some(v);
        }
    }
    if let Some((a, b)) = t.split('/') {
        if let Some(v) = growth(l, b, a, true) {
            return Some(v);
        }
    }
    if let Some(v) = growth(l, t, &one(), false) {
        return Some(v);
    }
    let mut rules = vec![];
    let v = scale(l, t, &mut rules, 0)?;
    if rules.is_empty() {
        return None;
    }
    out.step("Choose a local variable", l.substitution());
    out.step("Set the logarithmic scale", "L=-ln(|h|)→+∞");
    for (name, line) in rules {
        out.step(name, line)
    }
    out.step("Compare powers and logarithms", format!("{t}∼{}", v.formula()));
    if v.small() {
        return Some(exact(out, q(0)));
    }
    if v.large() {
        signed(&mut out, l, &v);
        return Some((out, None));
    }
    Some(exact(out, v.c))
}

#[cfg(test)]
mod tests {
    use super::*;
    fn run(src: &str) -> Report {
        query::solve([src, "", "", "-10", "10"], Domain::Auto, None, Default::default())
    }
    fn check(src: &str, want: &str) -> Report {
        let r = run(src);
        assert_eq!((r.status, r.value.as_str()), (Status::Complete, want), "{src} {:?}", r.steps.iter().map(|s| s.rule).collect::<Vec<_>>());
        assert!(!r.approximate);
        r
    }
    #[test]
    fn differences() {
        for (src, want, method) in [
            ("lim(sqrt(x^2+x)-x,x,∞)", "1/2", "Multiply by the conjugate"),
            ("lim(sqrt(4*t^2-6*t+1)-2*t,t,∞)", "-3/2", "Multiply by the conjugate"),
            ("lim(sqrt(x^2+5*x)-sqrt(x^2-x),x,-∞)", "-3", "Multiply by the conjugate"),
            ("lim(1/x-1/(exp(x)-1),x,0)", "1/2", "Use a common denominator"),
            ("lim(1/sin(x)-1/tan(x),x,0)", "0", "Use a common denominator"),
            ("lim(ln(3*x+2)-ln(x),x,∞)", "ln(3)", "Combine logarithms of positive arguments"),
            ("lim(ln(x+x^2)-ln(x),x,0+)", "0", "Combine logarithms of positive arguments"),
            ("lim(ln(x^2)-ln(x),x,∞)", "+∞", "Combine logarithms of positive arguments"),
        ] {
            let r = check(src, want);
            assert!(r.steps.iter().any(|s| s.rule == method), "{src}");
        }
        check("lim(sqrt(x^2+x)-x,x,-∞)", "+∞");
        check("lim(ln(x)-x,x,∞)", "−∞");
        check("lim(exp(x+2)-exp(x),x,∞)", "+∞");
        check("lim(exp(t)-exp(2*t),t,∞)", "−∞");
    }
    #[test]
    fn products() {
        for (src, want) in [
            ("lim(x*ln(x),x,0+)", "0"),
            ("lim(x*(exp(1/x)-1),x,∞)", "1"),
            ("lim(t*sin(3/t),t,-∞)", "3"),
            ("lim(x^3*exp(-x),x,∞)", "0"),
            ("lim(exp(-2*x)*exp(2*x+1),x,∞)", "e"),
            ("lim(exp(-x)*exp(3*x),x,∞)", "+∞"),
            ("lim(x*exp(1/x),x,0+)", "+∞"),
            ("lim(x*ln(x)^4,x,0+)", "0"),
            ("lim(ln(x)^2/x,x,∞)", "0"),
            ("lim(ln(x)*exp(-x),x,∞)", "0"),
        ] {
            check(src, want);
        }
    }
    #[test]
    fn vanishing_exponents() {
        for (src, want, kind) in [
            ("lim(x^x,x,0+)", "1", "0^(0)"),
            ("lim(sin(x)^x,x,0+)", "1", "0^(0)"),
            ("lim(t^(1/ln(t)),t,0+)", "e", "0^(0)"),
            ("lim(x^(-2/ln(x)),x,0+)", "exp(-2)", "0^(0)"),
            ("lim(exp(-1/x)^x,x,0+)", "exp(-1)", "0^(0)"),
            ("lim(x^(1/x),x,∞)", "1", "∞^(0)"),
            ("lim((1/x)^x,x,0+)", "1", "∞^(0)"),
            ("lim((x^3)^(2/ln(x)),x,∞)", "exp(6)", "∞^(0)"),
            ("lim(x^(1/ln(x)^2),x,∞)", "1", "∞^(0)"),
            ("lim(exp(x)^(3/x),x,∞)", "exp(3)", "∞^(0)"),
            ("lim(x^(1/sqrt(-ln(x))),x,0+)", "0", "0^(0)"),
            ("lim(x^(1/sqrt(ln(x))),x,∞)", "+∞", "∞^(0)"),
        ] {
            let r = check(src, want);
            assert!(r.steps.iter().any(|s| s.rule == "Identify the indeterminate power" && s.after.plain().contains(kind)), "{src} {:?}", r.steps.iter().map(|s| s.after.plain()).collect::<Vec<_>>());
        }
    }
    #[test]
    fn guard_sides_domains_and_cancellation() {
        let r = run("lim(exp(1/x^2)^x,x,0)");
        assert_eq!((r.status, r.value.as_str()), (Status::Empty, "0≠+∞"));
        let r = run("lim(exp(-1/x^2)^x,x,0)");
        assert_eq!((r.status, r.value.as_str()), (Status::Empty, "+∞≠0"));
        check("lim(exp(x)-exp(x),x,∞)", "0");
        check("lim(1/x-1/ln(1+x),x,0)", "-1/2");
        assert!(check("lim(x^(1/ln(x)),x,0+)", "e").steps.iter().any(|s| s.rule == "Cancel the common nonzero factor"));
        for src in ["lim(ln(x)-ln(2*x),x,0-)", "lim(sqrt(-x^2)-x,x,∞)", "lim(x^x,x,0-)", "lim((1/x)^x,x,0-)", "lim(ln(x)*x,x,0-)", "lim((1/(x-x))*sin(x),x,0)"] {
            let r = run(src);
            assert!(!matches!(r.status, Status::Complete | Status::Empty), "{src} {r:?}");
        }
        assert_eq!(run("lim(1/x^3-1/x,x,0)").status, Status::Empty);
        check("lim(1/x^2-1/(x^2+x^4),x,0)", "1");
    }
}
