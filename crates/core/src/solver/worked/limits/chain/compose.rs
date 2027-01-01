//! Finite limits form a small exact algebra of sums c·exp(r), c,r rational.
//! Infinities and unproved limits never enter this representation.
use super::*;
use std::collections::BTreeMap;

#[derive(Default)]
pub(super) struct Finite(BTreeMap<Q, Q>);
impl Finite {
    pub fn rational(r: Q) -> Self {
        Self(BTreeMap::from([(q(0), r)]))
    }
    pub fn exp(r: Q) -> Self {
        Self(BTreeMap::from([(r, q(1))]))
    }
    pub(super) fn scalar(&self) -> Option<Q> {
        if self.0.keys().any(|k| !k.is_zero()) {
            return None;
        }
        Some(self.0.get(&q(0)).cloned().unwrap_or_else(|| q(0)))
    }
    fn combine(&self, op: char, rhs: &Self) -> Option<Self> {
        let mut result = Self::default();
        let mut add = |exponent: Q, coefficient: Q| {
            let v = result.0.entry(exponent.clone()).or_default();
            *v += coefficient;
            if v.numer().bits() + v.denom().bits() > 2048 || exponent.numer().bits() + exponent.denom().bits() > 2048 {
                return None;
            }
            Some(())
        };
        match op {
            '+' | '-' => {
                for (k, c) in &self.0 {
                    add(k.clone(), c.clone())?
                }
                for (k, c) in &rhs.0 {
                    add(k.clone(), if op == '+' { c.clone() } else { -c })?
                }
            }
            '*' => {
                if self.0.len() * rhs.0.len() > 32 {
                    return None;
                }
                for (k, c) in &self.0 {
                    for (l, d) in &rhs.0 {
                        add(k + l, c * d)?
                    }
                }
            }
            '/' => {
                let d = rhs.scalar()?;
                if d.is_zero() {
                    return None;
                }
                for (k, c) in &self.0 {
                    add(k.clone(), c / &d)?
                }
            }
            _ => return None,
        }
        result.0.retain(|_, c| !c.is_zero());
        (result.0.len() <= 16).then_some(result)
    }
}
impl std::fmt::Display for Finite {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut any = false;
        for (k, c) in &self.0 {
            if c.is_zero() {
                continue;
            }
            if c.is_negative() {
                write!(f, "-")?
            } else if any {
                write!(f, "+")?
            }
            if k.is_zero() {
                write!(f, "{}", c.abs())?
            } else {
                if !c.abs().is_one() {
                    write!(f, "({})·", c.abs())?
                }
                if k.is_one() {
                    write!(f, "e")?
                } else {
                    write!(f, "exp({k})")?
                }
            }
            any = true;
        }
        if !any {
            write!(f, "0")?
        }
        Ok(())
    }
}
fn sub(local: &Local<'_>, t: &Term, remaining: &mut usize, depth: usize) -> Option<(Report, Finite)> {
    if stopped() || depth > DEPTH {
        return None;
    }
    let (report, value) = search(local, t, &mut Queue::default(), remaining, depth)?;
    if report.status != Status::Complete || report.approximate {
        return None;
    }
    Some((report, value?))
}
pub(super) fn compose(local: &Local<'_>, t: &Term, remaining: &mut usize, depth: usize) -> Option<(Report, Finite)> {
    let mut out = Report::default();
    let result = match t {
        Symbol(s) if s == "e" => {
            out.step("Keep the exact constant", "e=exp(1)");
            Finite::exp(q(1))
        }
        Fun("exp", u) | Bin('^', _, u) if matches!(t, Fun("exp", _)) || matches!(t,Bin('^',a,_) if matches!(a.as_ref(),Symbol(s) if s=="e")) => {
            let exponent = if let Some(v) = local.series(u).and_then(|v| v.value()) {
                v
            } else {
                let (mut arg, v) = sub(local, u, remaining, depth + 1)?;
                out.steps.append(&mut arg.steps);
                v.scalar()?
            };
            let value = Finite::exp(exponent.clone());
            out.step("Use continuity of the exponential", format!("{u}→{exponent}, {t}→{value}"));
            value
        }
        Fun("-", u) => {
            let (mut arg, v) = sub(local, u, remaining, depth + 1)?;
            out.steps.append(&mut arg.steps);
            let result = Finite::rational(q(-1)).combine('*', &v)?;
            out.step("Combine finite limits", format!("{t}→{result}"));
            result
        }
        Bin(op @ ('+' | '-' | '*' | '/'), a, b) => {
            let (mut left, u) = sub(local, a, remaining, depth + 1)?;
            let (mut right, v) = sub(local, b, remaining, depth + 1)?;
            let value = u.combine(*op, &v)?;
            out.step("Find the first finite limit", format!("A={a}"));
            out.steps.append(&mut left.steps);
            out.step("First finite limit", format!("A→{u}"));
            out.step("Find the second finite limit", format!("B={b}"));
            out.steps.append(&mut right.steps);
            out.step("Second finite limit", format!("B→{v}"));
            if *op == '/' {
                out.step("Check the denominator near the point", format!("B→{v}≠0"))
            }
            out.step("Combine finite limits", format!("lim(A{op}B)=({u}){op}({v})={value}"));
            value
        }
        _ => return None,
    };
    answer(&mut out, result.to_string());
    Some((out, result))
}

// If ln(base) approaches a finite nonzero constant, only the sign of
// the diverging exponent matters. The base must be positive on that side.
pub(super) fn divergent_power(local: &Local<'_>, t: &Term) -> Option<(Report, Option<Finite>)> {
    let (a, b) = t.split('^')?;
    let (leading_negative, odd, reason) = if let Some(p) = local.series(b) {
        if p.order >= 0 {
            return None;
        }
        let c = p.first()?;
        (c.is_negative(), p.order % 2 != 0, ("Find the leading term of the exponent", format!("{b}∼({c})·h^({})", p.order)))
    } else {
        // behavior() already checks positivity for ln and the sign of a
        // pole in the argument of exp, on the requested side.
        if !local.divergent(b) {
            return None;
        }
        match b {
            Fun("ln", u) => {
                let small = local.series(u)?.order > 0;
                let bound = if small { "0⁺" } else { "+∞" };
                (small, false, ("Determine the direction of the exponent", format!("{u}→{bound}, {b}→{}", sign(small))))
            }
            Fun("exp", u) | Bin('^', _, u) => (false, false, ("Determine the direction of the exponent", format!("{u}→+∞, {b}→+∞"))),
            _ => return None,
        }
    };
    let (base, log, negative) = match a {
        Symbol(s) if s == "e" => ("e".to_string(), "1".into(), false),
        Fun("sqrt", u) => {
            let v = local.series(u)?.value()?;
            if !v.is_positive() || v.is_one() {
                return None;
            }
            (format!("sqrt({v})"), format!("ln({v})/2"), v < q(1))
        }
        Fun("exp", u) => {
            let v = local.series(u)?.value()?;
            if v.is_zero() {
                return None;
            }
            (format!("exp({v})"), v.to_string(), v.is_negative())
        }
        _ => {
            let v = local.series(a)?.value()?;
            if !v.is_positive() || v.is_one() {
                return None;
            }
            (v.to_string(), format!("ln({v})"), v < q(1))
        }
    };
    let mut out = Report::default();
    out.step("Choose a local variable", local.substitution());
    out.step("Check positivity near the limit", format!("{a}→{base}>0"));
    let cmp = if negative { "<" } else { ">" };
    out.step("Determine the sign of the limiting logarithm", format!("ln({a})→{log}{cmp}0"));
    out.step("Take the logarithm of the positive power", format!("y={t}, ln(y)=({b})·ln({a})"));
    out.step(reason.0, reason.1);
    let mut side = |left: bool, label, approach: &str| {
        let minus = leading_negative ^ (left && odd);
        let decay = minus ^ negative;
        let v = if decay { "0" } else { "+∞" };
        out.step(label, format!("h→{approach}, {b}→{}, ln(y)→{}, y→{v}", sign(minus), sign(decay)));
        (v, decay)
    };
    let (value, decay) = if local.side.is_empty() && local.inf.is_none() {
        let l = side(true, "Left-hand limit", "0⁻");
        let r = side(false, "Right-hand limit", "0⁺");
        if l != r {
            out.finish(Status::Empty, "Limit does not exist", format!("{}≠{}", l.0, r.0));
            return Some((out, None));
        }
        l
    } else {
        let left = local.inf.unwrap_or(local.side == "-");
        side(left, "Return through the exponential", if left { "0⁻" } else { "0⁺" })
    };
    answer(&mut out, value);
    Some((out, decay.then(|| Finite::rational(q(0)))))
}

#[cfg(test)]
mod tests {
    use super::*;
    fn run(src: &str) -> Report {
        query::solve([src, "", "", "-10", "10"], Domain::Auto, None, Default::default())
    }
    fn check(src: &str, expected: &str) -> Report {
        let r = run(src);
        assert_eq!(r.status, Status::Complete, "{src} {r:?}");
        assert_eq!(r.value, expected, "{src} {r:?}");
        assert!(!r.approximate);
        r
    }
    #[test]
    fn requested_examples() {
        let r = check("lim((2+sin(x))^(1/x),x,0+)", "+∞");
        for label in ["Check positivity near the limit", "Determine the sign of the limiting logarithm", "Find the leading term of the exponent", "Return through the exponential"] {
            assert!(r.steps.iter().any(|s| s.rule == label));
        }
        let trace = r.steps.iter().map(|s| s.after.plain()).collect::<Vec<_>>().join(" ");
        assert!(trace.contains("ln(2)>0") && trace.contains("0⁺") && trace.contains("ln(y)→+∞"), "{trace}");
        for src in ["lim((1+x)^(1/x)-exp(1),x,0)", "lim((1+x)^(1/x)-e,x,0)"] {
            let r = check(src, "0");
            for label in ["Take the logarithm of the positive power", "Evaluate the limit of the logarithm", "First finite limit", "Second finite limit", "Combine finite limits"] {
                assert!(r.steps.iter().any(|s| s.rule == label), "{src} {label}");
            }
            assert!(r.steps.last().unwrap().after.plain().contains("(e)-(e)=0"));
        }
    }
    #[test]
    fn signed_exponents() {
        for (src, want) in [
            ("lim((2+sin(x))^(1/x),x,0-)", "0"),
            ("lim((3+t)^(-5/t),t,0+)", "0"),
            ("lim((3+t)^(-5/t),t,0-)", "+∞"),
            ("lim((1/2+sin(t))^(2/t),t,0+)", "0"),
            ("lim((1/2+sin(t))^(2/t),t,0-)", "+∞"),
            ("lim((1/3+y^2)^(-2/y^2),y,0)", "+∞"),
            ("lim((5+x)^(-1/(x-2)^2),x,2)", "0"),
            ("lim((a+1/t)^t,t,-∞);a=1/4", "+∞"),
            ("lim((3-1/y)^y,y,∞)", "+∞"),
            ("lim(exp(-2+x)^(3/x),x,0+)", "0"),
            ("lim((2+t)^ln(t),t,0+)", "0"),
            ("lim((1/2+t)^ln(t),t,0+)", "+∞"),
            ("lim(sqrt(2+1/t)^exp(t),t,∞)", "+∞"),
        ] {
            check(src, want);
        }
        for (src, want) in [("lim((2+sin(x))^(1/x),x,0)", "0≠+∞"), ("lim((1/2+x)^(1/x),x,0)", "+∞≠0")] {
            let r = run(src);
            assert_eq!(r.status, Status::Empty);
            assert_eq!(r.value, want);
            assert!(r.steps.iter().any(|s| s.rule == "Left-hand limit"));
            assert!(r.steps.iter().any(|s| s.rule == "Right-hand limit"));
        }
    }
    #[test]
    fn retain_all_terms() {
        for (src, want) in [
            ("lim((1+2*t)^(1/t)-exp(2),t,0)", "0"),
            ("lim((1-3*y)^(2/y)-exp(-6)+5,y,0)", "5"),
            ("lim(3*(1+x)^(2/x)-2*exp(2),x,0)", "exp(2)"),
            ("lim((1+x)^(1/x)-e+7/3,x,0)", "7/3"),
            ("lim((1+x)^(1/x)+(1-2*x)^(-1/(2*x))-2*e,x,0)", "0"),
            ("lim((1+x)^(1/x)-exp(2),x,0)", "e-exp(2)"),
            ("lim((1+x)^(1/x)-exp(1+x),x,0)", "0"),
            ("lim(exp(3)*exp(-1)-exp(2),x,0)", "0"),
            ("lim((1+x)^(1/x)-e^1,x,0)", "0"),
        ] {
            check(src, want);
        }
    }
    #[test]
    fn no_spurious_cancellation() {
        for src in ["lim((sin(x)-2)^(1/x),x,0+)", "lim((2+x)^(1/x)-(3+x)^(1/x),x,0+)", "lim(1/x-1/x^2+e,x,0+)", "lim((1+x)^(1/x)-exp(1/x),x,0+)", "lim((1+x)^(1/x)/(exp(x)-1),x,0)"] {
            let r = run(src);
            assert!(!r.steps.iter().any(|s| s.rule == "Combine finite limits"), "{src} {r:?}");
            assert_ne!(r.value, "0", "{src}");
        }
    }
}
