//! Exact arithmetic for linear and quadratic equations over Q(i).
use super::*;
use num_complex::Complex;
type G = Complex<Q>;
pub(super) fn evaluate(t: &Term) -> Option<String> {
    let p = poly(t, "")?;
    (p.len() == 1).then(|| display(&p[0]))
}
fn display(z: &G) -> String {
    if z.im.is_zero() {
        return z.re.to_string();
    }
    let a = if z.re.is_zero() { String::new() } else { z.re.to_string() };
    let sign = if z.im.is_negative() {
        "-"
    } else if a.is_empty() {
        ""
    } else {
        "+"
    };
    let b = if z.im.abs().is_one() { String::new() } else { z.im.abs().to_string() };
    format!("{a}{sign}{b}i")
}
fn poly(t: &Term, x: &str) -> Option<Vec<G>> {
    use Term::*;
    if stopped() {
        return None;
    }
    if let Some(p) = t.poly(x) {
        return (p.len() <= 3).then(|| p.into_iter().map(G::from).collect());
    }
    let mut p = match t {
        Symbol(s) if s == "i" => vec![G::new(q(0), q(1))],
        Fun("-", a) => poly(a, x)?.into_iter().map(|v| -v).collect(),
        Bin(op, a, b) => {
            let mut u = poly(a, x)?;
            let v = poly(b, x)?;
            match op {
                '+' | '-' => {
                    u.resize(u.len().max(v.len()), G::zero());
                    for (a, b) in u.iter_mut().zip(v) {
                        *a = a.clone() + if *op == '+' { b } else { -b };
                    }
                    u
                }
                '/' if v.len() == 1 && !v[0].is_zero() => u.into_iter().map(|c| c / &v[0]).collect(),
                '*' | '^' => {
                    let v = if *op == '^' {
                        if b.constant() != Some(q(2)) {
                            return None;
                        }
                        u.clone()
                    } else {
                        v
                    };
                    if u.len() + v.len() > 4 {
                        return None;
                    }
                    let mut w = vec![G::zero(); u.len() + v.len() - 1];
                    for (i, c) in u.iter().enumerate() {
                        for (j, d) in v.iter().enumerate() {
                            w[i + j] = &w[i + j] + c * d
                        }
                    }
                    w
                }
                _ => return None,
            }
        }
        _ => return None,
    };
    while p.len() > 1 && p.last()?.is_zero() {
        p.pop();
    }
    p.iter().all(|z| [&z.re, &z.im].iter().all(|v| v.numer().bits() + v.denom().bits() <= 2048)).then_some(p)
}
fn root(z: &G) -> Option<G> {
    let modulus = sqrt_exact(&z.norm_sqr())?;
    let re = sqrt_exact(&((&modulus + &z.re) / q(2)))?;
    let im = sqrt_exact(&((modulus - &z.re) / q(2)))?;
    Some(G::new(re, if z.im.is_negative() { -im } else { im }))
}
pub(super) fn solve(out: &mut Report, l: &Term, r: &Term, x: &str) -> Option<()> {
    for (a, b) in [(l, r), (r, l)] {
        if let Some(arg) = a.fun("exp") {
            let coeff = poly(arg, x)?;
            let rhs = poly(b, x)?;
            if let ([offset, slope], [v]) = (coeff.as_slice(), rhs.as_slice()) {
                if v.is_zero() {
                    out.finish(Status::Empty, "No solutions", "∅");
                    return Some(());
                }
                let angle = if v.re.is_zero() {
                    if v.im.is_positive() {
                        "π/2".into()
                    } else {
                        "-π/2".into()
                    }
                } else if v.im.is_zero() {
                    if v.re.is_positive() {
                        "0".into()
                    } else {
                        "π".into()
                    }
                } else {
                    format!("arg({})", display(v))
                };
                let real = if v.norm_sqr().is_one() { String::new() } else { format!("ln({})/2+", v.norm_sqr()) };
                let value = format!("{real}i({angle}+2kπ)");
                out.step("Use the principal argument and every period", format!("{arg}={value}, k∈ℤ"));
                let num = if offset.is_zero() { value } else { format!("{value}-({})", display(offset)) };
                let result = if slope.is_one() { num } else { format!("({num})/({})", display(slope)) };
                out.finish(Status::Complete, "Complex roots", format!("{x}={result}, k∈ℤ"));
                return Some(());
            }
        }
    }
    let p = poly(&bin('-', l.clone(), r.clone()), x)?;
    match p.as_slice() {
        [v] => {
            if v.is_zero() {
                out.finish(Status::All, "Identity", "ℂ")
            } else {
                out.finish(Status::Empty, "No solutions", "∅")
            }
        }
        [b, a] => {
            let z = -b / a;
            out.step("Divide by the coefficient", format!("{x}=(-({}))/({})", display(b), display(a)));
            out.check(format!("({})({})+({})=0", display(a), display(&z), display(b)));
            out.roots(vec![display(&z)], true);
        }
        [c, b, a] => {
            let h = -b / (a * q(2));
            let d = &h * &h - c / a;
            out.step("Complete the square", format!("({x}-({}))²={}", display(&h), display(&d)));
            let result = if let Some(v) = root(&d) {
                vec![display(&(&h + &v)), display(&(&h - &v))]
            } else {
                let center = if h.is_zero() { String::new() } else { display(&h) };
                ["-", "+"].map(|s| format!("{center}{s}√({})", display(&d))).to_vec()
            };
            out.roots(result, true)
        }
        _ => return None,
    }
    Some(())
}
