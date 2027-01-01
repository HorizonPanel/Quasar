use super::*;
use std::f64::consts::PI;
use Term::*;
fn radical(v: &Q) -> String {
    sqrt_exact(v).map_or_else(|| format!("√({v})"), |r| r.to_string())
}
fn coeff(v: &Q) -> String {
    if v.is_one() {
        String::new()
    } else {
        v.to_string()
    }
}
fn pair(center: &Q, delta: String) -> Vec<String> {
    if center.is_zero() {
        vec![format!("-{delta}"), delta]
    } else {
        vec![format!("{center}-{delta}"), format!("{center}+{delta}")]
    }
}
fn square_roots(v: &Q) -> Vec<String> {
    if v.is_zero() {
        return vec!["0".into()];
    }
    let d = if v.is_negative() { format!("{}i", if v == &q(-1) { String::new() } else { radical(&v.abs()) }) } else { radical(v) };
    pair(&q(0), d)
}
fn factor(v: &Q, x: &str) -> String {
    if v.is_negative() {
        format!("({x}+{})", -v)
    } else {
        format!("({x}-{v})")
    }
}
pub(super) fn split(out: &mut Report, p: &[Q], x: &str, real: &mut Vec<String>, extra: &mut Vec<String>, mult: usize) -> Option<()> {
    if stopped() {
        return None;
    }
    let start = real.len() + extra.len();
    match p {
        [c, b] => {
            let v = -c / b;
            out.step("Divide by the coefficient", format!("{x}={v}"));
            out.check(format!("({b})·({v})+({c})=0"));
            real.push(v.to_string());
        }
        [c, b, a] => {
            let d = b * b - q(4) * a * c;
            let h = -b / (q(2) * a);
            let v = &d / (q(4) * a * a);
            out.step("Compute the discriminant", format!("D=({b})²-4·({a})·({c})={d}"));
            if !d.is_negative() || out.domain == Domain::Complex {
                out.step("Use the quadratic formula", format!("{x}_(1,2)=(-b±√(b²-4ac))/(2a)"));
            }
            out.change("Complete the square", Some(format!("{}=0", show(p, x))), Relation::Equivalent, format!("{}²={v}", factor(&h, x)));
            if d.is_negative() {
                if out.domain == Domain::Real {
                    out.step("A real square cannot be negative", format!("{v}<0"));
                }
                let delta = if v == q(-1) { "i".into() } else { format!("{}i", radical(&v.abs())) };
                extra.extend(pair(&h, delta));
            } else if d.is_zero() {
                out.step("Multiplicity", format!("{x}={h}, m={}", 2 * mult));
                real.push(h.to_string());
            } else if let Some(roots) = quad(p) {
                for v in roots {
                    out.check(format!("{x}={v}: {}=0", at(p, &v)));
                    real.push(v.to_string());
                }
            } else {
                real.extend(pair(&h, radical(&v)));
            }
        }
        _ => {
            if let Some(v) = rational_root(p) {
                let d = divide(p, &[-&v, q(1)])?.0;
                out.change("A rational zero gives a linear factor", Some(format!("{}=0", show(p, x))), Relation::Equivalent, format!("{}({})=0", factor(&v, x), show(&d, x)));
                real.push(v.to_string());
                return split(out, &d, x, real, extra, mult);
            }
            return None;
        }
    }
    if mult > 1 {
        out.step("Multiplicity", format!("({})^{mult}=0, m={mult}", show(p, x)));
    }
    (real.len() + extra.len() > start).then_some(())
}
pub(super) fn finish(out: &mut Report, domain: Domain, real: Vec<String>, extra: Vec<String>) {
    if domain != Domain::Complex {
        out.roots(real.clone(), false)
    }
    if domain == Domain::Complex || (domain == Domain::Auto && !extra.is_empty()) {
        out.enter_complex();
        if !extra.is_empty() {
            out.step("Both signs are required because i²=−1", format!("i²=-1, {}", extra.join(", ")));
        }
        out.roots([real, extra].concat(), true)
    }
}
fn even(out: &mut Report, p: &[Q], x: &str, domain: Domain) -> Option<()> {
    if p.len() < 5 || p.len() % 2 == 0 || p.iter().skip(1).step_by(2).any(|v| !v.is_zero()) {
        return None;
    }
    let t = if x == "t" { "u" } else { "t" };
    let mut b: P = p.iter().step_by(2).cloned().collect();
    let mut roots = vec![];
    while b.len() > 3 {
        let v = rational_root(&b)?;
        roots.push(v.clone());
        b = divide(&b, &[-v, q(1)])?.0;
    }
    roots.extend(quad(&b)?);
    roots.sort_by(|a, b| b.cmp(a));
    let reduced: P = p.iter().step_by(2).cloned().collect();
    let condition = if domain == Domain::Complex { String::new() } else { format!(", {t}≥0") };
    out.step("Only even powers occur. Substitute the square", format!("{t}={x}²{condition}"));
    let factors = roots.iter().map(|r| factor(r, t)).collect::<String>();
    out.change("Factor the reduced polynomial", Some(format!("{}=0", show(&reduced, t))), Relation::Equivalent, format!("{}{factors}=0", coeff(reduced.last()?)));
    if let [a, b] = roots.as_slice() {
        out.step("Check the sum and product", format!("({})+({})={}, ({})·({})={}", -a, -b, -a - b, -a, -b, a * b));
    }
    out.step("A product is zero when at least one factor is zero", roots.iter().map(|v| format!("{t}={v}")).collect::<Vec<_>>().join("; "));
    let mut real = vec![];
    let mut extra = vec![];
    for v in &roots {
        if v.is_negative() {
            if domain != Domain::Complex {
                out.step("A real square cannot be negative", format!("{x}²={v}<0"));
            }
            extra.extend(square_roots(v));
        } else {
            let z = square_roots(v);
            out.step("Undo the substitution", format!("{x}²={v} ⇔ {x}∈{{{}}}", z.join(", ")));
            real.extend(z);
        }
    }
    if domain != Domain::Complex {
        out.roots(real.clone(), false);
    }
    let complex = domain == Domain::Complex || (domain == Domain::Auto && !extra.is_empty());
    if complex {
        out.enter_complex();
        for v in roots.iter().filter(|v| v.is_negative()) {
            out.step("Drop the real sign restriction and use i²=−1", format!("{x}²={v} ⇔ {x}∈{{{}}}", square_roots(v).join(", ")));
        }
    }
    for v in &roots {
        if v.is_negative() && !complex {
            continue;
        }
        let mut sum = String::new();
        for (i, c) in reduced.iter().enumerate().rev() {
            let term = c * v.pow(i as i32);
            if term.is_positive() && !sum.is_empty() {
                sum.push('+')
            }
            sum.push_str(&term.to_string());
        }
        out.check(format!("{x}²={v}: {sum}=0"));
    }
    if complex {
        out.roots([real, extra].concat(), true)
    }
    if roots.iter().all(|v| !v.is_zero()) && roots.windows(2).all(|s| s[0] != s[1]) {
        out.step("Distinct nonzero factors give simple roots", format!("m=1, deg={}", p.len() - 1));
    }
    Some(())
}
pub(super) fn polynomial(out: &mut Report, p: P, x: &str, domain: Domain) -> Option<()> {
    polynomial_mode(out, p, x, domain, true)
}
fn polynomial_mode(out: &mut Report, p: P, x: &str, domain: Domain, numeric: bool) -> Option<()> {
    if p.len() == 1 {
        if p[0].is_zero() {
            out.finish(Status::All, "Identity", if domain == Domain::Real { "ℝ" } else { "ℂ" })
        } else {
            out.finish(Status::Empty, "No solutions", "∅")
        }
        return Some(());
    }
    out.step("Expand and collect like terms", format!("{}=0", show(&p, x)));
    if even(out, &p, x, domain).is_some() {
        return Some(());
    }
    if p.len() > 3 && p[1..p.len() - 1].iter().all(Zero::is_zero) {
        let n = p.len() - 1;
        let v = -&p[0] / p.last()?;
        if v.is_zero() {
            out.step("Multiplicity", format!("{x}=0, m={n}"));
            finish(out, domain, vec!["0".into()], vec![]);
            return Some(());
        }
        let mut re = vec![];
        if n % 2 == 1 || v.is_positive() {
            let root = v.abs().numer().nth_root(n as u32);
            let d = v.abs().denom().nth_root(n as u32);
            let a = Q::new(root, d);
            let s = if a.pow(n as i32) == v.abs() { a.to_string() } else { format!("({})^(1/{n})", v.abs()) };
            if n % 2 == 0 || v.is_negative() {
                re.push(format!("-{s}"))
            }
            if v.is_positive() {
                re.push(s)
            }
        }
        if domain != Domain::Complex {
            out.roots(re.clone(), false)
        }
        if domain != Domain::Real {
            out.enter_complex();
            if n == 4 && v.is_negative() {
                if let Some(k) = sqrt_exact(&v.abs()) {
                    if let Some(b) = sqrt_exact(&(q(2) * &k)) {
                        out.change("Use the difference of two squares", Some(format!("({x}²+{k})²-({b}{x})²=0")), Relation::Equivalent, format!("({x}²-{b}{x}+{k})({x}²+{b}{x}+{k})=0"));
                    }
                }
            }
            let arg = if v.is_negative() { "π" } else { "0" };
            out.step("Take the modulus and all arguments modulo 2π", format!("ρ=({})^(1/{n}), α=({arg}+2πk)/{n}, k=0,…,{}", v.abs(), n - 1));
            out.step("Distinct arguments give every root", format!("{x}=ρ(cos(α)+i·sin(α))"));
            let z = if n == 3 && v == q(1) {
                vec!["1".into(), "(-1+i√3)/2".into(), "(-1-i√3)/2".into()]
            } else if n == 4 && v == q(-4) {
                vec!["1+i".into(), "1-i".into(), "-1+i".into(), "-1-i".into()]
            } else {
                (0..n).map(|k| format!("ρ·exp(i({arg}+2π·{k})/{n})")).collect()
            };
            out.check(format!("ρ^{n}·exp(i({arg}+2πk))={v}"));
            out.roots(z, true)
        }
        return Some(());
    }
    if shifted_even(out, &p, x, domain).is_some() {
        return Some(());
    }
    let mut re = vec![];
    let mut im = vec![];
    if p.len() > 3 {
        let g = gcd(p.clone(), derivative(&p))?;
        out.step("Common factors with the derivative detect repeated roots", format!("gcd(P,P′)={}", show(&g, x)));
        if g.len() > 1 {
            let mut f = divide(&p, &g)?.0;
            let mut rest = g;
            let mut m = 1;
            while f.len() > 1 {
                let next = gcd(f.clone(), rest.clone())?;
                let factor = divide(&f, &next)?.0;
                if factor.len() > 1 {
                    split(out, &factor, x, &mut re, &mut im, m)?;
                }
                rest = divide(&rest, &next)?.0;
                f = next;
                m += 1;
            }
            let count = re.len() + im.len();
            finish(out, domain, re, im);
            if out.domain == Domain::Complex {
                out.step("Number of roots counting multiplicity", format!("N={count}, ∑m={}", p.len() - 1));
            }
            return Some(());
        }
    }
    if split(out, &p, x, &mut re, &mut im, 1).is_some() {
        finish(out, domain, re, im);
        Some(())
    } else if p.len() == 4 {
        cubic(out, &p, x, domain)
    } else if p.len() == 5 {
        ferrari(out, &p, x, domain)
    } else {
        if !numeric {
            return None;
        }
        search::polynomial(out, &p, domain)
    }
}

fn quotient(t: &Term, x: &str, banned: &mut Vec<Q>) -> Option<(P, P)> {
    if let Some(p) = t.poly(x) {
        return Some((p, vec![q(1)]));
    }
    let Bin(op, a, b) = t else { return None };
    let (u, v) = quotient(a, x, banned)?;
    let (w, z) = quotient(b, x, banned)?;
    match op {
        '+' | '-' => Some((combine(multiply(&u, &z)?, multiply(&v, &w)?, *op)?, multiply(&v, &z)?)),
        '*' => Some((multiply(&u, &w)?, multiply(&v, &z)?)),
        '/' => {
            if w.len() > 1 {
                banned.extend(quad(&w)?)
            } else if w[0].is_zero() {
                return None;
            }
            Some((multiply(&u, &z)?, multiply(&v, &w)?))
        }
        _ => None,
    }
}
fn rational(out: &mut Report, a: &Term, b: &Term, x: &str, domain: Domain, numeric: bool) -> Option<()> {
    let mut banned = vec![];
    let (p, _) = quotient(&bin('-', a.clone(), b.clone()), x, &mut banned)?;
    if banned.is_empty() {
        return None;
    }
    banned.sort();
    banned.dedup();
    let exclusion = banned.iter().map(|v| format!("{x}≠{v}")).collect::<Vec<_>>().join(", ");
    out.step("Exclude denominator zeros before multiplying", &exclusion);
    out.change("Multiply by the nonzero denominator", Some(format!("{a}={b}")), Relation::Equivalent, format!("{}=0", show(&p, x)));
    out.steps.last_mut()?.conditions.push(Math::read(exclusion));
    if p.len() == 1 && p[0].is_zero() {
        let excluded = banned.iter().map(ToString::to_string).collect::<Vec<_>>().join(", ");
        if domain == Domain::Auto {
            out.step("Real roots", format!("ℝ∖{{{excluded}}}"));
            out.enter_complex();
        }
        out.finish(Status::All, "Identity", format!("{}∖{{{excluded}}}", if domain == Domain::Real { "ℝ" } else { "ℂ" }));
        return Some(());
    }
    let mut reduced = p;
    for v in banned {
        while reduced.len() > 1 && at(&reduced, &v).is_zero() {
            out.step("Discard a forbidden candidate", format!("{x}={v}, {x}≠{v}"));
            reduced = divide(&reduced, &[-&v, q(1)])?.0;
        }
    }
    polynomial_mode(out, reduced, x, domain, numeric)
}

fn transform(out: &mut Report, a: &Term, b: &Term, x: &str) -> Option<Vec<String>> {
    if let Some(inner) = a.fun("abs") {
        let k = b.constant()?;
        out.step("Absolute value gives two signs", format!("|{inner}|={k}"));
        let mut roots = vec![];
        if k >= q(0) {
            for v in [k.clone(), -k] {
                let p = combine(inner.poly(x)?, vec![v.clone()], '-')?;
                out.step("Solve this branch", format!("{inner}={v}"));
                split(out, &p, x, &mut roots, &mut vec![], 1)?;
            }
        }
        return Some(roots);
    }
    if let Some(inner) = a.fun("sqrt") {
        let r = b.poly(x)?;
        let f = inner.poly(x)?;
        let p = combine(f.clone(), multiply(&r, &r)?, '-')?;
        out.step("A real radical and its value must be nonnegative", format!("{inner}≥0, {b}≥0"));
        out.change("Squaring may introduce extraneous roots", Some(format!("{a}={b}")), Relation::Implies, format!("{}=0", show(&p, x)));
        let mut roots = vec![];
        for v in quad(&p)? {
            let y = at(&r, &v);
            if y.is_negative() {
                out.step("Discard a negative right side", format!("{x}={v}: {y}<0"))
            } else {
                out.check(format!("√({})={y}", at(&f, &v)));
                roots.push(v.to_string());
            }
        }
        return Some(roots);
    }
    let (u, v) = a.split('+')?;
    if let (Some(u), Some(v), Some(rhs)) = (u.fun("ln"), v.fun("ln"), b.fun("ln")) {
        let (p, r, c) = (u.poly(x)?, v.poly(x)?, rhs.constant()?);
        if p.len() != 2 || r.len() != 2 || !p[1].is_positive() || !r[1].is_positive() || !c.is_positive() {
            return None;
        }
        let lower = (-&p[0] / &p[1]).max(-&r[0] / &r[1]);
        out.step("Both logarithm arguments must be positive", format!("{u}>0, {v}>0 ⇔ {x}>{lower}"));
        let eq = combine(multiply(&p, &r)?, vec![c.clone()], '-')?;
        out.change("Combine logarithms on their common domain", Some(format!("{a}={b}")), Relation::Equivalent, format!("{u}·{v}={c}"));
        let mut roots = vec![];
        for k in quad(&eq)? {
            if k > lower {
                out.check(format!("{}·{}={c}", at(&p, &k), at(&r, &k)));
                roots.push(k.to_string());
            } else {
                out.step("Discard a forbidden candidate", format!("{x}={k}≤{lower}"))
            }
        }
        return Some(roots);
    }
    if let (Some(u), Some(v)) = (u.fun("sqrt"), v.fun("sqrt")) {
        let c = b.constant()?;
        let p = u.poly(x)?;
        let r = v.poly(x)?;
        if !c.is_positive() {
            return None;
        }
        let k = combine(vec![&c * &c], combine(p.clone(), r.clone(), '+')?, '-')?;
        if k.len() != 1 || k[0].is_negative() {
            return None;
        }
        let eq = combine(multiply(&p, &r)?, vec![k[0].clone().pow(2) / q(4)], '-')?;
        out.step("Both radicals must be defined", format!("{u}≥0, {v}≥0"));
        out.change("Square twice with sign checks", Some(format!("{a}={c}")), Relation::Equivalent, format!("2√(({u})({v}))={}", k[0]));
        if p.len() == 2 && r.len() == 2 && p[1] == -r[1].clone() {
            let (mut lo, mut hi) = (-&p[0] / &p[1], -&r[0] / &r[1]);
            if lo > hi {
                std::mem::swap(&mut lo, &mut hi)
            }
            out.step("Both radicals must be defined", format!("{lo}≤{x}≤{hi}"));
            // The sum is constant and positive. A nonnegative product forces
            // both radicands to be nonnegative, including at the endpoints.
            let mut roots = vec![];
            split(out, &eq, x, &mut roots, &mut vec![], 1)?;
            out.check(format!("({u})({v})={}, (√({u})+√({v}))²={}", k[0].clone().pow(2) / q(4), &c * &c));
            return Some(roots);
        }
        let mut roots = vec![];
        for z in quad(&eq)? {
            if !at(&p, &z).is_negative() && !at(&r, &z).is_negative() {
                out.check(format!("√({})+√({})={c}", at(&p, &z), at(&r, &z)));
                roots.push(z.to_string())
            }
        }
        return Some(roots);
    }
    None
}

pub(super) fn pi_coeff(t: &Term, x: &str, v: &Q) -> Option<(Q, i32)> {
    if t == &Symbol("π".into()) {
        return Some((q(1), 1));
    }
    if let Some(p) = t.poly(x) {
        return Some((at(&p, v), 0));
    }
    let Bin(op, a, b) = t else { return None };
    let (a, n) = pi_coeff(a, x, v)?;
    let (b, m) = pi_coeff(b, x, v)?;
    match op {
        '*' => Some((a * b, n + m)),
        '/' if !b.is_zero() => Some((a / b, n - m)),
        _ => None,
    }
}
fn vanishes(t: &Term, x: &str, v: &Q) -> Option<(bool, String)> {
    if let Some(p) = t.poly(x) {
        let z = at(&p, v);
        return Some((z.is_zero(), format!("{}={z}", show(&p, x))));
    }
    if let Some((a, n)) = t.power() {
        if n > 0 {
            return vanishes(a, x, v);
        }
    }
    if let Some((a, b)) = t.split('*') {
        let (az, u) = vanishes(a, x, v)?;
        let (bz, w) = vanishes(b, x, v)?;
        return Some((az || bz, format!("{u}, {w}")));
    }
    if let Some((a, b)) = t.split('-') {
        let (a, n) = a.power()?;
        let (b, m) = b.power()?;
        let u = a.fun("sin")?;
        if n == 2 && m == 2 && u == b.fun("cos")? {
            let twice = bin('*', Num(q(2)), u.clone());
            return vanishes(&Fun("cos", Box::new(twice)), x, v);
        }
    }
    let Fun(f, a) = t else { return None };
    if !matches!(*f, "sin" | "cos") {
        return None;
    }
    let (k, n) = pi_coeff(a, x, v)?;
    let zero = match n {
        0 => k.is_zero() && *f == "sin",
        1 => {
            if *f == "sin" {
                k.is_integer()
            } else {
                (&k - q(1) / q(2)).is_integer()
            }
        }
        _ => return None,
    };
    Some((zero, format!("{f}({k}{}){}0", if n == 1 { "π" } else { "" }, if zero { "=" } else { "≠" })))
}
fn positive(t: &Term) -> bool {
    if let Some((_, n)) = t.power() {
        return n > 0 && n % 2 == 0;
    }
    t.split('*').is_some_and(|(a, b)| positive(a) && positive(b))
}
fn squares(out: &mut Report, a: &Term, x: &str) -> Option<Vec<String>> {
    let terms = a.parts('+');
    if terms.len() < 2 || !terms.iter().all(|t| positive(t)) {
        return None;
    }
    let (i, mut p) = terms.iter().enumerate().find_map(|(i, t)| Some((i, t.power()?.0.poly(x)?)))?;
    let mut candidates = vec![];
    while p.len() > 1 {
        let z = rational_root(&p)?;
        p = divide(&p, &[-&z, q(1)])?.0;
        if !candidates.contains(&z) {
            candidates.push(z)
        }
    }
    if p[0].is_zero() {
        return None;
    }
    candidates.sort();
    out.step("Nonnegative summands must all vanish over ℝ", terms.iter().map(|t| format!("{t}=0")).collect::<Vec<_>>().join("; "));
    let factors = candidates.iter().map(|v| factor(v, x)).collect::<String>();
    let factors =
        if candidates.iter().all(|c| !c.is_zero() && candidates.contains(&-c)) { candidates.iter().filter(|v| v.is_positive()).map(|v| format!("({x}²-{})", v * v)).collect() } else { factors };
    out.change("Factor to obtain every possible candidate", Some(format!("{}=0", terms[i].power()?.0)), Relation::Equivalent, format!("{factors}=0"));
    out.step("Candidates", candidates.iter().map(ToString::to_string).collect::<Vec<_>>().join(", "));
    if terms.iter().any(|t| t.to_string().contains("sin") && t.to_string().contains("cos")) {
        out.step("Use the double angle identity", "sin(u)²-cos(u)²=-cos(2u)");
        out.step("A nonzero rational cannot be a multiple of π", "u∈ℚ, u≠0 ⇒ sin(u)≠0");
    }
    for (j, t) in terms.iter().enumerate() {
        if j != i {
            let mut keep = vec![];
            for z in candidates {
                let (ok, reason) = vanishes(t, x, &z)?;
                out.step(if ok { "Keep this candidate" } else { "Discard this candidate" }, format!("{x}={z}: {reason}"));
                if ok {
                    keep.push(z)
                }
            }
            candidates = keep;
        }
    }
    Some(candidates.iter().map(ToString::to_string).collect())
}
fn exp_poly(a: &Term, x: &str) -> Option<(Q, P)> {
    fn gather(t: &Term, x: &str, items: &mut Vec<(Q, Q)>, sign: Q, c: &mut Q) -> Option<()> {
        if let Bin(op @ ('+' | '-'), a, b) = t {
            gather(a, x, items, sign.clone(), c)?;
            return gather(b, x, items, if *op == '-' { -sign } else { sign }, c);
        }
        if let Some(v) = t.constant() {
            *c += sign * v;
            return Some(());
        }
        let (mut h, mut term) = (sign, t);
        if let Some((a, b)) = t.split('*') {
            if let Some(v) = a.constant() {
                h *= v;
                term = b
            } else {
                h *= b.constant()?;
                term = a
            }
        }
        let (base, exp) = term.split('^')?;
        let k = exp.poly(x)?;
        if k.len() != 2 || !k[0].is_zero() || !k[1].is_integer() || k[1].abs() > q(16) {
            return None;
        }
        let base = base.constant()?;
        if base <= q(1) {
            return None;
        }
        items.push((base.pow(k[1].to_integer().to_i32()?), h));
        Some(())
    }
    let mut c = q(0);
    let mut terms = vec![];
    gather(a, x, &mut terms, q(1), &mut c)?;
    let base = terms.iter().map(|v| &v.0).min()?.clone();
    if base <= q(1) {
        return None;
    }
    let mut p = vec![c, q(0), q(0)];
    for (b, k) in terms {
        if b == base {
            p[1] += k
        } else if b == &base * &base {
            p[2] += k
        } else {
            return None;
        }
    }
    bounded_exp(base, p)
}
fn bounded_exp(base: Q, mut p: P) -> Option<(Q, P)> {
    while p.len() > 1 && p.last()?.is_zero() {
        p.pop();
    }
    Some((base, p))
}
fn slope(a: &Term, x: &str) -> Option<Q> {
    let p = a.poly(x)?;
    if p.len() == 2 && p[0].is_zero() {
        Some(p[1].clone())
    } else {
        None
    }
}
fn periodic(out: &mut Report, a: &Term, b: &Term, x: &str, limits: (&str, &str)) -> Option<String> {
    let a = if let Some((u, n)) = a.power() {
        if n <= 0 || b.constant() != Some(q(0)) {
            return None;
        }
        u
    } else {
        a
    };
    let mut families = vec![];
    let half = q(1) / q(2);
    if let Some(arg) = a.fun("sin") {
        let k = slope(arg, x)?;
        if let Some(other) = b.fun("sin") {
            let m = slope(other, x)?;
            let sum = (&k + &m) * &half;
            let diff = (&k - &m) * &half;
            if sum.is_zero() || diff.is_zero() {
                return None;
            }
            out.change("Factor the difference without dividing by the sine", Some(format!("{a}={b}")), Relation::Equivalent, format!("2sin({diff}·{x})cos({sum}·{x})=0"));
            if k == q(2) * &m {
                out.step("Use the double angle identity", format!("sin({m}·{x})(2cos({m}·{x})-1)=0"));
                families.extend([(q(0), q(1) / &m), (q(1) / (q(3) * &m), q(2) / &m), (-q(1) / (q(3) * &m), q(2) / &m)]);
            } else {
                families.extend([(q(0), q(1) / diff), (&half / &sum, q(1) / sum)]);
            }
        } else if b.constant() == Some(q(0)) {
            families.push((q(0), q(1) / k))
        } else {
            return None;
        }
    } else if let Fun(f, arg) = a {
        if b.constant() != Some(q(0)) || !matches!(*f, "cos" | "tan") {
            return None;
        }
        let k = slope(arg, x)?;
        if *f == "tan" {
            out.step("Exclude denominator zeros before multiplying", format!("cos({arg})≠0"));
        }
        families.push((if *f == "cos" { &half / &k } else { q(0) }, q(1) / k))
    } else {
        return None;
    }
    let mut lines = vec![];
    for (offset, step) in &families {
        let step = step.abs();
        let k = if step.numer().is_one() && !step.is_one() { format!("kπ/{}", step.denom()) } else { format!("{}kπ", coeff(&step)) };
        let o = if offset.is_zero() {
            String::new()
        } else {
            format!("{}{}π/{}", if offset.is_negative() { "-" } else { "+" }, if offset.numer().abs().is_one() { String::new() } else { offset.numer().abs().to_string() }, offset.denom())
        };
        lines.push(format!("{x}={k}{o}"));
    }
    out.step("Use all zeros and periodicity", "sin(kπ)=0, cos(π/2+kπ)=0, k∈ℤ");
    if let (Ok(l), Ok(h)) = (bound(limits.0), bound(limits.1)) {
        let mut points = std::collections::BTreeSet::new();
        for (o, d) in families {
            let d = d.abs();
            let u = o.to_f64()?;
            let v = d.to_f64()?;
            let first = ((l / PI - u) / v - 1e-12).ceil();
            let last = ((h / PI - u) / v + 1e-12).floor();
            if first.abs() > 1e12 || last.abs() > 1e12 || last - first > 4095. {
                out.step("Interval listing omitted; use the full family", format!("[{l},{h}]"));
                return Some(format!("{}, k∈ℤ", lines.join("; ")));
            }
            for j in first as i64..=last as i64 {
                points.insert(&o + &d * q(j));
            }
        }
        out.interval = points.iter().filter_map(|v| v.to_f64().map(|x| x * PI)).collect();
        out.step("Intersection with the search interval", format!("N={}, [{},{}]", points.len(), limits.0, limits.1));
        if points.len() <= 24 {
            out.step("Roots in this interval", points.iter().map(|v| if v.is_zero() { "0".into() } else { format!("({v})π") }).collect::<Vec<_>>().join(", "));
        }
    }
    Some(format!("{}, k∈ℤ", lines.join("; ")))
}
pub(super) fn apply(out: &mut Report, l: &Term, r: &Term, x: &str, domain: Domain, limits: (&str, &str), numeric: bool) -> Option<()> {
    let diff = if r.constant() == Some(q(0)) {
        l.clone()
    } else if l.constant() == Some(q(0)) {
        r.clone()
    } else {
        bin('-', l.clone(), r.clone())
    };
    if let Some(p) = diff.poly(x) {
        if diff.split('*').is_some() {
            out.step("A product is zero when at least one factor is zero", format!("{diff}=0"))
        }
        return polynomial_mode(out, p, x, domain, numeric);
    }
    if rational(out, l, r, x, domain, numeric).is_some() {
        return Some(());
    }
    for (a, b) in [(l, r), (r, l)] {
        if a == &Symbol(x.into()) {
            let exact = match b {
                Symbol(s) if matches!(s.as_str(), "π" | "e" | "tau") => Some(s.clone()),
                Fun("sqrt", v) => v.constant().filter(|z| !z.is_negative()).map(|z| radical(&z)),
                _ => None,
            };
            if let Some(value) = exact {
                out.check(format!("{value}={b}"));
                out.roots(vec![value], domain == Domain::Complex);
                return Some(());
            }
        }
        if domain != Domain::Complex {
            if let (Some(arg), Some(value)) = (a.fun("ln"), b.constant()) {
                if let Some(k) = slope(arg, x) {
                    out.change("Undo the substitution", Some(format!("{a}={b}")), Relation::Equivalent, format!("{arg}=exp({value})>0"));
                    let z = if value.is_zero() { (q(1) / k).to_string() } else { format!("exp({value})/({k})") };
                    out.check(format!("ln(exp({value}))={value}"));
                    out.roots(vec![z], false);
                    out.real_only(domain);
                    return Some(());
                }
            }
            if let (Some((base, arg)), Some(value)) = (a.split('^'), b.constant()) {
                if let (Some(base), Some(k)) = (base.constant(), slope(arg, x)) {
                    if base.is_positive() && !base.is_one() {
                        out.step("Both logarithm arguments must be positive", format!("{base}>0, {base}≠1, ({base})^({arg})>0"));
                        let mut roots = vec![];
                        if value.is_positive() {
                            out.change("Undo the substitution", Some(format!("{a}={b}")), Relation::Equivalent, format!("{arg}·ln({base})=ln({value})"));
                            let z = (-32..=32).find(|j| base.pow(*j) == value).map_or_else(|| format!("ln({value})/(({k})·ln({base}))"), |j| (q(j as i64) / &k).to_string());
                            roots.push(z);
                        }
                        out.roots(roots, false);
                        out.real_only(domain);
                        return Some(());
                    }
                }
            }
        }
        if let Some(arg) = a.fun("exp") {
            let (Some(k), Some(c)) = (slope(arg, x), b.constant()) else { continue };
            if c.is_zero() {
                out.step("Take the modulus and all arguments modulo 2π", "|exp(z)|=exp(Re(z))>0");
                out.finish(Status::Empty, "No solutions", "∅");
                return Some(());
            }
            let real = if c.is_positive() {
                if c.is_one() {
                    "0".into()
                } else {
                    format!("ln({c})/({k})")
                }
            } else {
                "∅".into()
            };
            if domain != Domain::Complex {
                out.step("The real exponential is positive and strictly increasing", &real);
                out.finish(if c.is_positive() { Status::Complete } else { Status::Empty }, "Real roots", real)
            }
            if domain != Domain::Real {
                out.enter_complex();
                let arg = if c.is_negative() { "π" } else { "0" };
                out.step("Use the principal argument and every period", format!("|exp({k}{x})|={}, arg({c})={arg}, exp(2πik)=1", c.abs()));
                let s = if c.is_one() && k.is_one() { format!("{x}=2πik, k∈ℤ") } else { format!("{x}=(ln({})+i({arg}+2πk))/({k}), k∈ℤ", c.abs()) };
                out.finish(Status::Complete, "Complex roots", s);
            }
            return Some(());
        }
        if domain != Domain::Complex {
            if let Some(roots) = transform(out, a, b, x) {
                out.roots(roots, false);
                out.real_only(domain);
                return Some(());
            }
            if let Some(answer) = periodic(out, a, b, x, limits) {
                out.finish(Status::Complete, "Real roots", answer);
                out.real_only(domain);
                return Some(());
            }
        }
    }
    if domain == Domain::Complex {
        return None;
    }
    if let Some(z) = squares(out, &diff, x) {
        out.roots(z, false);
        out.real_only(domain);
        return Some(());
    }
    if let Some((base, p)) = exp_poly(&diff, x) {
        let candidates = quad(&p)?;
        out.step("Use one positive exponential as a new variable", format!("t=({base})^{x}>0, {}=0", show(&p, "t")));
        if candidates.len() == 2 {
            out.step("Factor the reduced polynomial", format!("{}{}=0", factor(&candidates[0], "t"), factor(&candidates[1], "t")));
        }
        let mut roots = vec![];
        for v in candidates {
            if v.is_positive() {
                let z = (-32..=32).find(|j| base.pow(*j) == v).map_or_else(|| format!("ln({v})/ln({base})"), |j| j.to_string());
                out.step("Undo the substitution", format!("t={v} ⇔ {x}={z}"));
                roots.push(z);
            } else {
                out.step("Discard a forbidden candidate", format!("t={v}≤0"))
            }
        }
        out.roots(roots, false);
        out.real_only(domain);
        return Some(());
    }
    None
}

// Cardano's substitution t=u+v, uv=-p/3. Use a trigonometric
// parametrization for three real roots, so no complex cube-root branch
// has to be chosen on the real page.
fn cubic(out: &mut Report, coeff: &[Q], x: &str, domain: Domain) -> Option<()> {
    let [_, c, b, a] = coeff else { return None };
    let h = -b / (q(3) * a);
    let p = c / a - q(3) * &h * &h;
    let r = at(coeff, &h) / a;
    let delta = (&r / q(2)).pow(2) + (&p / q(3)).pow(3);
    if delta.is_zero() {
        return None;
    }
    let t = if x == "t" { "y" } else { "t" };
    out.step("Remove the quadratic term", format!("{x}={t}+({h}), {t}³+({p}){t}+({r})=0"));
    out.step("Cardano discriminant", format!("Δ=({r}/2)²+({p}/3)³={delta}"));
    let shift = if h.is_zero() { String::new() } else { format!("{h}+") };
    if delta.is_negative() {
        let radius = -&p / q(3);
        out.step("Use the triple angle identity", format!("cos(3α)=4cos(α)³-3cos(α), {t}=2√({radius})cos(α)"));
        let angle = format!("acos(({})/√({}))", -&r / q(2), radius.pow(3));
        let roots = (0..3).map(|k| format!("{shift}2√({radius})cos(({angle}+{}π)/3)", 2 * k)).collect();
        finish(out, domain, roots, vec![]);
    } else {
        let cube = |sign| format!("({sign})^(1/3)");
        let u = cube(format!("{}+√({delta})", -&r / q(2)));
        let v = cube(format!("{}-√({delta})", -&r / q(2)));
        out.step("Take real cube roots", format!("u={u}, v={v}, uv={}", -&p / q(3)));
        out.check(format!("(u+v)³+({p})(u+v)+({r})=u³+v³+({r})=0"));
        let real = format!("{shift}u+v");
        if domain != Domain::Complex {
            out.roots(vec![real.clone()], false)
        }
        if domain != Domain::Real {
            out.enter_complex();
            out.step("Multiply by conjugate cube roots of unity", "((-1±i√(3))/2)³=1");
            let mut roots = vec![real];
            for sign in ["+", "-"] {
                roots.push(format!("{h}-(u+v)/2{sign}i√(3)(u-v)/2"))
            }
            out.roots(roots, true);
        }
    }
    Some(())
}

// A translated quartic is even precisely when its linear coefficient
// after depressing the cubic term vanishes. Decide the signs of both
// reduced roots by rational comparisons, without evaluating radicals.
fn shifted_even(out: &mut Report, p: &[Q], x: &str, domain: Domain) -> Option<()> {
    let [_, _, c, b, a] = p else { return None };
    let h = -b / (q(4) * a);
    if !at(&derivative(p), &h).is_zero() {
        return None;
    }
    let m = q(3) * &h * &h - c / (q(2) * a);
    let delta = &m * &m - at(p, &h) / a;
    if delta.is_zero() || at(p, &h).is_zero() {
        return None;
    }
    let t = if x == "t" { "y" } else { "t" };
    out.step("Only even powers occur. Substitute the square", format!("{t}={}², {}²={delta}", factor(&h, x), factor(&m, t)));
    let mut real = vec![];
    let mut extra = vec![];
    let mut complex_steps = vec![];
    for plus in [false, true] {
        let sign = if plus { "+" } else { "-" };
        let (value, positive) = if let Some(v) = sqrt_exact(&delta) {
            let root = if plus { &m + v } else { &m - v };
            (root.to_string(), root.is_positive())
        } else if delta.is_negative() {
            (format!("{m}{sign}{}i", radical(&delta.abs())), false)
        } else {
            let positive = if plus { m.is_positive() || delta > &m * &m } else { m.is_positive() && delta < &m * &m };
            (format!("{m}{sign}√({delta})"), positive)
        };
        let row = format!("{t}={value}, {}²={value}", factor(&h, x));
        if positive {
            out.step("Undo the substitution", row);
            real.extend(pair(&h, format!("√({value})")));
        } else {
            if domain != Domain::Complex && !delta.is_negative() {
                out.step("A real square cannot be negative", format!("{t}={value}<0"))
            }
            complex_steps.push(row);
            extra.extend(pair(&h, format!("√({value})")));
        }
    }
    if domain != Domain::Complex {
        if delta.is_negative() {
            out.step("A real square cannot be negative", format!("{delta}<0"))
        }
        out.roots(real.clone(), false);
    }
    if domain == Domain::Complex || domain == Domain::Auto && !extra.is_empty() {
        out.enter_complex();
        for row in complex_steps {
            out.step("Undo the substitution", row)
        }
        out.roots([real, extra].concat(), true)
    }
    Some(())
}

// For a square-free depressed quartic y^4+p y²+q y+r, q != 0,
// the resolvent has a positive root U since R(0)=-q² and R(+∞)>0.
// Sturm counts on the original polynomial determine the real branches
// without evaluating a radical or choosing a floating point tolerance.
fn ferrari(out: &mut Report, coeff: &[Q], x: &str, domain: Domain) -> Option<()> {
    let [e, d, c, b, a] = coeff else { return None };
    let shift = -b / (q(4) * a);
    let p = (c + q(3) * b * &shift + q(6) * a * &shift * &shift) / a;
    let linear = (d + q(2) * c * &shift + q(3) * b * shift.pow(2) + q(4) * a * shift.pow(3)) / a;
    if linear.is_zero() {
        return None;
    }
    let r = (e + d * &shift + c * shift.pow(2) + b * shift.pow(3) + a * shift.pow(4)) / a;
    let resolvent = vec![-linear.pow(2), p.pow(2) - q(4) * &r, q(2) * &p, q(1)];
    let intervals = search::isolate(&resolvent, false)?;
    let count = search::isolate(coeff, false)?.len();
    if !matches!(count, 0 | 2 | 4) {
        return None;
    }
    let y = if x == "y" { "t" } else { "y" };
    out.step("Remove the cubic term by a translation", format!("{x}={y}+({shift}), {}=0", show(&[r, p.clone(), linear.clone(), q(0), q(1)], y)));
    out.step("Form the Ferrari resolvent", format!("R(s)={}, R(0)<0, R(+∞)=+∞", show(&resolvent, "s")));
    out.step("Select the largest real root of the resolvent", format!("U=RootOf(R,{} )>0", intervals.len()));
    out.step("Factor the quartic into two quadratics", format!("({y}²+(({p})+U)/2)²=(√U·{y}-({linear})/(2√U))²"));
    out.step("Count real roots by Sturm sign variations", format!("N={count}, D_±=-2·({p})-U±2·({linear})/√U"));
    let mut real = vec![];
    let mut complex = vec![];
    for plus in [true, false] {
        let (sign, other) = if plus { ("+", "-") } else { ("-", "+") };
        let positive = count == 4 || count == 2 && plus == linear.is_positive();
        let cmp = if positive { ">" } else { "<" };
        out.step("Use the quadratic formula", format!("{y}²{sign}√U·{y}+(({p})+U{other}({linear})/√U)/2=0, D_({sign}){cmp}0"));
        for z in ["+", "-"] {
            let v = format!("({shift})+({other}√U{z}√(D_({sign})))/2");
            if positive {
                real.push(v)
            } else {
                complex.push(v)
            }
        }
    }
    finish(out, domain, real, complex);
    Some(())
}
