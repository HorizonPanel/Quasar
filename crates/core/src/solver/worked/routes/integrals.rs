use super::*;
use std::collections::BTreeMap;

#[derive(Clone, Hash, PartialEq, Eq)]
struct Integral {
    f: Term,
    x: String,
    a: Q,
    b: Option<Q>,
    factor: Q,
}
impl Measure for Integral {
    fn weight(&self) -> (usize, usize) {
        (engine::size(&self.f), self.f.to_string().len())
    }
}
// Collect exact endpoint terms. An empty name denotes a rational constant.
#[derive(Default)]
struct Value(BTreeMap<String, Q>);
impl Value {
    fn add(&mut self, c: Q, name: impl Into<String>) {
        *self.0.entry(name.into()).or_default() += c
    }
    fn extend(&mut self, other: Self, k: &Q) {
        for (s, c) in other.0 {
            self.add(c * k, s)
        }
    }
    fn log(&mut self, c: Q, v: Q) {
        if v.is_one() {
            return;
        }
        if v < q(1) {
            self.add(-c, format!("ln({})", v.recip()))
        } else {
            self.add(c, format!("ln({v})"))
        }
    }
    fn exp(&mut self, c: Q, v: Q) {
        if v.is_zero() {
            self.add(c, "")
        } else if v.is_one() {
            self.add(c, "e")
        } else {
            self.add(c, format!("exp({v})"))
        }
    }
    fn text(&self) -> String {
        let mut s = String::new();
        for (name, c) in self.0.iter().rev() {
            if c.is_zero() {
                continue;
            }
            if c.is_negative() {
                s.push('-')
            } else if !s.is_empty() {
                s.push('+')
            }
            if name.is_empty() {
                s.push_str(&c.abs().to_string())
            } else if c.abs().numer().is_one() {
                s.push_str(name);
                if !c.denom().is_one() {
                    s.push_str(&format!("/{}", c.denom()))
                }
            } else {
                s.push_str(&format!("({})·{name}", c.abs()))
            }
        }
        if s.is_empty() {
            "0".into()
        } else {
            s
        }
    }
}
enum Area {
    Finite(Value),
    Diverges,
}
use Area::*;

fn antiderivative(p: &P) -> P {
    std::iter::once(q(0)).chain(p.iter().enumerate().map(|(i, c)| c / q(i as i64 + 1))).collect()
}
fn polynomial(g: &Integral, p: &P, lines: &mut Vec<Line>) -> Area {
    let f = antiderivative(p);
    lines.push(("Find an antiderivative", format!("F({})={}", g.x, show(&f, &g.x))));
    let mut value = Value::default();
    if let Some(b) = &g.b {
        let (hi, lo) = (at(&f, b), at(&f, &g.a));
        lines.push(("Evaluate the endpoints", format!("F({b})-F({})=({hi})-({lo})", g.a)));
        value.add(hi - lo, "");
    } else if p.iter().any(|c| !c.is_zero()) {
        lines.push(("Inspect the leading term", "|F|→∞".into()));
        return Diverges;
    }
    Finite(value)
}
fn exponential(t: &Term) -> Option<&Term> {
    match t {
        Fun("exp", a) => Some(a),
        Bin('^', a, b) if matches!(a.as_ref(),Symbol(s) if s=="e") => Some(b),
        _ => None,
    }
}
// Repeated integration by parts terminates as the polynomial degree drops.
fn parts(g: &Integral, mut p: P, arg: &Term, lines: &mut Vec<Line>) -> Option<Area> {
    let linear = arg.poly(&g.x)?;
    let [_, k] = linear.as_slice() else { return None };
    let mut f = vec![q(0)];
    while !p.iter().all(Zero::is_zero) {
        if stopped() {
            return None;
        }
        let part = p.iter().map(|v| v / k).collect::<P>();
        if p.len() > 1 {
            lines.push(("Integrate by parts and lower the degree", format!("∫u dv=uv-∫v du, u={}, v=exp({arg})/({k}), u′={}", show(&p, &g.x), show(&derivative(&p), &g.x))));
        }
        f = combine(f, part.clone(), '+')?;
        p = derivative(&part).into_iter().map(|v| -v).collect()
    }
    lines.push(("Find an antiderivative", format!("F({})=({})·exp({arg})", g.x, show(&f, &g.x))));
    let mut value = Value::default();
    if let Some(b) = &g.b {
        value.exp(at(&f, b), at(&linear, b))
    } else if k.is_negative() || f.iter().all(Zero::is_zero) {
        lines.push(("Compare exponential growth", "F→0".into()))
    } else {
        lines.push(("Compare exponential growth", "|F|→∞".into()));
        return Some(Diverges);
    }
    value.exp(-at(&f, &g.a), at(&linear, &g.a));
    Some(Finite(value))
}

fn primitive(g: &Integral, lines: &mut Vec<Line>) -> Option<Area> {
    let (a, b, x) = (&g.a, &g.b, g.x.as_str());
    let mut value = Value::default();
    if let Some(p) = g.f.poly(x) {
        return Some(polynomial(g, &p, lines));
    }
    if let Some(arg) = exponential(&g.f) {
        return parts(g, vec![q(1)], arg, lines);
    }
    if let Some((u, v)) = g.f.split('*') {
        for (w, f) in [(u, v), (v, u)] {
            if let (Some(p), Some(arg)) = (w.poly(x), exponential(f)) {
                return parts(g, p, arg, lines);
            }
        }
    }
    if let Fun(name, t) = &g.f {
        if t.as_ref() != &Symbol(x.into()) {
            return None;
        }
        let b = b.as_ref()?;
        match *name {
            "ln" if !a.is_negative() => {
                lines.push(("Integrate by parts and lower the degree", format!("u=ln({x}), v={x}, F({x})={x}·ln({x})-{x}")));
                if a.is_zero() {
                    lines.push(("Evaluate the lower endpoint by a limit", format!("{x}·ln({x})→0")))
                } else {
                    value.log(-a, a.clone())
                }
                value.log(b.clone(), b.clone());
                value.add(a - b, "");
            }
            "sin" | "cos" => {
                let sine = *name == "sin";
                let k = q(if sine { -1 } else { 1 });
                let fun = if sine { "cos" } else { "sin" };
                lines.push(("Find an antiderivative", format!("F({x})={k}·{fun}({x})")));
                for (v, c) in [(b, k.clone()), (a, -k)] {
                    if v.is_zero() {
                        if sine {
                            value.add(c, "")
                        }
                    } else {
                        value.add(c, format!("{fun}({v})"))
                    }
                }
            }
            "sqrt" if !a.is_negative() => {
                lines.push(("Find an antiderivative", format!("F({x})=2·{x}^(3/2)/3")));
                for (v, c) in [(b, q(2)), (a, q(-2))] {
                    let scale = c * v / q(3);
                    if let Some(s) = sqrt_exact(v) {
                        value.add(scale * s, "")
                    } else {
                        value.add(scale, format!("sqrt({v})"))
                    }
                }
            }
            _ => return None,
        }
        return Some(Finite(value));
    }
    let (n, d) = g.f.split('/')?;
    let (p, r) = (n.poly(x)?, d.poly(x)?);
    let [c] = p.as_slice() else { return None };
    if c.is_zero() {
        return None;
    }
    if let [v, k] = r.as_slice() {
        let root = -v / k;
        if &root >= a && b.as_ref().is_none_or(|b| &root <= b) {
            lines.push(("Find the pole", format!("{x}={root}, 1/|{x}-({root})|")));
            return Some(Diverges);
        }
        lines.push(("Find an antiderivative", format!("F({x})=({c})·ln(|{d}|)/({k})")));
        let Some(b) = b else {
            lines.push(("Inspect the leading term", "|F|→∞".into()));
            return Some(Diverges);
        };
        value.log(c / k, (at(&r, b) / at(&r, a)).abs());
        return Some(Finite(value));
    }
    if r.len() >= 3 && r[..r.len() - 1].iter().all(Zero::is_zero) {
        let degree = r.len() as i32 - 1;
        if a <= &q(0) && b.as_ref().is_none_or(|b| b >= &q(0)) {
            lines.push(("Find the pole", format!("{x}=0")));
            return Some(Diverges);
        }
        let scale = c / r.last()? / q(1 - degree as i64);
        lines.push(("Find an antiderivative", format!("F({x})=({scale})·{x}^({})", 1 - degree)));
        let v = b.as_ref().map_or_else(|| q(0), |b| b.pow(1 - degree)) - a.pow(1 - degree);
        value.add(scale * v, "");
        return Some(Finite(value));
    }
    let [h, j, k] = r.as_slice() else { return None };
    let delta = q(4) * k * h - j * j;
    if delta.is_positive() {
        lines.push(("Complete the square", format!("4·({k})·({d})=(2·({k})·{x}+({j}))^2+{delta}")));
        let Some(root) = sqrt_exact(&delta) else {
            let root = format!("√({delta})");
            lines.push(("Find an antiderivative", format!("F({x})=({})·atan((2·({k})·{x}+({j}))/{root})/{root}", q(2) * c)));
            for (v, s) in [(b.as_ref(), c.clone()), (Some(a), -c)] {
                if let Some(v) = v {
                    let z = q(2) * k * v + j;
                    if !z.is_zero() {
                        value.add(q(2) * s, format!("atan(({z})/{root})/{root}"))
                    }
                } else {
                    value.add(if k.is_positive() { s } else { -s }, format!("π/{root}"))
                }
            }
            return Some(Finite(value));
        };
        let scale = q(2) * c / &root;
        lines.push(("Find an antiderivative", format!("F({x})=({scale})·atan((2·({k})·{x}+({j}))/({root}))")));
        for (v, s) in [(b.as_ref(), scale.clone()), (Some(a), -scale)] {
            let Some(v) = v else {
                value.add((if k.is_positive() { s } else { -s }) / q(2), "π");
                continue;
            };
            let t = (q(2) * k * v + j) / &root;
            if t.abs().is_one() {
                value.add(s * t / q(4), "π")
            } else if !t.is_zero() {
                value.add(s, format!("atan({t})"))
            }
        }
        return Some(Finite(value));
    }
    let roots = quad(&r)?;
    let (u, v) = (&roots[0], &roots[1]);
    if roots.iter().any(|z| z >= a && b.as_ref().is_none_or(|b| z <= b)) {
        lines.push(("Find the pole", format!("{x}∈{{{u},{v}}}")));
        return Some(Diverges);
    }
    if u == v {
        let scale = -c / k;
        lines.push(("Find an antiderivative", format!("F({x})=({scale})/({x}-({u}))")));
        value.add(scale * (b.as_ref().map_or_else(|| q(0), |z| (z - u).recip()) - (a - u).recip()), "");
        return Some(Finite(value));
    }
    let scale = c / (k * (u - v));
    lines.push(("Decompose into partial fractions", format!("({n})/({d})=({scale})·(1/({x}-({u}))-1/({x}-({v})))")));
    let mut ratio = (a - v) / (a - u);
    if let Some(b) = b {
        ratio *= (b - u) / (b - v)
    }
    value.log(scale, ratio.abs());
    Some(Finite(value))
}

fn substitution(g: &Integral, weight: &Term, outer: &Term, denom: bool) -> Option<(Integral, Vec<Line>)> {
    let x = &g.x;
    let arg = match outer {
        _ if denom => outer,
        Fun("sin" | "cos" | "exp" | "ln" | "sqrt", u) => u,
        _ => exponential(outer)?,
    };
    let p = arg.poly(x)?;
    if p.len() < 2 || arg == &Symbol(x.clone()) {
        return None;
    }
    let dp = derivative(&p);
    let w = weight.poly(x)?;
    let (ratio, rem) = divide(&w, &dp)?;
    let [k] = ratio.as_slice() else { return None };
    if k.is_zero() || !rem.iter().all(Zero::is_zero) {
        return None;
    }
    let signs = shifted(&dp, &g.a)?;
    let neg = signs.iter().all(|v| !v.is_positive());
    if !neg && signs.iter().any(Signed::is_negative) {
        return None;
    }
    let symbol = if x == "u" { "v" } else { "u" };
    let var = Symbol(symbol.into());
    let reverse = neg && g.b.is_none();
    let dir = if reverse { q(-1) } else { q(1) };
    let u = if reverse { Fun("-", Box::new(var)) } else { var };
    let f = if denom {
        bin('/', Num(q(1)), u)
    } else {
        let name = if let Fun(name, _) = outer { *name } else { "exp" };
        Fun(name, Box::new(u))
    };
    let mut a = at(&p, &g.a) * &dir;
    let mut b = g.b.as_ref().map(|end| at(&p, end) * &dir);
    let mut scale = k * &dir;
    let sign = if reverse { "-" } else { "" };
    let mut lines = vec![
        ("Substitute the inner function", format!("{symbol}={sign}({arg}), d{symbol}={sign}({})d{x}", show(&dp, x))),
        ("Check monotonicity on the integration interval", format!("{}{}0", show(&dp, x), if neg { "≤" } else { "≥" })),
    ];
    if let Some(end) = &mut b {
        if *end < a {
            std::mem::swap(&mut a, end);
            scale = -scale;
        }
    }
    let top = b.as_ref().map_or_else(|| "∞".into(), ToString::to_string);
    let factor = &g.factor * scale;
    lines.push(("Transform the integration bounds", format!("({factor})·∫_({a})^({top}) ({f}) d{symbol}")));
    Some((Integral { f, x: symbol.into(), a, b, factor }, lines))
}
fn expand(queue: &mut Queue<Integral>, node: &Node<Integral>) {
    let g = &node.goal;
    let mut add = |goal, lines, penalty| queue.push(goal, Some(node), lines, penalty);
    let one = Num(q(1));
    let mut candidates = vec![(&one, &g.f, false)];
    if let Some((a, b)) = g.f.split('*') {
        candidates.extend([(a, b, false), (b, a, false)])
    }
    if let Some((a, b)) = g.f.split('/') {
        candidates.push((a, b, true));
        if let Some((p, d)) = a.poly(&g.x).zip(b.poly(&g.x)) {
            if p.len() >= d.len() && d.len() > 1 {
                if let Some((s, r)) = divide(&p, &d) {
                    let whole = poly_term(&s, &g.x);
                    let f = if r.iter().all(Zero::is_zero) { whole } else { bin('+', whole, bin('/', poly_term(&r, &g.x), b.clone())) };
                    add(Integral { f: f.clone(), ..g.clone() }, vec![("Divide the polynomials on the original domain", format!("{b}≠0, {}={f}", g.f))], 1)
                }
            }
        }
    }
    for (weight, outer, denom) in candidates {
        if let Some((new, steps)) = substitution(g, weight, outer, denom) {
            add(new, steps, 0)
        }
        if !denom && outer != &g.f {
            if let Some(c) = weight.constant().filter(|v| !v.is_zero()) {
                add(Integral { f: outer.clone(), factor: &g.factor * &c, ..g.clone() }, vec![("Take a constant outside the integral", format!("{}=({c})·{outer}", g.f))], 1)
            }
        }
    }
}
fn search(goal: Integral, budget: &mut usize, depth: usize) -> Option<(Vec<Line>, Area)> {
    let mut queue = Queue::default();
    queue.push(goal, None, vec![], 0);
    while let Some(node) = queue.next() {
        if node.depth + depth > DEPTH {
            continue;
        }
        *budget = budget.checked_sub(1)?;
        let g = &node.goal;
        let mut lines = node.lines.clone();
        let mut result = primitive(g, &mut lines);
        if result.is_none() && node.depth + depth < DEPTH {
            lines = node.lines.clone();
            if let Bin(op @ ('+' | '-'), a, b) = &g.f {
                let mut split = || {
                    let mut sum = Value::default();
                    let mut trail = vec![("Use linearity after checking both integrals", format!("∫({})d{}=∫({a})d{}{op}∫({b})d{}", g.f, g.x, g.x, g.x))];
                    for (t, c) in [(a, q(1)), (b, if *op == '+' { q(1) } else { q(-1) })] {
                        let sub = Integral { f: *t.clone(), factor: q(1), ..g.clone() };
                        let (proof, Finite(v)) = search(sub, budget, depth + node.depth + 1)? else { return None };
                        trail.extend(proof);
                        sum.extend(v, &c)
                    }
                    Some((trail, Finite(sum)))
                };
                if let Some((trail, v)) = split() {
                    lines.extend(trail);
                    result = Some(v)
                }
            }
        }
        if let Some(area) = result {
            let answer = match area {
                Diverges => Diverges,
                Finite(v) => {
                    let mut total = Value::default();
                    total.extend(v, &g.factor);
                    let hi = g.b.as_ref().map_or_else(|| "∞".into(), ToString::to_string);
                    lines.push(("Evaluate the endpoints", format!("({})·∫_({})^({hi}) ({}) d{}={}", g.factor, g.a, g.f, g.x, total.text())));
                    Finite(total)
                }
            };
            return Some((lines, answer));
        }
        if depth + node.depth < DEPTH {
            expand(&mut queue, &node)
        }
    }
    None
}
pub(super) fn solve(f: Term, x: &str, a: Q, b: Option<Q>, budget: &mut usize, depth: usize) -> Option<Proof> {
    let Some((lines, result)) = search(Integral { f: f.clone(), x: x.into(), a: a.clone(), b: b.clone(), factor: q(1) }, budget, depth) else { return special_integral(&f, x, &a, b.as_ref()) };
    Some(match result {
        Diverges => done(lines, NO, ""),
        Finite(v) => done(lines, YES, v.text()),
    })
}

// At multiples of π/2 every boundary term is rational times a power of π.
pub(super) fn trig(f: &Term, x: &str, a: Q, b: Q) -> Option<Proof> {
    let (mut p, t) = if let Some((u, v)) = f.split('*') {
        if let Some(p) = u.poly(x) {
            (p, v)
        } else {
            (v.poly(x)?, u)
        }
    } else {
        (vec![q(1)], f)
    };
    let Fun(name @ ("sin" | "cos"), arg) = t else { return None };
    let linear = arg.poly(x)?;
    let [h, k] = linear.as_slice() else { return None };
    if !h.is_zero() || k.is_zero() {
        return None;
    }
    let mut sine = *name == "sin";
    let mut value = Value::default();
    let mut lines = vec![];
    while !p.iter().all(Zero::is_zero) {
        if stopped() {
            return None;
        }
        let c = q(if sine { -1 } else { 1 }) / k;
        let fun = if sine { "cos" } else { "sin" };
        let dp = derivative(&p);
        lines.push(("Integrate by parts and lower the degree", format!("∫u dv=uv-∫v du, u={}, v=({c})·{fun}({arg}), u′={}", show(&p, x), show(&dp, x))));
        for (v, sign) in [(&b, q(1)), (&a, q(-1))] {
            let halves = v * k * q(2);
            if !halves.is_integer() {
                return None;
            }
            let j = halves.to_integer().to_i64()?.rem_euclid(4) as usize;
            let z = if sine { [1, 0, -1, 0][j] } else { [0, 1, 0, -1][j] };
            for (i, w) in p.iter().enumerate() {
                let atom = match i {
                    0 => String::new(),
                    1 => "π".into(),
                    _ => format!("π^{i}"),
                };
                value.add(w * &c * &sign * q(z) * v.pow(i as i32), atom);
            }
        }
        sine = !sine;
        p = dp.iter().map(|w| -w * &c).collect();
    }
    lines.push(("Evaluate the endpoints", format!("F(({b})·π)-F(({a})·π)={}", value.text())));
    Some(done(lines, YES, value.text()))
}

// Euler integrals on the positive half-line and unit interval.
fn special_integral(f: &Term, x: &str, a: &Q, b: Option<&Q>) -> Option<Proof> {
    if stopped() || !a.is_zero() {
        return None;
    }
    let mut s = q(1);
    let mut t = q(1);
    let mut scale = q(1);
    let mut decay = None;
    for factor in f.parts('*') {
        if let Some(c) = factor.constant() {
            scale *= c;
            continue;
        }
        if let Some(u) = exponential(factor) {
            if decay.is_some() || b.is_some() {
                return None;
            }
            let p = u.poly(x)?;
            if p.len() < 2 || !p.last()?.is_negative() || !p[..p.len() - 1].iter().all(Zero::is_zero) {
                return None;
            }
            decay = Some((-p.last()?, q(p.len() as i64 - 1)));
            continue;
        }
        let (base, power) = if let Some((base, p)) = factor.split('^') {
            (base, p.constant()?)
        } else if let Some(base) = factor.fun("sqrt") {
            (base, q(1) / q(2))
        } else {
            (factor, q(1))
        };
        let p = base.poly(x)?;
        if p == [q(0), q(1)] {
            s += power
        } else if p == [q(1), q(-1)] && b == Some(&q(1)) {
            t += power
        } else {
            return None;
        }
    }
    if scale.is_zero() {
        return None;
    }
    let mut lines = vec![];
    if b == Some(&q(1)) {
        lines.push(("Check both endpoint exponents", format!("α={s}, β={t}, α>0, β>0 ⇔ B(α,β)<∞")));
        if !s.is_positive() || !t.is_positive() {
            return Some(done(lines, NO, ""));
        }
        lines.push(("Use the Euler beta integral", format!("B({s},{t})=Γ({s})·Γ({t})/Γ({})", &s + &t)));
        let mut v = Value::default();
        if let (Some((u, m)), Some((w, n)), Some((d, k))) = (gamma(&s), gamma(&t), gamma(&(&s + &t))) {
            lines.push(("Use the gamma recurrence", "Γ(1)=1, Γ(1/2)=√π, Γ(u+1)=u·Γ(u)".into()));
            v.add(scale * u * w / d, if m && n && !k { "π" } else { "" });
        } else {
            v.add(scale, format!("B({s},{t})"))
        }
        return Some(done(lines, YES, v.text()));
    }
    let (k, d) = decay?;
    lines.push(("Check the power at zero and the decay at infinity", format!("s={s}, k={k}>0, d={d}>0")));
    if !s.is_positive() {
        return Some(done(lines, NO, ""));
    }
    let z = &s / &d;
    lines.push(("Substitute the inner function", format!("u=({k})·{x}^({d}), du=({})·{x}^({})d{x}", &d * &k, &d - q(1))));
    lines.push(("Use the Euler gamma integral", format!("∫_(0)^∞ u^({})·exp(-u)du=Γ({z}), {z}>0", &z - q(1))));
    let mut v = Value::default();
    let (c, mut atom) = if let Some((c, m)) = gamma(&z) {
        lines.push(("Use the gamma recurrence", "Γ(1)=1, Γ(1/2)=√π, Γ(u+1)=u·Γ(u)".into()));
        (c, if m { String::from("√π") } else { String::new() })
    } else {
        (q(1), format!("Γ({z})"))
    };
    if !k.is_one() {
        if atom.is_empty() {
            atom.push('1')
        }
        atom.push_str(&format!("/({k})^({z})"))
    }
    v.add(scale * c / d, atom);
    Some(done(lines, YES, v.text()))
}
// Integer and half-integer recurrence. The flag denotes a factor of sqrt(pi).
fn gamma(v: &Q) -> Option<(Q, bool)> {
    if !v.is_positive() {
        return None;
    }
    if !(v * q(2)).is_integer() || v > &q(64) {
        return None;
    }
    let mut c = q(1);
    let mut z = v.clone();
    while z > q(1) {
        z -= q(1);
        c *= &z
    }
    Some((c, !z.is_one()))
}
