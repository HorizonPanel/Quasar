//! Real symbolic operations. Preserve domain obligations even when the
//! simplified expression no longer contains the restricted subexpression.
use super::*;
use Term::*;
mod analysis;
pub(super) mod differentiate;
mod normal;
pub(super) mod ode;
pub(super) mod primitive;
use differentiate::diff;
fn fun(name: &'static str, t: Term) -> Term {
    Fun(name, Box::new(t))
}
fn real_positive(t: &Term) -> bool {
    if stopped() {
        return false;
    }
    if let Some(c) = t.constant() {
        return c.is_positive();
    }
    match t {
        Symbol(s) => matches!(s.as_str(), "e" | "π" | "tau"),
        Fun("exp" | "cosh", _) => true,
        Bin('+', u, v) => {
            let (left, right) = (real_positive(u), real_positive(v));
            left && (right || weakly_nonnegative(v)) || right && weakly_nonnegative(u)
        }
        Bin('*' | '/', u, v) => real_positive(u) && real_positive(v),
        _ => false,
    }
}
fn nonnegative(t: &Term) -> bool {
    real_positive(t) || weakly_nonnegative(t)
}
fn weakly_nonnegative(t: &Term) -> bool {
    t == &Num(q(0)) || matches!(t, Fun("abs" | "sqrt", _)) || t.power().is_some_and(|(_, n)| n % 2 == 0)
}
fn conditions(t: &Term, strict: bool, guards: &mut Vec<String>) -> Option<()> {
    if stopped() {
        return None;
    }
    let mut require = |a: &Term, op: &str| -> Option<()> {
        if real_positive(a) || op == "≥" && nonnegative(a) {
            return Some(());
        }
        if let Some(c) = a.constant() {
            return (match op {
                "≠" => !c.is_zero(),
                ">" => c.is_positive(),
                _ => !c.is_negative(),
            })
            .then_some(());
        }
        if normal::ratio(a, &Num(q(1))).is_some_and(|v| v.is_zero()) && op != "≥" {
            return None;
        }
        let s = format!("{a}{op}0");
        if !guards.contains(&s) {
            guards.push(s)
        }
        Some(())
    };
    match t {
        Bin(op, a, b) => {
            match op {
                '/' => require(b, "≠")?,
                '^' => match t.power() {
                    Some((_, n)) if n <= 0 => require(a, "≠")?,
                    None => require(a, ">")?,
                    _ => (),
                },
                '+' | '-' | '*' => (),
                _ => return None,
            }
            conditions(a, strict, guards)?;
            conditions(b, strict, guards)?
        }
        Fun(name, u) => {
            match *name {
                "ln" | "Ci" => require(u, ">")?,
                "Ei" => require(u, "≠")?,
                "Si" | "erf" => (),
                "sqrt" => require(u, if strict { ">" } else { "≥" })?,
                "abs" if strict => require(u, "≠")?,
                "tan" => require(&Fun("cos", u.clone()), "≠")?,
                "acos" | "asin" => require(&bin('-', Num(q(1)), bin('^', *u.clone(), Num(q(2)))), if strict { ">" } else { "≥" })?,
                "-" | "sin" | "cos" | "exp" | "sinh" | "cosh" | "tanh" | "atan" | "abs" => (),
                _ => return None,
            }
            conditions(u, strict, guards)?
        }
        _ => (),
    }
    Some(())
}
fn identity(t: &Term, lines: &mut Vec<engine::Line>) -> Term {
    let node = match t {
        Bin(k, a, b) => bin(*k, identity(a, lines), identity(b, lines)),
        Fun(n, a) => fun(n, identity(a, lines)),
        _ => return t.clone(),
    };
    let mut next = None;
    if let Fun(n, a) = &node {
        next = match *n {
            "ln" => a.fun("exp").cloned(),
            "exp" => a.fun("ln").cloned(),
            "sqrt" => a.power().filter(|(_, n)| *n == 2).map(|(v, _)| fun("abs", v.clone())),
            "abs" if nonnegative(a) => Some(*a.clone()),
            _ => None,
        }
    }
    if let Some((a, b)) = node.split('+') {
        for (u, v) in [(a, b), (b, a)] {
            if let (Some((s, 2)), Some((c, 2))) = (u.power(), v.power()) {
                if s.fun("sin").is_some() && s.fun("sin") == c.fun("cos") {
                    next = Some(Num(q(1)))
                }
            }
        }
    }
    if let Some(result) = next {
        lines.push(("Apply an identity on the original domain", format!("{node}={result}")));
        result
    } else {
        node
    }
}
fn show_result(t: &Term, x: &str) -> String {
    if let Some(p) = t.poly(x) {
        return show(&p, x);
    }
    t.to_string()
}
fn derive(t: &Term, x: &str, lines: &mut Vec<engine::Line>) -> Option<Term> {
    let d = diff(t, x, &mut 160)?;
    if lines.len() < 16 {
        let mut sub = |u: &Term| {
            if !matches!(u, Num(_) | Symbol(_)) && engine::size(u) < 48 {
                if let Some(du) = diff(u, x, &mut 80) {
                    lines.push(("Find the derivative", format!("d/d{x}({u})={du}")));
                }
            }
        };
        match t {
            Bin(_, a, b) => {
                sub(a);
                sub(b)
            }
            Fun(_, u) => sub(u),
            _ => (),
        }
    }
    if engine::size(&d) > engine::SIZE {
        return None;
    }
    let label = match t {
        Bin('*', _, _) => "Use the product rule",
        Bin('/', _, _) => "Use the quotient rule",
        Bin('^', _, b) if b.constant().is_none() => "Use logarithmic differentiation",
        Bin('+' | '-', _, _) => "Use linearity of differentiation",
        _ => "Apply the chain rule",
    };
    lines.push((label, format!("d/d{x}({t})={d}")));
    let reduced = normal::reduce(&d, x).filter(|r| engine::size(r) <= engine::size(&d)).unwrap_or_else(|| d.clone());
    if reduced != d {
        lines.push(("Expand and collect like terms", format!("{d}={reduced}")))
    }
    Some(reduced)
}
pub(super) fn request(out: &mut Report, [src, params, options, _, _]: [&str; 5], domain: Domain) -> bool {
    if query::differential(src) {
        let options = if options.starts_with(";method=") { options } else { "" };
        ode::solve(out, &format!("{src}{options}"), params);
        return true;
    }
    if src.contains(['<', '>', '≤', '≥']) || src.starts_with("system(") || src.starts_with("det(") || src.starts_with("eigen(") {
        let result = if domain == Domain::Complex {
            None
        } else if src.contains(['<', '>', '≤', '≥']) {
            signs::solve(out, src, params)
        } else {
            linear::solve(out, src, params)
        };
        if result.is_none() {
            out.steps.truncate(1);
            out.finish(Status::Unknown, "No verified symbolic transformation", "?")
        }
        return true;
    }
    let Some((name, body)) = src.trim().split_once('(') else { return false };
    if !matches!(name, "diff" | "derivative" | "simplify" | "primitive" | "gradient" | "residue" | "laurent" | "taylor" | "analyze" | "ode2" | "boxint" | "contour" | "fourier") {
        return false;
    }
    let result = (|| {
        if domain == Domain::Complex && !matches!(name, "residue" | "laurent" | "contour") {
            return None;
        }
        let args = query::split(body.strip_suffix(')')?, ',')?;
        let x = args.get(1).copied().unwrap_or("x");
        if args.len() > 2 && !matches!(name, "gradient" | "boxint" | "contour") && !(args.len() == 3 && matches!(name, "residue" | "taylor" | "laurent")) {
            return None;
        }
        let id = index(x).ok()?;
        let (_, values, mask) = query::bindings(params, 1 << id)?;
        if values.iter().enumerate().any(|(i, v)| i != id && mask & (1 << i) != 0 && v.is_none()) {
            return None;
        }
        let f = Formula::exact(args[0])?;
        if domain == Domain::Auto && f.variables & (1 << 8) != 0 && mask & (1 << 8) == 0 && !(name == "gradient" && args[1..].contains(&"i")) {
            return None;
        }
        let t = Term::parse(&f, &values)?;
        if engine::size(&t) > engine::SIZE {
            return None;
        }
        if !params.is_empty() {
            out.step("Substitute parameters", params)
        }
        let mut guards = vec![];
        conditions(&t, matches!(name, "diff" | "derivative" | "gradient"), &mut guards)?;
        let mut lines = vec![];
        let value = match name {
            "fourier" => analysis::fourier(&t, x, &mut lines)?,
            "contour" if args.len() == 4 => analysis::contour(&t, x, query::rational_value(args[2], params)?, query::rational_value(args[3], params)?, &mut lines)?,
            "boxint" if guards.is_empty() && args[1..].chunks(3).all(|axis| index(axis[0]).is_ok_and(|id| values[id].is_none())) => normal::integrate_box(&t, &args[1..], &mut lines)?,
            "analyze" => analysis::analyze(&t, x, &mut lines)?,
            "ode2" => analysis::ode(&t, x, &mut lines)?,
            "residue" | "laurent" | "taylor" => {
                let a = Term::parse(&Formula::exact(args.get(2).copied().unwrap_or("0"))?, &values)?.constant()?;
                analysis::expand(&t, x, name, a, &mut lines)?
            }
            "simplify" => {
                let b = simplify(&t, x, &mut lines)?;
                if lines.is_empty() {
                    lines.push(("Expand and collect like terms", format!("{t}={}", show_result(&b, x))))
                }
                show_result(&b, x)
            }
            "diff" | "derivative" => show_result(&derive(&t, x, &mut lines)?, x),
            "gradient" if (3..=9).contains(&args.len()) => {
                let mut parts = vec![];
                for v in &args[1..] {
                    let i = index(v).ok()?;
                    if values[i].is_some() {
                        return None;
                    }
                    parts.push(show_result(&derive(&t, v, &mut lines)?, v))
                }
                format!("({})", parts.join(", "))
            }
            "primitive" => {
                let f = primitive::find(&t, x, &mut lines)?;
                conditions(&f, true, &mut guards)?;
                format!("{} + C", show_result(&f, x))
            }
            _ => return None,
        };
        if !guards.is_empty() {
            out.step("Work on intervals satisfying these conditions", guards.join(", "))
        }
        for (rule, line) in lines {
            out.step(rule, line)
        }
        Some(value)
    })();
    if let Some(v) = result {
        out.finish(Status::Complete, "Result", v)
    } else {
        out.finish(Status::Unknown, "No verified symbolic transformation", "?")
    }
    true
}

#[cfg(test)]
mod tests;

pub(super) mod branches;
mod linear;
mod signs;
fn sample(lo: Option<&Q>, hi: Option<&Q>) -> Q {
    match (lo, hi) {
        (None, None) => q(0),
        (Some(l), None) => l + q(1),
        (None, Some(h)) => h - q(1),
        (Some(l), Some(h)) => (l + h) / q(2),
    }
}
fn interval(lo: Option<&Q>, hi: Option<&Q>, left: bool, right: bool) -> String {
    let l = if left && lo.is_some() { "[" } else { "(" };
    let r = if right && hi.is_some() { "]" } else { ")" };
    format!("{l}{}, {}{r}", lo.map_or_else(|| "-∞".into(), ToString::to_string), hi.map_or_else(|| "∞".into(), ToString::to_string))
}

// A normal form can be larger than its input. Keep it as a frontier
// state so it can expose a subsequent identity, but prefer compact results.
fn simplify(t: &Term, x: &str, lines: &mut Vec<engine::Line>) -> Option<Term> {
    use engine::{Measure, Queue};
    let mut queue = Queue::default();
    queue.push(t.clone(), None, vec![], 0);
    let mut best = None;
    let mut cost = (usize::MAX, usize::MAX);
    while let Some(node) = queue.next() {
        let a = &node.goal;
        if a.weight() < cost {
            cost = a.weight();
            best = Some((a.clone(), node.lines.clone()));
        }
        if node.depth >= engine::DEPTH {
            continue;
        }
        let mut proof = vec![];
        let next = identity(a, &mut proof);
        if &next != a {
            queue.push(next, Some(&node), proof, 0)
        }
        if let Some(b) = normal::reduce(a, x).filter(|v| v != a) {
            let line = format!("{a}={b}");
            queue.push(b, Some(&node), vec![("Expand and collect like terms", line)], 1)
        }
        if let Some((u, v)) = a.split('/') {
            let mut top = u.parts('*');
            let mut bottom = v.parts('*');
            let mut cancel = vec![];
            top.retain(|f| {
                if let Some(i) = bottom.iter().position(|g| g == f) {
                    bottom.remove(i);
                    cancel.push(("Cancel a nonzero common factor", format!("{f}≠0")));
                    false
                } else {
                    true
                }
            });
            if !cancel.is_empty() {
                let product = |v: Vec<&Term>| v.into_iter().cloned().reduce(|a, b| bin('*', a, b)).unwrap_or(Num(q(1)));
                let b = if bottom.is_empty() { product(top) } else { bin('/', product(top), product(bottom)) };
                cancel.push(("Expand and collect like terms", format!("{a}={b}")));
                queue.push(b, Some(&node), cancel, 0);
            }
        }
    }
    let (result, path) = best?;
    lines.extend(path);
    Some(result)
}
pub(super) fn unrestricted(t: &Term, x: &str) -> Option<(Term, Vec<engine::Line>)> {
    let mut guards = vec![];
    conditions(t, false, &mut guards)?;
    if !guards.is_empty() {
        return None;
    }
    let mut lines = vec![];
    let result = simplify(t, x, &mut lines)?;
    (result != *t).then_some((result, lines))
}
