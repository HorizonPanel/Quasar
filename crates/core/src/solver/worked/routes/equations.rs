use super::*;
#[derive(Clone, Hash, PartialEq, Eq)]
struct Equation {
    left: Term,
    right: Term,
    real: bool,
}
impl Measure for Equation {
    fn weight(&self) -> (usize, usize) {
        (engine::size(&self.left) + engine::size(&self.right), self.left.to_string().len() + self.right.to_string().len())
    }
}
fn expand(queue: &mut Queue<Equation>, node: &Node<Equation>, x: &str, domain: Domain) {
    let g = &node.goal;
    for (a, b) in [(&g.left, &g.right), (&g.right, &g.left)] {
        if stopped() || a.constant().is_some() {
            continue;
        }
        if domain != Domain::Complex && a.poly(x).is_none() {
            if let Some((left, steps)) = symbolic::unrestricted(a, x) {
                queue.push(Equation { left, right: b.clone(), real: true }, Some(node), steps, 2)
            }
        }
        let mut push = |l: Term, r: Term, real: bool, name, condition: String| {
            if real && domain == Domain::Complex {
                return;
            }
            let rhs = r.constant().map(Num).unwrap_or(r);
            let line = format!("{condition}{a}={b} ⇔ {l}={rhs}");
            queue.push(Equation { left: l, right: rhs, real: g.real || real }, Some(node), vec![(name, line)], if real { 2 } else { 0 })
        };
        let k = b.constant();
        if let Fun("-", u) = a {
            push(*u.clone(), Fun("-", Box::new(b.clone())), false, "Isolate the variable expression", String::new())
        }
        if let Bin(op, u, v) = a {
            let move_term = "Isolate the variable expression";
            match op {
                '+' | '-' => {
                    // Move a polynomial across only when it simplifies a
                    // non-polynomial side. This avoids cycling on x=x+1.
                    if v.constant().is_some() || u.poly(x).is_none() && v.poly(x).is_some() && k.is_some() {
                        push(*u.clone(), bin(if *op == '+' { '-' } else { '+' }, b.clone(), *v.clone()), false, move_term, String::new());
                    }
                    if u.constant().is_some() || v.poly(x).is_none() && u.poly(x).is_some() && k.is_some() {
                        let r = if *op == '+' { bin('-', b.clone(), *u.clone()) } else { bin('-', *u.clone(), b.clone()) };
                        push(*v.clone(), r, false, move_term, String::new());
                    }
                }
                '*' => {
                    for (factor, rest) in [(u, v), (v, u)] {
                        if let Some(c) = factor.constant().filter(|v| !v.is_zero()) {
                            push(*rest.clone(), bin('/', b.clone(), Num(c.clone())), false, move_term, format!("{c}≠0, "));
                        } else if k == Some(q(0)) && factor.fun("exp").and_then(|v| v.poly(x)).is_some() {
                            push(*rest.clone(), Num(q(0)), false, "Divide by the nonzero exponential", format!("{factor}≠0, "));
                        }
                    }
                }
                '/' if v.constant().is_some_and(|c| !c.is_zero()) => push(*u.clone(), bin('*', b.clone(), *v.clone()), false, move_term, format!("{v}≠0, ")),
                '^' if k == Some(q(0)) && a.power().is_some_and(|(_, n)| n > 0) => push(*u.clone(), Num(q(0)), false, "A positive power vanishes exactly with its base", String::new()),
                _ => (),
            }
        }
        if let Some(t) = a.fun("sqrt") {
            if let Some(c) = k.as_ref().filter(|v| !v.is_negative()) {
                push(t.clone(), Num(c * c), true, "Square a nonnegative equality", format!("{c}≥0, "));
            }
        }
        if let Some(t) = a.fun("abs") {
            if let Some(c) = k.as_ref().filter(|v| !v.is_negative()) {
                push(bin('^', t.clone(), Num(q(2))), Num(c * c), true, "Square a nonnegative equality", format!("{c}≥0, "));
            }
        }
        if let Some(t) = a.fun("ln") {
            if let Some(z) = t.fun("exp") {
                push(z.clone(), b.clone(), true, "Undo inverse functions on their domain", format!("{t}>0, "))
            }
            if let Some(c) = b.fun("ln").and_then(Term::constant).filter(|v| v.is_positive()) {
                push(t.clone(), Num(c.clone()), true, "Use injectivity of the logarithm", format!("{c}>0, "));
            } else if k == Some(q(0)) {
                push(t.clone(), Num(q(1)), true, "Undo inverse functions on their domain", format!("{t}>0, "))
            }
        }
        if let Some(t) = a.fun("exp") {
            if let Some(u) = b.fun("exp") {
                push(t.clone(), u.clone(), true, "The real exponential is positive and strictly increasing", String::new())
            } else if k == Some(q(1)) {
                push(t.clone(), Num(q(0)), true, "The real exponential is positive and strictly increasing", String::new())
            }
            if let (Some(u), Some(c)) = (t.fun("ln"), k.as_ref().filter(|c| c.is_positive())) {
                push(u.clone(), b.clone(), true, "Undo inverse functions on their domain", format!("{c}>0, "));
            }
        }
    }
}
pub(in crate::solver::worked) fn solve(out: &mut Report, l: &Term, r: &Term, x: &str, domain: Domain, bounds: (&str, &str)) -> bool {
    let mut queue = Queue::default();
    queue.push(Equation { left: l.clone(), right: r.clone(), real: false }, None, vec![], 0);
    while let Some(node) = queue.next() {
        let g = &node.goal;
        let mode = if g.real { Domain::Real } else { domain };
        if let Some(mut proof) = symbolic::branches::solve(&g.left, &g.right, x, mode) {
            if g.real {
                proof.real_only(domain)
            }
            commit(out, node.lines, proof);
            return true;
        }
        for inverse in [true, false] {
            let mut proof = Report { domain: out.domain, ..Default::default() };
            let ok = if inverse { inverse::solve(&mut proof, &g.left, &g.right, x, mode, bounds) } else { rules::apply(&mut proof, &g.left, &g.right, x, mode, bounds, false) };
            if stopped() {
                return false;
            }
            if ok.is_some() && !proof.approximate {
                if g.real {
                    proof.real_only(domain)
                }
                commit(out, node.lines, proof);
                return true;
            }
        }
        if node.depth < DEPTH {
            expand(&mut queue, &node, x, domain)
        }
    }
    false
}
