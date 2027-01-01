//! Bounded best-first proof search. Only exact identities enter the queue.
//! Local equivalents and Taylor remainders are checked on the complete quotient.
use super::*;
use std::collections::HashSet;
use Term::*;
mod compose;
mod forms;
use compose::Finite;

use engine::{Line, DEPTH, SIZE, STATES};
type Queue = engine::Queue<Goal>;
type Node = engine::Node<Goal>;

#[derive(Clone, Hash, PartialEq, Eq)]
struct Goal {
    expr: Term,
    // A substitution has a new limiting point and possibly a new side.
    at_zero: Option<&'static str>,
    // Logarithms awaiting inversion, part of the proof obligation.
    lifts: u8,
}
impl engine::Measure for Goal {
    fn weight(&self) -> (usize, usize) {
        (engine::size(&self.expr), self.expr.to_string().len())
    }
}
fn one() -> Term {
    Num(q(1))
}
fn fun(name: &'static str, arg: Term) -> Term {
    Fun(name, Box::new(arg))
}
fn product(a: Term, b: Term) -> Term {
    if a == one() {
        b
    } else if b == one() {
        a
    } else {
        bin('*', a, b)
    }
}
fn quotient(a: Term, b: Term) -> Term {
    if b == one() {
        a
    } else {
        bin('/', a, b)
    }
}

fn logarithm(local: &Local<'_>, base: &Term, power: &Term) -> Option<(Vec<Line>, Term)> {
    if power.constant().is_some() {
        return None;
    }
    let mut lines = vec![("Choose a local variable", local.substitution())];
    if let Some(u) = forms::exponential(base) {
        lines.push(("Check positivity near the limit", format!("{base}>0")));
        if let Some(form) = forms::power_form(local, base, power) {
            lines.push(form)
        }
        let result = product(power.clone(), u.clone());
        lines.push(("Take the logarithm of the positive power", format!("y=({base})^({power}), ln(y)={result}")));
        return Some((lines, result));
    }
    let b = local.series(base)?;
    let lead = b.first()?;
    // In a two-sided punctured interval an odd leading power changes sign.
    let odd = b.order % 2 != 0;
    if odd && local.inf.is_none() && local.side.is_empty() {
        return None;
    }
    if lead.is_negative() ^ (odd && local.inf.unwrap_or(local.side == "-")) {
        return None;
    }
    let test = if b.order == 0 { format!("{base}→{lead}>0") } else { format!("{base}∼({lead})·h^({})>0", b.order) };
    lines.push(("Check positivity near the limit", test));
    if let Some(form) = forms::power_form(local, base, power) {
        lines.push(form)
    }
    if b.value() == Some(q(1)) {
        if let Some(p) = local.series(power).filter(|p| p.order < 0) {
            let odd = p.order % 2 != 0;
            let arrow = if odd && local.side.is_empty() && local.inf.is_none() {
                format!("|{power}|→∞")
            } else {
                format!("{power}→{}", sign(p.first()?.is_negative() ^ (odd && local.inf.unwrap_or(local.side == "-"))))
            };
            lines.push(("Identify the indeterminate power", format!("{base}→1, {arrow}, 1^∞")));
        }
    }
    let log = fun("ln", base.clone());
    let result = if let Some((a, b)) = power.split('/') { quotient(product(a.clone(), log), b.clone()) } else { product(power.clone(), log) };
    lines.push(("Take the logarithm of the positive power", format!("y=({base})^({power}), ln(y)={result}")));
    Some((lines, result))
}

// A nested power is replaced by an identity, never by an asymptotic
// equivalent inside a sum or difference.
fn nested(t: &Term, local: &Local<'_>) -> Option<(Vec<Line>, Term)> {
    if stopped() {
        return None;
    }
    match t {
        Bin('^', a, b) if b.constant().is_none() => {
            let (mut steps, v) = logarithm(local, a, b)?;
            let changed = fun("exp", v);
            steps.push(("Rewrite the power inside the expression", format!("{t}={changed}")));
            Some((steps, changed))
        }
        Bin(op, a, b) => {
            if let Some((s, v)) = nested(a, local) {
                Some((s, bin(*op, v, *b.clone())))
            } else {
                let (s, v) = nested(b, local)?;
                Some((s, bin(*op, *a.clone(), v)))
            }
        }
        Fun(name, v) => {
            let (s, v) = nested(v, local)?;
            Some((s, fun(name, v)))
        }
        _ => None,
    }
}

fn branches(qs: &mut Queue, node: &Node, local: &Local<'_>) {
    let target = &node.goal;
    let t = &target.expr;
    let mut push = |expr: Term, steps: Vec<Line>, penalty, at_zero, lifts| qs.push(Goal { expr, at_zero, lifts }, Some(node), steps, penalty);
    let (at, lifts) = (target.at_zero, target.lifts);
    if let Some((base, power)) = t.split('^') {
        if let Some((steps, v)) = logarithm(local, base, power) {
            push(v, steps, 0, at, lifts + 1)
        }
    } else if let Some((steps, v)) = nested(t, local) {
        push(v, steps, 6, at, lifts)
    }
    if let Some((u, v)) = t.split('*') {
        for (p, g) in [(u, v), (v, u)] {
            if stopped() {
                return;
            }
            if let Some((a, b)) = p.split('/') {
                let changed = quotient(product(g.clone(), a.clone()), b.clone());
                push(changed.clone(), vec![("Collect factors into one quotient", format!("{t}={changed}"))], 0, at, lifts)
            }
            if local.series(p).is_some_and(|s| s.first().is_some()) || local.divergent(p) {
                let changed = quotient(g.clone(), bin('/', one(), p.clone()));
                let penalty = if g.fun("ln").is_some() { 0 } else { 7 };
                push(changed.clone(), vec![("Rewrite a product as a quotient", format!("{p}≠0, {t}={changed}"))], penalty, at, lifts)
            }
        }
    }
    if let Some((n, d)) = t.split('/') {
        if let Some((a, b)) = d.split('/') {
            if local.series(b).is_some_and(|s| s.first().is_some()) {
                let changed = quotient(product(n.clone(), b.clone()), a.clone());
                push(changed.clone(), vec![("Collect factors into one quotient", format!("{b}≠0, {t}={changed}"))], 2, at, lifts);
            }
        }
        if let Some((a, b)) = n.split('/') {
            let changed = quotient(a.clone(), product(b.clone(), d.clone()));
            push(changed.clone(), vec![("Collect factors into one quotient", format!("{t}={changed}"))], 2, at, lifts);
        }
    }
    if at.is_some() {
        return;
    }
    // Try common small arguments, including those underneath powers or
    // inside both base and exponent. Reject substitutions leaving x free.
    let mut todo = vec![t];
    let mut seen = HashSet::new();
    while let Some(u) = todo.pop() {
        if stopped() {
            return;
        }
        match u {
            Bin(_, a, b) => {
                todo.push(a);
                todo.push(b)
            }
            Fun(_, a) => todo.push(a),
            _ => continue,
        }
        if u == t || !seen.insert(u) {
            continue;
        }
        let Some(changed) = hopital::replace(t, u, local.x) else { continue };
        let Some((proof, side)) = local.small(u) else { continue };
        let suffix = match side {
            "-" => "⁻",
            "+" => "⁺",
            _ => "",
        };
        let steps =
            vec![("Choose a local variable", local.substitution()), ("Prove the inner variable tends to zero", proof), ("Substitute the common argument", format!("lim_(u→0{suffix}) ({changed})"))];
        push(changed, steps, 8, Some(side), lifts);
    }
}

fn lift(r: &mut Report) -> Option<()> {
    if r.status == Status::Empty {
        // advanced() proves nonexistence only for a pole with opposite signs.
        if !matches!(r.value.as_str(), "−∞≠+∞" | "+∞≠−∞") {
            return None;
        }
        let pair = if r.value.starts_with('−') { "0≠+∞" } else { "+∞≠0" };
        r.step("Exponentiate the two one-sided limits", format!("exp(-∞)=0, exp(+∞)=+∞, {pair}"));
        r.finish(Status::Empty, "Limit does not exist", pair);
        return Some(());
    }
    let exact = r.value.clone();
    let v = &exact;
    r.step("Evaluate the limit of the logarithm", format!("lim(ln(y))={v}"));
    let value = match v.as_str() {
        "0" => "1".into(),
        "1" => "e".into(),
        "−∞" => "0".into(),
        "+∞" => "+∞".into(),
        _ => format!("exp({v})"),
    };
    let formula = if let Some((num, "2")) = v.split_once('/') {
        let n = num.trim_start_matches('-');
        let base = if n == "1" { "e".to_string() } else { format!("e^({n})") };
        let factor = if num.starts_with('-') { "1/" } else { "" };
        format!("exp({v})={factor}sqrt({base})")
    } else if value.starts_with("exp(") {
        format!("lim(y)=exp({v})")
    } else {
        format!("exp({v})={value}")
    };
    r.step("Return through the exponential", formula);
    answer(r, value);
    Some(())
}
fn search(local: &Local<'_>, term: &Term, qs: &mut Queue, remaining: &mut usize, depth: usize) -> Option<(Report, Option<Finite>)> {
    qs.push(Goal { expr: term.clone(), at_zero: None, lifts: 0 }, None, vec![], 0);
    let zero = q(0);
    let unit = one();
    while let Some(mut node) = qs.next() {
        if depth + node.depth > DEPTH {
            continue;
        }
        *remaining = remaining.checked_sub(1)?;
        let goal = &node.goal;
        let sub = Local { x: "u", a: &zero, inf: None, side: goal.at_zero.unwrap_or("") };
        let ctx = if goal.at_zero.is_some() { &sub } else { local };
        // Prefer an explanatory identity, retaining the original expression
        // for the analytic fallback. Deferred nodes are never expanded twice.
        if !node.deferred && depth + node.depth < DEPTH && *remaining > 1 {
            if let Some((expr, lines)) = forms::reduce(ctx, &goal.expr) {
                let before = qs.seen.len();
                qs.push(Goal { expr, ..goal.clone() }, Some(&node), lines, 0);
                if qs.seen.len() > before {
                    node.deferred = true;
                    node.score += SIZE + DEPTH * 4;
                    qs.pending.push(node);
                    continue;
                }
            }
        }
        let (n, d) = goal.expr.split('/').unwrap_or((&goal.expr, &unit));
        let mut proof = Report::default();
        let solution = if advanced(&mut proof, ctx, n, d).is_some() {
            // The analytic engine produces rational finite values or a signed
            // pole. Never parse formatted symbolic results as finite scalars.
            let exact = proof.value.parse::<Q>().ok().map(Finite::rational);
            Some((proof, exact))
        } else if let Some(result) = forms::finish(ctx, &goal.expr) {
            Some(result)
        } else if let Some(result) = compose::divergent_power(ctx, &goal.expr) {
            Some(result)
        } else if depth + node.depth < DEPTH && goal.at_zero.is_none() {
            compose::compose(ctx, &goal.expr, remaining, depth + node.depth).map(|(r, v)| (r, Some(v)))
        } else {
            None
        };
        if stopped() {
            return None;
        }
        if let Some((mut proof, mut finite)) = solution {
            for _ in 0..goal.lifts {
                finite = finite.and_then(|v| v.scalar()).map(Finite::exp);
            }
            if (0..goal.lifts).all(|_| lift(&mut proof).is_some()) {
                let mut path = Report::default();
                let mut last_local = None;
                for (title, line) in node.lines {
                    if title == "Choose a local variable" {
                        if last_local.as_ref() == Some(&line) {
                            continue;
                        }
                        last_local = Some(line.clone());
                    }
                    path.step(title, line)
                }
                if last_local == Some(ctx.substitution()) && proof.steps.first().is_some_and(|s| s.rule == "Choose a local variable") {
                    proof.steps.remove(0);
                }
                path.steps.append(&mut proof.steps);
                path.finish(proof.status, proof.answer, proof.value);
                return Some((path, finite));
            }
        }
        if depth + node.depth < DEPTH && *remaining > 0 && !stopped() {
            branches(qs, &node, ctx)
        }
    }
    None
}
pub(super) fn solve(out: &mut Report, local: &Local<'_>, term: &Term) -> bool {
    let mut remaining = STATES;
    let Some((mut found, _)) = search(local, term, &mut Queue::default(), &mut remaining, 0) else { return false };
    if stopped() {
        return false;
    }
    out.steps.append(&mut found.steps);
    out.finish(found.status, found.answer, found.value);
    true
}

#[cfg(test)]
mod tests {
    use super::*;
    fn run(s: &str) -> Report {
        query::solve([s, "", "", "-10", "10"], Domain::Auto, None, Default::default())
    }
    #[test]
    fn original_input_and_alias() {
        for src in ["lim(cos(sin(x))^(1/arcsin(x)^2),x,0)", "lim(cos(sin(x))^(1/asin(x)^2),x,0)"] {
            let report = run(src);
            assert_eq!(report.value, "exp(-1/2)", "{report:?}");
            let labels = report.steps.iter().map(|s| s.rule).collect::<Vec<_>>();
            assert!(labels.contains(&"Identify the indeterminate power"));
            assert!(labels.contains(&"Take the logarithm of the positive power"));
            assert_eq!(labels.last().unwrap(), &"Return through the exponential");
            let tex = report.steps[0].after.tex();
            assert!(tex.contains("\\frac") && tex.contains("\\arcsin"), "{tex}");
            let value = report.steps.iter().find(|s| s.rule == "Evaluate the limit of the logarithm").unwrap();
            assert!(value.after.tex().contains("-\\frac{1}{2}"), "{}", value.after.tex());
            let log = report.steps.iter().find(|s| s.rule == "Take the logarithm of the positive power").unwrap().after.tex();
            assert!(log.contains("\\frac{\\ln") && log.contains("\\arcsin"), "{log}");
            assert!(report.steps.last().unwrap().after.tex().contains("\\sqrt{e}"));
            assert!(!report.approximate);
        }
    }
    #[test]
    fn families() {
        for (src, want) in [
            ("lim((1+x)^(1/x),x,0)", "e"),
            ("lim((1+2/x)^x,x,∞)", "exp(2)"),
            ("lim((sin(x)/x)^(1/x^2),x,0)", "exp(-1/6)"),
            ("lim((1+x)^(1/sin(x)),x,0)", "e"),
            ("lim((1+sqrt(x))^(-1/sqrt(x)),x,0+)", "exp(-1)"),
            ("lim((cos(3*x))^(1/x^2),x,0)", "exp(-9/2)"),
            ("lim((1+sin(x))^(2/tan(x)),x,0)", "exp(2)"),
            ("lim((1+sin(x)-x)^(1/x^3),x,0)", "exp(-1/6)"),
            ("lim(x^x,x,0+)", "1"),
            ("lim(x^(1/x),x,∞)", "1"),
            ("lim((1+x)^(1/x^2),x,0+)", "+∞"),
            ("lim((1+x)^(1/x^2),x,0-)", "0"),
            ("lim(((1+x)^x-1)/x^2,x,0)", "1"),
            ("lim((1+sqrt(x))^(1/sqrt(x)),x,0+)", "e"),
        ] {
            let r = run(src);
            assert_eq!(r.value, want, "{src} {r:?}");
        }
        let r = run("lim((1+x)^(1/x^2),x,0)");
        assert_eq!(r.status, Status::Empty);
        for src in ["lim(tan(sqrt(x))/u,x,0+);u=pi", "lim((-1+x)^(1/x),x,0)", "lim(x^x,x,0-)", "lim((1+sqrt(x))^(1/sqrt(x)),x,0-)", "lim((1+x)^(1/(x-x)),x,0)"] {
            let r = run(src);
            assert!(!matches!(r.status, Status::Complete | Status::Empty), "{src} {r:?}");
            assert!(!r.steps.iter().any(|s| s.rule == "Take the logarithm of the positive power"));
        }
    }
    #[test]
    fn backtrack_from_insufficient_precision() {
        // ln(1+x^20) loses its first nonzero term at the current precision.
        // Reparameterizing by x^20 before taking logs recovers it.
        let expr = Term::parse(&Formula::exact("(1+x^20)^(1/x^20)").unwrap(), &Default::default()).unwrap();
        let zero = q(0);
        let ctx = Local { x: "x", a: &zero, inf: None, side: "" };
        let mut qs = Queue::default();
        let mut remaining = STATES;
        let (r, _) = search(&ctx, &expr, &mut qs, &mut remaining, 0).unwrap();
        assert_eq!(r.value, "e");
        assert!(qs.tried >= 4, "{}", qs.tried);
        assert!(r.steps.iter().any(|s| s.rule == "Substitute the common argument"));
        assert_eq!(r.steps.iter().filter(|s| s.rule == "Take the logarithm of the positive power").count(), 1);
        assert_eq!(run("lim((1+x^20)^(1/x^20),x,0)").value, "e");
    }
    #[test]
    fn dedup_and_cancel() {
        let mut qs = Queue::default();
        for _ in 0..STATES * 2 {
            qs.push(Goal { expr: one(), at_zero: None, lifts: 0 }, None, vec![], 0)
        }
        assert_eq!(qs.pending.len(), 1);
        for i in 0..100 {
            qs.push(Goal { expr: Num(q(i)), at_zero: None, lifts: 0 }, None, vec![], 0)
        }
        assert_eq!(qs.pending.len(), STATES);
        let cancel = Arc::new(AtomicBool::new(true));
        LIMIT.with_borrow_mut(|l| *l = Some((Instant::now() + Duration::from_secs(2), cancel.clone())));
        assert!(qs.next().is_none());
        LIMIT.with_borrow_mut(|l| *l = None);
        let r = query::solve(["lim((1+x)^(1/x),x,0)", "", "", "", ""], Domain::Auto, None, cancel);
        assert_eq!(r.status, Status::Partial);
    }
}
