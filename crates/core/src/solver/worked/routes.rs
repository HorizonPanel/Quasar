//! Symbolic routes for equations and calculus. Scratch reports are committed
//! only after a complete proof, so abandoned branches never leak into the UI.
use super::*;
use engine::{Line, Measure, Node, Queue, DEPTH, STATES};
use Term::*;
mod equations;
mod functional;
mod integrals;
mod series;
#[cfg(test)]
mod tests;
pub(super) use equations::solve as equation;

pub(super) fn commit(out: &mut Report, lines: Vec<Line>, mut result: Report) {
    for (name, expr) in lines {
        out.step(name, expr)
    }
    out.steps.append(&mut result.steps);
    result.steps = std::mem::take(&mut out.steps);
    result.original = out.original.take();
    *out = result;
}

fn read(s: &str, values: &[Option<Q>; 27], allow: u32) -> Option<Term> {
    let f = Formula::exact(s)?;
    if f.variables & !allow != 0 {
        return None;
    }
    Term::parse(&f, values)
}
fn endpoint(s: &str, values: &[Option<Q>; 27], allow: u32) -> Option<Q> {
    read(s, values, allow)?.constant()
}
pub(super) fn calculus(out: &mut Report, task: Task, [src, params, x, lo, hi]: [&str; 5]) -> bool {
    if task == Task::Series && matches!(hi.trim(), "inf" | "+inf" | "∞" | "+∞") {
        if let Some(problem) = functional::PowerSeries::read(src, params, x, lo) {
            if !params.is_empty() {
                out.step("Substitute parameters", params);
            }
            problem.explain(out);
            return true;
        }
    }
    let Some((term, lower, upper)) = (|| {
        let id = index(x).ok()?;
        let (_, values, mask) = query::bindings(params, 1 << id)?;
        let fixed = mask & !(1 << id);
        let term = read(src, &values, mask)?;
        let lower = endpoint(lo, &values, fixed)?;
        let upper = if matches!(hi.trim(), "inf" | "+inf" | "∞" | "+∞") { None } else { Some(endpoint(hi, &values, fixed)?) };
        Some((term, lower, upper))
    })() else {
        return false;
    };
    if stopped() || engine::size(&term) > engine::SIZE {
        return false;
    }
    let mut budget = STATES;
    let result = match task {
        Task::Integral if upper.as_ref().is_none_or(|b| b > &lower) => {
            integrals::solve(term.clone(), x, lower.clone(), upper.clone(), &mut budget, 0).or_else(|| symbolic::primitive::definite(&term, x, &lower, upper.as_ref()?))
        }
        Task::Series if upper.is_none() && lower.is_integer() && !lower.is_negative() => series::solve(term, x, lower, &mut budget),
        _ => None,
    };
    let Some((lines, result)) = result.filter(|_| !stopped()) else { return false };
    if !params.is_empty() {
        out.step("Substitute parameters", params)
    }
    commit(out, lines, result);
    true
}
type Proof = (Vec<Line>, Report);
fn done(node_lines: Vec<Line>, answer: &'static str, value: impl Into<String>) -> Proof {
    let mut report = Report { domain: Domain::Real, ..Default::default() };
    report.finish(Status::Complete, answer, value);
    (node_lines, report)
}
const YES: &str = "Absolutely convergent";
const NO: &str = "Divergent";
const CONDITIONAL: &str = "Conditionally convergent";

// Coefficients in t=x-a, used for sign certificates on [a,+∞).
pub(super) fn shifted(p: &P, a: &Q) -> Option<P> {
    let mut r = vec![q(0)];
    for c in p.iter().rev() {
        r = combine(multiply(&r, &[a.clone(), q(1)])?, vec![c.clone()], '+')?;
    }
    Some(r)
}
fn positive(p: &P, a: &Q) -> bool {
    shifted(p, a).is_some_and(|s| s[0].is_positive() && s.iter().all(|v| !v.is_negative()))
}
pub(super) fn poly_term(p: &P, x: &str) -> Term {
    let mut parts = vec![];
    for (i, c) in p.iter().enumerate() {
        if c.is_zero() {
            continue;
        }
        let mut v = Symbol(x.into());
        if i > 1 {
            v = bin('^', v, Num(q(i as i64)))
        }
        if i == 0 {
            v = Num(c.clone())
        } else if !c.is_one() {
            v = bin('*', Num(c.clone()), v)
        }
        parts.push(v)
    }
    parts.into_iter().reduce(|u, v| bin('+', u, v)).unwrap_or(Num(q(0)))
}

pub(super) fn trig(out: &mut Report, [src, params, x, lo, hi]: [&str; 5]) -> bool {
    let Some(proof) = (|| {
        let id = index(x).ok()?;
        let (_, values, mask) = query::bindings(params, 1 << id)?;
        let f = read(src, &values, mask)?;
        if engine::size(&f) > engine::SIZE {
            return None;
        }
        let angle = |s: &str| {
            let t = read(s, &values, mask & !(1 << id))?;
            let (a, n) = rules::pi_coeff(&t, x, &q(0))?;
            (n == 1 || a.is_zero()).then_some(a)
        };
        integrals::trig(&f, x, angle(lo)?, angle(hi)?)
    })() else {
        return false;
    };
    if !params.is_empty() {
        out.step("Substitute parameters", params)
    }
    commit(out, proof.0, proof.1);
    true
}
