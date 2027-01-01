//! Bounded, local worked solutions. Exact rules precede numerical exploration.
mod algebra;
mod engine;
mod gaussian;
mod inverse;
mod limits;
pub mod notation;
mod parameters;
mod plane;
pub mod query;
mod routes;
mod rules;
pub(super) mod search;
mod symbolic;
use super::{bound, index, Formula, Op, Task};
use crate::i18n::tr;
use algebra::*;
use notation::Math;
use num_rational::BigRational as Q;
use num_traits::{One, Signed, ToPrimitive, Zero};
use std::sync::{
    atomic::{AtomicBool, Ordering},
    Arc,
};
use std::time::{Duration, Instant};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Domain {
    #[default]
    Auto,
    Real,
    Complex,
}
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Status {
    Complete,
    Empty,
    All,
    Partial,
    NotFound,
    #[default]
    Unknown,
    Invalid,
}
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Relation {
    Equivalent,
    Implies,
    Check,
    Explain,
    Approx,
}
#[derive(Debug)]
pub struct Step {
    pub rule: &'static str,
    pub before: Option<Math>,
    pub after: Math,
    pub relation: Relation,
    pub domain: Domain,
    pub conditions: Vec<Math>,
    pub children: Vec<Step>,
}
#[derive(Default, Debug)]
pub struct Report {
    pub ode: Option<OdeData>,
    pub steps: Vec<Step>,
    pub answer: &'static str,
    pub value: String,
    pub status: Status,
    pub approximate: bool,
    pub domain: Domain,
    pub original: Option<(Term, Term)>,
    pub roots: Vec<String>,
    pub complex: Vec<String>,
    pub interval: Vec<f64>,
}
const NEXT: &str = "Continue in the complex plane (ℂ)";
#[derive(Debug)]
pub struct OdeData {
    pub phase: Option<Arc<Phase>>,
    pub variable: String,
    pub names: Vec<String>,
    pub interval: (f64, f64),
    pub bounded: bool,
    pub tracks: Vec<OdeTrack>,
    pub initial_labels: Vec<String>,
}
#[derive(Debug)]
pub enum OdeTrack {
    Exact(Vec<String>, Option<String>),
    Samples(Vec<Vec<f64>>, Option<Continuation>),
    Adaptive { times: Vec<f64>, path: Vec<Vec<f64>>, cursor: Continuation },
}
pub use symbolic::ode::{Continuation, Phase};
impl Report {
    fn step(&mut self, rule: &'static str, after: impl Into<String>) {
        self.change(rule, None, Relation::Explain, after);
    }
    fn change(&mut self, rule: &'static str, before: Option<String>, relation: Relation, after: impl Into<String>) {
        self.steps.push(Step { rule, before: before.map(Math::read), relation, after: Math::read(after.into()), domain: self.domain, conditions: vec![], children: vec![] });
    }
    fn check(&mut self, after: impl Into<String>) {
        self.change("Check by substitution", None, Relation::Check, after)
    }
    fn finish(&mut self, status: Status, label: &'static str, value: impl Into<String>) {
        self.status = status;
        self.answer = label;
        self.value = value.into();
    }
    fn enter_complex(&mut self) {
        if self.domain != Domain::Complex {
            self.domain = Domain::Complex;
            self.step(NEXT, "ℝ ⊂ ℂ");
        }
    }
    fn real_only(&mut self, requested: Domain) {
        if requested == Domain::Auto {
            self.step("Completeness over ℂ is unknown", "ℂ: ?");
        }
    }
    fn roots(&mut self, mut values: Vec<String>, complex: bool) {
        let mut unique = Vec::new();
        for r in values.drain(..) {
            if !unique.contains(&r) {
                unique.push(r);
            }
        }
        if complex {
            self.complex = unique.clone()
        } else {
            self.roots = unique.clone()
        }
        let label = if complex { "Complex roots" } else { "Real roots" };
        let value = if unique.is_empty() { "∅".into() } else { format!("{{{}}}", unique.join(", ")) };
        self.step(label, format!("S_{} = {value}", if complex { "ℂ" } else { "ℝ" }));
        self.finish(if unique.is_empty() { Status::Empty } else { Status::Complete }, label, value);
    }
    pub fn copy(&self, tex: bool) -> String {
        let mut lines = Vec::new();
        for s in self.steps.iter().flat_map(|s| std::iter::once(s).chain(s.children.iter())) {
            let formula = s.formula();
            lines.push(if tex { format!("\\text{{{}}} & {} ", notation::escape(tr(s.rule)), formula.tex()) } else { format!("{}\n{}", tr(s.rule), formula.plain()) });
        }
        let result = Math::read(self.value.clone());
        if tex {
            lines.push(format!("\\text{{{}}} & {}", notation::escape(tr(self.answer)), result.tex()));
            format!("\\begin{{aligned}}\n{}\n\\end{{aligned}}", lines.join(" \\\\\n"))
        } else {
            lines.push(format!("{} {}", tr(self.answer), result.plain()));
            lines.join("\n")
        }
    }
}
impl Step {
    pub fn formula(&self) -> Math {
        let mut row = vec![];
        if let Some(b) = &self.before {
            row.push(b.clone());
            row.push(Math::read(
                match self.relation {
                    Relation::Equivalent => " ⇔ ",
                    Relation::Implies => " ⇒ ",
                    Relation::Approx => " ≈ ",
                    _ => " → ",
                }
                .into(),
            ));
        }
        row.push(self.after.clone());
        for c in &self.conditions {
            row.push(Math::read(", ".into()));
            row.push(c.clone());
        }
        Math::Row(row)
    }
}
thread_local! {static LIMIT:std::cell::RefCell<Option<(Instant,Arc<AtomicBool>)>>=const{std::cell::RefCell::new(None)};}
fn stopped() -> bool {
    LIMIT.with_borrow(|s| s.as_ref().is_some_and(|(t, c)| c.load(Ordering::Relaxed) || Instant::now() >= *t))
}
pub fn run(task: Task, fields: [&str; 5], domain: Domain, cancel: Arc<AtomicBool>) -> Report {
    calculate(task, fields, domain, None, cancel, Method::Auto)
}
/// Numerical exploration is opt-in. Even here, return a symbolic solution if available.
pub fn search_complex(fields: [&str; 5], imag: [&str; 2], cancel: Arc<AtomicBool>) -> Report {
    calculate(Task::Equation, fields, Domain::Complex, Some(imag), cancel, Method::Auto)
}
#[derive(PartialEq, Clone, Copy)]
enum Method {
    Auto,
    Exact,
    Numeric,
}
fn calculate(task: Task, fields: [&str; 5], domain: Domain, imag: Option<[&str; 2]>, cancel: Arc<AtomicBool>, method: Method) -> Report {
    LIMIT.with_borrow_mut(|s| *s = Some((Instant::now() + Duration::from_secs(3), cancel)));
    let mut out = Report { domain: if task == Task::Equation && domain == Domain::Complex { domain } else { Domain::Real }, ..Default::default() };
    let [source, _, x, lo, hi] = fields;
    if fields.iter().chain(imag.iter().flatten()).any(|s| s.len() > 1024) {
        out.finish(Status::Invalid, super::INVALID, "");
    } else if !stopped() {
        if task == Task::Limit {
            if let Err(e) = limits::solve(&mut out, fields) {
                out.finish(Status::Invalid, e, "")
            }
        } else if task != Task::Equation {
            let symbol = match task {
                Task::Integral => format!("∫_({lo})^({hi}) ({source}) d{x}"),
                Task::Series => format!("∑_({x}={lo})^({}) ({source})", if bound(hi) == Ok(f64::INFINITY) { "∞" } else { hi }),
                _ => source.to_string(),
            };
            out.step("Original problem", symbol);
            match task {
                Task::Expression if symbolic::request(&mut out, fields, domain) => {}
                Task::Expression if domain != Domain::Real && imaginary_expression(&mut out, source, fields[1]) => {}
                Task::Integral | Task::Series if routes::calculus(&mut out, task, fields) => {}
                Task::Integral if routes::trig(&mut out, fields) => {}
                Task::Series if bound(hi).is_ok_and(f64::is_finite) => {
                    if let Err(e) = query::finite_sum(&mut out, fields, method == Method::Exact) {
                        out.finish(Status::Invalid, e, "")
                    }
                }
                _ if method == Method::Exact => {
                    if let Some(v) = query::rational_value(source, fields[1]).filter(|_| task == Task::Expression) {
                        out.finish(Status::Complete, "Result", v.to_string())
                    } else {
                        out.finish(Status::Unknown, "No verified symbolic transformation", "?")
                    }
                }
                _ => {
                    legacy(&mut out, task, fields);
                    if task == Task::Expression && out.status == Status::Complete {
                        if let Some(value) = query::rational_value(source, fields[1]) {
                            out.value = value.to_string()
                        }
                    }
                }
            }
        } else if let Err(e) = equation(&mut out, fields, domain, imag, method) {
            out.finish(Status::Invalid, e, "");
        }
    }
    if stopped() && task == Task::Limit {
        out.finish(Status::Partial, "Limit proof interrupted", "?");
    } else if stopped() {
        out.step("Search interrupted; remaining region unverified", format!("[{lo},{hi}]"));
        out.finish(Status::Partial, "Partial result", out.value.clone());
    }
    // Keep arithmetic with its parent. The full export always includes it.
    let steps = std::mem::take(&mut out.steps);
    for step in steps {
        if matches!(step.rule, "Keep the half containing a sign change" | "Check the sum and product") {
            if let Some(parent) = out.steps.last_mut() {
                parent.children.push(step);
                continue;
            }
        }
        out.steps.push(step);
    }
    LIMIT.with_borrow_mut(|s| *s = None);
    out
}
fn imaginary_expression(out: &mut Report, s: &str, params: &str) -> bool {
    let Some((_, values, mask)) = query::bindings(params, 0) else { return false };
    let Some(f) = Formula::exact(s) else { return false };
    if f.variables & !mask != 1 << 8 {
        return false;
    }
    out.domain = Domain::Complex;
    out.step("Use i as the imaginary unit", "i²=-1");
    if let Some(value) = Term::parse(&f, &values).and_then(|v| gaussian::evaluate(&v)) {
        out.finish(Status::Complete, "Result", value)
    } else {
        out.finish(Status::Unknown, "No exact solution found", "?")
    }
    true
}
fn legacy(out: &mut Report, task: Task, [s, p, x, l, h]: [&str; 5]) {
    let old = super::solve(task, s, p, x, l, h);
    for (label, value) in old.steps {
        if label != "Move all terms to the left" {
            out.step(label, value);
        }
    }
    let status = match old.answer {
        super::INVALID | super::PARAM | super::BOUNDS | super::DOMAIN => Status::Invalid,
        super::UNKNOWN => Status::Unknown,
        _ => Status::Complete,
    };
    out.approximate = old.value.contains('≈');
    out.finish(status, old.answer, old.value);
}
fn equation(out: &mut Report, fields: [&str; 5], domain: Domain, imag: Option<[&str; 2]>, method: Method) -> Result<(), &'static str> {
    let [s, params, x, lo, hi] = fields;
    let x = x.trim();
    let id = index(x)?;
    let (a, b) = s.split_once('=').unwrap_or((s, "0"));
    let (l, r) = (Formula::exact(a).ok_or(super::INVALID)?, Formula::exact(b).ok_or(super::INVALID)?);
    let mut values: [Option<Q>; 27] = Default::default();
    let mut vars = [0.; 27];
    let mut mask = 1 << id;
    let mut rational = true;
    out.step("Original problem", format!("{a}={b}, {x} ∈ {}", if domain == Domain::Complex { "ℂ" } else { "ℝ" }));
    for pair in params.split(';').map(str::trim).filter(|s| !s.is_empty()) {
        let (key, v) = pair.split_once('=').ok_or(super::PARAM)?;
        let i = index(key)?;
        if mask & (1 << i) != 0 {
            return Err(super::PARAM);
        }
        mask |= 1 << i;
        let f = Formula::exact(v).filter(|f| f.variables == 0).ok_or(super::PARAM)?;
        vars[i] = f.eval(&vars);
        if !vars[i].is_finite() {
            return Err(super::PARAM);
        }
        values[i] = Term::parse(&f, &values).and_then(|t| t.constant());
        rational &= values[i].is_some();
        out.step(if i == 8 { "Parameter i is distinct from the imaginary unit" } else { "Substitute parameters" }, pair);
    }
    let left = Term::parse(&l, &values).ok_or(super::INVALID)?;
    let right = Term::parse(&r, &values).ok_or(super::INVALID)?;
    out.original = Some((left.clone(), right.clone()));
    let imaginary = domain != Domain::Real && (l.variables | r.variables) & !mask == (1 << 8);
    if imaginary {
        out.enter_complex();
        out.step("Use i as the imaginary unit", "i²=-1");
        mask |= 1 << 8;
        if rational && gaussian::solve(out, &left, &right, x).is_some() {
            return Ok(());
        }
        if domain == Domain::Auto {
            out.finish(Status::Unknown, "No exact solution found", "?");
            return Ok(());
        }
    }
    if (l.variables | r.variables) & !mask != 0 {
        if !rational || parameters::solve(out, &left, &right, x, domain).is_none() {
            out.finish(Status::Unknown, super::PARAM, "?")
        }
        return Ok(());
    }
    let mut eval = |v: f64| {
        vars[id] = v;
        (l.eval(&vars), r.eval(&vars))
    };
    if rational && !imaginary && method != Method::Numeric {
        if routes::equation(out, &left, &right, x, domain, (lo, hi)) || stopped() {
            return Ok(());
        }
        if method == Method::Exact {
            if domain != Domain::Complex && bin('-', left.clone(), right.clone()).poly(x).and_then(|p| search::algebraic(out, &p, x)).is_some() {
                out.real_only(domain);
            } else {
                out.finish(Status::Unknown, "No verified symbolic transformation", "?")
            }
            return Ok(());
        }
        // Permit isolation/refinement only after every exact route has failed.
        let mut fallback = Report { domain: out.domain, ..Default::default() };
        if rules::apply(&mut fallback, &left, &right, x, domain, (lo, hi), true).is_some() {
            routes::commit(out, vec![], fallback);
            return Ok(());
        }
    }
    if method == Method::Exact {
        out.finish(Status::Unknown, "No verified symbolic transformation", "?");
        return Ok(());
    }
    if domain == Domain::Complex {
        if let Some([bottom, top]) = imag {
            let mut args = vars.map(num_complex::Complex64::from);
            if imaginary {
                args[8] = num_complex::Complex64::I;
            }
            return plane::search(out, &l, &r, id, &args, [lo, hi, bottom, top]);
        }
        out.finish(Status::Unknown, "No exact solution found. Try a bounded search.", "?");
        return Ok(());
    }
    let (lo, hi) = (bound(lo)?, bound(hi)?);
    if lo >= hi || !(hi - lo).is_finite() {
        return Err(super::BOUNDS);
    }
    let sq = if right.constant() == Some(q(0)) { left.power().filter(|(_, n)| *n > 1) } else { None };
    let reduced = sq.filter(|_| rational);
    if let Some((inner, _)) = reduced {
        out.change("A positive power vanishes exactly with its base", Some(format!("{left}=0")), Relation::Equivalent, format!("{inner}=0"));
        let f = Formula::parse(&inner.to_string(), false, None).ok_or(super::INVALID)?;
        let mut inner_vars = [0.; 27];
        search::scan(
            out,
            lo,
            hi,
            |v| {
                inner_vars[id] = v;
                f.eval(&inner_vars)
            },
            &mut eval,
        );
    } else {
        let mut vars2 = [0.; 27];
        for pair in params.split(';').filter(|p| p.contains('=')) {
            let (k, v) = pair.split_once('=').unwrap();
            vars2[index(k)?] = super::scalar(v, false, None).ok_or(super::PARAM)?;
        }
        search::scan(
            out,
            lo,
            hi,
            |v| {
                vars2[id] = v;
                l.eval(&vars2) - r.eval(&vars2)
            },
            &mut eval,
        );
    }
    if rational && !stopped() {
        let (a, b) = reduced.and_then(|(inner, _)| inner.split('-')).unwrap_or((&left, &right));
        if out.interval.len() == 1 && lo <= 0. && hi >= 1. && b == &Term::Symbol(x.into()) {
            let identity = vec![q(0), q(1)];
            if a.fun("cos").and_then(|v| v.poly(x)) == Some(identity) {
                out.step("Strict decrease gives a unique zero", format!("|{x}|≤1, f′({x})=-sin({x})-1<0, f(0)>0>f(1)"));
                out.finish(Status::Complete, "Certified real roots", out.value.clone())
            } else if a.fun("exp").and_then(|v| v.poly(x)) == Some(vec![q(0), q(-1)]) {
                out.step("Strict decrease gives a unique zero", format!("f′({x})=-exp(-{x})-1<0, f(0)>0>f(1)"));
                out.finish(Status::Complete, "Certified real roots", out.value.clone())
            }
        }
        if a.fun("sin").and_then(|v| v.poly(x)) == Some(vec![q(0), q(1)]) && b.poly(x) == Some(vec![q(0), q(1) / q(2)]) && lo <= -2. && hi >= 2. && out.interval.len() == 3 {
            out.step("Bound the variable using the sine range", format!("|{x}/2|=|sin({x})|≤1 ⇒ |{x}|≤2"));
            out.step("Odd symmetry and strict concavity give one positive root", format!("f(-{x})=-f({x}), f(0)=0, f′(0)=1/2, f″({x})=-sin({x})<0 (0<{x}≤2), f(2)<0"));
            out.finish(Status::Complete, "Certified real roots", out.value.clone())
        }
    }
    out.real_only(domain);
    Ok(())
}

#[cfg(test)]
mod tests;
