//! Ordinary differential equations in one independent variable.
//! Replace derivatives with fresh names before parsing scalar expressions.
//! A system and all its initial data form one atomic request.
use super::*;
use std::collections::BTreeMap;
mod matrix;
mod numeric;
pub use numeric::{phase::Phase, Continuation};
mod scalar;
#[cfg(test)]
mod tests;
struct Solution {
    answer: String,
    track: Option<OdeTrack>,
}
type Jet = (char, usize);
type Matrix = Vec<Vec<Q>>;
#[derive(Clone, Debug)]
struct Problem {
    x: String,
    order: BTreeMap<char, usize>,
    names: BTreeMap<Jet, String>,
    rows: Vec<Term>,
    initial: BTreeMap<Jet, Q>,
    origin: Q,
    end: Option<Q>,
    boundary: BTreeMap<Jet, Q>,
    guesses: Vec<Q>,
    method: String,
    shoot: String,
}
fn label((y, n): Jet) -> String {
    format!("{y}{}", "′".repeat(n))
}
fn variable(c: char) -> bool {
    c.is_ascii_lowercase() && c != 'e'
}
fn head(s: &str) -> Option<(Jet, &str)> {
    let y = s.chars().next()?;
    if !variable(y) {
        return None;
    }
    let rest = &s[1..];
    let suffix = rest.trim_start_matches('′');
    Some(((y, (rest.len() - suffix.len()) / '′'.len_utf8()), suffix))
}
fn argument(s: &str) -> Option<&str> {
    s.strip_prefix('(')?.strip_suffix(')')
}
fn parts(s: &str) -> Option<Vec<&str>> {
    let mut result = vec![];
    for row in query::split(s, ';')? {
        let body = if let Some(inner) = row.strip_prefix("system(").or_else(|| row.strip_prefix("ode(")) { inner.strip_suffix(')')? } else { row };
        for eq in query::split(body, ';')? {
            result.extend(query::split(eq, ',')?)
        }
    }
    Some(result)
}
use crate::solver::worked::notation::Math;

fn parse(src: &str, params: &str) -> Option<(Problem, Math)> {
    let clean = src.replace("\r\n", "\n").replace([' ', '\t'], "").replace(['\n', '\r'], ";");
    let force_exact = clean.starts_with("exact(");
    let inner = clean.strip_prefix("numeric(").or_else(|| clean.strip_prefix("exact("));
    let force_numeric = inner.is_some() && !force_exact;
    let source = if let Some(s) = inner { s.strip_suffix(')')? } else { &clean };
    let mut items = parts(source)?;
    let mut method = force_exact.then_some("exact");
    let mut shoot = None;
    let mut target = None;
    let mut guess = None;
    let mut filtered = vec![];
    for s in items.drain(..) {
        if let Some(t) = s.strip_prefix("method=") {
            if method.replace(t).is_some() {
                return None;
            }
        } else if let Some(t) = s.strip_prefix("shoot=") {
            if shoot.replace(t).is_some() {
                return None;
            }
        } else if let Some(t) = s.strip_prefix("to=") {
            if target.replace(t).is_some() {
                return None;
            }
        } else if let Some(t) = s.strip_prefix("guess=") {
            if guess.replace(t).is_some() {
                return None;
            }
        } else {
            filtered.push(s)
        }
    }
    let items = filtered;
    if items.len() > 32 {
        return None;
    }
    let mut order = BTreeMap::new();
    let mut explicit = None;
    for s in &items {
        for (i, _) in s.match_indices('′') {
            let before = &s[..i];
            if before.ends_with('′') {
                continue;
            }
            let y = before.chars().next_back()?;
            if !variable(y) || before[..i - 1].ends_with(|c: char| c.is_ascii_alphabetic()) {
                return None;
            }
            let ((_, n), tail) = head(&s[i - 1..])?;
            if n > 6 {
                return None;
            }
            let o = order.entry(y).or_insert(0usize);
            *o = (*o).max(n);
            if let Some((arg, _)) = tail.strip_prefix('(').and_then(|v| v.split_once(')')) {
                if arg.len() == 1 && arg.chars().all(variable) && explicit.replace(arg).is_some_and(|v| v != arg) {
                    return None;
                }
            }
        }
    }
    if order.is_empty() || order.values().sum::<usize>() > 8 {
        return None;
    }
    // Also infer t in y′ = y(t) when the left side omits the argument.
    for s in &items {
        for (i, c) in s.char_indices() {
            if !order.contains_key(&c) || s[..i].ends_with(|a: char| a.is_ascii_alphabetic()) {
                continue;
            }
            if let Some((arg, _)) = s[i + 1..].strip_prefix('(').and_then(|v| v.split_once(')')) {
                if arg.len() == 1 && arg.chars().all(variable) && explicit.replace(arg).is_some_and(|v| v != arg) {
                    return None;
                }
            }
        }
    }
    let mut equations = vec![];
    let mut conditions = vec![];
    let mut parameters = vec![params];
    for item in &items {
        if item.is_empty() {
            continue;
        }
        if item.len() == 1 && item.chars().all(variable) {
            if explicit.replace(item).is_some_and(|x| x != *item) {
                return None;
            }
            continue;
        }
        let (l, r) = item.split_once('=')?;
        if r.contains('=') || r.is_empty() {
            return None;
        }
        if let Some((jet, tail)) = head(l) {
            if let Some(arg) = argument(tail) {
                if order.contains_key(&jet.0) && !arg.chars().all(variable) {
                    conditions.push((jet, arg, r));
                    continue;
                }
            }
            if tail.is_empty() && jet.1 == 0 && !order.contains_key(&jet.0) {
                parameters.push(item);
                continue;
            }
        }
        if !item.contains('′') {
            return None;
        }
        equations.push((l, r));
    }
    if equations.len() != order.len() {
        return None;
    }
    let params = parameters.join(";");
    let (_, values, mask) = query::bindings(&params, 0)?;
    if values.iter().enumerate().any(|(i, v)| mask & (1 << i) != 0 && v.is_none()) {
        return None;
    }
    let mut names = BTreeMap::new();
    let mut fresh = ('a'..='z').rev().filter(|c| variable(*c) && !matches!(c, 'i' | 'x' | 't') && !clean.contains(*c) && !params.contains(*c));
    for (&v, &n) in &order {
        if mask & (1 << index(&v.to_string()).ok()?) != 0 {
            return None;
        }
        names.insert((v, 0), v.to_string());
        for j in 1..=n {
            names.insert((v, j), fresh.next()?.to_string());
        }
    }
    let mut rows = vec![];
    let mut free = 0u32;
    let mut read = |s: &str| {
        let mut normalized = String::new();
        let mut rest = s;
        while !rest.is_empty() {
            let c = rest.chars().next()?;
            if order.contains_key(&c) && !normalized.ends_with(|ch: char| ch.is_ascii_alphabetic()) && !rest[1..].starts_with(|ch: char| ch.is_ascii_alphabetic()) {
                let (jet, tail) = head(rest)?;
                normalized.push_str(names.get(&jet)?);
                rest = tail;
                if let Some(body) = tail.strip_prefix('(') {
                    let (arg, after) = body.split_once(')')?;
                    if Some(arg) != explicit {
                        return None;
                    }
                    rest = after;
                }
            } else {
                normalized.push(c);
                rest = &rest[c.len_utf8()..]
            }
        }
        let f = Formula::exact(&normalized)?;
        free |= f.variables;
        Term::parse(&f, &values)
    };
    for &(l, r) in &equations {
        rows.push(bin('-', read(l)?, read(r)?))
    }
    free &= !mask;
    for name in names.values() {
        free &= !(1 << index(name).ok()?)
    }
    let x = if let Some(v) = explicit {
        v.to_owned()
    } else if free.count_ones() == 1 && free.trailing_zeros() < 26 {
        crate::solver::letter(free.trailing_zeros() as usize).to_string()
    } else if order.len() == 1 && !order.contains_key(&'x') {
        "x".into()
    } else {
        "t".into()
    };
    let bit = 1 << index(&x).ok()?;
    if free & !bit != 0 || mask & bit != 0 || names.values().any(|v| v == &x) {
        return None;
    }
    let mut points = BTreeMap::<Q, BTreeMap<Jet, Q>>::new();
    for &(jet, arg, r) in &conditions {
        let point = query::rational_value(arg, &params)?;
        if jet.1 >= *order.get(&jet.0)? || points.entry(point).or_default().insert(jet, query::rational_value(r, &params)?).is_some() {
            return None;
        }
    }
    if points.len() > 2 {
        return None;
    }
    let (origin, initial) = points.pop_first().unwrap_or_default();
    let mut end = None;
    let mut boundary = BTreeMap::new();
    if let Some((at, data)) = points.pop_first() {
        if data.len() + initial.len() != order.values().sum::<usize>() {
            return None;
        }
        end = Some(at);
        boundary = data;
    }
    if let Some(t) = target {
        if end.is_some() {
            return None;
        }
        let at = query::rational_value(t, &params)?;
        if at == origin {
            return None;
        }
        end = Some(at);
    }
    let method = method.unwrap_or(if force_numeric || guess.is_some() || shoot.is_some() { "rk4" } else { "auto" });
    if !matches!(method, "auto" | "matrix" | "factor" | "riccati" | "exact" | "rk4" | "midpoint" | "heun" | "dp54") {
        return None;
    }
    if method == "dp54" && !boundary.is_empty() {
        return None;
    }
    if (force_numeric || (target.is_some() && method != "auto") || guess.is_some() || shoot.is_some()) && !matches!(method, "rk4" | "midpoint" | "heun" | "dp54") {
        return None;
    }
    let explicit_shoot = shoot;
    let shoot = shoot.unwrap_or("newton");
    if !matches!(shoot, "newton" | "secant" | "bisect") || shoot != "newton" && boundary.len() != 1 {
        return None;
    }
    let mut guesses = vec![];
    if let Some(g) = guess {
        for v in query::split(argument(g).unwrap_or(g), ',')? {
            guesses.push(query::rational_value(v, &params)?);
        }
        if boundary.is_empty() || guesses.len() != if shoot == "newton" { boundary.len() } else { 2 } {
            return None;
        }
    }
    // Keep the user's equations before replacement of derivatives by internal variables.
    let mut system: Vec<_> = equations.iter().map(|(l, r)| Math::read(format!("{l} = {r}"))).collect();
    let mut sections = vec![if system.len() == 1 { ("Equation", system.pop()?) } else { ("Differential equations", Math::Cases(system)) }];
    if !conditions.is_empty() {
        let data = conditions.iter().map(|&(jet, arg, r)| format!("{}({arg}) = {r}", label(jet))).collect::<Vec<_>>().join(",  ");
        sections.push((if boundary.is_empty() { "Initial conditions" } else { "Boundary conditions" }, Math::read(data)));
    }
    if let Some(b) = &end {
        let range = if b > &origin { format!("{x} ∈ [{origin}, {b}]") } else { format!("{x} = {origin} → {b}") };
        sections.push(("Integration interval", Math::read(range)));
    } else if explicit.is_some() {
        sections.push(("Independent variable", Math::read(x.clone())));
    }
    let bindings = parameters.iter().filter(|s| !s.is_empty()).copied().collect::<Vec<_>>();
    if !bindings.is_empty() {
        sections.push(("Parameters", Math::read(bindings.join(", "))));
    }
    if method != "auto" {
        sections.push(("Method", Math::Text(method.to_owned())));
    }
    if let Some(s) = explicit_shoot {
        sections.push(("Shooting method", Math::Text(s.to_owned())));
    }
    if let Some(g) = guess {
        sections.push(("Initial guess", Math::read(g.into())));
    }
    Some((Problem { x, order, names, rows, origin, initial, end, boundary, guesses, method: method.into(), shoot: shoot.into() }, Math::Sections(sections)))
}
pub(super) fn solve(out: &mut Report, src: &str, params: &str) {
    let Some((p, statement)) = parse(src, params) else {
        out.finish(Status::Invalid, "Check derivatives and initial data", "");
        return;
    };
    if let Some(first) = out.steps.first_mut().filter(|s| s.rule == "Original problem") {
        first.after = statement;
    }
    out.domain = Domain::Real;
    if !params.is_empty() {
        out.step("Substitute parameters", params)
    }
    let mut lines = vec![];
    // Each route has a private proof. Only publish a chain after verification.
    let mut result = None;
    let method = p.method.as_str();
    if !(method == "auto" && p.end.is_some() && p.boundary.is_empty()) && !matches!(method, "rk4" | "midpoint" | "heun" | "dp54") {
        result = search(&p, &mut lines);
    }
    if let Some(v) = result {
        for (rule, expr) in lines {
            out.step(rule, expr);
            if matches!(rule, "Choose a state vector" | "Apply the initial conditions" | "Construct the coefficient matrix" | "Close the system under differentiation") {
                if let Some(step) = out.steps.last_mut() {
                    step.after.ode_array(rule == "Construct the coefficient matrix")
                }
            }
        }
        out.ode = plot_data(&p, v.track, false);
        out.finish(Status::Complete, "Solution of the differential equation", v.answer)
    } else if !matches!(method, "auto" | "rk4" | "midpoint" | "heun" | "dp54") {
        out.finish(Status::Unknown, "Exact method not applicable", "?")
    } else if !stopped() && p.initial.len() + p.boundary.len() == p.order.values().sum::<usize>() {
        lines.clear();
        if let Some(v) = numeric::solve(&p, &mut lines) {
            for (rule, expr) in lines {
                out.step(rule, expr)
            }
            out.approximate = true;
            out.ode = plot_data(&p, v.track, true);
            out.finish(Status::Complete, "Numerical trajectory", v.answer)
        } else {
            out.finish(Status::Unknown, "No reliable numerical trajectory", "?")
        }
    } else if method != "auto" || p.end.is_some() {
        out.finish(Status::Invalid, "Provide all initial or boundary data", "?")
    } else {
        out.finish(Status::Unknown, "No verified differential equation method", "?")
    }
    if !stopped() {
        if let Some(model) = Phase::build(&p) {
            if !model.roots.is_empty() {
                out.step("Linearize at the equilibrium points", "f=g=0, Δ=(tr J)^2-4·det J, λ=(tr J±√(Δ))/2");
                for e in model.roots.iter().take(6) {
                    out.step(e.kind, e.analysis.clone())
                }
            }
            let data = out.ode.get_or_insert_with(|| OdeData {
                variable: p.x.clone(),
                names: model.names.to_vec(),
                interval: (0., std::f64::consts::TAU),
                bounded: false,
                tracks: vec![],
                initial_labels: vec![],
                phase: None,
            });
            data.phase = Some(Arc::new(model));
        }
    }
}

// A small breadth-first proof search. Expand a rewrite only after all
// applicable terminal routes failed. Keep domain-restricted rows intact.
fn search(p: &Problem, proof: &mut Vec<engine::Line>) -> Option<Solution> {
    use std::collections::{BTreeSet, VecDeque};
    type Route = fn(&Problem, &mut Vec<engine::Line>) -> Option<Solution>;
    let mut pending = VecDeque::from([(p.clone(), Vec::new(), 0usize)]);
    let mut seen = BTreeSet::from([p.rows.clone()]);
    let top = p.order.iter().map(|(&v, &k)| &p.names[&(v, k)]).collect::<Vec<_>>();
    while let Some((state, prefix, depth)) = pending.pop_front() {
        for (name, route) in [("matrix", matrix::solve as Route), ("factor", scalar::solve), ("riccati", matrix::projective)] {
            if stopped() {
                return None;
            }
            if !matches!(p.method.as_str(), "auto" | "exact") && p.method != name {
                continue;
            }
            let mut steps = vec![];
            if let Some(solution) = route(&state, &mut steps) {
                *proof = prefix;
                proof.extend(steps);
                return Some(solution);
            }
        }
        if depth >= 3 || seen.len() >= 8 {
            continue;
        }
        for isolate in [true, false] {
            let rewrite = |row: &Term| -> Option<Term> {
                let mut guards = vec![];
                conditions(row, false, &mut guards)?;
                if !guards.is_empty() {
                    return None;
                }
                if isolate {
                    let (i, c, rest) = numeric::isolate(row, &top)?;
                    if c.is_zero() {
                        return None;
                    }
                    Some(bin('-', Symbol(top[i?].clone()), normal::reduce(&bin('/', rest, Num(-c)), &p.x)?))
                } else {
                    let Bin('-', u, v) = row else { return None };
                    Some(bin('-', normal::reduce(u, &p.x)?, normal::reduce(v, &p.x)?))
                }
            };
            let Some(rows) = state.rows.iter().map(rewrite).collect::<Option<Vec<_>>>() else { continue };
            if stopped() || rows.iter().map(|t| t.to_string().len()).sum::<usize>() > 2048 || !seen.insert(rows.clone()) {
                continue;
            }
            let mut steps = prefix.clone();
            for row in &rows {
                let Bin('-', u, v) = row else { return None };
                fn display(t: &Term, p: &Problem) -> Term {
                    match t {
                        Symbol(x) => p.names.iter().find(|(_, s)| *s == x).map_or_else(|| t.clone(), |(&key, _)| Symbol(label(key))),
                        Fun(f, u) => fun(f, display(u, p)),
                        Bin(op, u, v) => bin(*op, display(u, p), display(v, p)),
                        _ => t.clone(),
                    }
                }
                steps.push((if isolate { "Isolate the highest derivatives" } else { "Expand and collect like terms" }, format!("{}={}", display(u, p), display(v, p))));
            }
            pending.push_back((Problem { rows, ..state.clone() }, steps, depth + 1));
        }
    }
    None
}

fn plot_data(p: &Problem, track: Option<OdeTrack>, numeric: bool) -> Option<OdeData> {
    let mut tracks = vec![track?];
    let mut initial_labels = vec![String::new()];
    let jets = p.order.iter().flat_map(|(&v, &k)| (0..k).map(move |j| (v, j))).collect::<Vec<_>>();
    let start = p.origin.to_f64()?;
    let end = if let Some(v) = &p.end {
        v.to_f64()?
    } else if numeric {
        start + 1.
    } else {
        start + std::f64::consts::TAU
    };
    if !start.is_finite() || !end.is_finite() || start == end {
        return None;
    }
    // Independent IVPs, never a scaling of a nonlinear trajectory. Do not
    // change boundary data or replace an accepted path by a coarser one.
    if jets.len() > 1 && p.boundary.is_empty() && p.initial.len() == jets.len() {
        let key = *jets.iter().find(|k| !p.initial[k].is_zero()).unwrap_or(&jets[0]);
        let caption = |s: &Problem| format!("{}({})={}", label(key), s.origin, s.initial[&key]);
        initial_labels[0] = caption(p);
        for factor in [q(1) / q(2), q(3) / q(2)] {
            if stopped() {
                break;
            }
            let mut other = p.clone();
            let z = &p.initial[&key];
            other.initial.insert(key, if z.is_zero() { factor - q(1) } else { z * factor });
            let variant = if numeric { numeric::solve(&other, &mut vec![]) } else { search(&other, &mut vec![]) };
            if let Some(t) = variant.and_then(|v| v.track) {
                initial_labels.push(caption(&other));
                tracks.push(t)
            }
        }
    }
    Some(OdeData { phase: None, variable: p.x.clone(), names: jets.into_iter().map(label).collect(), interval: (start, end), bounded: !p.boundary.is_empty() || numeric, initial_labels, tracks })
}
