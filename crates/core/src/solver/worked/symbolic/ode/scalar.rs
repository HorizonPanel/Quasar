use super::*;
use engine::Line;

fn zero(t: &Term) -> bool {
    matches!(t,Num(c)if c.is_zero())
}
fn reduced(t: Term, x: &str) -> Option<Term> {
    let t = normal::reduce(&t, x)?;
    if let Some(p) = t.poly(x) {
        return Some(routes::poly_term(&p, x));
    }
    Some(t)
}
fn integral(t: &Term, x: &str, origin: Option<&Q>, lines: &mut Vec<Line>) -> Option<Term> {
    if zero(t) {
        return Some(Num(q(0)));
    }
    let f = primitive::find(t, x, lines)?;
    let mut guards = vec![];
    conditions(&f, true, &mut guards)?;
    if !guards.is_empty() {
        if origin.is_some() {
            return None;
        }
        lines.push(("Work on intervals satisfying these conditions", guards.join(", ")));
    }
    if let Some(a) = origin {
        let v = primitive::endpoint(&f, x, a)?;
        if !zero(&v) {
            return reduced(bin('-', f, v), x);
        }
    }
    Some(f)
}
pub(super) fn solve(p: &Problem, lines: &mut Vec<Line>) -> Option<Solution> {
    let (&v, &order) = p.order.first_key_value()?;
    if !p.boundary.is_empty() || p.rows.len() != 1 || order != 1 {
        return None;
    }
    let x = &p.x;
    let y = v.to_string();
    let dy = &p.names[&(v, 1)];
    let mut groups = normal::ode_terms(&p.rows[0], &y, dy)?;
    let lead = groups.remove(&(0, 1))?;
    if groups.keys().any(|(k, j)| *j != 0 || *k > 12) {
        return None;
    }
    let initial = p.initial.get(&(v, 0));
    let mut guards = vec![];
    conditions(&p.rows[0], false, &mut guards)?;
    conditions(&bin('/', Num(q(1)), lead.clone()), false, &mut guards)?;
    if !guards.is_empty() {
        if initial.is_some() || guards.iter().any(|s| s.contains(dy)) {
            return None;
        }
        lines.push(("Work on intervals satisfying these conditions", guards.join(", ")));
    }
    let coefficient = |t: Term| reduced(bin('/', fun("-", t), lead.clone()), x);
    let a = coefficient(groups.remove(&(1, 0)).unwrap_or(Num(q(0))))?;
    if groups.len() > 1 {
        return None;
    }
    let ((n, _), raw) = groups.pop_first().unwrap_or(((0, 0), Num(q(0))));
    let b = coefficient(raw)?;
    let m = 1 - n as i64;
    let mut k = initial.cloned();
    let nonlinear = n > 1;
    let u = if nonlinear { ["u", "w", "v"].into_iter().find(|z| *z != x && *z != y)? } else { y.as_str() };
    if nonlinear {
        lines.push(("Apply the Bernoulli substitution", format!("{y}′=({a})·{y}+({b})·{y}^{n}, {y}≠0, {u}={y}^({m})")));
        if let Some(v0) = initial {
            if v0.is_zero() {
                lines.push(("Check the zero solution before division", format!("{y}=0 ⇒ {y}′=0")));
                return Some(Solution { answer: format!("{y}({x})=0"), track: Some(OdeTrack::Exact(vec!["0".into()], None)) });
            }
            k = Some(v0.pow(m as i32))
        } else {
            lines.push(("Check the zero solution before division", format!("{y}=0 ⇒ {y}′=0")))
        }
    }

    let scale = |t| reduced(bin('*', Num(q(m)), t), x);
    let a = scale(a)?;
    let b = scale(b)?;
    lines.push(("Write a first order linear equation", format!("{u}′=({a})·{u}+({b})")));
    let origin = initial.map(|_| &p.origin);
    let f = integral(&a, x, origin, lines)?;
    let mu = if zero(&f) { Num(q(1)) } else { fun("exp", fun("-", f.clone())) };
    let source = reduced(bin('*', mu.clone(), b.clone()), x)?;
    lines.push(("Choose a nonvanishing integrating factor", format!("μ={mu}>0, μ′=-({a})·μ")));
    lines.push(("Apply the product rule to the equation", format!("(μ·{u})′={source}")));
    let rhs = if let Some(z) = k { Num(z) } else { Symbol("C".into()) };
    let mut steps = vec![];
    let body = if let Some(g) = integral(&source, x, origin, &mut steps) {
        lines.extend(steps);
        let sum = if zero(&g) { rhs } else { reduced(bin('+', rhs, g), x)? };
        let value = if zero(&f) { sum } else { bin('*', fun("exp", f), sum) };
        // Check the product rule before dividing by μ. Its derivative and
        // the primitive of μb were certified by the symbolic integrator.
        if let Some(z) = initial {
            let at0 = primitive::endpoint(&value, x, &p.origin)?;
            if normal::reduce(&bin('-', at0, Num(z.pow(m as i32))), x)? != Num(q(0)) {
                return None;
            }
        }
        let text = show_result(&value, x);
        lines.push(("Recover the unknown functions", format!("{u}={text}")));
        text
    } else {
        // Variation of constants is still exact when the remaining integral
        // cannot be expressed in elementary functions.
        let start = origin.map_or_else(|| format!("{x}_0"), ToString::to_string);
        lines.push(("Use variation of constants", format!("G′({x})={source}, G({start})=0")));
        format!("(({rhs})+∫_({start})^({x}) ({source})d{x})/({mu})")
    };
    lines.push(("Verify the differential system by substitution", format!("μ·({u}′-({a})·{u})=μ·({b}), μ≠0")));
    if let Some(z) = initial {
        lines.push(("Check the initial data", format!("μ({})=1, {y}({})={z}", p.origin, p.origin)))
    }
    if !nonlinear {
        let track = (!lines.iter().any(|v| v.0 == "Work on intervals satisfying these conditions") && !body.contains('∫')).then(|| OdeTrack::Exact(vec![body.clone()], None));
        return Some(Solution { answer: format!("{y}({x})={body}"), track });
    }
    let r = n - 1;
    let sign = if r % 2 == 0 {
        lines.push(("Work on intervals satisfying these conditions", format!("{u}>0")));
        initial.map_or("±", |v| if v.is_negative() { "-" } else { "" })
    } else {
        lines.push(("Work on intervals satisfying these conditions", format!("{u}≠0")));
        ""
    };
    let root = if r == 1 { format!("1/({body})") } else { format!("{sign}1/root_({r})({body})") };
    lines.push(("Undo the substitution", format!("{y}^({m})={u} ⇒ {y}={root}")));
    let extra = if initial.is_none() { format!(", {y}=0") } else { String::new() };
    let track =
        (r == 1 && !body.contains('∫') && lines.iter().filter(|v| v.0 == "Work on intervals satisfying these conditions").count() == 1).then(|| OdeTrack::Exact(vec![root.clone()], Some(body)));
    Some(Solution { answer: format!("{y}({x})={root}{extra}"), track })
}
