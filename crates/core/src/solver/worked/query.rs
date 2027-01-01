//! Single-line input shared by the widget and detached calculator windows.
use super::*;

fn call(source: &str) -> Option<(&str, &str)> {
    let (name, body) = source.trim().split_once('(')?;
    let name = name.trim();
    matches!(name, "∫" | "int" | "integral" | "∑" | "Σ" | "sum" | "series" | "solve" | "lim" | "limit").then_some((name, body))
}
pub fn differential(source: &str) -> bool {
    source.contains(['\'', '`', '′', '″', '’', '‴'])
}
pub fn kind(source: &str) -> Task {
    if differential(source) {
        return Task::Expression;
    }
    if source.trim_start().starts_with("system(") || source.contains(['<', '>', '≤', '≥']) {
        return Task::Expression;
    }
    match call(source) {
        Some(("∫" | "int" | "integral", _)) => Task::Integral,
        Some(("∑" | "Σ" | "sum" | "series", _)) => Task::Series,
        Some(("solve", _)) => Task::Equation,
        Some(("lim" | "limit", _)) => Task::Limit,
        _ if source.split(';').next().is_some_and(|s| s.contains('=')) => Task::Equation,
        _ => Task::Expression,
    }
}
pub(super) fn split(s: &str, separator: char) -> Option<Vec<&str>> {
    let mut depth = 0usize;
    let mut start = 0;
    let mut fields = Vec::new();
    for (i, c) in s.char_indices() {
        match c {
            '(' => depth += 1,
            ')' => depth = depth.checked_sub(1)?,
            _ if c == separator && depth == 0 => {
                fields.push(s[start..i].trim());
                start = i + 1;
            }
            _ => (),
        }
    }
    fields.push(s[start..].trim());
    (depth == 0).then_some(fields)
}
fn variable(source: &str, params: &str, domain: Domain) -> String {
    let mut mask = 0u32;
    for side in source.split('=') {
        if let Some(f) = Formula::exact(side) {
            mask |= f.variables;
        }
    }
    for param in params.split(';') {
        if let Some((key, _)) = param.split_once('=') {
            if let Ok(i) = index(key) {
                mask &= !(1 << i);
            }
        }
    }
    if domain != Domain::Real {
        mask &= !(1 << 8)
    }
    for c in ['x', 'z', 'y', 't', 'n'] {
        if mask & (1 << (c as u8 - b'a')) != 0 {
            return c.to_string();
        }
    }
    if mask.count_ones() == 1 && mask.trailing_zeros() < 26 {
        return super::super::letter(mask.trailing_zeros() as usize).to_string();
    }
    "x".into()
}
fn parse([source, params, x, lo, hi]: [&str; 5], domain: Domain) -> Option<(Task, [String; 5])> {
    if source.len() > 1024 {
        return None;
    }
    if differential(source) {
        let s = source.replace(['\'', '`', '’'], "′").replace('″', "′′").replace('‴', "′′′");
        return Some((Task::Expression, [s, params.into(), x.into(), lo.into(), hi.into()]));
    }
    let parts = split(source, ';')?;
    let task = kind(parts[0]);
    let params = std::iter::once(params).chain(parts.iter().skip(1).copied()).filter(|s| !s.trim().is_empty()).collect::<Vec<_>>().join(";");
    let (body, var, from, to) = if let Some((_, body)) = call(parts[0]) {
        let body = body.strip_suffix(')')?;
        let sep = if body.contains(';') { ';' } else { ',' };
        let args = split(body, sep)?;
        match (task, args.as_slice()) {
            (Task::Equation, [s]) => (*s, x, lo, hi),
            (Task::Equation, [s, v]) => (*s, *v, lo, hi),
            (Task::Integral, [s, v]) => return Some((Task::Expression, [format!("primitive({s},{v})"), params, (*v).into(), String::new(), String::new()])),
            (Task::Integral, [s, v, a, b]) => (*s, *v, *a, *b),
            (Task::Integral, [s, a, b]) => (*s, "x", *a, *b),
            (Task::Series, [s, v, a, b]) => (*s, *v, *a, *b),
            (Task::Series, [s, v, a]) => (*s, *v, *a, "∞"),
            (Task::Series, [s]) => (*s, "n", "1", "∞"),
            (Task::Limit, [s, v, a, d]) => (*s, *v, *a, *d),
            (Task::Limit, [s, v, a]) => (*s, *v, *a, ""),
            _ => return None,
        }
    } else {
        (parts[0], x, lo, hi)
    };
    if body.is_empty() {
        return None;
    }
    let var = if var.trim().is_empty() {
        variable(body, &params, domain)
    } else if var.trim() == "lambda" {
        "λ".into()
    } else {
        var.trim().to_owned()
    };
    Some((task, [body.into(), params, var, from.into(), to.into()]))
}
pub fn solve(fields: [&str; 5], domain: Domain, imag: Option<[&str; 2]>, cancel: Arc<AtomicBool>) -> Report {
    let mut fields = fields;
    let method = if differential(fields[0]) {
        Method::Auto
    } else if let Some(inner) = fields[0].trim().strip_prefix("exact(").and_then(|s| s.strip_suffix(')')) {
        fields[0] = inner;
        Method::Exact
    } else if let Some(inner) = fields[0].trim().strip_prefix("numeric(").and_then(|s| s.strip_suffix(')')) {
        fields[0] = inner;
        Method::Numeric
    } else {
        Method::Auto
    };
    let Some((task, args)) = parse(fields, domain) else { return Report { status: Status::Invalid, answer: super::super::INVALID, ..Default::default() } };
    let fields = args.each_ref().map(String::as_str);
    if method != Method::Auto {
        if method == Method::Numeric && task != Task::Equation {
            return Report { status: Status::Invalid, answer: super::super::INVALID, ..Default::default() };
        }
        return calculate(task, fields, domain, imag, cancel, method);
    }
    if let (Task::Equation, Domain::Complex, Some(bounds)) = (task, domain, imag) {
        return search_complex(fields, bounds, cancel);
    }
    run(task, fields, domain, cancel)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn one_editor() {
        assert_eq!(Math::read("(3)  ^  (2)".into()).tex(), Math::read("(3)^(2)".into()).tex());
        assert_eq!(Math::read("1  /  2".into()).tex(), Math::read("1/2".into()).tex());
        let run = |s| solve([s, "", "", "-10", "10"], Domain::Real, None, Default::default());
        assert_eq!(run("∑(n²,n,1,10)").value, "385");
        assert_eq!(run("1/3+1/6").value, "1/2");
        assert_eq!(run("sum(a*n,n,1,3);a=2").value, "12");
        assert_eq!(run("sum(1/n,n,0,4)").status, Status::Invalid);
        for (s, value) in
            [("2+3*4", "14"), ("sin(π/2)+sqrt(9)", "4"), ("sqrt(a²+b²); a=3; b=4", "5"), ("y²=9", "{-3, 3}"), ("solve(x²-9)", "{-3, 3}"), ("solve(a*y=8,y);a=2", "{4}"), ("∫(x^2,x,0,3)", "9")]
        {
            assert_eq!(run(s).value, value, "{s}");
        }
        for s in ["sum(1/n²,n,1)", "∑(1/n²;n;1;∞)", "integral(1/x²,x,1,inf)"] {
            assert_eq!(run(s).answer, "Absolutely convergent", "{s}")
        }
        for s in ["", "∫(x)", "sum(x,,)", "solve(x=2", "1+("] {
            assert_eq!(run(s).status, Status::Invalid, "{s}")
        }
    }
}

pub(super) fn bindings(params: &str, mut mask: u32) -> Option<([f64; 27], [Option<Q>; 27], u32)> {
    let mut vars = [0.; 27];
    let mut exact: [Option<Q>; 27] = Default::default();
    for pair in params.split(';').map(str::trim).filter(|s| !s.is_empty()) {
        let (key, value) = pair.split_once('=')?;
        let i = index(key).ok()?;
        if mask & (1 << i) != 0 {
            return None;
        }
        mask |= 1 << i;
        let f = Formula::exact(value).filter(|f| f.variables == 0)?;
        vars[i] = f.eval(&vars);
        if !vars[i].is_finite() {
            return None;
        }
        exact[i] = Term::parse(&f, &exact).and_then(|v| v.constant());
    }
    Some((vars, exact, mask))
}

pub(super) fn rational_value(s: &str, params: &str) -> Option<Q> {
    let (_, values, _) = bindings(params, 0)?;
    let f = Formula::exact(s)?;
    Term::parse(&f, &values)?.constant()
}

pub(super) fn finite_sum(out: &mut Report, [src, params, x, lo, hi]: [&str; 5], strict: bool) -> Result<(), &'static str> {
    use super::super::{BOUNDS, DOMAIN, INVALID, PARAM};
    let (a, b) = if strict {
        let integer = |s: &str| rational_value(s, params).filter(Q::is_integer).and_then(|v| v.to_integer().to_i64()).ok_or(BOUNDS);
        (integer(lo)? as f64, integer(hi)? as f64)
    } else {
        (bound(lo)?, bound(hi)?)
    };
    if a.fract() != 0. || b.fract() != 0. || a > b || a.abs() > 1e12 || b.abs() > 1e12 || b - a >= 10000. {
        return Err(BOUNDS);
    }
    let i = index(x)?;
    let (mut vars, values, mask) = bindings(params, 1 << i).ok_or(PARAM)?;
    let f = Formula::exact(src).ok_or(INVALID)?;
    if f.variables & !mask != 0 {
        return Err(PARAM);
    }
    if !params.is_empty() {
        out.step("Substitute parameters", params)
    }
    let polynomial = Term::parse(&f, &values).and_then(|t| t.poly(x));
    if polynomial.is_none() {
        let mut values = values;
        let mut steps = vec![];
        let exact = (|| {
            let mut total = q(0);
            for n in a as i64..=b as i64 {
                if stopped() {
                    return None;
                }
                values[i] = Some(q(n));
                let v = Term::parse(&f, &values)?.constant()?;
                total += &v;
                if total.numer().bits() + total.denom().bits() > 4096 {
                    return None;
                }
                if n - (a as i64) < 3 || n == b as i64 {
                    steps.push(format!("{x}={n}, f({n})={v}, S={total}"))
                }
            }
            Some(total)
        })();
        if let Some(total) = exact {
            for step in steps {
                out.step("Evaluate the operation", step)
            }
            out.finish(Status::Complete, "Result", total.to_string());
            return Ok(());
        }
        if strict {
            out.finish(Status::Unknown, "No verified symbolic transformation", "?");
            return Ok(());
        }
    }
    let mut total = q(0);
    let (mut sum, mut correction) = (0., 0.);
    for n in a as i64..=b as i64 {
        if stopped() {
            return Ok(());
        }
        let show = n - (a as i64) < 3 || n == b as i64;
        if let Some(p) = &polynomial {
            let value = at(p, &q(n));
            total += &value;
            if show {
                out.step("Evaluate the operation", format!("{x}={n}, f({n})={value}, S={total}"))
            }
        } else {
            vars[i] = n as f64;
            let value = f.eval(&vars);
            let y = value - correction;
            let next = sum + y;
            if !next.is_finite() {
                return Err(DOMAIN);
            }
            correction = (next - sum) - y;
            sum = next;
            if show {
                out.step("Evaluate the operation", format!("{x}={n}, f({n})≈{}, S≈{}", super::super::num(value), super::super::num(sum)))
            }
        }
    }
    out.approximate = polynomial.is_none();
    out.finish(Status::Complete, "Result", if out.approximate { format!("≈ {}", super::super::num(sum)) } else { total.to_string() });
    Ok(())
}
