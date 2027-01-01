use super::*;
use Term::*;
pub(super) fn stolz(out: &mut Report, s: &str, x: &str, values: &[Option<Q>; 27], mask: u32) -> Option<()> {
    let fields = query::split(s, '/')?;
    let [top, den] = fields.as_slice() else { return None };
    let (name, body) = top.split_once('(')?;
    if !matches!(name, "sum" | "∑" | "series") {
        return None;
    }
    let args = query::split(body.strip_suffix(')')?, ',')?;
    let [src, k, lo, end] = args.as_slice() else { return None };
    if *end != x || mask & (1 << index(k).ok()?) != 0 {
        return None;
    }
    let a = lo.parse::<i32>().ok()?;
    let p = Term::parse(&Formula::exact(src)?, values)?.poly(k)?;
    let d = Term::parse(&Formula::exact(den)?, values)?.poly(x)?;
    if d.len() < 2 || !d.last()?.is_positive() {
        return None;
    }
    let prev = routes::shifted(&d, &q(-1))?;
    let delta = combine(d.clone(), prev, '-')?;
    if !delta.last()?.is_positive() {
        return None;
    }
    let result = if p.len() < delta.len() {
        "0".into()
    } else if p.len() == delta.len() {
        (p.last()? / delta.last()?).to_string()
    } else {
        sign(p.last()?.is_negative()).into()
    };
    if let Some(first) = out.steps.first_mut() {
        first.after = Math::read(format!("lim_({x}→∞) (S_({x}))/(B({x}))"));
    }
    out.step("Define the partial sums", format!("S_({x})=∑_({k}={a})^({x}) ({src})"));
    out.step("Check eventual increase and unboundedness", format!("B({x})={}→∞", show(&d, x)));
    out.step("Inspect the leading term", format!("B({x})-B({x}-1)={} >0, {x}→∞", show(&delta, x)));
    out.step("Subtract successive partial sums", format!("S_({x})-S_({x}-1)={}, {x}>{a}", show(&p, x)));
    out.step("Apply the Stolz Cesaro theorem", format!("lim (S_({x}))/(B({x}))=lim ({})/({})", show(&p, x), show(&delta, x)));
    out.step("Compare the leading powers", format!("deg P={}, deg ΔB={}", p.len() - 1, delta.len() - 1));
    answer(out, result);
    Some(())
}
// Ramification on the positive side only, for rational powers of x.
pub(in crate::solver::worked) fn ramify(t: &Term, x: &str) -> Option<(Term, i64)> {
    fn fractional(t: &Term, x: &str) -> Option<Q> {
        match t {
            Fun("sqrt", a) if **a == Symbol(x.into()) => Some(q(1) / q(2)),
            Bin('^', a, b) if **a == Symbol(x.into()) => b.constant().filter(|v| !v.is_integer()),
            _ => None,
        }
    }
    fn collect(t: &Term, x: &str, d: &mut i64) -> Option<()> {
        if stopped() {
            return None;
        }
        if let Some(v) = fractional(t, x) {
            let n = v.denom().to_i64()?;
            *d = (*d..=24).find(|z| z % *d == 0 && z % n == 0)?;
        } else {
            match t {
                Bin(_, a, b) => {
                    collect(a, x, d)?;
                    collect(b, x, d)?
                }
                Fun(_, u) => collect(u, x, d)?,
                _ => (),
            }
        }
        Some(())
    }
    fn sub(t: &Term, x: &str, d: i64) -> Term {
        if let Some(v) = fractional(t, x) {
            return bin('^', Symbol(x.into()), Num(v * q(d)));
        }
        match t {
            Symbol(s) if s == x => bin('^', t.clone(), Num(q(d))),
            Bin(op, a, b) => bin(*op, sub(a, x, d), sub(b, x, d)),
            Fun(n, u) => Fun(n, Box::new(sub(u, x, d))),
            _ => t.clone(),
        }
    }
    let mut d = 1;
    collect(t, x, &mut d)?;
    if d == 1 {
        return None;
    }
    let v = sub(t, x, d);
    (engine::size(&v) <= engine::SIZE).then_some((v, d))
}
pub(super) fn puiseux(out: &mut Report, t: &Term, x: &str) -> Option<()> {
    let (v, d) = ramify(t, x)?;
    let zero = q(0);
    let local = Local { x, a: &zero, inf: None, side: "+" };
    let s = local.series(&v)?;
    let result = if s.order < 0 { sign(s.first()?.is_negative()).into() } else { s.value()?.to_string() };
    out.step("Introduce a positive fractional power", format!("h={x}^(1/{d})>0, {x}=h^{d}"));
    out.step("Expand in powers of the local variable", format!("{t}={}", s.describe()));
    answer(out, result);
    Some(())
}
