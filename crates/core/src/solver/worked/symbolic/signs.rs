use super::*;
// Rational sign charts. A sample is used only after all real zeros and
// poles have been isolated, so the sign is constant on each open cell.
pub(super) fn roots(mut p: P) -> Option<Vec<Q>> {
    let mut roots = vec![];
    while p.len() > 3 {
        let z = rational_root(&p)?;
        p = divide(&p, &[-&z, q(1)])?.0;
        roots.push(z);
    }
    if p.len() == 3 && &p[1] * &p[1] < q(4) * &p[2] * &p[0] {
        return Some(roots);
    }
    if p.len() > 1 {
        roots.extend(quad(&p)?)
    }
    Some(roots)
}
fn rational(t: &Term, x: &str, poles: &mut Vec<Q>) -> Option<(P, P)> {
    if let Some(p) = t.poly(x) {
        return Some((p, vec![q(1)]));
    }
    let Bin(k, l, r) = t else { return None };
    let (a, b) = rational(l, x, poles)?;
    let (c, d) = rational(r, x, poles)?;
    match k {
        '/' => {
            if c.iter().all(Zero::is_zero) {
                return None;
            }
            poles.extend(roots(c.clone())?);
            Some((multiply(&a, &d)?, multiply(&b, &c)?))
        }
        '*' => Some((multiply(&a, &c)?, multiply(&b, &d)?)),
        '+' | '-' => Some((combine(multiply(&a, &d)?, multiply(&b, &c)?, *k)?, multiply(&b, &d)?)),
        _ => None,
    }
}
pub(super) fn solve(out: &mut Report, s: &str, params: &str) -> Option<()> {
    let op = ["<=", ">=", "≤", "≥", "<", ">"].into_iter().find(|k| s.contains(k))?;
    let (l, r) = s.split_once(op)?;
    let (l, r) = (Formula::exact(l.trim())?, Formula::exact(r.trim())?);
    let (_, values, mask) = query::bindings(params, 0)?;
    let vars = (l.variables | r.variables) & !mask;
    if vars.count_ones() != 1 || vars.trailing_zeros() >= 26 {
        return None;
    }
    let x = crate::solver::letter(vars.trailing_zeros() as usize).to_string();
    let t = bin('-', Term::parse(&l, &values)?, Term::parse(&r, &values)?);
    let mut poles = vec![];
    let (p, d) = rational(&t, &x, &mut poles)?;
    let mut points = roots(p.clone())?;
    points.extend_from_slice(&poles);
    points.sort();
    points.dedup();
    if points.len() > 24 {
        return None;
    }
    out.step("Find zeros and excluded points", format!("({})/({}){op}0, {x}∉{{{}}}", show(&p, &x), show(&d, &x), poles.iter().map(ToString::to_string).collect::<Vec<_>>().join(", ")));
    let mut cells = vec![];
    let val = |v: &Q| at(&p, v) * at(&d, v);
    let accept = |z: Q| if z.is_zero() { op != "<" && op != ">" } else { z.is_positive() == matches!(op, ">" | ">=" | "≥") };
    for i in 0..=points.len() {
        let lo = i.checked_sub(1).map(|j| &points[j]);
        let hi = points.get(i);
        let v = sample(lo, hi);
        let z = val(&v);
        out.step("Determine the sign between successive critical points", format!("{} , {x}={v}, sign(f)=sign({z})", interval(lo, hi, false, false)));
        cells.push(accept(z));
        if let Some(point) = hi {
            cells.push(!poles.contains(point) && accept(val(point)))
        }
    }
    let mut parts = vec![];
    let mut i = 0;
    while i < cells.len() {
        if !cells[i] {
            i += 1;
            continue;
        }
        let first = i;
        while i + 1 < cells.len() && cells[i + 1] {
            i += 1
        }
        if first == i && i % 2 == 1 {
            parts.push(format!("{{{}}}", points[i / 2]))
        } else {
            parts.push(interval(first.checked_sub(1).map(|j| &points[j / 2]), points.get(i / 2), first % 2 == 1, i % 2 == 1))
        }
        i += 1;
    }
    if parts.is_empty() {
        out.finish(Status::Empty, "No solutions", "∅")
    } else {
        out.finish(Status::Complete, "Result", parts.join(" ∪ "))
    }
    Some(())
}
