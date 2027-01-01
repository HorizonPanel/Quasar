//! Rational identities in a bounded polynomial ring. Non-algebraic subterms
//! are independent atoms. Equality is only valid on the original domain.
use super::*;
use std::collections::BTreeMap;
type Poly = BTreeMap<Vec<Term>, Q>;
fn atom(t: Term) -> Poly {
    match t {
        Num(c) if c.is_zero() => Poly::new(),
        Num(c) => Poly::from([(vec![], c)]),
        _ => Poly::from([(vec![t], q(1))]),
    }
}
fn one() -> Poly {
    atom(Num(q(1)))
}
fn add(p: &mut Poly, key: Vec<Term>, c: Q) -> Option<()> {
    if stopped() || key.len() > 40 || p.len() > 96 {
        return None;
    }
    let v = p.get(&key).cloned().unwrap_or_default() + c;
    if v.numer().bits() + v.denom().bits() > 2048 {
        return None;
    }
    if v.is_zero() {
        p.remove(&key);
    } else {
        p.insert(key, v);
    }
    Some(())
}
fn mul(a: &Poly, b: &Poly) -> Option<Poly> {
    if a.len() * b.len() > 512 {
        return None;
    }
    let mut r = Poly::new();
    for (u, c) in a {
        for (v, d) in b {
            let mut key = u.clone();
            key.extend_from_slice(v);
            key.sort();
            add(&mut r, key, c * d)?;
        }
    }
    Some(r)
}
fn form(t: &Term) -> Option<(Poly, Poly)> {
    if stopped() {
        return None;
    }
    match t {
        Fun("-", u) => {
            let (mut p, d) = form(u)?;
            for c in p.values_mut() {
                *c = -c.clone()
            }
            Some((p, d))
        }
        Bin('^', u, _) if t.power().is_some_and(|(_, n)| n.unsigned_abs() <= 16) => {
            let (_, n) = t.power()?;
            let (mut a, mut b) = form(u)?;
            if n <= 0 && a.is_empty() {
                return None;
            }
            if n < 0 {
                std::mem::swap(&mut a, &mut b)
            }
            let (mut p, mut d) = (one(), one());
            for _ in 0..n.unsigned_abs() {
                p = mul(&p, &a)?;
                d = mul(&d, &b)?
            }
            Some((p, d))
        }
        Bin(op @ ('+' | '-' | '*' | '/'), u, v) => {
            let (a, b) = form(u)?;
            let (c, d) = form(v)?;
            match op {
                '*' => Some((mul(&a, &c)?, mul(&b, &d)?)),
                '/' if !c.is_empty() => Some((mul(&a, &d)?, mul(&b, &c)?)),
                '/' => None,
                _ => {
                    let mut p = mul(&a, &d)?;
                    for (k, v) in mul(&b, &c)? {
                        add(&mut p, k, if *op == '+' { v } else { -v })?
                    }
                    Some((p, mul(&b, &d)?))
                }
            }
        }
        _ => Some((atom(t.clone()), one())),
    }
}
pub(super) fn ratio(a: &Term, b: &Term) -> Option<Q> {
    let (p, r) = form(a)?;
    let (s, d) = form(b)?;
    let left = mul(&p, &d)?;
    let right = mul(&s, &r)?;
    let (k, c) = right.first_key_value()?;
    let scale = left.get(k).cloned().unwrap_or_default() / c;
    (mul(&right, &atom(Num(scale.clone())))? == left).then_some(scale)
}
fn term(p: Poly) -> Option<Term> {
    let mut result = None;
    let mut size = 0;
    for (mut key, c) in p.into_iter().rev() {
        let mut parts = vec![];
        while let Some(t) = key.pop() {
            let mut n = 1;
            while key.last() == Some(&t) {
                key.pop();
                n += 1;
            }
            size += engine::size(&t) + 2;
            if size > engine::SIZE {
                return None;
            }
            parts.push(if n == 1 { t } else { bin('^', t, Num(q(n))) });
        }
        let negative = c.is_negative() && result.is_some();
        let k = if negative { -c } else { c };
        if parts.is_empty() || !k.is_one() {
            parts.insert(0, Num(k))
        }
        let item = parts.into_iter().reduce(|l, r| bin('*', l, r))?;
        result = Some(if let Some(prev) = result { bin(if negative { '-' } else { '+' }, prev, item) } else { item });
    }
    Some(result.unwrap_or(Num(q(0))))
}
pub(super) fn reduce(t: &Term, x: &str) -> Option<Term> {
    let (p, d) = form(t)?;
    if d.is_empty() {
        return None;
    }
    if p.is_empty() {
        return Some(Num(q(0)));
    }
    if let Some(q) = ratio(t, &Num(q(1))) {
        return Some(Num(q));
    }
    let (a, b) = (term(p)?, term(d)?);
    if b == Num(q(1)) {
        return Some(a);
    }
    if let Some((p, d)) = a.poly(x).zip(b.poly(x)) {
        let g = gcd(p.clone(), d.clone())?;
        if g.len() > 1 {
            let l = routes::poly_term(&divide(&p, &g)?.0, x);
            let r = routes::poly_term(&divide(&d, &g)?.0, x);
            return Some(if r == Num(q(1)) { l } else { bin('/', l, r) });
        }
    }
    Some(bin('/', a, b))
}

pub(super) fn integrate_box(t: &Term, args: &[&str], lines: &mut Vec<engine::Line>) -> Option<String> {
    let (mut p, d) = form(t)?;
    if d.len() != 1 || args.is_empty() || args.len() % 3 != 0 || args.len() > 12 {
        return None;
    }
    let scale = d.get(&vec![])?;
    let mut seen = std::collections::HashSet::new();
    for axis in args.as_chunks::<3>().0 {
        let x = axis[0];
        index(x).ok()?;
        if !seen.insert(x) {
            return None;
        }
        let a = query::rational_value(axis[1], "")?;
        let b = query::rational_value(axis[2], "")?;
        let mut next = Poly::new();
        for (mut monomial, c) in p {
            let len = monomial.len();
            monomial.retain(|v| v != &Symbol(x.into()));
            let n = (len - monomial.len() + 1) as i32;
            add(&mut next, monomial, c * (b.pow(n) - a.pow(n)) / q(n as i64))?;
        }
        p = next;
        lines.push(("Integrate the polynomial along one axis", format!("∫_({a})^({b}) f d{x}=({})/({scale})", term(p.clone())?)));
    }
    if p.is_empty() {
        return Some("0".into());
    }
    if p.len() != 1 {
        return None;
    }
    Some((p.get(&vec![])? / scale).to_string())
}

// Collect by y and y′ only. Functions of the free variable stay as
// independent coefficients. Do not lose a denominator involving y.
pub(super) fn ode_terms(t: &Term, y: &str, dy: &str) -> Option<BTreeMap<(usize, usize), Term>> {
    fn depends(t: &Term, y: &str, dy: &str) -> bool {
        match t {
            Symbol(s) => s == y || s == dy,
            Bin(_, a, b) => depends(a, y, dy) || depends(b, y, dy),
            Fun(_, a) => depends(a, y, dy),
            _ => false,
        }
    }
    let (p, d) = form(t)?;
    if d.is_empty() || d.keys().flatten().any(|u| depends(u, y, dy)) {
        return None;
    }
    let mut groups = BTreeMap::new();
    for (key, c) in p {
        let (mut a, mut b) = (0, 0);
        let mut rest = vec![];
        for atom in key {
            match &atom {
                Symbol(s) if s == y => a += 1,
                Symbol(s) if s == dy => b += 1,
                _ if depends(&atom, y, dy) => return None,
                _ => rest.push(atom),
            }
        }
        add(groups.entry((a, b)).or_insert_with(Poly::new), rest, c)?;
    }
    groups.into_iter().map(|(k, p)| Some((k, term(p)?))).collect()
}

pub(super) fn monomials(t: &Term, vars: &[String]) -> Option<BTreeMap<Vec<usize>, Q>> {
    let (p, d) = form(t)?;
    if d.len() != 1 {
        return None;
    }
    let denominator = d.get(&vec![])?;
    let mut result = BTreeMap::new();
    for (key, c) in p {
        let mut factors = vec![];
        for atom in key {
            let Symbol(name) = atom else { return None };
            factors.push(vars.iter().position(|v| v == &name)?);
        }
        factors.sort();
        result.insert(factors, c / denominator);
    }
    Some(result)
}
