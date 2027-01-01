use super::*;
use num_bigint::BigInt;

pub(super) fn q(n: i64) -> Q {
    Q::from_integer(n.into())
}
fn decimal(s: &str) -> Option<Q> {
    let (a, e) = s.split_once('e').map_or(Some((s, 0)), |(a, b)| Some((a, b.parse::<i32>().ok()?)))?;
    if e.unsigned_abs() > 120 || a.len() > 120 {
        return None;
    }
    let n = a.split_once('.').map_or(0, |(_, v)| v.len()) as i32;
    Some(Q::from_integer(a.replace('.', "").parse::<BigInt>().ok()?) * q(10).pow(e - n))
}
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Term {
    Num(Q),
    Symbol(String),
    Fun(&'static str, Box<Term>),
    Bin(char, Box<Term>, Box<Term>),
}
use Term::*;
pub(super) fn bin(op: char, a: Term, b: Term) -> Term {
    Bin(op, Box::new(a), Box::new(b))
}
impl Term {
    pub(super) fn parse(f: &Formula, values: &[Option<Q>; 27]) -> Option<Self> {
        let mut nums = f.literals.iter();
        let mut stack = Vec::new();
        for op in &f.code {
            let item = match *op {
                Op::Number(_) => {
                    let s = nums.next()?;
                    match s.as_str() {
                        "pi" => Symbol("π".into()),
                        "e" | "tau" => Symbol(s.clone()),
                        _ => Num(decimal(s)?),
                    }
                }
                Op::Variable(26) => Symbol("θ".into()),
                Op::Variable(i) => values[i].clone().map(Num).unwrap_or_else(|| Symbol(super::super::letter(i).to_string())),
                Op::Unary(_, name) => Fun(name, Box::new(stack.pop()?)),
                Op::Binary(_, op) => {
                    let b = stack.pop()?;
                    bin(op, stack.pop()?, b)
                }
            };
            stack.push(item);
        }
        stack.pop()
    }
    pub(super) fn split(&self, c: char) -> Option<(&Self, &Self)> {
        match self {
            Bin(k, a, b) if *k == c => Some((a, b)),
            _ => None,
        }
    }
    pub(super) fn fun(&self, n: &str) -> Option<&Self> {
        match self {
            Fun(k, a) if *k == n => Some(a),
            _ => None,
        }
    }
    pub(super) fn parts(&self, c: char) -> Vec<&Self> {
        if let Some((a, b)) = self.split(c) {
            let mut v = a.parts(c);
            v.extend(b.parts(c));
            v
        } else {
            vec![self]
        }
    }
    pub(super) fn constant(&self) -> Option<Q> {
        let p = self.poly("")?;
        (p.len() == 1).then(|| p[0].clone())
    }
    pub(super) fn power(&self) -> Option<(&Self, i32)> {
        let (a, b) = self.split('^')?;
        let v = b.constant()?;
        if !v.is_integer() {
            return None;
        }
        Some((a, v.to_integer().to_i32()?))
    }
    pub(super) fn poly(&self, x: &str) -> Option<P> {
        if stopped() {
            return None;
        }
        match self {
            Num(v) => Some(vec![v.clone()]),
            Symbol(s) if s == x => Some(vec![q(0), q(1)]),
            Fun("-", a) => Some(a.poly(x)?.into_iter().map(|n| -n).collect()),
            Bin(op, a, b) => {
                let l = a.poly(x)?;
                let r = b.poly(x)?;
                match op {
                    '+' | '-' => combine(l, r, *op),
                    '*' => multiply(&l, &r),
                    '/' if r.len() == 1 && !r[0].is_zero() => bounded(l.into_iter().map(|n| n / &r[0]).collect()),
                    '^' if r.len() == 1 && r[0].is_integer() => {
                        let n = r[0].to_integer().to_i32()?;
                        if !(-64..=64).contains(&n) || (n <= 0 && l[0].is_zero() && l.len() == 1) {
                            return None;
                        }
                        if l.len() == 1 {
                            return bounded(vec![l[0].pow(n)]);
                        }
                        if n < 0 || (l.len() - 1) * n as usize > 32 {
                            return None;
                        }
                        (0..n).try_fold(vec![q(1)], |p, _| multiply(&p, &l))
                    }
                    _ => None,
                }
            }
            _ => None,
        }
    }
}
impl std::fmt::Display for Term {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Num(v) => write!(f, "{v}"),
            Symbol(s) => write!(f, "{s}"),
            Fun(n, a) => write!(f, "{n}({a})"),
            Bin(op, a, b) => write!(f, "({a}{op}{b})"),
        }
    }
}
pub(super) type P = Vec<Q>;
fn bounded(mut p: P) -> Option<P> {
    while p.len() > 1 && p.last()?.is_zero() {
        p.pop();
    }
    (p.len() <= 33 && p.iter().all(|n| n.numer().bits() + n.denom().bits() <= 2048)).then_some(p)
}
pub(super) fn combine(mut a: P, b: P, op: char) -> Option<P> {
    a.resize(a.len().max(b.len()), q(0));
    for (x, y) in a.iter_mut().zip(b) {
        if op == '+' {
            *x += y
        } else {
            *x -= y
        }
    }
    bounded(a)
}
pub(super) fn multiply(a: &[Q], b: &[Q]) -> Option<P> {
    if a.len() + b.len() > 34 || stopped() {
        return None;
    }
    let mut p = vec![q(0); a.len() + b.len() - 1];
    for (i, x) in a.iter().enumerate() {
        for (j, y) in b.iter().enumerate() {
            p[i + j] += x * y;
        }
    }
    bounded(p)
}
pub(super) fn at(p: &[Q], v: &Q) -> Q {
    p.iter().rev().fold(q(0), |s, a| s * v + a)
}
pub(super) fn show(p: &[Q], x: &str) -> String {
    let mut out = String::new();
    for (i, v) in p.iter().enumerate().rev() {
        if v.is_zero() {
            continue;
        }
        if v.is_negative() {
            out.push('-')
        } else if !out.is_empty() {
            out.push('+')
        }
        if i == 0 || !v.abs().is_one() {
            out.push_str(&v.abs().to_string())
        }
        if i > 0 {
            out.push_str(x)
        }
        if i > 1 {
            out.push_str(&format!("^{i}"))
        }
    }
    if out.is_empty() {
        "0".into()
    } else {
        out
    }
}
pub(super) fn divide(a: &[Q], b: &[Q]) -> Option<(P, P)> {
    if b.last()?.is_zero() {
        return None;
    }
    let mut r = a.to_vec();
    let mut d = vec![q(0); a.len().saturating_sub(b.len()) + 1];
    while r.len() >= b.len() && !r.last()?.is_zero() {
        if stopped() {
            return None;
        }
        let n = r.len() - b.len();
        let c = r.last()? / b.last()?;
        d[n] = c.clone();
        for (i, v) in b.iter().enumerate() {
            r[n + i] -= v * &c;
        }
        r = bounded(r)?;
    }
    Some((bounded(d)?, r))
}
pub(super) fn derivative(p: &[Q]) -> P {
    p.iter().enumerate().skip(1).map(|(i, a)| a * q(i as i64)).collect()
}
pub(super) fn gcd(mut p: P, mut b: P) -> Option<P> {
    while b.len() > 1 || !b[0].is_zero() {
        let r = divide(&p, &b)?.1;
        p = b;
        b = r;
    }
    let c = p.last()?.clone();
    Some(p.into_iter().map(|v| v / &c).collect())
}
pub(super) fn rational_root(p: &[Q]) -> Option<Q> {
    if p[0].is_zero() {
        return Some(q(0));
    }
    let divisors = |a: &Q| {
        let v = a.abs().to_integer().to_i64().unwrap_or(0);
        (1..=128).filter(move |k| v % k == 0).collect::<Vec<_>>()
    };
    let lead = divisors(p.last()?);
    for n in divisors(&p[0]) {
        for d in &lead {
            for sign in [1, -1] {
                if stopped() {
                    return None;
                }
                let v = q(n * sign) / q(*d);
                if at(p, &v).is_zero() {
                    return Some(v);
                }
            }
        }
    }
    None
}
pub(super) fn sqrt_exact(v: &Q) -> Option<Q> {
    if v.is_negative() {
        return None;
    }
    let a = Q::new(v.numer().sqrt(), v.denom().sqrt());
    (&a * &a == *v).then_some(a)
}
pub(super) fn quad(p: &[Q]) -> Option<Vec<Q>> {
    match p {
        [c, b] => Some(vec![-c / b]),
        [c, b, a] => {
            let d = sqrt_exact(&(b * b - q(4) * a * c))?;
            Some(vec![(-b - &d) / (q(2) * a), (-b + d) / (q(2) * a)])
        }
        _ => None,
    }
}
