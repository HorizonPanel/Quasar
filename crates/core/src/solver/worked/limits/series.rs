//! Exact germs in h=x-a or h=1/x. A missing coefficient beyond the
//! precision boundary is unknown, never assumed zero after cancellation.
use super::*;
const N: usize = 12;
#[derive(Clone)]
pub(in crate::solver::worked) struct Series {
    pub order: i32,
    pub c: P,
}
impl Series {
    fn new(mut order: i32, mut c: P) -> Option<Self> {
        if stopped() || order.unsigned_abs() > 512 || c.iter().any(|v| v.numer().bits() + v.denom().bits() > 2048) {
            return None;
        }
        let zeros = c.iter().take_while(|v| v.is_zero()).count();
        order += zeros as i32;
        c.drain(..zeros);
        Some(Self { order, c })
    }
    fn mono(order: i32, v: Q) -> Option<Self> {
        let mut c = vec![q(0); N];
        c[0] = v;
        Self::new(order, c)
    }
    fn constant(v: Q) -> Option<Self> {
        Self::mono(0, v)
    }
    pub fn first(&self) -> Option<&Q> {
        self.c.first()
    }
    pub fn value(&self) -> Option<Q> {
        if self.order > 0 {
            Some(q(0))
        } else if self.order == 0 {
            self.first().cloned()
        } else {
            None
        }
    }
    fn end(&self) -> i32 {
        self.order + self.c.len() as i32
    }
    fn coeff(&self, i: i32) -> Q {
        if i < self.order {
            q(0)
        } else {
            self.c[(i - self.order) as usize].clone()
        }
    }
    fn add(&self, b: &Self, sub: bool) -> Option<Self> {
        let start = self.order.min(b.order);
        let end = self.end().min(b.end()).min(start + N as i32);
        Self::new(start, (start..end).map(|i| if sub { self.coeff(i) - b.coeff(i) } else { self.coeff(i) + b.coeff(i) }).collect())
    }
    fn mul(&self, b: &Self) -> Option<Self> {
        let mut c = vec![q(0); self.c.len().min(b.c.len())];
        for (i, u) in self.c.iter().enumerate().take(c.len()) {
            if !u.is_zero() {
                for (v, w) in c[i..].iter_mut().zip(&b.c) {
                    if !w.is_zero() {
                        *v += u * w
                    }
                }
            }
        }
        Self::new(self.order + b.order, c)
    }
    pub fn div(&self, b: &Self) -> Option<Self> {
        let lead = b.first()?;
        let mut c: P = Vec::new();
        for i in 0..self.c.len().min(b.c.len()) {
            let mut v = self.c[i].clone();
            for j in 1..=i {
                v -= &b.c[j] * &c[i - j]
            }
            v /= lead;
            if v.numer().bits() + v.denom().bits() > 2048 {
                return None;
            }
            c.push(v)
        }
        Self::new(self.order - b.order, c)
    }
    fn pow(&self, n: i32) -> Option<Self> {
        if n.unsigned_abs() > 64 {
            return None;
        }
        let one = Self::constant(q(1))?;
        if n <= 0 {
            self.first()?;
        }
        if n < 0 {
            return one.div(&self.pow(-n)?);
        }
        let mut v = one;
        for _ in 0..n {
            v = v.mul(self)?;
        }
        Some(v)
    }
    // Analytic composition only at an interior point. Compute coefficients
    // recursively and truncate the remainder before using it in a quotient.
    fn compose(&self, name: &str, alpha: Option<&Q>) -> Option<Self> {
        if self.order <= 0 {
            return None;
        }
        if name == "tan" {
            return self.compose("sin", None)?.div(&self.compose("cos", None)?);
        }
        let mut coeff = match name {
            "cos" | "exp" | "pow" => q(1),
            "sin" | "asin" | "atan" | "ln" => q(0),
            _ => return None,
        };
        let mut result = Self::constant(coeff.clone())?;
        let mut power = Self::constant(q(1))?;
        let mut odd = if name == "cos" { -q(1) / q(2) } else { q(1) };
        for k in 1..=N as i64 {
            power = power.mul(self)?;
            if power.order >= result.end() {
                break;
            }
            coeff = match name {
                "exp" => coeff / q(k),
                "pow" => coeff * (alpha? - q(k - 1)) / q(k),
                "ln" => q(if k % 2 == 1 { 1 } else { -1 }) / q(k),
                "sin" | "cos" => {
                    if (k % 2 == 1) == (name == "sin") {
                        let v = odd.clone();
                        odd = -odd / q(k + 1) / q(k + 2);
                        v
                    } else {
                        q(0)
                    }
                }
                "atan" | "asin" if k % 2 == 1 => {
                    let v = odd.clone() / q(k);
                    odd = if name == "atan" { -odd } else { odd * q(k) / q(k + 1) };
                    v
                }
                _ => q(0),
            };
            if !coeff.is_zero() {
                result = result.add(&power.mul(&Self::constant(coeff.clone())?)?, false)?;
            }
        }
        Some(result)
    }
    pub fn describe(&self) -> String {
        let mut s = String::new();
        for (i, v) in self.c.iter().enumerate().filter(|(_, v)| !v.is_zero()).take(3) {
            let k = self.order + i as i32;
            if !s.is_empty() && v.is_positive() {
                s.push('+')
            }
            if v.is_negative() {
                s.push('-')
            }
            if k == 0 || !v.abs().is_one() {
                s.push_str(&v.abs().to_string());
                if k != 0 {
                    s.push('·')
                }
            }
            if k != 0 {
                s.push('h');
                if k != 1 {
                    s.push_str(&format!("^({k})"))
                }
            }
        }
        let next = self.c.iter().enumerate().filter(|(_, v)| !v.is_zero()).nth(3).map_or(self.end(), |(i, _)| self.order + i as i32);
        if !s.is_empty() {
            s.push('+')
        }
        format!("{s}O(h^({next}))")
    }
}

pub(in crate::solver::worked) struct Local<'a> {
    pub x: &'a str,
    pub a: &'a Q,
    pub inf: Option<bool>,
    pub side: &'a str,
}
#[derive(Default)]
pub(super) struct Work {
    pub rules: Vec<String>,
    pub cancellation: bool,
}
impl Local<'_> {
    pub fn substitution(&self) -> String {
        if self.inf.is_some() {
            format!("h=1/{}, h→0", self.x)
        } else {
            format!("h={}-({}), h→0", self.x, self.a)
        }
    }
    pub fn series(&self, t: &Term) -> Option<Series> {
        self.expand(t, &mut Work::default(), 0)
    }
    pub(super) fn expand(&self, t: &Term, w: &mut Work, depth: u8) -> Option<Series> {
        use Term::*;
        if depth > 48 || stopped() {
            return None;
        }
        let sub = |u: &Term, w: &mut Work| self.expand(u, w, depth + 1);
        let one = Series::constant(q(1))?;
        let (name, arg, alpha) = match t {
            Num(v) => return Series::constant(v.clone()),
            Symbol(s) if s == self.x => {
                return if self.inf.is_some() {
                    Series::mono(-1, q(1))
                } else if self.a.is_zero() {
                    Series::mono(1, q(1))
                } else {
                    Series::constant(self.a.clone())?.add(&Series::mono(1, q(1))?, false)
                }
            }
            Symbol(_) => return None,
            Fun("-", a) => return sub(a, w)?.mul(&Series::constant(q(-1))?),
            Fun("sqrt", a) => {
                let v = sub(a, w)?;
                if v.order % 2 != 0 {
                    return None;
                }
                let k = v.order / 2;
                // sqrt(h^(2k)) = |h|^k. For odd k the sign of h is essential.
                if k % 2 != 0 && self.inf.is_none() && self.side.is_empty() {
                    return None;
                }
                let c = v.first()?;
                let mut root = sqrt_exact(c)?;
                if k % 2 != 0 && self.inf.unwrap_or(self.side == "-") {
                    root = -root
                }
                let z = v.div(&Series::mono(v.order, c.clone())?)?.add(&one, true)?;
                let body = z.compose("pow", Some(&(q(1) / q(2))))?;
                if w.rules.len() < 12 {
                    w.rules.push(format!("{a}∼({c})·h^({})>0, sqrt({a})∼({root})·h^({k})", v.order))
                }
                return Series::mono(k, root)?.mul(&body);
            }
            Fun(name, a) => (*name, a, None),
            Bin('^', a, b) if matches!(a.as_ref(),Symbol(s) if s=="e") => ("exp", b, None),
            Bin('^', a, b) => {
                let k = b.constant()?;
                if k.is_integer() {
                    return sub(a, w)?.pow(k.to_integer().to_i32()?);
                }
                ("pow", a, Some(k))
            }
            Bin(op, a, b) => {
                let l = sub(a, w)?;
                let r = sub(b, w)?;
                return match op {
                    '*' => l.mul(&r),
                    '/' => l.div(&r),
                    '+' | '-' => {
                        let result = l.add(&r, *op == '-')?;
                        if result.order > l.order && l.first().is_some() {
                            let special = if *op == '-' && a.constant() == Some(q(1)) {
                                b.fun("cos").map(|u| format!("u={u}→0, 1-cos(u)∼u^2/2"))
                            } else if *op == '-' && b.constant() == Some(q(1)) {
                                match a.as_ref() {
                                    Fun("exp", u) => Some(format!("u={u}→0, exp(u)-1∼u")),
                                    Bin('^', e, u) if matches!(e.as_ref(),Symbol(s) if s=="e") => Some(format!("u={u}→0, e^u-1∼u")),
                                    Fun("sqrt", base) => Some(format!("u={base}-1→0, sqrt(1+u)-1∼u/2")),
                                    Bin('^', base, k) if sub(base, &mut Work::default())?.value() == Some(q(1)) && !k.constant()?.is_zero() => Some(format!("u={base}-1→0, (1+u)^({k})-1∼({k})·u")),
                                    _ => None,
                                }
                            } else {
                                None
                            };
                            if let Some(s) = special.filter(|_| result.first().is_some()) {
                                w.rules.push(s)
                            } else {
                                w.cancellation = true
                            }
                        }
                        Some(result)
                    }
                    _ => None,
                };
            }
        };
        let mut u = sub(arg, w)?;
        if matches!(name, "ln" | "pow") {
            u = u.add(&one, true)?;
        }
        let result = u.compose(name, alpha.as_ref())?;
        if u.first().is_some() && w.rules.len() < 12 {
            if name == "ln" {
                if let Some(a) = arg.fun("cos") {
                    w.rules.push(format!("cos({a})-1∼-({a})^2/2"));
                }
                w.rules.push(format!("{arg}-1∼({})·h^({})", u.first()?, u.order));
            }
            let rule = match name {
                "sin" | "asin" | "tan" | "atan" => format!("u={arg}→0, {name}(u)∼u"),
                "ln" => format!("u={arg}-1→0, 1+u>0, ln(1+u)∼u"),
                "pow" => format!("u={arg}-1→0, 1+u>0, (1+u)^({})→1", alpha?),
                "cos" | "exp" => format!("u={arg}→0, {name}(u)→1"),
                _ => return None,
            };
            w.rules.push(rule)
        }
        Some(result)
    }
}
