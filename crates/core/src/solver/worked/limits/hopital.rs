//! Symbolic differentiation is used only after checking both original
//! limits, differentiability nearby and a nonvanishing denominator derivative.
use super::{series::Local, *};
use Term::*;

use super::super::symbolic::differentiate::diff;
#[derive(PartialEq, Clone, Copy)]
enum Form {
    Zero,
    Infinite,
    Regular,
}
impl Local<'_> {
    // Every successful series is analytic in a punctured neighbourhood.
    // Log and exponential at divergent arguments need a separate sign proof.
    fn behavior(&self, t: &Term) -> Option<Form> {
        if let Some(s) = self.series(t) {
            return Some(if s.order < 0 {
                Form::Infinite
            } else if s.order > 0 {
                Form::Zero
            } else {
                s.first()?;
                Form::Regular
            });
        }
        let (log, u) = match t {
            Fun("ln", u) => (true, u),
            Fun("exp", u) => (false, u),
            Bin('^', e, u) if matches!(e.as_ref(),Symbol(s) if s=="e") => (false, u),
            _ => return None,
        };
        let s = self.series(u)?;
        let odd = s.order % 2 != 0;
        if odd && self.inf.is_none() && self.side.is_empty() {
            return None;
        }
        let negative = s.first()?.is_negative() ^ (odd && self.inf.unwrap_or(self.side == "-"));
        if log {
            if negative || s.order == 0 {
                return None;
            }
            Some(Form::Infinite)
        } else if s.order < 0 {
            Some(if negative { Form::Zero } else { Form::Infinite })
        } else {
            None
        }
    }

    pub fn hopital(&self, n: &Term, d: &Term) -> Option<(Vec<(&'static str, String)>, String)> {
        let (mut n, mut d) = (n.clone(), d.clone());
        let mut steps = Vec::new();
        for _ in 0..4 {
            let form = self.behavior(&n)?;
            if form == Form::Regular || self.behavior(&d)? != form {
                return None;
            }
            let mut budget = 100;
            let dn = diff(&n, self.x, &mut budget)?;
            let dd = diff(&d, self.x, &mut budget)?;
            if dn.to_string().len() + dd.to_string().len() > 380 {
                return None;
            }
            let proof = if let Some(v) = self.series(&dd) {
                format!("g′∼({})·h^({})≠0", v.first()?, v.order)
            } else if self.behavior(&dd)? == Form::Infinite {
                "|g′|→∞".to_owned()
            } else {
                return None;
            };
            let goal = if form == Form::Zero { "f→0, g→0" } else { "|f|→∞, |g|→∞" };
            steps.push(("Check the indeterminate form", format!("f={n}, g={d}, {goal}")));
            steps.push(("Check differentiability near the point", format!("f′={dn}, g′={dd}, {proof}")));
            steps.push(("Apply L'Hopital's rule", format!("lim(f/g)=lim(({dn})/({dd}))")));
            let (a, b) = (self.behavior(&dn)?, self.behavior(&dd)?);
            if a == b && a != Form::Regular {
                // At a pole or at infinity the differentiated elements can
                // still both vanish but their leading powers now cancel.
                if self.inf.is_some() || a == Form::Infinite {
                    if let Some(r) = self.series(&dn).zip(self.series(&dd)).and_then(|(p, q)| p.div(&q)) {
                        if let Some(v) = r.value() {
                            steps.push(("Compare the leading powers", format!("f′/g′={}→{v}", r.describe())));
                            return Some((steps, v.to_string()));
                        }
                    }
                }
                n = dn;
                d = dd;
                continue;
            }
            if b == Form::Infinite && a != Form::Infinite || a == Form::Zero && b == Form::Regular {
                steps.push(("Evaluate the derivative ratio", if b == Form::Infinite { "|g′|→∞, f′/g′→0" } else { "f′→0, g′→c≠0, f′/g′→0" }.to_owned()));
                return Some((steps, "0".to_owned()));
            }
            let av = self.series(&dn)?.value()?;
            let bv = self.series(&dd)?.value()?;
            if bv.is_zero() {
                return None;
            }
            let value = &av / &bv;
            steps.push(("Evaluate the derivative ratio", format!("({av})/({bv})={value}")));
            return Some((steps, value.to_string()));
        }
        None
    }
}

// Reparameterize by a common small subexpression even if it has no
// integer-power expansion in x (e.g. sqrt(x) or exp(-x) at +infinity).
pub(super) fn replace(t: &Term, u: &Term, x: &str) -> Option<Term> {
    if t == u {
        return Some(Symbol("u".into()));
    }
    Some(match t {
        // Avoid capturing a parameter named u when introducing the new variable.
        Symbol(s) if s == x || s == "u" => return None,
        Fun(name, v) => Fun(name, Box::new(replace(v, u, x)?)),
        Bin(op, a, b) => bin(*op, replace(a, u, x)?, replace(b, u, x)?),
        _ => t.clone(),
    })
}
impl Local<'_> {
    pub(super) fn small(&self, t: &Term) -> Option<(String, &'static str)> {
        if let Some(s) = self.series(t) {
            if s.order <= 0 {
                return None;
            }
            let side = if s.order % 2 != 0 && self.inf.is_none() && self.side.is_empty() {
                ""
            } else if s.first()?.is_negative() ^ (s.order % 2 != 0 && self.inf.unwrap_or(self.side == "-")) {
                "-"
            } else {
                "+"
            };
            return Some((format!("u={t}∼({})·h^({})→0", s.first()?, s.order), side));
        }
        match t {
            Fun("sqrt" | "abs", v) => {
                let s = self.series(v)?;
                if s.order <= 0 {
                    return None;
                }
                let odd = s.order % 2 != 0;
                let negative = s.first()?.is_negative() ^ (odd && self.inf.unwrap_or(self.side == "-"));
                if t.fun("sqrt").is_some() && (negative || odd && self.inf.is_none() && self.side.is_empty()) {
                    return None;
                }
                Some((format!("{v}∼({})·h^({}), u={t}→0⁺", s.first()?, s.order), "+"))
            }
            Fun("exp", v) | Bin('^', _, v) if self.behavior(t) == Some(Form::Zero) => Some((format!("{v}→-∞, u={t}→0⁺"), "+")),
            _ => None,
        }
    }
    pub(super) fn divergent(&self, t: &Term) -> bool {
        self.behavior(t) == Some(Form::Infinite)
    }
}
