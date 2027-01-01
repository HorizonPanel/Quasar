use super::*;
fn op(kind: char, a: Term, b: Term) -> Term {
    let is = |t: &Term, n| matches!(t,Num(v) if *v==q(n));
    match kind {
        '*' if is(&a, 0) || is(&b, 0) => Num(q(0)),
        '*' if is(&a, 1) => b,
        '*' | '/' if is(&b, 1) => a,
        '+' | '-' if is(&b, 0) => a,
        '+' if is(&a, 0) => b,
        '^' if is(&b, 1) => a,
        '^' if is(&b, 0) => Num(q(1)),
        _ => bin(kind, a, b),
    }
}
pub(in crate::solver::worked) fn diff(t: &Term, x: &str, budget: &mut usize) -> Option<Term> {
    if stopped() {
        return None;
    }
    *budget = budget.checked_sub(1)?;
    let mul = |a, b| op('*', a, b);
    let div = |a, b| op('/', a, b);
    let pow = |a, n| op('^', a, Num(n));
    let one = Num(q(1));
    let minus = |a| mul(Num(q(-1)), a);
    Some(match t {
        Num(_) => Num(q(0)),
        Symbol(s) if s == x => one,
        Symbol(_) => Num(q(0)),
        Fun("ln", a) if a.fun("abs").is_some() => {
            let v = a.fun("abs")?;
            div(diff(v, x, budget)?, v.clone())
        }
        Fun(name, a) => {
            let da = diff(a, x, budget)?;
            let sq = || pow(*a.clone(), q(2));
            let sqrt = |v| Fun("sqrt", Box::new(v));
            let outer = match *name {
                "-" => Num(q(-1)),
                "erf" => mul(div(Num(q(2)), sqrt(Symbol("π".into()))), fun("exp", fun("-", sq()))),
                "Si" => div(Fun("sin", a.clone()), *a.clone()),
                "Ci" => div(Fun("cos", a.clone()), *a.clone()),
                "Ei" => div(Fun("exp", a.clone()), *a.clone()),
                "sin" => Fun("cos", a.clone()),
                "cos" => minus(Fun("sin", a.clone())),
                "exp" => t.clone(),
                "ln" => div(one, *a.clone()),
                "tan" => div(one, pow(Fun("cos", a.clone()), q(2))),
                "atan" => div(one.clone(), op('+', one, sq())),
                "sinh" => Fun("cosh", a.clone()),
                "cosh" => Fun("sinh", a.clone()),
                "tanh" => div(one, pow(Fun("cosh", a.clone()), q(2))),
                "acos" => minus(div(one.clone(), sqrt(op('-', one, sq())))),
                "abs" => div(*a.clone(), t.clone()),
                "asin" => div(one.clone(), sqrt(op('-', one, sq()))),
                "sqrt" => div(one, mul(Num(q(2)), t.clone())),
                _ => return None,
            };
            mul(outer, da)
        }
        Bin('^', a, b) if matches!(a.as_ref(),Symbol(s) if s=="e") => mul(t.clone(), diff(b, x, budget)?),
        Bin('^', a, b) => {
            let Some(k) = b.constant() else {
                let logarithm = Fun("ln", a.clone());
                let dlog = op('+', mul(diff(b, x, budget)?, logarithm), mul(*b.clone(), div(diff(a, x, budget)?, *a.clone())));
                return Some(mul(t.clone(), dlog));
            };
            if k.is_zero() {
                return Some(Num(q(0)));
            }
            mul(mul(Num(k.clone()), pow(*a.clone(), k - q(1))), diff(a, x, budget)?)
        }
        Bin(kind, a, b) => {
            let da = diff(a, x, budget)?;
            let db = diff(b, x, budget)?;
            match kind {
                '+' | '-' => op(*kind, da, db),
                '*' => op('+', mul(da, *b.clone()), mul(*a.clone(), db)),
                '/' => div(op('-', mul(da, *b.clone()), mul(*a.clone(), db)), pow(*b.clone(), q(2))),
                _ => return None,
            }
        }
    })
}
