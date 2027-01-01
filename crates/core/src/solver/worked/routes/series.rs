use super::*;
use limits::series::Local;
#[derive(Clone, Hash, PartialEq, Eq)]
struct Series {
    term: Term,
    alternating: bool,
}
impl Measure for Series {
    fn weight(&self) -> (usize, usize) {
        (engine::size(&self.term), self.term.to_string().len())
    }
}
fn nonzero(t: &Term, x: &str, a: &Q) -> bool {
    t.poly(x).is_some_and(|p| positive(&p, a) || positive(&p.iter().map(|v| -v).collect(), a))
}
fn pos(t: &Term, x: &str, a: &Q) -> bool {
    if let Some(p) = t.poly(x) {
        return positive(&p, a);
    }
    match t {
        Bin('+' | '*' | '/', u, v) => pos(u, x, a) && pos(v, x, a),
        Fun("exp", u) => defined(u, x, a),
        _ => false,
    }
}
// Prove the whole tail is defined, including its initial terms.
fn defined(t: &Term, x: &str, a: &Q) -> bool {
    if stopped() {
        return false;
    }
    match t {
        Num(_) => true,
        Symbol(s) => s == x,
        Fun("-" | "exp" | "sin" | "cos" | "atan", u) => defined(u, x, a),
        Fun("sqrt" | "ln", u) => pos(u, x, a),
        Bin('+' | '-' | '*', u, v) => defined(u, x, a) && defined(v, x, a),
        Bin('/', u, v) => defined(u, x, a) && (nonzero(v, x, a) || pos(v, x, a)),
        Bin('^', u, _) => t.power().is_some_and(|(_, n)| if n > 0 { defined(u, x, a) } else { nonzero(u, x, a) }),
        _ => false,
    }
}
fn rational(t: &Term, x: &str) -> Option<(P, P)> {
    if let Some(p) = t.poly(x) {
        return Some((p, vec![q(1)]));
    }
    let Bin(op, u, v) = t else { return None };
    let (a, b) = rational(u, x)?;
    let (c, d) = rational(v, x)?;
    match op {
        '+' | '-' => Some((combine(multiply(&a, &d)?, multiply(&b, &c)?, *op)?, multiply(&b, &d)?)),
        '*' => Some((multiply(&a, &c)?, multiply(&b, &d)?)),
        '/' => Some((multiply(&a, &d)?, multiply(&b, &c)?)),
        _ => None,
    }
}
// A quadratic denominator with rational roots separated by a positive
// integer yields an exact finite boundary sum after partial fractions.
fn telescope(t: &Term, x: &str, a: &Q, lines: &mut Vec<Line>) -> Option<Q> {
    let (p, d) = rational(t, x)?;
    let [c] = p.as_slice() else { return None };
    if d.len() != 3 || c.is_zero() {
        return None;
    }
    let mut roots = quad(&d)?;
    roots.sort();
    let (u, v) = (&roots[0], &roots[1]);
    let gap = v - u;
    if v >= a || !gap.is_integer() {
        return None;
    }
    let k = gap.to_integer().to_i64()?;
    if !(1..=64).contains(&k) {
        return None;
    }
    let factor = c / (&d[2] * &gap);
    lines.push(("Decompose into partial fractions", format!("b({x})=({factor})/({x}-({v})), {t}=b({x})-b({x}+{k})")));
    let mut total = q(0);
    for j in 0..k {
        total += &factor / (a + q(j) - v)
    }
    lines.push(("Cancel the interior terms of partial sums", format!("S_N=({total})-∑_(j=1)^({k}) b(N+j)")));
    lines.push(("Pass to the limit of partial sums", format!("b(N+j)→0, S_N→{total}")));
    Some(total)
}
#[derive(Default)]
struct Ratio {
    order: i64,
    constant: Option<Q>,
    correction: Q,
    factorial: bool,
    alternating: bool,
}
impl Ratio {
    fn gather(&mut self, t: &Term, x: &str, a: &Q, power: i64) -> Option<()> {
        if stopped() || power.unsigned_abs() > 32 {
            return None;
        }
        if let Some(p) = t.poly(x) {
            self.correction += q(power * (p.len() as i64 - 1));
            return p.iter().any(|c| !c.is_zero()).then_some(()).filter(|_| power > 0 || nonzero(t, x, a));
        }
        let factor = match t {
            Bin('*' | '/', u, v) => {
                self.gather(u, x, a, power)?;
                return self.gather(v, x, a, if t.split('/').is_some() { -power } else { power });
            }
            Bin('^', u, v) => {
                if let Some((_, n)) = t.power() {
                    if n == 0 {
                        return None;
                    }
                    return self.gather(u, x, a, power * i64::from(n));
                }
                let base = u.constant()?.abs();
                let p = v.poly(x)?;
                let [b, k] = p.as_slice() else { return None };
                if base.is_zero() || !k.is_integer() || !b.is_integer() {
                    return None;
                }
                let slope = k.to_integer().to_i32()?;
                if slope.unsigned_abs() > 32 {
                    return None;
                }
                self.alternating ^= u.constant()?.is_negative() && slope % 2 != 0 && power % 2 != 0;
                base.pow(slope)
            }
            Fun("!", u) => {
                let p = u.poly(x)?;
                let [b, k] = p.as_slice() else { return None };
                if !k.is_integer() || !b.is_integer() || at(&p, a).is_negative() {
                    return None;
                }
                let slope = k.to_integer().to_i32()?;
                if !(1..=32).contains(&slope) {
                    return None;
                }
                // ∏(kn+b+j), j=1..k has relative coefficient
                // sum((b+j)/k) = b+(k+1)/2 in front of 1/n.
                self.factorial = true;
                self.correction += q(power) * (b + (k + q(1)) / q(2));
                self.order += power * i64::from(slope);
                k.pow(slope)
            }
            _ => return None,
        };
        if factor.numer().bits() + factor.denom().bits() > 2048 {
            return None;
        }
        let value = self.constant.take().unwrap_or_else(|| q(1)) * factor.pow(power as i32);
        if value.numer().bits() + value.denom().bits() > 4096 {
            return None;
        }
        self.constant = Some(value);

        Some(())
    }
}
fn ratio(t: &Term, x: &str, a: &Q, lines: &mut Vec<Line>) -> Option<&'static str> {
    let mut r = Ratio::default();
    r.gather(t, x, a, 1)?;
    let c = r.constant?;
    let result = if r.order == 0 { c.cmp(&q(1)) } else { r.order.cmp(&0) };
    if result.is_eq() {
        if !r.factorial || factorials(t, x, a).is_some() {
            return None;
        }
        let p = -r.correction;
        if r.alternating && !p.is_positive() {
            return None;
        }
        lines.push(("Apply the ratio test", format!("|a_({x}+1)/a_({x})|→1")));
        lines.push(("Expand the factorial ratios", format!("(k{x}+b+k)!/(k{x}+b)! = (k{x})^k(1+(b+(k+1)/2)/{x}+O(1/{x}^2))")));
        lines.push(("Apply the Raabe test", format!("|a_({x})/a_({x}+1)|=1+({p})/{x}+O(1/{x}^2)")));
        if p > q(1) {
            return Some(YES);
        }
        if p.is_one() {
            lines.push(("Use the Gauss test at the boundary", format!("1+1/{x}+O(1/{x}^2)")))
        }
        if r.alternating {
            lines.push(("Use the alternating series test", format!("{p}>0, |a_({x}+1)/a_({x})|≤1-({p})/(2{x}), |a_({x})|↓0")));
            return Some(CONDITIONAL);
        }
        lines.push(("Use eventual constant sign", format!("{p}≤1")));
        return Some(NO);
    }
    lines.push(("Apply the ratio test", format!("|a_({x}+1)/a_({x})|∼({c})·{x}^({})", r.order)));
    let limit = if r.order == 0 {
        c.to_string()
    } else if r.order > 0 {
        "∞".into()
    } else {
        "0".into()
    };
    let cmp = if result.is_lt() { "<" } else { ">" };
    lines.push(("Compare the ratio limit with one", format!("L={limit}{cmp}1")));
    Some(if result.is_lt() { YES } else { NO })
}
fn geometric(t: &Term, x: &str, a: &Q, lines: &mut Vec<Line>) -> Option<Proof> {
    let (u, v) = t.split('^')?;
    let base = u.constant()?;
    let p = v.poly(x)?;
    let [b, k] = p.as_slice() else { return None };
    if !k.is_integer() || !b.is_integer() || base.is_zero() {
        return None;
    }
    let (s, m) = (k.to_integer().to_i32()?, at(&p, a).to_integer().to_i32()?);
    if s.unsigned_abs() > 32 || m.unsigned_abs() > 128 {
        return None;
    }
    let r = base.pow(s);
    lines.push(("Identify the geometric ratio", format!("a_({x}+1)=({r})·a_({x})")));
    if r.abs() >= q(1) {
        lines.push(("Convergence requires terms to tend to zero", format!("|{r}|≥1, aₙ↛0")));
        return Some(done(std::mem::take(lines), NO, "aₙ↛0"));
    }
    let first = base.pow(m);
    let sum = &first / (q(1) - &r);
    lines.push(("Sum the geometric series", format!("|{r}|<1, S=({first})/(1-({r}))={sum}")));
    Some(done(std::mem::take(lines), YES, sum.to_string()))
}
fn test(node: &Node<Series>, x: &str, a: &Q) -> Option<Proof> {
    let mut lines = node.lines.clone();
    let g = &node.goal;
    let t = &g.term;
    if !g.alternating {
        if let Some(proof) = even_sum(t, x, a, &lines) {
            return Some(proof);
        }
        if let Some(p) = geometric(t, x, a, &mut lines) {
            return Some(p);
        }
        if let Some(answer) = ratio(t, x, a, &mut lines) {
            return Some(done(lines, answer, ""));
        }
    }
    if let Some(proof) = comparison(t, x, a, g.alternating, &lines) {
        return Some(proof);
    }
    if !defined(t, x, a) && !matches!(t,Bin('^',u,v) if pos(u,x,a)&&defined(v,x,a)) {
        return None;
    }
    lines.push(("Check all terms from the lower index", format!("{x}≥{a}, |a_({x})|=|{t}|")));
    if !g.alternating {
        if let Some(total) = telescope(t, x, a, &mut lines) {
            return Some(done(lines, YES, total.to_string()));
        }
    }
    let zero = q(0);
    let local = Local { x, a: &zero, inf: Some(false), side: "" };
    if let Some((base, exponent)) = t.split('^') {
        if pos(base, x, a) && defined(exponent, x, a) {
            let log = bin('*', exponent.clone(), Fun("ln", Box::new(base.clone())));
            if let Some(v) = local.series(&log).and_then(|v| v.value()) {
                lines.push(("Take the logarithm of the positive power", format!("ln(|a_({x})|)={log}→{v}")));
                lines.push(("Convergence requires terms to tend to zero", format!("|a_({x})|→exp({v})≠0")));
                return Some(done(lines, NO, ""));
            }
        }
    }
    let s = local.series(t)?;
    let order = s.order;
    lines.push(("Expand the general term at infinity", format!("h=1/{x}, {t}={}", s.describe())));
    if let Some(c) = s.first() {
        lines.push(("Apply limit comparison with a power series of terms", format!("|a_({x})|·{x}^({order})→{}>0", c.abs())));
    } else if order <= 1 {
        return None;
    }
    if order > 1 {
        return Some(done(lines, YES, format!("{order}>1")));
    }
    if order <= 0 {
        lines.push(("Convergence requires terms to tend to zero", "aₙ↛0".into()));
        return Some(done(lines, NO, "aₙ↛0"));
    }
    if g.alternating {
        lines.push(("The absolute series diverges", format!("|a_({x})|∼({})/{x}", s.first()?.abs())));
        lines.push(("Differentiate the convergent expansion near infinity", format!("b({x})=|a_({x})|, b′({x})∼-({})/{x}^2<0", s.first()?.abs())));
        lines.push(("Use the alternating series test", format!("b({x})↓0")));
        return Some(done(lines, CONDITIONAL, ""));
    }
    lines.push(("Use eventual constant sign", format!("a_({x})∼({})/{x}", s.first()?)));
    Some(done(lines, NO, ""))
}
// Cancel factorials only after proving both arguments are nonnegative
// integers throughout the summation range.
fn factorials(t: &Term, x: &str, a: &Q) -> Option<Term> {
    let (u, v) = t.split('/')?;
    let p = u.fun("!")?.poly(x)?;
    let d = v.fun("!")?.poly(x)?;
    if p.len() != 2 || d.len() != 2 || p[1] != d[1] || !p[1].is_positive() || !p.iter().chain(&d).all(Q::is_integer) {
        return None;
    }
    let (larger, smaller) = if p[0] < d[0] { (&d, &p) } else { (&p, &d) };
    let gap = (&larger[0] - &smaller[0]).to_integer().to_i64()?;
    if !(1..=12).contains(&gap) || at(smaller, a).is_negative() {
        return None;
    }
    let mut product = vec![q(1)];
    for j in 1..=gap {
        product = multiply(&product, &[&smaller[0] + q(j), smaller[1].clone()])?;
    }
    let product = poly_term(&product, x);
    Some(if p[0] < d[0] { bin('/', Num(q(1)), product) } else { product })
}
fn pole(t: &Term, x: &str, a: &Q) -> Option<Q> {
    if stopped() {
        return None;
    }
    if let Some((_, v)) = t.split('/') {
        if let Some(p) = v.poly(x) {
            if at(&p, a).is_zero() {
                return Some(a.clone());
            }
            if let Some(z) = quad(&p).and_then(|roots| roots.into_iter().find(|z| z.is_integer() && z >= a)) {
                return Some(z);
            }
        }
    }
    match t {
        Bin(_, u, v) => pole(u, x, a).or_else(|| pole(v, x, a)),
        Fun(_, v) => pole(v, x, a),
        _ => None,
    }
}
pub(super) fn solve(term: Term, x: &str, a: Q, budget: &mut usize) -> Option<Proof> {
    if let Some(z) = pole(&term, x, &a) {
        let mut r = Report { domain: Domain::Real, ..Default::default() };
        r.finish(Status::Invalid, crate::solver::DOMAIN, "");
        return Some((vec![("Find the pole", format!("{x}={z}"))], r));
    }
    let mut queue = Queue::default();
    queue.push(Series { term, alternating: false }, None, vec![], 0);
    while let Some(node) = queue.next() {
        *budget = budget.checked_sub(1)?;
        // Prefer cancellation and a possible exact sum. Keep the original
        // comparison as a fallback if the common denominator grows too much.
        if !node.deferred && node.depth < DEPTH && matches!(&node.goal.term,Bin('+'|'-',u,v) if u.split('/').is_some()&&v.split('/').is_some()) {
            let mut later = node.clone();
            later.score += engine::SIZE + DEPTH * 4;
            later.deferred = true;
            queue.pending.push(later);
        } else {
            if let Some(proof) = test(&node, x, &a) {
                return Some(proof);
            }
            if node.deferred {
                continue;
            }
        }
        let g = &node.goal;
        if node.depth >= DEPTH {
            continue;
        }
        let mut push = |term: Term, alt: bool, label, formula: String, penalty| queue.push(Series { term, alternating: alt }, Some(&node), vec![(label, formula)], penalty);
        if let Some(t) = factorials(&g.term, x, &a) {
            push(t.clone(), g.alternating, "Cancel factorials by recurrence", format!("{x}≥{a}, {}={t}", g.term), 0);
        }
        if !g.alternating {
            let mut factors = vec![];
            if let Some((u, v)) = g.term.split('*') {
                factors.extend([(u, v.clone()), (v, u.clone())])
            }
            if let Some((u, v)) = g.term.split('/') {
                factors.push((u, bin('/', Num(q(1)), v.clone())));
                if let Some((m, n)) = u.split('*') {
                    for (left, right) in [(m, n), (n, m)] {
                        let t = bin('*', left.clone(), bin('/', right.clone(), v.clone()));
                        push(t.clone(), false, "Regroup the factors", format!("{}={t}", g.term), 1);
                    }
                }
            }
            for (s, rest) in factors {
                if let Some((base, index)) = s.split('^') {
                    if base.constant() == Some(q(-1)) {
                        if let Some(p) = index.poly(x).filter(|p| p.len() == 2 && p.iter().all(|c| c.is_integer()) && p[1].to_integer() % 2 != num_bigint::BigInt::from(0)) {
                            let sign = if (&p[0].to_integer() % num_bigint::BigInt::from(2)).is_zero() { "" } else { "-" };
                            push(rest, true, "Separate the alternating sign", format!("(-1)^({})={sign}(-1)^{x}", show(&p, x)), 1);
                        }
                    }
                }
            }
        }
        if let Bin(op @ ('+' | '-'), u, v) = &g.term {
            if let (Some((p, r)), Some((s, d))) = (u.split('/'), v.split('/')) {
                if nonzero(r, x, &a) && nonzero(d, x, &a) {
                    let t = bin('/', bin(*op, bin('*', p.clone(), d.clone()), bin('*', s.clone(), r.clone())), bin('*', r.clone(), d.clone()));
                    push(t.clone(), g.alternating, "Use a common denominator", format!("{}={t}", g.term), 0);
                }
            }
        }
    }
    None
}

fn comparison(t: &Term, x: &str, a: &Q, alt: bool, path: &[Line]) -> Option<Proof> {
    let mut lines = path.to_vec();
    if let Some((u, v)) = t.split('^') {
        if v == &Symbol(x.into()) && pos(u, x, a) {
            let (p, d) = rational(u, x)?;
            if p.len() <= d.len() {
                let l = if p.len() < d.len() { q(0) } else { p.last()? / d.last()? };
                if !l.is_one() {
                    lines.push(("Apply the root test to the series", format!("|a_({x})|^(1/{x})={u}→{l}")));
                    return Some(done(lines, if l < q(1) { YES } else { NO }, ""));
                }
            }
        }
    }
    let (top, den) = t.split('/')?;
    let n = Symbol(x.into());
    let (base, p) = den.split('^').map_or_else(|| Some((den, q(1))), |(b, k)| Some((b, k.constant()?)))?;
    if !a.is_positive() {
        return None;
    }
    if base == &n && p.is_positive() && !alt {
        if let Fun("sin" | "cos", arg) = top {
            let poly = arg.poly(x)?;
            if poly.len() != 2 {
                return None;
            }
            let k = &poly[1];
            // For nonzero rational k, neither k nor 2k is a multiple of 2π.
            lines.push(("Bound the trigonometric partial sums", format!("k={k}≠0, k∈ℚ, |∑ exp(i·k·{x})|≤2/|1-exp(i·k)|")));
            lines.push(("Apply Dirichlet's test", format!("1/{x}^({p})↓0")));
            if p > q(1) {
                lines.push(("Apply limit comparison with a power series of terms", format!("|a_({x})|≤1/{x}^({p})")));
                return Some(done(lines, YES, ""));
            }
            let sign = if top.fun("sin").is_some() { "-" } else { "+" };
            lines.push(("Compare with the square of the oscillating factor", format!("|{top}|≥({top})^2=(1{sign}cos(2·({arg})))/2")));
            lines.push(("Apply Dirichlet's test", format!("∑ cos(2·({arg}))/{x}^({p})∈ℝ, ∑ 1/{x}^({p})=∞")));
            return Some(done(lines, CONDITIONAL, ""));
        }
    }
    if !top.constant().is_some_and(|c| !c.is_zero()) || a < &q(2) {
        return None;
    }
    let mut order = [q(0), q(0), q(0)];
    for factor in den.parts('*') {
        let (mut arg, k) = factor.split('^').map_or_else(|| Some((factor, q(1))), |(b, v)| Some((b, v.constant()?)))?;
        if k.is_negative() {
            return None;
        }
        let mut level = 0;
        while let Some(u) = arg.fun("ln") {
            arg = u;
            level += 1
        }
        if arg != &n || level > 2 || level == 2 && a < &q(3) {
            return None;
        }
        order[level] += k;
    }
    if order[1].is_zero() && order[2].is_zero() {
        return None;
    }
    lines.push(("Check positivity and monotone decrease", format!("{x}≥{a}, |a_({x})|↓0")));
    for (i, p) in order.iter().enumerate() {
        let v = ["x", "u", "v"][i];
        if !p.is_one() {
            let q1 = order.get(i + 1).cloned().unwrap_or_default();
            let q2 = order.get(i + 2).cloned().unwrap_or_default();
            lines.push(("Apply the integral test to logarithmic powers", format!("p={p}, q={q1}, r={q2}, L=(ln({v}))^q·(ln(ln({v})))^r")));
            let epsilon = (p - q(1)).abs() / q(2);
            let comparison = if p > &q(1) { format!("1/({v}^p·L)≤1/{v}^p, p>1") } else { format!("L≤{v}^({epsilon}), 1/({v}^p·L)≥1/{v}^({}), {}<1", p + &epsilon, p + &epsilon) };
            lines.push(("Compare the leading powers", format!("{v}→∞, {comparison}")));
            if p > &q(1) {
                return Some(done(lines, YES, ""));
            }
            if alt {
                lines.push(("Use the alternating series test", format!("|a_({x})|↓0")))
            }
            return Some(done(lines, if alt { CONDITIONAL } else { NO }, ""));
        }
        let w = ["u", "v", "w"][i];
        lines.push(("Substitute the inner function", format!("{w}=ln({v}), d{w}=d{v}/{v}")));
    }
    lines.push(("Apply the integral test to logarithmic powers", "∫ 1 dw→∞".into()));
    Some(done(lines, if alt { CONDITIONAL } else { NO }, ""))
}

// Fourier expansion of x^(2m) evaluated at π. After division by π^(2m)
// the triangular system for ζ(2j)/π^(2j) has rational coefficients.
fn even_sum(t: &Term, x: &str, a: &Q, path: &[Line]) -> Option<Proof> {
    if !a.is_one() {
        return None;
    }
    let (u, v) = t.split('/')?;
    let (arg, n) = v.power()?;
    if !(2..=20).contains(&n) || n % 2 != 0 || arg != &Symbol(x.into()) {
        return None;
    }
    let mut scale = u.constant();
    let mut alternating = false;
    if let Some((base, index)) = u.split('^') {
        if base.constant()? != q(-1) {
            return None;
        }
        let poly = index.poly(x)?;
        let [h, k] = poly.as_slice() else { return None };
        if !h.is_integer() || !k.is_integer() {
            return None;
        }
        let odd = |z: &Q| !(z.to_integer() % num_bigint::BigInt::from(2)).is_zero();
        alternating = odd(k);
        scale = Some(q(if odd(h) { -1 } else { 1 }))
    }
    let mut scale = scale?;
    let mut lines = path.to_vec();
    lines.push(("Apply limit comparison with a power series of terms", format!("∑ 1/{x}^{n}<∞, {n}>1")));
    lines.push(("Use the real Fourier basis", "f(t)=t^(2m), -π≤t≤π, f(-π)=f(π)".into()));
    lines.push(("Evaluate the Fourier series at the endpoint", "Z_j=ζ(2j)/π^(2j), 1=1/(2m+1)+2∑_(j=1)^m (-1)^(j-1)·(2m)!·Z_j/(2m-2j+1)!".into()));
    let mut values = vec![];
    for m in 1..=i64::from(n / 2) {
        if stopped() {
            return None;
        }
        let mut rem = q(1) - q(1) / q(2 * m + 1);
        let mut c = q(4 * m);
        for j in 1..=m {
            if j > 1 {
                c *= q((2 * m - 2 * j + 3) * (2 * m - 2 * j + 2));
            }
            if j == m {
                break;
            }
            rem -= &c * &values[(j - 1) as usize];
            c = -c;
        }
        let z = rem / c;
        lines.push(("Solve for successive even zeta values", format!("Z_({m})={z}, ζ({})=({z})·π^{}", 2 * m, 2 * m)));
        values.push(z);
    }
    if alternating {
        lines.push(("Separate even and odd indices", format!("∑ (-1)^{x}/{x}^{n}=(2^(1-{n})-1)·ζ({n})")));
        scale *= q(2).pow(1 - n) - q(1);
    }
    let c = scale * values.last()?;
    let value = if c.is_zero() {
        "0".into()
    } else if c.numer().is_one() && !c.denom().is_one() {
        format!("π^{n}/{}", c.denom())
    } else {
        format!("({c})·π^{n}")
    };
    Some(done(lines, YES, value))
}
