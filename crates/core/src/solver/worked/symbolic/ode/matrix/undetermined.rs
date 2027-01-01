//! Exact undetermined coefficients for scalar constant-coefficient ODEs.
//! Keep real cos/sin pairs together, including the initially absent partner.
use super::*;

struct Piece {
    a: Q,
    b: Q,
    sine: bool,
    poly: P,
}
impl Piece {
    fn product(&self, rhs: &Self) -> Option<Self> {
        if !self.b.is_zero() && !rhs.b.is_zero() {
            return None;
        }
        let a = &self.a + &rhs.a;
        let b = &self.b + &rhs.b;
        if !bounded(&a) || !bounded(&b) {
            return None;
        }
        Some(Self { a, b, sine: self.sine || rhs.sine, poly: multiply(&self.poly, &rhs.poly)? })
    }
}
fn pieces(t: &Term, x: &str) -> Option<Vec<Piece>> {
    if stopped() {
        return None;
    }
    if let Some(poly) = t.poly(x) {
        return Some(vec![Piece { a: q(0), b: q(0), sine: false, poly }]);
    }
    let (kind, arg) = match t {
        Fun(f @ ("exp" | "cos" | "sin"), u) => (*f, u),
        Bin('^', a, b) if matches!(&**a,Symbol(s) if s=="e") => ("exp", b),
        Fun("-", u) => return pieces(&bin('*', Num(q(-1)), *u.clone()), x),
        Bin(op @ ('+' | '-' | '*' | '/'), u, v) => {
            let mut l = pieces(u, x)?;
            let mut r = pieces(v, x)?;
            if l.len() + r.len() > 64 {
                return None;
            }
            match op {
                '+' | '-' => {
                    if *op == '-' {
                        for p in &mut r {
                            p.poly = multiply(&p.poly, &[q(-1)])?
                        }
                    }
                    l.extend(r);
                    return Some(l);
                }
                '/' => {
                    let z = v.constant()?;
                    if z.is_zero() {
                        return None;
                    }
                    for p in &mut l {
                        p.poly = multiply(&p.poly, &[q(1) / &z])?
                    }
                    return Some(l);
                }
                _ => {
                    if l.len() * r.len() > 64 {
                        return None;
                    }
                    return l.iter().flat_map(|u| r.iter().map(move |v| u.product(v))).collect();
                }
            }
        }
        _ => return None,
    };
    let k = arg.poly(x)?;
    if k.len() > 2 || !k[0].is_zero() {
        return None;
    }
    let rate = k.get(1).cloned().unwrap_or_else(|| q(0));
    let sine = kind == "sin";
    let c = if !sine {
        q(1)
    } else if rate.is_zero() {
        q(0)
    } else {
        rate.signum()
    };
    let (a, b) = if kind == "exp" { (rate, q(0)) } else { (q(0), rate.abs()) };
    Some(vec![Piece { a, b, sine, poly: vec![c] }])
}

// Collect jet coefficients separately. A product involving a jet must
// have a rational multiplier, even if it syntactically resembles forcing.
fn split(t: &Term, x: &str, jets: &[String], factor: Q, op: &mut P, out: &mut Vec<Piece>) -> Option<()> {
    if stopped() || !bounded(&factor) {
        return None;
    }
    match t {
        Bin(k @ ('+' | '-'), l, r) => {
            split(l, x, jets, factor.clone(), op, out)?;
            return split(r, x, jets, if *k == '+' { factor } else { -factor }, op, out);
        }
        Fun("-", u) => return split(u, x, jets, -factor, op, out),
        Bin('*', l, r) if l.constant().is_some() => return split(r, x, jets, factor * l.constant()?, op, out),
        Bin('*', l, r) if r.constant().is_some() => return split(l, x, jets, factor * r.constant()?, op, out),
        Bin('/', l, r) if r.constant().is_some() => {
            let c = r.constant()?;
            if c.is_zero() {
                return None;
            }
            return split(l, x, jets, factor / c, op, out);
        }
        Symbol(s) if jets.contains(s) => {
            let i = jets.iter().position(|v| v == s)?;
            op[i] += factor;
            return bounded(&op[i]).then_some(());
        }
        _ => {}
    }
    for mut piece in pieces(t, x)? {
        if out.len() >= 64 {
            return None;
        }
        piece.poly = multiply(&piece.poly, &[-&factor])?;
        out.push(piece);
    }
    Some(())
}
fn multiplicity(op: &P, a: &Q, b: &Q) -> Option<(usize, P, P)> {
    let divisor = if b.is_zero() { vec![-a, q(1)] } else { vec![a * a + b * b, q(-2) * a, q(1)] };
    let mut p = op.clone();
    let mut s = 0;
    while p.len() >= divisor.len() {
        let (next, r) = divide(&p, &divisor)?;
        if r.iter().any(|z| !z.is_zero()) {
            break;
        }
        s += 1;
        p = next
    }
    Some((s, divisor, p))
}
// Rows of D represent derivatives of basis functions. L(D) thus acts
// from the right on rows of coefficients.
fn operator(op: &P, d: &Matrix) -> Option<Matrix> {
    let mut result = zeros(d.len(), d.len());
    for c in op.iter().rev() {
        result = mul(&result, d)?;
        for (i, row) in result.iter_mut().enumerate() {
            row[i] += c;
            if !bounded(&row[i]) {
                return None;
            }
        }
    }
    Some(result)
}
fn sum(items: impl IntoIterator<Item = String>) -> String {
    let mut out = String::new();
    for v in items {
        if v == "0" {
            continue;
        }
        if !out.is_empty() && !v.starts_with('-') {
            out.push('+')
        }
        out.push_str(&v);
    }
    if out.is_empty() {
        "0".into()
    } else {
        out
    }
}
fn wave(a: &Q, b: &Q, x: &str, sine: bool) -> String {
    let arg = |k: &Q| combination(std::slice::from_ref(k), &[x.into()]);
    let e = if a.is_zero() { "1".into() } else { format!("exp({})", arg(a)) };
    if b.is_zero() {
        e
    } else {
        times(&e, &format!("{}({})", if sine { "sin" } else { "cos" }, arg(b)))
    }
}
struct Particular {
    formulas: Vec<Vec<String>>,
    // Initial values in an exact basis of constants at the origin.
    values: BTreeMap<String, P>,
}

impl Particular {
    fn append(&mut self, p: &Problem, op: &P, a: Q, b: Q, polys: [P; 2], lines: &mut Vec<Line>) -> Option<()> {
        let width = if b.is_zero() { 1 } else { 2 };
        let m = polys[0].len().max(polys[1].len()) - 1;
        let (s, divisor, quotient) = multiplicity(op, &a, &b)?;
        let size = (s + m + 1) * width;
        let offset = s * width;
        if size > 32 || stopped() {
            return None;
        }
        let mut d = zeros(size, size);
        let mut rhs = zeros(size, 1);
        let mut powers = vec![];
        let mut names = vec![];
        for j in 0..=s + m {
            let power = match j {
                0 => "1".into(),
                1 => p.x.clone(),
                _ => format!("{}^{j}", p.x),
            };
            for k in 0..width {
                let i = j * width + k;
                names.push(times(&power, &wave(&a, &b, &p.x, k == 1)));
                d[i][i] = a.clone();
                if width == 2 {
                    d[i][i ^ 1] = if k == 0 { -&b } else { b.clone() }
                }
                if j > 0 {
                    d[i][i - width] = q(j as i64)
                }
                if let Some(c) = polys[k].get(j) {
                    rhs[i][0] = c.clone()
                }
            }
            powers.push(power);
        }
        let l = operator(op, &d)?;
        let system = (0..size).map(|i| l[offset..].iter().map(|row| row[i].clone()).collect()).collect::<Matrix>();
        let coeff = solve_linear(system.clone(), rhs.clone())?;
        let mut row = vec![q(0); offset];
        row.extend(coeff.iter().flatten().cloned());
        let target = rhs.into_iter().flatten().collect::<P>();
        // Repeated differentiation of the recovered polynomial, independent
        // of the matrix Horner construction used for the linear system.
        let mut check = vec![q(0); size];
        let mut formulas = vec![];
        for (j, c) in op.iter().enumerate() {
            if stopped() {
                return None;
            }
            for (z, v) in check.iter_mut().zip(&row) {
                *z += c * v;
                if !bounded(z) {
                    return None;
                }
            }
            if j + 1 == op.len() {
                break;
            }
            let mut terms = vec![];
            for k in 0..width {
                let poly = row.iter().skip(k).step_by(width).cloned().collect::<P>();
                if poly.iter().all(Zero::is_zero) {
                    continue;
                }
                let value = at(&poly, &p.origin);
                if !bounded(&value) {
                    return None;
                }
                if !value.is_zero() && (!p.origin.is_zero() || k == 0) {
                    let key = if p.origin.is_zero() { "1".into() } else { wave(&a, &b, &format!("({})", p.origin), k == 1) };
                    self.values.entry(key).or_insert_with(|| vec![q(0); op.len() - 1])[j] += value;
                }
                let w = wave(&a, &b, &p.x, k == 1);
                if w == "1" || poly.iter().filter(|v| !v.is_zero()).count() == 1 {
                    terms.push(combination(&poly, &powers.iter().map(|u| times(u, &w)).collect::<Vec<_>>()));
                } else {
                    terms.push(format!("{w}·({})", combination(&poly, &powers)))
                }
            }
            let formula = sum(terms);
            self.formulas[j].push(formula.clone());
            formulas.push(formula);
            row = mul(&vec![row], &d)?.pop()?;
        }
        if check != target {
            return None;
        }
        let unknowns = (1..=size - offset).map(|i| format!("A_{i}")).collect::<Vec<_>>();
        let trial = unknowns.iter().zip(&names[offset..]).map(|(z, v)| times(z, v)).collect::<Vec<_>>().join("+");
        let factor = show(&divisor, "r");
        let proof = if s == 0 {
            let rem = divide(op, &divisor)?.1;
            format!("R(r)={}≠0", show(&rem, "r"))
        } else {
            format!("L(r)=({factor})^{s}·({})", show(&quotient, "r"))
        };
        lines.push(("Determine resonance multiplicity", format!("α={a}, β={b}, F(r)={factor}, {proof}, s={s}")));
        lines.push(("Shift the trial polynomial by the resonance order", format!("m={m}, {}^{s}·P_m({})", p.x, p.x)));
        lines.push(("Choose a trial solution", format!("y_p={trial}")));
        for (r, c) in system.iter().zip(&target) {
            if r.iter().any(|z| !z.is_zero()) {
                lines.push(("Match coefficients", format!("{}={c}", combination(r, &unknowns))))
            }
        }
        lines.push(("Solve for the undetermined coefficients", unknowns.iter().zip(coeff.iter().flatten()).map(|(z, v)| format!("{z}={v}")).collect::<Vec<_>>().join(", ")));
        lines.push(("Verify the particular solution", format!("y_p={}, L(D)y_p-({})=0", formulas[0], combination(&target, &names))));
        Some(())
    }
}
pub(super) fn solve(p: &Problem, lines: &mut Vec<Line>) -> Option<Solution> {
    if p.order.len() != 1 || !p.boundary.is_empty() || p.rows.len() != 1 {
        return None;
    }
    let (&y, &n) = p.order.iter().next()?;
    let jets = (0..=n).map(|j| p.names[&(y, j)].clone()).collect::<Vec<_>>();
    let mut op = vec![q(0); n + 1];
    let mut parts = vec![];
    split(&p.rows[0], &p.x, &jets, q(1), &mut op, &mut parts)?;
    if op[n].is_zero() {
        return None;
    }
    let mut groups = BTreeMap::new();
    for piece in parts {
        let pair = groups.entry((piece.a, piece.b)).or_insert_with(|| [vec![q(0)], vec![q(0)]]);
        let i = usize::from(piece.sine);
        pair[i] = combine(pair[i].clone(), piece.poly, '+')?;
    }
    groups.retain(|_, pair| pair.iter().flatten().any(|z| !z.is_zero()));
    if groups.is_empty() || groups.len() > 8 {
        return None;
    }
    lines.push(("Form the characteristic polynomial", format!("D=d/d{}, L(r)={}", p.x, show(&op, "r"))));
    let x = if p.origin.is_zero() { p.x.clone() } else { format!("({}-({}))", p.x, p.origin) };
    // A resonant frequency supplies a candidate rational quadratic
    // even when the square-free part has several conjugate pairs.
    let roots = factors(op.clone()).or_else(|| {
        let mut rest = op.clone();
        let mut known = vec![];
        for (a, b) in groups.keys() {
            if stopped() {
                return None;
            }
            let (s, _, quotient) = multiplicity(&rest, a, b)?;
            if s != 0 {
                known.push((a.clone(), -(b * b), s));
                rest = quotient;
            }
        }
        if known.is_empty() {
            return None;
        }
        known.extend(factors(rest)?);
        Some(known)
    })?;
    let (basis, d, mut b0) = basis_from_factors(roots, &x, lines)?;
    if basis.len() != n || operator(&op, &d)?.iter().flatten().any(|v| !v.is_zero()) {
        return None;
    }
    let mut w = vec![];
    for _ in 0..n {
        w.push(b0.iter().flatten().cloned().collect());
        b0 = mul(&d, &b0)?;
    }
    let inverse = solve_linear(w.clone(), unit(n))?;
    if mul(&w, &inverse)? != unit(n) {
        return None;
    }
    lines.push(("Verify a fundamental system", format!("L(D)b=0, rank W({})={n}", p.origin)));
    let mut part = Particular { formulas: vec![vec![]; n], values: BTreeMap::new() };
    for ((a, b), pair) in groups {
        part.append(p, &op, a, b, pair, lines)?
    }
    let weights = if p.initial.is_empty() {
        (1..=n).map(|i| format!("C_{i}")).collect::<Vec<_>>()
    } else {
        // Determine the homogeneous correction by its jet at the
        // initial point. Unknown initial derivatives remain independent.
        let mut values = BTreeMap::new();
        let mut free = 0;
        for j in 0..n {
            if let Some(v) = p.initial.get(&(y, j)) {
                values.entry("1".to_owned()).or_insert_with(|| vec![q(0); n])[j] = v.clone();
            } else {
                free += 1;
                let mut column = vec![q(0); n];
                column[j] = q(1);
                values.insert(format!("C_{free}"), column);
            }
        }
        for (k, v) in part.values {
            for (z, c) in values.entry(k).or_insert_with(|| vec![q(0); n]).iter_mut().zip(v) {
                *z -= c
            }
        }
        let keys = values.keys().cloned().collect::<Vec<_>>();
        let rhs = (0..n).map(|j| values.values().map(|v| v[j].clone()).collect()).collect::<Matrix>();
        let c = mul(&inverse, &rhs)?;
        if mul(&w, &c)? != rhs {
            return None;
        }
        let coeff = c.iter().map(|r| combination(r, &keys)).collect::<Vec<_>>();
        lines.push(("Apply the initial conditions", format!("W({})·C=Y({})-Y_p({}), C=({})", p.origin, p.origin, p.origin, coeff.join(", "))));
        coeff
    };
    let mut formulas = vec![];
    let mut power = unit(n);
    for j in 0..n {
        let homogeneous = weights.iter().zip(&power).filter_map(|(c, row)| {
            let v = combination(row, &basis);
            if c == "0" || v == "0" {
                return None;
            }
            if v == "1" {
                return Some(c.clone());
            }
            if c == "1" {
                return Some(v);
            }
            let grouped = |s: &str| if s.contains('+') || s.contains('-') { format!("({s})") } else { s.to_owned() };
            Some(times(&grouped(c), &grouped(&v)))
        });
        let value = sum(homogeneous.chain(part.formulas[j].iter().cloned()));
        if value.len() > 4096 {
            return None;
        }
        formulas.push(value);
        power = mul(&power, &d)?;
    }
    let answer = format!("{y}({})={}", p.x, formulas[0]);
    lines.push(("Recover the unknown functions", answer.clone()));
    Some(Solution { answer, track: Some(OdeTrack::Exact(formulas, None)) })
}
