use super::*;
use engine::Line;
mod undetermined;
fn zeros(n: usize, m: usize) -> Matrix {
    vec![vec![q(0); m]; n]
}
fn unit(n: usize) -> Matrix {
    let mut a = zeros(n, n);
    for (i, row) in a.iter_mut().enumerate() {
        row[i] = q(1)
    }
    a
}
fn bounded(z: &Q) -> bool {
    z.numer().bits() + z.denom().bits() <= 4096
}
fn mul(a: &Matrix, b: &Matrix) -> Option<Matrix> {
    let mut out = zeros(a.len(), b.first()?.len());
    for (i, row) in a.iter().enumerate() {
        if stopped() {
            return None;
        }
        for (k, c) in row.iter().enumerate().filter(|(_, v)| !v.is_zero()) {
            for (z, v) in out[i].iter_mut().zip(&b[k]) {
                *z += c * v;
                if !bounded(z) {
                    return None;
                }
            }
        }
    }
    Some(out)
}
// Solve a full-column-rank linear system with several right hand sides.
// Keep all rows until consistency has been checked.
fn solve_linear(mut a: Matrix, mut b: Matrix) -> Option<Matrix> {
    let n = a.first()?.len();
    if a.len() < n {
        return None;
    }
    for j in 0..n {
        if stopped() {
            return None;
        }
        let pivot = (j..a.len()).find(|i| !a[*i][j].is_zero())?;
        a.swap(j, pivot);
        b.swap(j, pivot);
        let k = a[j][j].clone();
        for c in a[j].iter_mut().chain(&mut b[j]) {
            *c /= &k;
            if !bounded(c) {
                return None;
            }
        }
        let row = a[j].clone();
        let rhs = b[j].clone();
        for i in 0..a.len() {
            if i == j || a[i][j].is_zero() {
                continue;
            }
            let m = a[i][j].clone();
            for (c, v) in a[i].iter_mut().chain(&mut b[i]).zip(row.iter().chain(&rhs)) {
                *c -= &m * v;
                if !bounded(c) {
                    return None;
                }
            }
        }
    }
    if b[n..].iter().flatten().any(|v| !v.is_zero()) {
        return None;
    }
    b.truncate(n);
    Some(b)
}
fn combination(coeff: &[Q], terms: &[String]) -> String {
    let mut text = String::new();
    for (c, t) in coeff.iter().zip(terms) {
        if c.is_zero() {
            continue;
        }
        if c.is_negative() {
            text.push('-')
        } else if !text.is_empty() {
            text.push('+')
        }
        if t == "1" {
            text.push_str(&c.abs().to_string());
            continue;
        }
        if !c.abs().is_one() {
            text.push_str(&format!("{}·", c.abs()))
        }
        text.push_str(t);
    }
    if text.is_empty() {
        "0".into()
    } else {
        text
    }
}
// Lift polynomial forcing into additional state components 1,x,...,x^m.
fn lift(t: &Term, x: &str, max: &mut usize, waves: &mut Vec<Term>) -> Option<Term> {
    if let Fun("sin" | "cos" | "exp", arg) = t {
        let poly = arg.poly(x)?;
        if poly.len() != 2 {
            return None;
        }
        if let Some(i) = waves.iter().position(|u| u == t) {
            return Some(Symbol(format!("#{i}")));
        }
        let i = waves.len();
        waves.push(t.clone());
        if t.fun("sin").is_some() {
            waves.push(Fun("cos", arg.clone()))
        }
        if t.fun("cos").is_some() {
            waves.push(Fun("sin", arg.clone()))
        }
        return Some(Symbol(format!("#{i}")));
    }
    if let Bin('^', a, b) = t {
        if matches!(a.as_ref(),Symbol(s)if s=="e") {
            return lift(&Fun("exp", b.clone()), x, max, waves);
        }
    }
    if let Some(p) = t.poly(x) {
        if p.len() > 8 {
            return None;
        }
        *max = (*max).max(p.len() - 1);
        let mut sum = Num(p[0].clone());
        for (i, c) in p.into_iter().enumerate().skip(1) {
            sum = bin('+', sum, bin('*', Num(c), Symbol(format!("@{i}"))))
        }
        return Some(sum);
    }
    match t {
        Bin(k, a, b) => Some(bin(*k, lift(a, x, max, waves)?, lift(b, x, max, waves)?)),
        Fun("-", a) => Some(fun("-", lift(a, x, max, waves)?)),
        _ => Some(t.clone()),
    }
}
struct State {
    a: Matrix,
    start: Matrix,
    terms: Vec<String>,
    jets: Vec<Jet>,
}
fn state(p: &Problem, lines: &mut Vec<Line>) -> Option<State> {
    let mut jets = vec![];
    let mut high = vec![];
    for (&v, &k) in &p.order {
        high.push((v, k));
        jets.extend((0..k).map(|j| (v, j)));
    }
    let m = high.len();
    let n = jets.len();
    let mut degree = 0;
    let mut waves = vec![];
    let lifted = p.rows.iter().map(|t| lift(t, &p.x, &mut degree, &mut waves)).collect::<Option<Vec<_>>>()?;
    let mut symbols = high.iter().chain(&jets).map(|jet| p.names[jet].clone()).collect::<Vec<_>>();
    symbols.extend((0..waves.len()).map(|i| format!("#{i}")));
    let offset = n + waves.len();
    symbols.extend((1..=degree).map(|i| format!("@{i}")));
    let mut left = vec![];
    let mut right = vec![];
    for t in lifted {
        let mut row = linear::affine(&t, &symbols)?;
        let mut r = row.split_off(m);
        r[offset..].rotate_right(1);
        right.push(r.into_iter().map(|z| -z).collect());
        left.push(row);
    }
    let coeff = solve_linear(left.clone(), right.clone())?;
    if mul(&left, &coeff)? != right {
        return None;
    }
    let extra = if coeff.iter().any(|row| row[offset..].iter().any(|v| !v.is_zero())) { degree + 1 } else { 0 };
    let size = offset + extra;
    if size > 10 {
        return None;
    }
    let mut a = zeros(size, size);
    let mut names = jets.iter().copied().map(label).collect::<Vec<_>>();
    names.extend(waves.iter().map(ToString::to_string));
    names.extend((0..extra).map(|j| match j {
        0 => "1".into(),
        1 => p.x.clone(),
        _ => format!("{}^{j}", p.x),
    }));
    let mut terms = vec!["1".into()];
    let mut start = zeros(size, 1 + n - p.initial.len());
    for (i, &jet) in jets.iter().enumerate() {
        let next = (jet.0, jet.1 + 1);
        if let Some(k) = high.iter().position(|v| *v == next) {
            a[i].clone_from_slice(&coeff[k][..size])
        } else {
            a[i][i + 1] = q(1)
        }
        if let Some(v) = p.initial.get(&jet) {
            start[i][0] = v.clone()
        } else {
            let j = terms.len();
            terms.push(format!("C_{j}"));
            start[i][j] = q(1)
        }
    }
    for (i, wave) in waves.iter().enumerate() {
        let Fun(name, arg) = wave else { return None };
        let poly = arg.poly(&p.x)?;
        if !at(&poly, &p.origin).is_zero() {
            return None;
        }
        let k = poly[1].clone();
        start[n + i][0] = q(if *name == "sin" { 0 } else { 1 });
        if *name == "exp" {
            a[n + i][n + i] = k
        } else {
            let partner = if *name == "sin" { "cos" } else { "sin" };
            let j = waves.iter().position(|v| matches!(v, Fun(f, u) if *f == partner && u == arg))?;
            a[n + i][n + j] = if *name == "sin" { k } else { -k }
        }
    }
    for j in 0..extra {
        start[offset + j][0] = p.origin.pow(j as i32);
        if j > 0 {
            a[offset + j][offset + j - 1] = q(j as i64)
        }
    }
    lines.push(("Choose a state vector", format!("{}∈ℝ, Y=({})", p.x, names.join(", "))));
    for (i, row) in a.iter().enumerate() {
        let expr = combination(row, &names);
        let name = format!("Y_{}′", i + 1);
        lines.push(("Isolate the highest derivatives", format!("{name}={expr}")));
    }
    lines.push(("Apply the initial conditions", format!("Y({})=({})", p.origin, start.iter().map(|row| combination(row, &terms)).collect::<Vec<_>>().join(", "))));
    Some(State { a, start, terms, jets })
}
// Find the first exact dependence of I,A,...,A^n, testing every entry.
fn minimal(a: &Matrix) -> Option<P> {
    let n = a.len();
    let mut cols = vec![vec![]; n * n];
    let mut power = unit(n);
    for _ in 1..=n {
        for (col, z) in cols.iter_mut().zip(power.iter().flatten()) {
            col.push(z.clone())
        }
        power = mul(a, &power)?;
        let rhs = power.iter().flatten().map(|z| vec![-z]).collect();
        if let Some(solution) = solve_linear(cols.clone(), rhs) {
            let mut p = solution.into_iter().flatten().collect::<P>();
            p.push(q(1));
            return Some(p);
        }
    }
    None
}
fn factors(mut p: P) -> Option<Vec<(Q, Q, usize)>> {
    let mut roots = BTreeMap::new();
    while p.len() > 1 {
        let common = gcd(p.clone(), derivative(&p))?;
        let simple = divide(&p, &common)?.0;
        let (h, d, f) = if let Some(z) = rational_root(&simple) {
            (z.clone(), q(0), vec![-z, q(1)])
        } else if let [c, b, a] = simple.as_slice() {
            let h = -b / (q(2) * a);
            let d = &h * &h - c / a;
            (h, d, simple)
        } else if let [c, b] = simple.as_slice() {
            (-c / b, q(0), simple)
        } else {
            return None;
        };
        *roots.entry((h, d)).or_insert(0) += 1;
        let (next, r) = divide(&p, &f)?;
        if !r.iter().all(Zero::is_zero) {
            return None;
        }
        p = next;
    }
    Some(roots.into_iter().map(|((h, d), k)| (h, d, k)).collect())
}

fn times(a: &str, b: &str) -> String {
    if a == "1" {
        b.into()
    } else if b == "1" {
        a.into()
    } else {
        format!("{a}·{b}")
    }
}
// Real basis b with b'=D b. For conjugate roots the second component
// is sin(ωt)/ω so that all entries of D remain rational.
fn basis(poly: P, x: &str, lines: &mut Vec<Line>) -> Option<(Vec<String>, Matrix, Matrix)> {
    basis_from_factors(factors(poly)?, x, lines)
}
fn basis_from_factors(roots: Vec<(Q, Q, usize)>, x: &str, lines: &mut Vec<Line>) -> Option<(Vec<String>, Matrix, Matrix)> {
    let n = roots.iter().map(|(_, delta, m)| if delta.is_zero() { *m } else { 2 * m }).sum();
    let mut d = zeros(n, n);
    let mut initial = zeros(n, 1);
    let mut names = vec![];
    for (h, delta, mult) in roots {
        let exp = if h.is_zero() {
            "1".into()
        } else if h.is_one() {
            format!("exp({x})")
        } else {
            format!("exp(({h})·{x})")
        };
        let width = if delta.is_zero() { 1 } else { 2 };
        let w = sqrt_exact(&delta.abs()).map_or_else(|| format!("√({})", delta.abs()), |v| v.to_string());
        let arg = if w == "1" { x.to_string() } else { format!("{w}·{x}") };
        let (c, s) = if delta.is_negative() { ("cos", "sin") } else { ("cosh", "sinh") };
        let base = names.len();
        for j in 0..mult {
            let i = names.len();
            let scale = match j {
                0 => "1".into(),
                1 => x.to_string(),
                _ => format!("{x}^{j}"),
            };
            let prefix = times(&scale, &exp);
            if width == 1 {
                names.push(prefix)
            } else {
                names.push(times(&prefix, &format!("{c}({arg})")));
                let sine = times(&prefix, &format!("{s}({arg})"));
                names.push(if w == "1" { sine } else { format!("{sine}/({w})") });
                d[i][i + 1] = delta.clone();
                d[i + 1][i] = q(1);
            }
            if j == 0 {
                initial[i][0] = q(1)
            }
            for k in i..i + width {
                d[k][k] = h.clone();
                if j > 0 {
                    d[k][k - width] = q(j as i64)
                }
            }
        }
        let root = if delta.is_zero() { format!("r={h}") } else { format!("(r-({h}))²={delta}") };
        lines.push(("Construct solutions for each characteristic factor", format!("{root}, m={mult}, {}", names[base..].join(", "))));
    }
    Some((names, d, initial))
}
pub(super) fn solve(p: &Problem, lines: &mut Vec<Line>) -> Option<Solution> {
    // Retain the compact state-vector derivation on elementary first-order problems.
    let scalar = p.order.len() == 1 && p.method != "matrix" && p.boundary.is_empty();
    let first = scalar && p.order.values().next() == Some(&1);
    let compact = if first { state(p, lines) } else { None };
    if scalar && compact.is_none() {
        lines.clear();
        if let Some(solution) = undetermined::solve(p, lines) {
            return Some(solution);
        }
        lines.clear();
    }
    let mut system = (if first { compact } else { state(p, lines) }).or_else(|| {
        if !p.boundary.is_empty() {
            return None;
        }
        lines.clear();
        polynomial_state(p, lines)
    })?;
    if !p.boundary.is_empty() {
        boundary(p, &mut system, lines)?
    }
    render(p, system, lines, false)
}
fn render(p: &Problem, system: State, lines: &mut Vec<Line>, ratio: bool) -> Option<Solution> {
    let State { a, start, terms, jets } = system;
    lines.push((
        "Construct the coefficient matrix",
        format!("Y′=A·Y, A=({})", a.iter().map(|row| format!("({})", row.iter().map(ToString::to_string).collect::<Vec<_>>().join(", "))).collect::<Vec<_>>().join(", ")),
    ));
    let poly = minimal(&a)?;
    let degree = poly.len() - 1;
    let x = if p.origin.is_zero() { p.x.clone() } else { format!("({}-({}))", p.x, p.origin) };
    lines.push(("Find the minimal polynomial of the system", format!("P(r)={}, P(A)=0, P(d/d{})Y=0", show(&poly, "r"), p.x)));
    let Some((names, d, b0)) = basis(poly, &x, lines) else {
        if stopped() || ratio {
            return None;
        }

        lines.push(("Use the matrix exponential", format!("E=exp({x}·A), E′=A·E, E({})=I", p.origin)));
        lines.push(("Verify the differential system by substitution", format!("Y′=A·E·Y({})=A·Y", p.origin)));
        return Some(Solution { answer: format!("Y({})=exp({x}·A)·Y({})", p.x, p.origin), track: None });
    };
    let mut w = vec![];
    let mut b = b0.clone();
    let mut y = start.clone();
    let mut rhs = vec![];
    for _ in 0..degree {
        w.push(b.iter().flatten().cloned().collect());
        rhs.push(y.iter().flatten().cloned().collect());
        b = mul(&d, &b)?;
        y = mul(&a, &y)?;
    }
    let coeff = solve_linear(w.clone(), rhs.clone())?;
    if mul(&w, &coeff)? != rhs {
        return None;
    }
    lines.push(("Match the derivatives at the initial point", format!("d^jY/d{}^j ({})=A^j·Y({}), 0≤j<{degree}", p.x, p.origin, p.origin)));
    let mut values = vec![vec![]; a.len()];
    for (k, term) in terms.iter().enumerate() {
        let mut f = zeros(a.len(), degree);
        for (i, row) in f.iter_mut().enumerate() {
            for (j, v) in row.iter_mut().enumerate() {
                *v = coeff[j][i * terms.len() + k].clone()
            }
        }
        if mul(&a, &f)? != mul(&f, &d)? {
            return None;
        }
        let at0 = mul(&f, &b0)?;
        for (i, row) in at0.iter().enumerate() {
            if row[0] != start[i][k] {
                return None;
            }
            let v = combination(&f[i], &names);
            if v != "0" {
                values[i].push(if term == "1" {
                    v
                } else if v == "1" {
                    term.clone()
                } else {
                    format!("{term}·({v})")
                })
            }
        }
    }
    let value = |i: usize| if values[i].is_empty() { "0".into() } else { values[i].join("+") };
    if ratio {
        lines.push(("Work on intervals satisfying these conditions", format!("V={}≠0", value(jets.len()))));
        lines.push(("Check the quotient rule", "Z=U/V, Z′=(U′·V-U·V′)/V^2".into()));
    }
    let mut answers = vec![];
    let mut formulas = vec![];
    for (i, &jet) in jets.iter().enumerate() {
        let expr = if ratio { format!("({})/({})", value(i), value(jets.len())) } else { value(i) };
        formulas.push(expr.clone());
        if jet.1 != 0 {
            continue;
        }
        let solution = format!("{}({})={expr}", jet.0, p.x);
        lines.push(("Recover the unknown functions", solution.clone()));
        answers.push(solution)
    }
    lines.push(("Verify the differential system by substitution", "b′=D·b, Y=F·b, F·D=A·F ⇒ Y′-A·Y=0".into()));
    lines.push(("Check the initial data", format!("F·b(0)=Y({})", p.origin)));
    Some(Solution { answer: answers.join(", "), track: Some(OdeTrack::Exact(formulas, ratio.then(|| value(jets.len())))) })
}

// For polynomial autonomous systems a finite list of monomials sometimes
// closes under differentiation. The lift is exact only if every derivative
// lies in its span. Reject a growing basis instead of truncating the ODE.
fn polynomial_state(p: &Problem, lines: &mut Vec<Line>) -> Option<State> {
    let n = p.order.len();
    if n < 2 || p.order.values().any(|k| *k != 1) {
        return None;
    }
    let jets = p.order.keys().map(|&v| (v, 0)).collect::<Vec<_>>();
    let vars = jets.iter().map(|j| p.names[j].clone()).collect::<Vec<_>>();
    let mut fields = vec![None; n];
    for row in &p.rows {
        let Bin('-', left, right) = row else { return None };
        let Symbol(name) = left.as_ref() else { return None };
        let i = jets.iter().position(|&(v, _)| &p.names[&(v, 1)] == name)?;
        let mut guards = vec![];
        conditions(right, false, &mut guards)?;
        if !guards.is_empty() || fields[i].replace(normal::monomials(right, &vars)?).is_some() {
            return None;
        }
    }
    let mut basis = (0..n).map(|i| vec![i]).collect::<Vec<_>>();
    let mut rows = vec![];
    while rows.len() < basis.len() {
        if stopped() {
            return None;
        }
        let factors = &basis[rows.len()];
        let mut derivative = BTreeMap::<Vec<usize>, Q>::new();
        for (j, &index) in factors.iter().enumerate() {
            let mut rest = factors.clone();
            rest.remove(j);
            for (key, c) in fields[index].as_ref()? {
                let mut next = rest.clone();
                next.extend_from_slice(key);
                next.sort();
                *derivative.entry(next).or_default() += c;
            }
        }
        let mut row = vec![q(0); 10];
        for (key, c) in derivative {
            if c.is_zero() {
                continue;
            }
            if key.len() > 6 || !bounded(&c) {
                return None;
            }
            let col = if let Some(i) = basis.iter().position(|v| v == &key) {
                i
            } else {
                if basis.len() >= 10 {
                    return None;
                }
                basis.push(key);
                basis.len() - 1
            };
            row[col] = c;
        }
        rows.push(row);
    }
    let names = basis.iter().map(|key| if key.is_empty() { "1".into() } else { key.iter().map(|&i| vars[i].clone()).collect::<Vec<_>>().join("·") }).collect::<Vec<_>>();
    // Every lifted monomial initially equals the same product of the
    // original free constants. Do not introduce independent lifted data.
    let mut terms = vec!["1".to_string()];
    let mut start = zeros(basis.len(), basis.len() + 1);
    lines.push(("Close the system under differentiation", format!("Y=({})", names.join(", "))));
    for (i, row) in rows.iter_mut().enumerate() {
        row.truncate(basis.len());
        let value = basis[i].iter().filter_map(|&k| p.initial.get(&jets[k]).cloned()).product::<Q>();
        if !bounded(&value) {
            return None;
        }
        let factors = basis[i].iter().filter(|&&k| !p.initial.contains_key(&jets[k])).map(|&k| format!("C_{}", k + 1)).collect::<Vec<_>>();
        let term = if factors.is_empty() { "1".into() } else { factors.join("·") };
        let j = terms.iter().position(|v| v == &term).unwrap_or_else(|| {
            terms.push(term);
            terms.len() - 1
        });
        start[i][j] = value;
        lines.push(("Use the product rule", format!("({})′={}", names[i], combination(row, &names))));
    }
    for row in &mut start {
        row.truncate(terms.len())
    }
    lines.push(("Apply the initial conditions", format!("Y({})=({})", p.origin, start.iter().map(|v| combination(v, &terms)).collect::<Vec<_>>().join(", "))));
    Some(State { a: rows, start, terms, jets })
}

// Apply a terminating exponential series to the whole affine family.
// Termination is certified on every column, including the forcing.
fn boundary(p: &Problem, s: &mut State, lines: &mut Vec<Line>) -> Option<()> {
    let end = p.end.as_ref()?;
    let dt = end - &p.origin;
    let mut at = s.start.clone();
    let mut term = at.clone();
    for j in 1..=s.a.len() + 1 {
        term = mul(&s.a, &term)?;
        if term.iter().flatten().all(Zero::is_zero) {
            lines.push(("Propagate the free initial values", format!("A^{j}·Y({})=0, Δ={dt}, Y({end})=exp(Δ·A)·Y({})", p.origin, p.origin)));
            break;
        }
        if j > s.a.len() {
            return None;
        }
        for (c, v) in term.iter_mut().flatten().zip(at.iter_mut().flatten()) {
            *c *= &dt / q(j as i64);
            *v += &*c;
            if !bounded(v) {
                return None;
            }
        }
    }
    let (mut left, mut right) = (vec![], vec![]);
    for (jet, b) in &p.boundary {
        let row = &at[s.jets.iter().position(|k| k == jet)?];
        lines.push(("Impose the boundary values", format!("{}({end})={}={b}", label(*jet), combination(row, &s.terms))));
        left.push(row[1..].to_vec());
        right.push(vec![b - &row[0]]);
    }
    let mut c = solve_linear(left.clone(), right.clone())?;
    if mul(&left, &c)? != right {
        return None;
    }
    lines.push(("Verify the boundary residual", format!("{}, R=0", c.iter().enumerate().map(|(i, z)| format!("C_{}={}", i + 1, z[0])).collect::<Vec<_>>().join(", "))));
    c.insert(0, vec![q(1)]);
    s.start = mul(&s.start, &c)?;
    s.terms.truncate(1);
    Some(())
}

// A common linear form in all quadratic terms gives a projective
// linear system. The normalized denominator starts at one.
pub(super) fn projective(p: &Problem, lines: &mut Vec<Line>) -> Option<Solution> {
    if !p.boundary.is_empty() || p.order.values().any(|k| *k != 1) {
        return None;
    }
    let jets = p.order.keys().map(|&v| (v, 0)).collect::<Vec<_>>();
    let n = jets.len();
    let vars = jets.iter().map(|j| p.names[j].clone()).collect::<Vec<_>>();
    let mut a = zeros(n + 1, n + 1);
    let mut used = vec![false; n];
    let mut common = None;
    for eq in &p.rows {
        let Bin('-', left, right) = eq else { return None };
        let Symbol(name) = left.as_ref() else { return None };
        let i = jets.iter().position(|&(v, _)| &p.names[&(v, 1)] == name)?;
        if used[i] {
            return None;
        }
        used[i] = true;
        let mut guards = vec![];
        conditions(right, false, &mut guards)?;
        if !guards.is_empty() {
            return None;
        }
        let mut linear = vec![q(0); n];
        for (key, c) in normal::monomials(right, &vars)? {
            match key.as_slice() {
                [] => a[i][n] = c,
                [j] => a[i][*j] = c,
                [j, k] if *j == i || *k == i => linear[if *j == i { *k } else { *j }] = c,
                _ => return None,
            }
        }
        if linear.iter().all(Zero::is_zero) || common.replace(linear.clone()).is_some_and(|v| v != linear) {
            return None;
        }
    }
    let form = common?;
    for (v, c) in a[n].iter_mut().zip(&form) {
        *v = -c
    }
    let mut start = zeros(n + 1, n + 1 - p.initial.len());
    start[n][0] = q(1);
    let mut terms = vec!["1".into()];
    for (i, key) in jets.iter().enumerate() {
        if let Some(v) = p.initial.get(key) {
            start[i][0] = v.clone()
        } else {
            let j = terms.len();
            terms.push(format!("C_{j}"));
            start[i][j] = q(1)
        }
    }
    lines.push(("Identify the common quadratic factor", format!("Z=({}), L(Z)={}, Z′=B·Z+b+Z·L(Z)", vars.join(", "), combination(&form, &vars))));
    lines.push(("Linearize by homogeneous coordinates", format!("Y=(U,V), Z=U/V, U′=B·U+b·V, V′=-L(U), V({})=1", p.origin)));
    lines.push(("Apply the initial conditions", format!("Y({})=({})", p.origin, start.iter().map(|row| combination(row, &terms)).collect::<Vec<_>>().join(", "))));
    render(p, State { a, start, terms, jets }, lines, true)
}
