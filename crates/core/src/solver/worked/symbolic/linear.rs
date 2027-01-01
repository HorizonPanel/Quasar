use super::*;
pub(super) fn affine(t: &Term, vars: &[String]) -> Option<Vec<Q>> {
    let mut row = vec![q(0); vars.len() + 1];
    if let Some(c) = t.constant() {
        row[vars.len()] = c;
        return Some(row);
    }
    match t {
        Symbol(s) => row[vars.iter().position(|v| v == s)?] = q(1),
        Fun("-", a) => return Some(affine(a, vars)?.into_iter().map(|z| -z).collect()),
        Bin(op, a, b) => {
            let p = affine(a, vars)?;
            let d = affine(b, vars)?;
            let n = vars.len();
            let left = p[..n].iter().all(Zero::is_zero);
            let right = d[..n].iter().all(Zero::is_zero);
            for i in 0..=n {
                row[i] = match op {
                    '+' => &p[i] + &d[i],
                    '-' => &p[i] - &d[i],
                    '*' if left => &p[n] * &d[i],
                    '*' if right => &d[n] * &p[i],
                    '/' if right && !d[n].is_zero() => &p[i] / &d[n],
                    _ => return None,
                }
            }
        }
        _ => return None,
    }
    Some(row)
}
fn text(p: &[Q]) -> String {
    p.iter().map(ToString::to_string).collect::<Vec<_>>().join(", ")
}
pub(super) fn solve(out: &mut Report, s: &str, params: &str) -> Option<()> {
    let (name, body) = s.split_once('(')?;
    let rows = query::split(body.strip_suffix(')')?, ',')?;
    let (_, values, mask) = query::bindings(params, 0)?;
    let det = matches!(name, "det" | "eigen");
    let mut vars = vec![];
    let mut matrix = vec![];
    if rows.is_empty() || rows.len() > 8 {
        return None;
    }
    if det {
        for row in &rows {
            let entries = query::split(row.strip_prefix('(')?.strip_suffix(')')?, ',')?;
            if entries.len() != rows.len() {
                return None;
            }
            matrix.push(entries.iter().map(|s| Term::parse(&Formula::exact(s)?, &values)?.constant()).collect::<Option<Vec<_>>>()?)
        }
    } else {
        let mut bits = 0;
        let mut terms = vec![];
        for row in &rows {
            let (l, r) = row.split_once('=')?;
            let (l, r) = (Formula::exact(l.trim())?, Formula::exact(r.trim())?);
            bits |= l.variables | r.variables;
            terms.push(bin('-', Term::parse(&l, &values)?, Term::parse(&r, &values)?));
        }
        bits &= !mask;
        if bits == 0 || bits >> 26 != 0 || bits.count_ones() > 8 {
            return None;
        }
        for i in 0..26 {
            if bits & (1 << i) != 0 {
                vars.push(crate::solver::letter(i).to_string())
            }
        }
        for t in terms {
            let mut row = affine(&t, &vars)?;
            row[vars.len()] *= q(-1);
            matrix.push(row)
        }
    }
    let n = if det { rows.len() } else { vars.len() };
    if name == "eigen" {
        if n > 4 {
            return None;
        }
        let mut b = vec![vec![q(0); n]; n];
        for (i, row) in b.iter_mut().enumerate() {
            row[i] = q(1)
        }
        let mut p = vec![q(1)];
        for k in 1..=n {
            if stopped() {
                return None;
            }
            let mut next = vec![vec![q(0); n]; n];
            for i in 0..n {
                for j in 0..n {
                    next[i][j] = (0..n).map(|h| &matrix[i][h] * &b[h][j]).sum();
                }
            }
            let c = -(0..n).map(|i| next[i][i].clone()).sum::<Q>() / q(k as i64);
            if c.numer().bits() + c.denom().bits() > 2048 {
                return None;
            }
            out.step("Compute characteristic coefficients by traces", format!("c_{k}=-tr(A·B_{})/{k}={c}", k - 1));
            for (i, row) in next.iter_mut().enumerate() {
                row[i] += &c
            }
            b = next;
            p.insert(0, c);
        }
        out.step("Solve the characteristic equation", format!("det(λI-A)={}=0", show(&p, "λ")));
        return rules::apply(out, &routes::poly_term(&p, "λ"), &Num(q(0)), "λ", Domain::Auto, ("", ""), false);
    }
    let original = matrix.clone();
    let mut pivots = vec![];
    let mut determinant = q(1);
    for col in 0..n {
        let k = pivots.len();
        let Some(j) = (k..matrix.len()).find(|i| !matrix[*i][col].is_zero()) else {
            determinant = q(0);
            continue;
        };
        if j != k {
            matrix.swap(k, j);
            determinant = -determinant;
            out.step("Swap rows to obtain a nonzero pivot", format!("R_{}↔R_{}", k + 1, j + 1));
        }
        let c = matrix[k][col].clone();
        determinant *= &c;
        for z in &mut matrix[k] {
            *z /= &c
        }
        out.step("Divide the pivot row by its nonzero pivot", format!("R_{} / ({c}) = ({})", k + 1, text(&matrix[k])));
        let pivot = matrix[k].clone();
        for (i, row) in matrix.iter_mut().enumerate() {
            if stopped() {
                return None;
            }
            if i == k || row[col].is_zero() {
                continue;
            }
            let factor = row[col].clone();
            for (v, u) in row.iter_mut().zip(&pivot) {
                *v -= &factor * u;
                if v.numer().bits() + v.denom().bits() > 4096 {
                    return None;
                }
            }
            out.step("Eliminate the pivot variable", format!("R_{}-({factor})R_{}=({})", i + 1, k + 1, text(row)));
        }
        pivots.push(col);
    }
    if det {
        out.step("Account for row swaps and pivot factors", format!("det A={determinant}"));
        out.finish(Status::Complete, "Result", determinant.to_string());
        return Some(());
    }
    if matrix.iter().any(|r| r[..n].iter().all(Zero::is_zero) && !r[n].is_zero()) {
        out.finish(Status::Empty, "No solutions", "∅");
        return Some(());
    }
    let mut answer = vec![];
    for (i, &j) in pivots.iter().enumerate() {
        let mut value = matrix[i][n].to_string();
        for (k, v) in vars.iter().enumerate() {
            if k != j && !matrix[i][k].is_zero() {
                value.push_str(&format!("-({})·{v}", matrix[i][k]))
            }
        }
        answer.push(format!("{}={value}", vars[j]));
    }
    for (k, v) in vars.iter().enumerate() {
        if !pivots.contains(&k) {
            answer.push(format!("{v}∈ℝ"))
        }
    }
    if pivots.len() == n {
        for row in original {
            let check: Q = (0..n).map(|i| &row[i] * &matrix[i][n]).sum();
            if check != row[n] {
                return None;
            }
            out.check(format!("{check}={}", row[n]));
        }
    }
    out.finish(Status::Complete, "Result", answer.join(", "));
    Some(())
}
