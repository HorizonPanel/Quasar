//! Real power series (a*x+b)^n / n^p. Keep the two endpoint tests
//! separate: a negative slope reverses the alternating endpoint.
use super::*;
use crate::solver::letter;

pub(super) struct PowerSeries {
    variable: String,
    index: String,
    slope: Q,
    offset: Q,
    p: Q,
    start: u32,
}

impl PowerSeries {
    pub(super) fn read(src: &str, params: &str, index_name: &str, lower: &str) -> Option<Self> {
        let start = lower.trim().parse::<u32>().ok()?;
        let index_id = index(index_name).ok()?;
        let (_, values, mask) = query::bindings(params, 1 << index_id)?;
        let formula = Formula::exact(src)?;
        let free = formula.variables & !mask;
        if free.count_ones() != 1 || free.trailing_zeros() >= 26 || free == 1 << 8 || stopped() {
            return None;
        }
        let variable = letter(free.trailing_zeros() as usize).to_string();
        let index = letter(index_id).to_string();
        let term = Term::parse(&formula, &values)?;
        if engine::size(&term) > engine::SIZE {
            return None;
        }
        let n = Symbol(index.clone());
        let (power, p) = match term.split('/') {
            None => (&term, q(0)),
            Some(_) if start == 0 => return None,
            Some((top, bottom)) if bottom == &n => (top, q(1)),
            Some((top, bottom)) => {
                let (base, exponent) = bottom.split('^')?;
                if base != &n {
                    return None;
                }
                (top, exponent.constant()?)
            }
        };
        let (base, exponent) = power.split('^')?;
        if exponent != &n {
            return None;
        }
        let [offset, slope]: [Q; 2] = base.poly(&variable)?.try_into().ok()?;
        if slope.is_zero() || stopped() {
            return None;
        }
        Some(Self { variable, index, slope, offset, p, start })
    }

    pub(super) fn explain(&self, out: &mut Report) {
        let Self { variable: x, index: n, slope, offset, p, start } = self;
        let center = -offset / slope;
        let radius = slope.abs().recip();
        let left = &center - &radius;
        let right = &center + &radius;
        let ratio = if slope.is_integer() { format!("({})", show(&[offset.clone(), slope.clone()], x)) } else { format!("(({slope})*{x}+({offset}))") };
        out.step("Apply the root test to the series", format!("lim_({n}→∞) |a_{n}|^(1/{n})=|{ratio}|"));
        out.step("Center and radius of convergence", format!("c={center}, R={radius}"));
        out.step("Absolutely convergent", format!("{left}<{x}<{right}"));
        out.step("Divergent", format!("|{ratio}|>1"));
        let endpoint = |out: &mut Report, point: &Q, alternating: bool| {
            let (sign, test) = if alternating { (-1, format!("(-1)^{n}")) } else { (1, "1".into()) };
            out.step("Substitute the endpoint", format!("{x}={point}, {ratio}={sign}"));
            if p.is_one() {
                if alternating {
                    out.step("Conditionally convergent by the alternating series test", format!("a_{n}={test}/{n}, 1/{n}→0"));
                } else {
                    out.step("The harmonic series diverges", format!("a_{n}=1/{n}"));
                }
                return alternating;
            }
            if p.is_zero() {
                out.step("Terms do not tend to zero", format!("a_{n}={test}, |a_{n}|=1"));
                return false;
            }
            let (label, condition) = if p > &q(1) {
                ("Absolutely convergent by the p-series test", format!("{p}>1"))
            } else if alternating && p.is_positive() {
                ("Conditionally convergent by the alternating series test", format!("0<{p}≤1"))
            } else if p.is_positive() {
                ("Divergent by the p-series test", format!("{p}≤1"))
            } else {
                ("Terms do not tend to zero", format!("{p}≤0"))
            };
            out.step(label, format!("a_{n}={test}/{n}^({p}), {condition}"));
            p > &q(1) || alternating && p.is_positive()
        };
        let l = if endpoint(out, &left, slope.is_positive()) { '[' } else { '(' };
        let r = if endpoint(out, &right, slope.is_negative()) { ']' } else { ')' };
        if p > &q(1) {
            out.step("Uniform convergence by the Weierstrass test", format!("|a_{n}|≤1/{n}^({p}), {p}>1"));
        } else {
            out.step("Uniform convergence on smaller closed intervals", format!("|{ratio}|≤ρ<1, |a_{n}|≤ρ^{n}/{n}^({p}), {n}≥1"));
        }
        if p.is_one() && *start == 1 {
            out.step("Integrate the geometric series on compact subintervals", format!("|{ratio}|<1, ∫_(0)^({ratio}) 1/(1-t)dt=-ln(1-{ratio})"));
            out.step("Use Abel continuity at the convergent endpoint", format!("{ratio}=-1, S=-ln(2)"));
        }
        if p.is_zero() {
            let numerator = if *start == 0 { "1".into() } else { format!("{ratio}^{start}") };
            out.step("Sum the geometric series", format!("S({x})={numerator}/(1-{ratio})"));
        }
        out.finish(Status::Complete, "Interval of convergence", format!("{x} ∈ {l}{left}, {right}{r}"));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    fn run(src: &str) -> Report {
        query::solve([src, "", "", "-10", "10"], Domain::Auto, None, Default::default())
    }

    #[test]
    fn endpoints_and_orientation() {
        for (src, expected) in [
            ("sum(x^n,n,0,∞)", "x ∈ (-1, 1)"),
            ("sum(x^n/n,n,1,∞)", "x ∈ [-1, 1)"),
            ("∑((1-2*x)^n/n,n,1,∞)", "x ∈ (0, 1]"),
            ("sum(((x-2)/3)^n/n^2,n,1,inf)", "x ∈ [-1, 5]"),
            ("sum((3*t)^k/k^(1/2),k,2,∞)", "t ∈ [-1/3, 1/3)"),
            ("sum((a*x)^n/n^p,n,1,∞);a=-2;p=3", "x ∈ [-1/2, 1/2]"),
            ("sum((a*x)^n/n^p,n,1,∞);a=2;p=1/2", "x ∈ [-1/2, 1/2)"),
            ("sum((x+1)^n/n^(-2),n,1,∞)", "x ∈ (-2, 0)"),
        ] {
            let r = run(src);
            assert_eq!(r.value, expected, "{src}: {r:?}");
            assert_eq!(r.status, Status::Complete);
            assert!(!r.approximate);
            super::super::super::tests::validate_tex(&r.copy(true));
        }
    }

    #[test]
    fn no_spurious_interval() {
        for src in ["sum(x^n/n,n,0,∞)", "sum((x*y)^n,n,1,∞)", "sum((x^2)^n,n,1,∞)", "sum(x^n,n,1,3)", "sum(x^n,n,1,∞);x=2", "sum(1/n^2,n,1,∞)"] {
            assert_ne!(run(src).answer, "Interval of convergence", "{src}");
        }
    }
}
