use super::*;
fn solve(s: &str) -> Report {
    query::solve([s, "", "", "-10", "10"], Domain::Auto, None, Default::default())
}
fn exact(s: &str) -> Report {
    let r = solve(s);
    for step in &r.steps {
        assert!(crate::i18n::known(step.rule), "{s} {}", step.rule)
    }
    super::super::tests::validate_tex(&r.copy(true));
    assert!(r.status == Status::Complete && !r.approximate, "{s} {r:?}");
    r
}
#[test]
fn exact_queries_preserve_exclusions_and_endpoint_direction() {
    for (input, expected) in [
        ("sum((5-2*x)^n/n,n,1,inf)", "x ∈ (2, 3]"),
        ("(x^2-9)/(x-3)>=0", "[-3, 3) ∪ (3, ∞)"),
        ("exact(ln(x-2)+ln(x+2)=ln(21))", "{5}"),
        ("system(3*x-y=8,x+2*y=5)", "x=3, y=1"),
        ("det((7,-2),(3,4))", "34"),
    ] {
        assert_eq!(exact(input).value, expected, "{input}");
    }
}

#[test]
fn domain() {
    let r = exact("simplify((x^2-1)/(x-1),x)");
    assert_eq!(r.value, "x+1");
    assert!(r.steps.iter().any(|s| s.rule == "Work on intervals satisfying these conditions"));
    assert_eq!(exact("simplify(sin(t)^2+cos(t)^2,t)").value, "1");
    assert_eq!(exact("simplify(sqrt(x^2),x)").value, "abs(x)");
    assert_eq!(solve("simplify(0/(x-x),x)").status, Status::Unknown);
    assert_eq!(exact("diff(x^3+2*x,x)").value, "3x^2+2");
    assert_eq!(exact("gradient(x^2+y^2,x,y)").value, "(2x, 2y)");
    assert!(exact("diff(x^x,x)").value.contains("ln"));
    assert!(exact("diff(sin(x^2),x)").value.contains("cos"));
}
#[test]
fn verified_primitives() {
    for src in [
        "x^2+2*x",
        "1/x",
        "1/(1+x^2)",
        "2*x*exp(x^2)",
        "cos(x)*exp(sin(x))",
        "x^2*sin(3*x)",
        "exp(2*x)*cos(3*x)",
        "1/(x+1)^3",
        "sin(x)+cos(x)",
        "ln(x)",
        "1/(x*(x+1)*(x+2))",
        "exp(-x^2)",
        "sin(x)/x",
        "exp(x)/x",
    ] {
        let r = exact(&format!("integral({src},x)"));
        assert!(r.value.ends_with("+ C") && r.steps.iter().any(|s| s.rule == "Check by differentiation"), "{src} {r:?}")
    }
    assert_eq!(solve("primitive(exp(x^2),x)").status, Status::Unknown)
}

#[test]
fn branches() {
    for (s, k) in [
        ("(x^2+3*x)^2-5*(x^2+3*x)+4=0", "Substitute a repeated expression"),
        ("abs(x-2)+abs(x+3)=7", "Resolve absolute values on a sign interval"),
        ("ln(x-1)+ln(x+1)=ln(8)", "Combine logarithms on their domain"),
        ("x^3+exp(x)=1", "Prove strict monotonicity"),
    ] {
        let r = exact(s);
        assert!(r.steps.iter().any(|v| v.rule == k), "{s} {r:?}")
    }
    assert_eq!(exact("ln(x-1)+ln(x+1)=ln(8)").value, "{3}");
    assert_eq!(exact("abs(x-2)+abs(x+3)=7").value, "{-4, 3}");
}
#[test]
fn charts_and_matrices() {
    assert_eq!(exact("(x^2-1)/(x-1)>=0").value, "[-1, 1) ∪ (1, ∞)");
    assert_eq!(exact("x^2<=0").value, "{0}");
    assert_eq!(exact("system(x+y=5,2*x-y=1)").value, "x=2, y=3");
    assert_eq!(solve("system(x+y=5,2*x+2*y=1)").status, Status::Empty);
    assert_eq!(exact("det((1,2),(3,4))").value, "-2");
    assert_eq!(solve("system(x*y=1,x+y=2)").status, Status::Unknown)
}

#[test]
fn series_and_limits() {
    for (s, k, answer) in [
        ("(2*n)!/(4^n*(n!)^2)", "Apply the Raabe test", "Divergent"),
        ("(2*n)!/(4^n*(n!)^2*n)", "Apply the Raabe test", "Absolutely convergent"),
        ("(n/(2*n+1))^n", "Apply the root test to the series", "Absolutely convergent"),
        ("1/(n*ln(n)*ln(ln(n))^2)", "Apply the integral test to logarithmic powers", "Absolutely convergent"),
        ("sin(3*n+1)/n", "Apply Dirichlet's test", "Conditionally convergent"),
    ] {
        let r = exact(&format!("sum({s},n,3,∞)"));
        assert_eq!(r.answer, answer, "{r:?}");
        assert!(r.steps.iter().any(|v| v.rule == k), "{s} {r:?}")
    }
    assert_eq!(exact("lim(x^2*sin(1/x),x,0)").value, "0");
    assert_eq!(exact("lim(cos(3/(t-2))*(t-2),t,2)").value, "0");
}

#[test]
fn explicit_methods() {
    let r = exact("exact(x^5-x-1=0)");
    assert!(r.value.contains("RootOf") && r.roots.len() == 1);
    assert_eq!(solve("exact(cos(x)=x)").status, Status::Unknown);
    assert!(solve("numeric(cos(x)=x)").approximate);
    assert_eq!(exact("exact(1/3+1/6)").value, "1/2");
}

#[test]
fn local_analysis() {
    assert_eq!(exact("residue(exp(z)/z^3,z,0)").value, "1/2");
    assert!(exact("laurent(1/(x-2),x,2)").value.contains("h^(-1)"));
    assert_eq!(solve("taylor(1/x,x,0)").status, Status::Unknown);
    assert!(exact("taylor(sin(x),x,0)").value.contains("1/6"));
    assert!(exact("analyze(x^3-3*x,x)").value.contains("min"));
    assert!(exact("ode2(x^2+2*x+5,x)").value.contains("cos"));
}

#[test]
fn exact_calculus() {
    assert_eq!(exact("exact(sum(1/n,n,1,4))").value, "25/12");
    assert!(exact("integral(exp(-x^2),x,0,1)").value.contains("erf"));
    assert_eq!(solve("exact(integral(sin(x)/x,x,-1,1))").status, Status::Unknown);
}

#[test]
fn inverse_branches() {
    assert!(exact("x*e^x=5").value.contains("W_"));
    assert_eq!(exact("x*exp(x)=-1/4").roots.len(), 2);
    assert_eq!(solve("x*exp(x)=-1").status, Status::Empty);
    assert_eq!(exact("x^3+e^x=1").value, "{0}");
    assert!(exact("sin(x)+2*cos(x)=1").value.contains("atan"));
    assert_eq!(solve("sin(t)-3*cos(t)=5").status, Status::Empty);
}

#[test]
fn guarded_chain() {
    let r = exact("simplify((sin(x)*exp(x))/sin(x),x)");
    assert_eq!(r.value, "exp(x)");
    assert!(r.steps.iter().any(|s| s.rule == "Work on intervals satisfying these conditions"));
    assert_eq!(exact("sin(x)^2+cos(x)^2+x=4").value, "{3}");
    assert_ne!(solve("exact((x-1)*exp(x)/(x-1)=exp(1))").value, "{1}");
}

#[test]
fn ferrari() {
    for (s, n) in [("x^4+x+1=0", 0), ("x^4-x-1=0", 2), ("x^4-10*x^2+x+3=0", 4)] {
        let r = exact(s);
        assert_eq!(r.roots.len(), n, "{r:?}");
        assert!(r.steps.iter().any(|s| s.rule == "Form the Ferrari resolvent"), "{r:?}");
    }
}

#[test]
fn applications() {
    assert_eq!(exact("integral(exp(-x^2),x,0,∞)").value, "√π/2");
    assert_eq!(exact("integral(x^(-1/2)*(1-x)^(-1/2),x,0,1)").value, "π");
    assert_eq!(exact("boxint(x*y,x,0,2,y,0,3)").value, "9");
    assert_eq!(exact("contour(1/(z*(z-2)),z,0,1)").value, "(-1)·πi");
    assert_eq!(solve("contour(1/(z-1),z,0,1)").status, Status::Unknown);
    assert!(exact("fourier(x,x)").value.contains("b_n=-"));
    assert_eq!(exact("eigen((2,1),(1,2))").value, "{1, 3}");
}

#[test]
fn safeguards() {
    for s in ["diff(ln(x),x)", "diff(abs(x),x)", "primitive(1/(x-2),x)", "simplify(exp(ln(x)),x)"] {
        let r = exact(s);
        assert!(r.steps.iter().any(|v| v.rule == "Work on intervals satisfying these conditions"), "{r:?}")
    }
    let r = exact("sum(((2*n)!)^2/(16^n*(n!)^4),n,1,∞)");
    assert_eq!(r.answer, "Divergent");
    assert!(r.steps.iter().any(|s| s.rule == "Use the Gauss test at the boundary"));
    for s in ["exact(diff(x^x,x))", "exact(simplify((x^2-1)/(x-1),x))", "integral(exp(-x^2),x,0,∞)", "system(x+y=2,2*x+y=4)"] {
        let r = query::solve([s, "", "", "-10", "10"], Domain::Auto, None, Arc::new(AtomicBool::new(true)));
        assert_eq!(r.status, Status::Partial)
    }
}

#[test]
fn even_zeta() {
    for (n, d) in [(2, 6), (4, 90), (6, 945), (8, 9450)] {
        let r = exact(&format!("sum(1/n^{n},n,1,∞)"));
        assert_eq!(r.value, format!("π^{n}/{d}"))
    }
    assert_eq!(exact("sum((-1)^(n+1)/n^2,n,1,∞)").value, "π^2/12")
}

#[test]
fn sequences_and_radicals() {
    assert_eq!(exact("lim(sum(k^2,k,1,n)/n^3,n,∞)").value, "1/3");
    assert_eq!(exact("lim(sin(x^(1/3))/x^(1/3),x,0+)").value, "1");
    assert_eq!(exact("lim((exp(sqrt(x))-1)/sqrt(x),x,0+)").value, "1");
}
