use super::*;
fn parse(src: &str) -> Report {
    query::solve([src, "", "", "-10", "10"], Domain::Auto, None, Default::default())
}
fn exact(src: &str) -> Report {
    let r = parse(src);
    super::super::tests::validate_tex(&r.copy(true));
    assert!(r.status == Status::Complete && !r.approximate, "{src} {r:?}");
    r
}
#[test]
fn equations() {
    for (src, value) in [("2*sqrt(3*x+1)+4=10", "8/3"), ("3*abs(2*x-5)-6=0", "7/2"), ("exp(x)*(x^2-4)=0", "-2"), ("ln(exp(x^2-4))=0", "-2")] {
        let r = exact(src);
        assert!(r.value.contains(value), "{src} {r:?}");
    }
}
#[test]
fn integration() {
    for (src, value) in [
        ("2*x/(1+x^2),x,0,1", "ln(2)"),
        ("x*exp(-x^2),x,0,∞", "1/2"),
        ("x^2*exp(-x),x,0,∞", "2"),
        ("x*exp(x),x,0,1", "1"),
        ("x*sin(x),x,0,π", "π"),
        ("x^2*cos(x),x,0,π", "-(2)·π"),
        ("1/(x+1)^2,x,0,∞", "1"),
        ("1/(1+x^2),x,0,∞", "π/2"),
        ("1/(2+x^2),x,0,∞", "π/√(8)"),
        ("1/(x*(x+1)),x,1,∞", "ln(2)"),
        ("(x^2-1)/(x-1),x,0,2", "4"),
    ] {
        let r = exact(&format!("integral({src})"));
        assert_eq!(r.value, value, "{src} {r:?}");
    }
}
#[test]
fn sums() {
    for (src, answer, value) in [
        ("1/(n*(n+1))", YES, "1"),
        ("1/n-1/(n+2)", YES, "3/2"),
        ("ln(1+1/n)-1/n", YES, ""),
        ("sqrt(n^2+1)-n", NO, ""),
        ("sin(1/n)", NO, ""),
        ("(-1)^n*sin(1/n)", CONDITIONAL, ""),
        ("(n/(n+1))^n", NO, ""),
        ("n^2/2^n", YES, ""),
        ("3^n/n!", YES, ""),
        ("n!/3^n", NO, ""),
        ("n!/(n+2)!", YES, "1/2"),
        ("(2*n)!/(2*n+1)!", NO, ""),
        ("(1/2)^n", YES, "1"),
    ] {
        let r = exact(&format!("sum({src},n,1,∞)"));
        assert_eq!(r.answer, answer, "{src} {r:?}");
        if !value.is_empty() {
            assert_eq!(r.value, value)
        }
    }
}

#[test]
fn safeguards() {
    assert_eq!(parse("sum(1/(n-2),n,1,∞)").status, Status::Invalid);
    assert_eq!(exact("integral(1/(x-2)^2,x,0,3)").answer, NO);
    assert_eq!(exact("integral(1/x,x,-1,1)").answer, NO);
    assert_eq!(exact("integral(a*x*exp(x^2),x,0,1);a=2").value, "e-1");
    assert_eq!(exact("sum(2*(-1)^n/(n+1),n,1,∞)").answer, CONDITIONAL);
    assert_eq!(parse("2*sqrt(x)+4=2").status, Status::Empty);
    for src in ["x+1=0", "integral(x,x,0,1)", "sum(1/n,n,1,∞)"] {
        let r = query::solve([src, "", "", "-10", "10"], Domain::Auto, None, Arc::new(AtomicBool::new(true)));
        assert_eq!(r.status, Status::Partial);
    }
}
#[test]
fn chain_steps() {
    for (src, rule) in [
        ("2*sqrt(3*x+1)+4=10", "Isolate the variable expression"),
        ("integral(x*exp(x^2),x,0,1)", "Substitute the inner function"),
        ("sum(1/n-1/(n+2),n,1,∞)", "Use a common denominator"),
        ("sum(ln(1+1/n)-1/n,n,1,∞)", "Expand the general term at infinity"),
    ] {
        let r = exact(src);
        assert!(r.steps.iter().any(|s| s.rule == rule), "{src} {r:?}");
    }
}
