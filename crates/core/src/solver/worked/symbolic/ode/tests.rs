use super::*;
fn run(s: &str) -> Report {
    query::solve([s, "", "", "-10", "10"], Domain::Auto, None, Default::default())
}
fn exact(s: &str) -> Report {
    let r = run(s);
    for step in &r.steps {
        assert!(crate::i18n::known(step.rule), "{}", step.rule)
    }
    crate::solver::worked::tests::validate_tex(&r.copy(true));
    assert!(r.status == Status::Complete && !r.approximate, "{s} {r:?}");
    r
}
#[test]
fn scalar_linear() {
    for (s, value) in
        [("y'=y", "y(x)=C_1·(exp(x))"), ("y`=y;y(0)=2", "y(x)=2·exp(x)"), ("y''+y=0;y(0)=1;y'(0)=0", "y(x)=cos(x)"), ("y″=0;y(0)=1;y'(0)=2", "y(x)=1+2·x"), ("y'=2*x;y(0)=1", "y(x)=1+x^2")]
    {
        assert_eq!(exact(s).value, value, "{s}")
    }
}
#[test]
fn coupled() {
    for s in ["system(x'=y,y'=-x,x(0)=1,y(0)=0)", "x`=y;y`=-x;x(0)=1;y(0)=0", "x′(t)=y(t);y′(t)=-x(t);x(0)=1;y(0)=0", "x'=y\r\ny'=-x\r\nx(0)=1\r\ny(0)=0"] {
        assert_eq!(exact(s).value, "x(t)=cos(t), y(t)=-sin(t)");
    }
    for s in ["system(x'=2*x+y,y'=2*y)", "y''-2*y'+y=0", "y''+3*y'+2*y=x", "system(u'=v,v'=w,w'=0)", "y'''-y'=0", "y'=a*y;a=3", "y''+4*y=0;y(1)=3"] {
        exact(s);
    }
}

#[test]
fn nonlinear() {
    for s in ["y'=x*y", "y'=y^2", "y'=y-y^2", "y'=x*y^3;y(0)=-1", "y'+x*y=1", "y'=x*y;y(0)=2"] {
        let r = exact(s);
        assert!(r.steps.iter().any(|s| s.rule == "Apply the product rule to the equation"), "{s} {r:?}")
    }
    assert_eq!(exact("y'=sin(x);y(0)=2").value, "y(x)=-cos(x)+3");
    assert_eq!(exact("y'=y^2;y(0)=0").value, "y(x)=0");
    assert!(exact("y'=y^2").value.contains("y=0"));
}

#[test]
fn resonant_forcing() {
    assert_eq!(exact("y'-y=exp(x);y(0)=0").value, "y(x)=x·exp(x)");
    let mixed = exact("y'=exp(x)+cos(x);y(0)=1");
    assert!(mixed.value.contains("exp(x)") && mixed.value.contains("sin(x)"), "{mixed:?}");
    let r = exact("y''+y=sin(x);y(0)=0;y'(0)=0");
    assert!(r.value.contains("x·cos(x)") && r.value.contains("sin(x)"), "{r:?}");
    assert!(exact("y'''+y'+y=0").value.contains("·A)"));
}

#[test]
fn invalid_and_unsupported() {
    for s in ["y'=1;y(0)=2;y(0)=3", "y''=0;y(0)=0;y'(1)=2;y(1)=2", "y'(t)+y(x)=0", "y'=y;y'(0)=1", "system(x'=y,y'=x,x(0)=0,y(1)=0,y(2)=3)", "'y=x", "y''="] {
        assert_eq!(run(s).status, Status::Invalid, "{s}")
    }
    for s in ["y'=sin(y)", "x'=x*y;y'=x+y", "y'^2=y", "y''+y^3=0"] {
        assert_eq!(run(s).status, Status::Unknown, "{s}")
    }
    assert!(exact("y'=y(t)").value.starts_with("y(t)"));
    assert_eq!(run("system(x+y=2,x-y=0)").value, "x=1, y=1");
    let r = query::solve(["x'=y;y'=-x", "", "", "-10", "10"], Domain::Auto, None, Arc::new(AtomicBool::new(true)));
    assert_eq!(r.status, Status::Partial)
}

#[test]
fn polynomial_closure() {
    let r = exact("x'=x;y'=x^2;x(0)=1;y(0)=0");
    assert!(r.steps.iter().any(|s| s.rule == "Close the system under differentiation"));
    assert!(r.value.contains("exp((2)·t)"), "{r:?}");
    assert_eq!(run("x'=x*y;y'=x+y;x(0)=1;y(0)=1;method=exact").status, Status::Unknown)
}

#[test]
fn export() {
    let r = exact("y'`+y=0");
    let tex = r.copy(true);
    assert!(tex.contains(r"^{\prime\prime}") && !tex.contains(r"^{\prime}^{\prime}"), "{tex}");
    assert_eq!(exact("x′=x; x(0)=1").value, exact("x`=x;x(0)=1").value);
}

#[test]
fn boundary_data() {
    assert_eq!(exact("y''=0;y(0)=0;y'(1)=2").value, "y(x)=2·x");
    assert_eq!(exact("y''=2;y(0)=1;y(2)=5").value, "y(x)=1+x^2");
    assert_eq!(exact("x'=y;y'=0;x(0)=0;x(2)=4").value, "x(t)=2·t, y(t)=2");
    assert_eq!(run("y''=0;y'(0)=0;y'(1)=1").status, Status::Unknown);
}
#[test]
fn homogeneous() {
    let r = exact("y'=1+y^2;y(0)=0");
    assert!(r.value.contains("sin") && r.value.contains("cos"), "{r:?}");
    exact("x'=y+x^2;y'=-x+x*y;x(0)=1;y(0)=0");
    assert_eq!(run("x'=y+x^2;y'=-x+2*x*y;x(0)=1;y(0)=0;method=riccati").status, Status::Unknown);
}
fn trajectory(s: &str) -> Report {
    let r = run(s);
    assert!(r.approximate && r.status == Status::Complete, "{s} {r:?}");
    for step in &r.steps {
        assert!(crate::i18n::known(step.rule), "{}", step.rule)
    }
    crate::solver::worked::tests::validate_tex(&r.copy(true));
    r
}
#[test]
fn integrators() {
    for m in ["rk4", "heun", "midpoint"] {
        let r = trajectory(&format!("y'=y;y(0)=1;method={m}"));
        let z = r.value.split_once('≈').unwrap().1.parse::<f64>().unwrap();
        assert!((z - std::f64::consts::E).abs() < 2e-6);
    }
    trajectory("y''+sin(y)=0;y(0)=1;y'(0)=0");
    trajectory("y''+sin(y)=0;y(0)=1;y'(0)=0;method=heun;to=2");
    let r = trajectory("y'=cos(128*pi*x);y(0)=0;method=rk4");
    assert!(r.value.ends_with("≈0") || r.value.rsplit_once('≈').unwrap().1.parse::<f64>().unwrap().abs() < 1e-6);
    trajectory("x'=x-x*y;y'=x*y-y;x(0)=2;y(0)=1;to=2");
    trajectory("numeric(y'=y;y(1)=1;to=0)");
    assert_eq!(run("y'=y;method=rk4").status, Status::Invalid);
    assert_eq!(run("y'=y^2;y(0)=1;to=2").status, Status::Unknown);
    assert_eq!(run("y'=1/x;y(0)=1;method=rk4").status, Status::Unknown);
}
#[test]
fn analytic_reference_values_on_shifted_and_boundary_problems() {
    assert_eq!(exact("y''=0;y(1)=3;y(3)=9").value, "y(x)=3+3·(x-(1))");
    for method in ["rk4", "heun", "midpoint"] {
        let r = trajectory(&format!("y'=-2*y;y(1)=3;to=2;method={method}"));
        let end = r.value.rsplit_once('≈').unwrap().1.parse::<f64>().unwrap();
        assert!((end - 3.0 * (-2.0_f64).exp()).abs() < 1e-6, "{method}: {end}");
        assert!(r.steps.iter().any(|s| s.rule == "Compare successive grids at shared nodes"));
    }
    for method in ["newton", "secant", "bisect"] {
        let r = trajectory(&format!("y''=y;y(0)=0;y(1)=1;shoot={method}"));
        let derivative = r.value.rsplit_once('≈').unwrap().1.parse::<f64>().unwrap();
        assert!((derivative - 1.0 / 1.0_f64.tanh()).abs() < 1e-6, "{method}: {derivative}");
    }
}

#[test]
fn shooting() {
    for m in ["newton", "secant", "bisect"] {
        let r = trajectory(&format!("y''+y=0;y(0)=0;y(1)=0.5;shoot={m}"));
        let slope = r.value.rsplit_once('≈').unwrap().1.parse::<f64>().unwrap();
        assert!((slope - 0.5 / 1_f64.tan()).abs() < 1e-6, "{r:?}");
    }
    trajectory("y''=-y^3;y(0)=0;y(1)=1");
    trajectory("x'=x*y;y'=x+y;x(0)=1;y(0.5)=1");
    assert_eq!(run("y''=0;y(0)=0;y(1)=2;shoot=bisect;guess=(-1,1)").status, Status::Unknown);
    assert_eq!(run("y''=0;y(0)=0;y(1)=2;method=bogus").status, Status::Invalid);
}

#[test]
fn chained_rewrites() {
    let r = exact("2*y'-2*y^2=2;y(0)=0;method=riccati");
    assert!(r.steps.iter().any(|s| s.rule == "Isolate the highest derivatives"));
    let r = exact("x'=x;y'-x^2=0");
    assert!(r.value.contains("C_1·C_1"), "{r:?}");
    assert_eq!(run("exact(y''+sin(y)=0;y(0)=1;y'(0)=0)").status, Status::Unknown);
    assert_eq!(run("y'=1+y^2;y(0)=0;method=matrix").status, Status::Unknown);
    assert_eq!(run("y'=1/y;y(0)=0;method=rk4").status, Status::Unknown);
}

#[test]
fn exponential_typesetting() {
    let r = exact("y'-e^x=y");
    let tex = r.copy(true);
    for step in &r.steps {
        crate::solver::worked::tests::validate_tex(&step.formula().tex());
    }
    assert!(tex.contains(r"Y_{1}^{\prime}") && tex.contains(r"Y_{2}^{\prime}") && tex.contains(r"{C}_{1}") && tex.contains(r"{e}^{x}") && !tex.contains(r"\exp"), "{tex}");
    assert!(tex.contains(r"\begin{pmatrix}1 & 1 \\ 0 & 1\end{pmatrix}"), "{tex}");
    let nested = Math::read("exp(x+1)^2".into()).tex();
    assert!(nested.contains(r"\left({e}^{x+1}\right)"), "{nested}");
}

#[test]
fn phase_analysis() {
    for (s, k) in [
        ("x'=y;y'=-x", "Stable center"),
        ("x'=y;y'=x", "Unstable saddle"),
        ("x'=y;y'=-x-y", "Attracting focus"),
        ("x'=x;y'=2*y", "Repelling node"),
        ("y''+y=0", "Stable center"),
        ("x'=y;y'=-x+x^3", "Stable Hamiltonian center"),
        ("x'=y;y'=-x+y^3", "Linearization inconclusive"),
    ] {
        let r = run(s);
        let model = r.ode.as_ref().and_then(|d| d.phase.as_ref()).unwrap_or_else(|| panic!("{s} {r:?}"));
        let z = model.roots.iter().find(|e| e.point == (0., 0.)).unwrap();
        assert_eq!(z.kind, k, "{s}");
        assert!(z.exact);
    }
    let m = run("x'=y;y'=-x+x^3").ode.unwrap().phase.unwrap();
    assert_eq!(m.roots.len(), 3);
    let p = run("x'=y-2;y'=1-x").ode.unwrap().phase.unwrap();
    assert_eq!(p.roots[0].point, (1., 2.));
    assert_eq!(p.velocity((2., 2.)), Some((0., -1.)));
    assert_eq!(run("x'=x;y'=0").ode.unwrap().phase.unwrap().scope, "Continuum of equilibria");
    assert_eq!(run("x'=1;y'=0").ode.unwrap().phase.unwrap().scope, "No equilibria");
    assert!(run("y''+y=x").ode.unwrap().phase.is_none());
    let p = run("y''+sin(y)=0").ode.unwrap().phase.unwrap();
    assert!(p.roots.iter().any(|e| e.exact && e.point == (0., 0.) && e.kind == "Stable Hamiltonian center"));
    assert!(p.roots.iter().any(|e| (e.point.0 - std::f64::consts::PI).abs() < 1e-8 && e.kind == "Unstable saddle"));
    let p = run("x'=y;y'=-x").ode.unwrap().phase.unwrap();
    // A real-time preview can legitimately stop mid-turn under load.
    let turn = std::f64::consts::TAU;
    let (preview, t) = p.path((2., 0.), turn);
    let z = preview.last().unwrap();
    assert!((z.0 - 2. * t.cos()).hypot(z.1 + 2. * t.sin()) < 1e-5);
    assert_eq!(p.path_until((2., 0.), turn, Instant::now()), (vec![(2., 0.)], 0.));
    let (line, elapsed) = p.path_until((2., 0.), turn, Instant::now() + Duration::from_secs(1));
    assert_eq!(elapsed, turn);
    assert!(line.len() > 100 && line[1].1 < 0.);
    let last = line.last().unwrap();
    assert!((last.0 - 2.).hypot(last.1) < 1e-5);
}

#[test]
fn phase_region_and_branches() {
    let p = run("x'=x-12;y'=-2*y").ode.unwrap().phase.unwrap();
    assert!(p.roots.is_empty());
    let m = p.explore([9., 15., -3., 3.], false, Default::default()).unwrap();
    assert_eq!(m.roots[0].point, (12., 0.));
    assert_eq!(m.branches.len(), 4);
    for b in &m.branches {
        assert!(b.points.len() > 20);
        for z in &b.points {
            assert!(if b.stable { (z.0 - 12.).abs() < 1e-7 } else { z.1.abs() < 1e-7 })
        }
    }
    assert!(p.explore([1., 0., 0., 1.], false, Default::default()).is_none());
    let p = run("x'=y;y'=x-x^3").ode.unwrap().phase.unwrap();
    assert_eq!(p.branches.len(), 4);
    assert_eq!(p.explore([0.3, 1.5, -1., 1.], false, Default::default()).unwrap().roots.len(), 1);
}
#[test]
fn return_map() {
    for (s, attract) in [("x'=-y+x*(1-x^2-y^2);y'=x+y*(1-x^2-y^2)", true), ("x'=-y-x*(1-x^2-y^2);y'=x-y*(1-x^2-y^2)", false)] {
        let p = run(s).ode.unwrap().phase.unwrap();
        let m = p.explore([-3., 3., -3., 3.], true, Default::default()).unwrap();
        let cycles = m.cycles.unwrap();
        assert_eq!(cycles.len(), 1, "{s}");
        let v = &cycles[0];
        assert!((v.period - std::f64::consts::TAU).abs() < 1e-4);
        assert_eq!(v.log_multiplier < 0., attract);
        assert!((v.log_multiplier.abs() - 2. * std::f64::consts::TAU).abs() < 0.001);
    }
    for s in ["x'=y;y'=-x", "x'=y;y'=-x-y", "x'=y;y'=x-x^3"] {
        let p = run(s).ode.unwrap().phase.unwrap();
        assert!(p.explore([-3., 3., -3., 3.], true, Default::default()).unwrap().cycles.unwrap().is_empty())
    }
    let p = run("x'=y;y'=(1-x^2)*y-x").ode.unwrap().phase.unwrap();
    let m = p.explore([-4., 4., -4., 4.], true, Default::default()).unwrap();
    let cycles = m.cycles.unwrap();
    assert!(cycles.iter().any(|c| (c.period - 6.6633).abs() < 0.001 && c.log_multiplier < 0.));
}

// Independent local power series for the forced Duffing oscillator.
// Match coefficients of y'', including the Cauchy product for y³.
// This uses neither the solver's expression tree nor its RK stages.
fn duffing_series(x: f64, y: f64, v: f64, h: f64) -> (f64, f64) {
    let mut a = [0.; 10];
    a[0] = y;
    a[1] = v;
    let (sin, cos) = (1.2 * x).sin_cos();
    let mut forcing = [0.3 * cos, -0.36 * sin];
    for k in 0..8 {
        let mut cube = 0.;
        for i in 0..=k {
            for j in 0..=k - i {
                cube += a[i] * a[j] * a[k - i - j]
            }
        }
        let divisor = ((k + 1) * (k + 2)) as f64;
        a[k + 2] = (forcing[k % 2] - 0.2 * (k + 1) as f64 * a[k + 1] + a[k] - cube) / divisor;
        forcing[k % 2] *= -1.44 / divisor;
    }
    let (mut value, mut derivative) = (0., 0.);
    for c in a.into_iter().rev() {
        derivative = derivative * h + value;
        value = value * h + c;
    }
    (value, derivative)
}
#[test]
fn duffing_retry_in_auto() {
    for (source, y0) in [("y''+0.2*y'-y+y^3=0.3*cos(1.2*x);y(0)=0.1;y'(0)=0;to=40", 0.1), ("y''+0.2*y'-y+y^3=0.3*cos(1.2*x);y(0)=0.1001;y'(0)=0;to=40", 0.1001)] {
        let r = trajectory(source);
        assert!(r.steps.iter().any(|s| s.rule == "Retry on a finer grid"));
        assert!(r.steps.iter().any(|s| s.rule == "Check a second step size"));
        let data = r.ode.unwrap();
        assert_eq!(data.interval, (0., 40.));
        assert!(data.bounded);
        let OdeTrack::Samples(path, _) = &data.tracks[0] else { panic!("missing samples") };
        let n = path.len() - 1;
        assert!(n > 16 && n <= 4096);
        let h = 40. / (4 * n) as f64;
        let (mut y, mut v) = (y0, 0.);
        for (i, node) in path.iter().enumerate() {
            if i > 0 {
                for j in 4 * (i - 1)..4 * i {
                    (y, v) = duffing_series(j as f64 * h, y, v, h)
                }
            }
            assert_eq!(node.len(), 2);
            assert!((node[0] - y).abs() < 1e-7 && (node[1] - v).abs() < 1e-7, "{source} at {i}/{n}: {node:?} vs {y}, {v}");
        }
    }
}

#[test]
fn retry_preserves_domain_and_cancellation() {
    let source = "y'=-50*y^3;y(0)=1;to=1";
    let r = trajectory(source);
    assert!(r.steps.iter().any(|s| s.rule == "Retry on a finer grid"));
    let end = r.value.rsplit_once('≈').unwrap().1.parse::<f64>().unwrap();
    assert!((end - 1. / 101_f64.sqrt()).abs() < 1e-6);
    let cancel = Arc::new(AtomicBool::new(true));
    let r = query::solve([source, "", "", "", ""], Domain::Auto, None, cancel);
    assert!(r.ode.is_none() && r.status != Status::Complete);
    for s in ["y'=1/(x-0.5);y(0)=0;to=1", "y'=y^3;y(0)=1;to=1", "y'=ln(1-x);y(0)=0;to=1"] {
        let r = run(s);
        assert!(r.ode.is_none() && r.status == Status::Unknown, "{s} {r:?}");
    }
}

#[test]
fn undetermined_in_auto_and_exact() {
    for src in ["y′′′-y′′=x^2*e^x", "y'''-y''=x^2*exp(x)"] {
        for source in [src.to_owned(), format!("exact({src})")] {
            let r = exact(&source);
            assert!(r.steps.iter().any(|s| s.rule == "Verify the particular solution"));
            assert_eq!(r.value, "y(x)=C_1+C_2·x+C_3·exp(x)+exp(x)·(6·x-2·x^2+1/3·x^3)");
            let tex = r.copy(true);
            assert!(tex.contains(r"\beta ") && tex.contains(r"\frac{1}{3}") && tex.contains(r"{A}_{3}") && tex.contains(r"{e}^{x}"), "{tex}");
            let OdeTrack::Exact(f, None) = &r.ode.unwrap().tracks[0] else { panic!("missing exact track") };
            assert_eq!(f.len(), 3);
        }
    }
}

#[test]
fn undetermined_families() {
    for (source, expected) in [
        ("y''-y=x*exp(2*x)", "exp(2·x)·(-4/9+1/3·x)"),
        ("y''-2*y'+y=x*exp(x)", "1/6·x^3·exp(x)"),
        ("y''+y=x*cos(x)", "1/4·x·cos(x)+1/4·x^2·sin(x)"),
        ("y''''+5*y''+4*y=cos(x)+cos(2*x)", "1/6·x·sin(x)-1/12·x·sin(2·x)"),
        ("y''''+2*y''+y=cos(x)", "-1/8·x^2·cos(x)"),
        ("y''-2*y'+5*y=exp(x)*cos(2*x)", "1/4·x·exp(x)·sin(2·x)"),
        ("y'''-y''=x^2*exp(x);y(0)=0;y'(0)=6;y''(0)=8", "y(x)=exp(x)·(6·x-2·x^2+1/3·x^3)"),
        ("y''=x^2", "1/12·x^4"),
        ("y''-y=2*x+exp(2*x)+cos(-x)", "-2·x"),
        ("y'''-y''=x^2+e^x", "x·exp(x)"),
        ("y'-y=x*exp(x)", "1/2·x^2·exp(x)"),
        ("y''=x*exp(x);y(1)=2;y'(1)=3", "exp((1))"),
    ] {
        let r = exact(source);
        assert!(r.value.contains(expected), "{source}: {}", r.value);
        assert!(r.steps.iter().any(|s| s.rule == "Verify the particular solution"), "{source}");
        for step in &r.steps {
            crate::solver::worked::tests::validate_tex(&step.formula().tex())
        }
    }
    let r = exact("y''+4*y=exp(-2*x)*((x+1)*cos(3*x)+(x^2-2)*sin(3*x))+x^3+exp(2*x)");
    assert_eq!(r.steps.iter().filter(|s| s.rule == "Verify the particular solution").count(), 3);
    assert!(!run("y''+x*y'=x*exp(x);method=exact").steps.iter().any(|s| s.rule == "Verify the particular solution"));
}

#[test]
fn lorenz_auto() {
    let r = trajectory("x'=10*(y-x);y'=x*(28-z)-y;z'=x*y-8*z/3;x(0)=1;y(0)=1;z(0)=1;to=20");
    let data = r.ode.unwrap();
    assert_eq!(data.interval, (0., 20.));
    let OdeTrack::Adaptive { times, path, .. } = &data.tracks[0] else { panic!("adaptive path required") };
    assert_eq!(times.len(), path.len());
    assert_eq!(times[0], 0.);
    assert_eq!(times.last(), Some(&20.));
    assert!(times.windows(2).all(|p| p[1] > p[0]));
    assert!(times.windows(3).any(|p| (p[2] - 2. * p[1] + p[0]).abs() > 1e-5));
    assert!(path.iter().flatten().all(|v| v.is_finite()));
    assert!(r.steps.iter().any(|s| s.rule == "Local error control does not bound global error"));
    // Independent RK4 reference at h=1/8000, checked again at h=1/4000.
    for (v, w) in path.last().unwrap().iter().zip([13.79319960, 12.95180395, 34.90160869]) {
        assert!((v - w).abs() < 0.0001)
    }
    assert!(path.iter().any(|r| r[0] < -12. && r[2] > 25.) && path.iter().any(|r| r[0] > 12. && r[2] > 25.));
}

#[test]
fn adaptive_accuracy_and_domain() {
    for source in ["y'=y;y(0)=1;to=4;method=dp54", "y'=y;y(0)=1;to=-4;method=dp54"] {
        let r = trajectory(source);
        let data = r.ode.unwrap();
        let OdeTrack::Adaptive { times, path, .. } = &data.tracks[0] else { panic!("adaptive") };
        assert_eq!(*times.last().unwrap(), data.interval.1);
        for (&t, row) in times.iter().zip(path) {
            assert!((row[0] - t.exp()).abs() < 1e-9)
        }
    }
    for source in ["y'=1/(x-0.5);y(0)=0;to=1;method=dp54", "y'=y^2;y(0)=1;to=2;method=dp54", "y'=ln(1-x);y(0)=0;to=2;method=dp54"] {
        let r = run(source);
        assert!(r.status == Status::Unknown && r.ode.is_none())
    }
    let r = query::solve(["y'=y;y(0)=1;method=dp54", "", "", "", ""], Domain::Auto, None, Arc::new(AtomicBool::new(true)));
    assert!(r.ode.is_none() && r.status != Status::Complete);
}

#[test]
fn ode_statement_sections() {
    let report = run("x'=10*(y-x);y'=x*(28-z)-y;z'=x*y-8*z/3;x(0)=1;y(0)=1;z(0)=1;to=20");
    let Math::Sections(parts) = &report.steps[0].after else { panic!("missing structured ODE") };
    assert!(matches!(&parts[0].1, Math::Cases(rows) if rows.len()==3));
    assert_eq!(parts[1].0, "Initial conditions");
    assert_eq!(parts[1].1.plain(), "x(0) = 1, y(0) = 1, z(0) = 1");
    assert_eq!(parts[2].1.plain(), "t ∈ [0, 20]");
    assert!(parts.iter().all(|(key, _)| crate::i18n::known(key)));
    let tex = report.steps[0].formula().tex();
    assert!(tex.contains("\\begin{cases}") && tex.split_whitespace().collect::<String>().contains("\\in[0,20]") && !tex.contains("to="));
    crate::solver::worked::tests::validate_tex(&report.copy(true));
    for (input, expected) in [
        ("y''=0;y(0)=0;y(2)=1", vec![("Boundary conditions", "y(0) = 0, y(2) = 1"), ("Integration interval", "x ∈ [0, 2]")]),
        ("y'=a*y;y(2)=1;a=2;to=-1;method=rk4", vec![("Integration interval", "x = 2 → -1"), ("Parameters", "a=2"), ("Method", "rk4")]),
        ("system(u'=v,v'=-u);u(0)=2;v(0)=3", vec![("Initial conditions", "u(0) = 2, v(0) = 3")]),
    ] {
        let r = run(input);
        let Math::Sections(parts) = &r.steps[0].after else { panic!("{input}") };
        for (key, value) in expected {
            assert!(parts.iter().any(|(title, body)| *title == key && body.plain() == value), "{parts:?}");
        }
    }
}
