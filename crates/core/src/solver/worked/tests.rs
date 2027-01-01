use super::*;
const CASES: [&str; 38] = [
    "x^4-5*x^2-6=0",
    "x^2+2*x+5=0",
    "x^3=1",
    "(x-2)^4*(x^2+1)^2=0",
    "(x^2-1)/(x-1)=2",
    "(x-1)/(x-1)=1",
    "sqrt(x+2)=x",
    "abs(2*x-3)=5",
    "a*x+b=0",
    "sin(2*x)=sin(x)",
    "4^x-5*2^x+4=0",
    "ln(x-1)+ln(x+1)=ln(3)",
    "exp(x)=1",
    "x^5-x-1=0",
    "cos(x)=x",
    "(cos(x)-x)^2=0",
    "1/(x-0.123)=0",
    "(x-1)^2+10^(-12)=0",
    "(x-1)*(x-1.0000001)=0",
    "sin(100*x)=0",
    "((x^2-5*x+5)^2-1)^2+cos(pi*x/2)^4+(x^2+1)^2*sin(pi*(x^2-1)/8)^6=0",
    "((x^2-5*x+5)^2-1)^2+cos(pi*x/2)^4+(x^2+1)^2*sin(pi*(x^2-0)/8)^6=0",
    "sqrt(x+5)+sqrt(9-x)=5",
    "sqrt(2*x+3)=x",
    "abs(x^2-5*x+4)=2",
    "ln(x-2)+ln(x+2)=ln(5)",
    "3^(2*x)-10*3^x+9=0",
    "sin(3*x)=sin(x)",
    "sin(40*x)^2=0",
    "(x^2-9)/(x-3)=6",
    "(x^2-9)/(x-3)=x+3",
    "(x-1.00001)^2*(x-1.00002)^2=0",
    "(exp(-x)-x)^2=0",
    "sin(x)=x/2",
    "x^6+4*x^4-x^2-4=0",
    "x^4+4=0",
    "exp(2*x)=-1",
    "(x^2+2*x+5)^3*(x-2)^2=0",
];
fn solve(i: usize, d: Domain) -> Report {
    let (a, b) = match i {
        15 | 16 | 33 => ("0", "1"),
        20 | 29 => ("0", "pi"),
        28 => ("0", "2*pi"),
        _ => ("-10", "10"),
    };
    run(Task::Equation, [CASES[i - 1], "", "x", a, b], d, Default::default())
}
#[test]
fn acceptance() {
    for i in 1..=38 {
        let r = solve(i, Domain::Auto);
        let expected = match i {
            1 => "{-√(6), √(6), -i, i}",
            2 => "{-1-2i, -1+2i}",
            3 => "{1, (-1+i√3)/2, (-1-i√3)/2}",
            4 => "{2, -i, i}",
            5 | 17 | 22 | 30 => "∅",
            6 => "ℂ∖{1}",
            7 => "{2}",
            8 => "{4, -1}",
            9 => "a ≠ 0",
            10 => "2kπ-π/3",
            11 | 27 => "{0, 2}",
            12 => "{2}",
            24 | 26 => "{3}",
            13 => "2πik",
            14 => "1.167303978",
            15 | 16 => "0.7390851332",
            18 => "1/1000000i",
            19 => "{1, 10000001/10000000}",
            20 => "kπ/100",
            21 => "{1, 3}",
            23 => "√(75/4)",
            25 => "√(17/4)",
            28 => "kπ/2+π/4",
            29 => "kπ/40",
            31 => "ℂ∖{3}",
            32 => "{100001/100000, 50001/50000}",
            33 => "0.5671432904",
            34 => "1.895494267",
            35 => "{-1, 1, -i, i, -2i, 2i}",
            36 => "{1+i, 1-i, -1+i, -1-i}",
            37 => "π+2πk",
            38 => "{2, -1-2i, -1+2i}",
            _ => unreachable!(),
        };
        assert!(r.value.contains(expected), "{i} {}", r.value);
        assert_eq!(
            r.status,
            match i {
                5 | 17 | 22 | 30 => Status::Empty,
                6 | 31 => Status::All,
                _ => Status::Complete,
            },
            "{i}"
        );
        for step in &r.steps {
            assert!(crate::i18n::known(step.rule), "{}", step.rule)
        }
        assert!(crate::i18n::known(r.answer), "{}", r.answer);
        let tex = r.copy(true);
        validate_tex(&tex);
        assert_eq!(tex.matches('&').count(), r.steps.iter().map(|s| s.children.len() + 1).sum::<usize>() + 1);
        assert_eq!(tex.matches('{').count(), tex.matches('}').count());
    }
    for (i, n) in [(20, 101), (28, 7), (29, 41), (34, 3)] {
        assert_eq!(solve(i, Domain::Real).interval.len(), n)
    }
    assert_eq!(solve(14, Domain::Complex).complex.len(), 5);
    for i in [1, 2, 3, 4, 14, 18, 35, 36, 37, 38] {
        let r = solve(i, Domain::Real);
        assert!(r.steps.iter().all(|s| s.domain == Domain::Real));
        assert_eq!(solve(i, Domain::Auto).value, solve(i, Domain::Complex).value);
    }
    let r = solve(1, Domain::Auto);
    let steps = r.steps.iter().map(|s| s.rule).collect::<Vec<_>>();
    let divider = steps.iter().position(|k| *k == NEXT).unwrap();
    assert_eq!(steps[divider - 1], "Real roots");
    assert!(r.copy(false).contains("36-30-6=0"));
}
#[test]
fn simultaneous_zeros() {
    for (d, expected) in [(4, "∅"), (8, "{-2, 2}")] {
        let s = format!("(x^6-14*x^4+49*x^2-36)^2+(sin(pi*x/{d})^2-cos(pi*x/{d})^2)^4+(x^3-4*x)^2*sin(x^2+1)^6=0");
        let r = run(Task::Equation, [&s, "", "x", "-10", "10"], Domain::Real, Default::default());
        assert_eq!(r.value, expected);
        assert!(!r.approximate);
        assert!(r.steps.iter().any(|s| s.rule == "Use the double angle identity"));
    }
}
#[test]
fn cancel_and_export() {
    let r = run(Task::Equation, ["x^5-x-1=0", "", "x", "0", "1"], Domain::Real, Arc::new(AtomicBool::new(true)));
    assert_eq!(r.status, Status::Partial);
    let tex = Math::read(r"sqrt((x+1)/(2+1/(x+3)))".into()).tex();
    assert_eq!(tex.matches(r"\frac").count(), 2);
    assert!(tex.contains(r"\sqrt"));
    assert!(!Math::read(r"\input{file}%".into()).tex().contains(r"\input"));
}

// Independent structural reader for the emitted TeX subset. Check command
// arity, groups and environments without using the display parser.
pub(super) fn validate_tex(mut s: &str) {
    let mut groups = Vec::new();
    let mut need = 0;
    let mut environments = Vec::new();
    while let Some(c) = s.chars().next() {
        s = &s[c.len_utf8()..];
        if need > 0 {
            assert_eq!(c, '{', "{s}")
        }
        match c {
            '{' => {
                groups.push(need);
                need = 0
            }
            '}' => {
                let args = groups.pop().unwrap();
                need = usize::saturating_sub(args, 1)
            }
            '^' | '_' => need = 1,
            '\\' => {
                let end = s.bytes().take_while(u8::is_ascii_alphabetic).count();
                let cmd = &s[..end];
                s = &s[end..];
                match cmd {
                    "" => s = &s[1..],
                    "begin" | "end" => {
                        let (name, rest) = s.strip_prefix('{').unwrap().split_once('}').unwrap();
                        assert!(matches!(name, "cases" | "aligned" | "pmatrix"));
                        if cmd == "begin" {
                            environments.push(name)
                        } else {
                            assert_eq!(environments.pop(), Some(name))
                        }
                        s = rest;
                    }
                    "frac" => need = 2,
                    "sqrt" | "text" | "mathbb" => need = 1,
                    "left" | "right" | "sin" | "cos" | "tan" | "exp" | "ln" | "log" | "pi" | "theta" | "varphi" | "infty" | "int" | "sum" | "rho" | "alpha" | "beta" | "prime" | "ldots" | "varnothing"
                    | "le" | "ge" | "ne" | "iff" | "Rightarrow" | "to" | "cdot" | "in" | "notin" | "pm" | "sim" | "approx" | "subset" | "setminus" | "Delta" | "epsilon" => (),
                    "mu" | "leftarrow" | "lim" | "arg" | "arcsin" | "arccos" | "arctan" | "lambda" | "sinh" | "cosh" | "tanh" => (),
                    _ => panic!("Unexpected TeX command: {cmd}"),
                }
            }
            _ => (),
        }
    }
    assert!(groups.is_empty() && environments.is_empty() && need == 0)
}

#[test]
fn variations() {
    let solve = |s, params| run(Task::Equation, [s, params, "y", "-10", "10"], Domain::Real, Default::default());
    let r = solve("y^2+a*y+b=0", "");
    for sign in ["D>0", "D=0", "D<0"] {
        assert!(r.value.contains(sign))
    }
    assert_eq!(solve("y^2+2*i*y+1=0", "i=1").value, "{-1}");
    assert_eq!(solve("1/(y-1)+1/(y+1)=0", "").value, "{0}");
    assert_eq!(solve("3=ln(2*y)", "").value, "{exp(3)/(2)}");
    assert_eq!(solve("2^(3*y)=8", "").value, "{1}");
    assert_eq!(solve("y^4-10*y^2+9=0", "").roots.len(), 4);
    assert_eq!(solve("y=0.1+0.2", "").value, "{3/10}");
    assert_eq!(solve("y=pi", "").value, "{π}");
    assert_eq!(solve("y=sqrt(2)", "").value, "{√(2)}");
    assert_eq!(solve("sqrt(-(y-0.123)^2)=0", "").value, "{123/1000}");
    assert_eq!(Math::read("y^-2".into()).tex(), "{y}^{-2}");
    assert_eq!(Math::read("y/-2".into()).tex(), r"\frac{y}{-2}");
    assert_eq!(solve("y=y", "").status, Status::All);
    assert_eq!(solve("tan(y)=7", "").interval.len(), 6);
    assert_eq!(solve("y+(", "").status, Status::Invalid);
    assert_eq!(solve("cos(y)=2", "").status, Status::Empty);
    let z = solve("cos(y)=y", "").interval[0];
    assert!((z - 0.7390851332151607).abs() < 1e-14 && (z.cos() - z).abs() < 1e-14);
    for task in [Task::Expression, Task::Integral, Task::Series] {
        let (src, p, l, h) = task.example();
        let r = run(task, [src, p, task.variable(), l, h], Domain::Auto, Default::default());
        validate_tex(&r.copy(true))
    }
}

#[test]
fn complex_symbolic_first() {
    for (s, needle) in [
        ("cos(x)=2", "ln(2+√(3))"),
        ("sin(3*x+1)=1/2", "π/6"),
        ("exp(x)=exp(2*x+1)", "2kπi"),
        ("cosh(x)=0", "acos(0)"),
        ("sinh(x)=0", "kπi"),
        ("tanh(x)=2", "ln(3)"),
        ("tan(x)=7", "atan(7)"),
        ("exp(2*x+1)=3", "ln(3)"),
        ("sin(x)^2-sin(x)=0", "π/2"),
        ("ln(3*x-1)=2", "exp(2)"),
        ("2*cos(x)^2-3*cos(x)+1=0", "π/3"),
    ] {
        let r = search_complex([s, "", "x", "0", "0"], ["", ""], Default::default());
        assert_eq!(r.status, Status::Complete, "{s} {}", r.value);
        assert!(r.value.contains(needle) && !r.approximate, "{s} {}", r.value);
        for step in &r.steps {
            assert!(crate::i18n::known(step.rule), "{}", step.rule)
        }
        validate_tex(&r.copy(true));
    }
}
#[test]
fn complex_box() {
    let fields = ["exp(x)=x", "", "x", "-2", "2"];
    let normal = run(Task::Equation, fields, Domain::Complex, Default::default());
    assert_eq!(normal.status, Status::Unknown);
    assert!(!normal.approximate);
    for (bounds, n) in [(["-2", "2"], 2), (["0", "2"], 1), (["-2", "0"], 1), (["0", "1"], 0)] {
        let r = search_complex(fields, bounds, Default::default());
        validate_tex(&r.copy(true));
        assert_eq!(r.complex.len(), n, "{bounds:?} {}", r.value);
        assert_eq!(r.status, if n == 0 { Status::NotFound } else { Status::Partial });
        for z in &r.complex {
            assert!(z.starts_with("0.318131505") && z.contains("1.337235701"), "{z}");
        }
    }
    assert_eq!(search_complex(fields, ["2", "0"], Default::default()).status, Status::Invalid);
    assert_eq!(search_complex(["abs(x)=x", "", "x", "-1", "1"], ["-1", "1"], Default::default()).status, Status::Unknown);
    assert!(search_complex(["1/(exp(x)-x)=0", "", "x", "-2", "2"], ["-2", "2"], Default::default()).complex.is_empty());
}

#[test]
fn cardano_before_iteration() {
    for (s, n) in [("x^3-x-1=0", 1), ("x^3-3*x+1=0", 3), ("x^3+3*x^2+x+2=0", 1)] {
        let r = run(Task::Equation, [s, "", "x", "0", "0"], Domain::Auto, Default::default());
        assert_eq!(r.roots.len(), n, "{s} {}", r.value);
        assert_eq!(r.status, Status::Complete);
        assert!(!r.approximate);
        if n == 1 {
            assert_eq!(r.complex.len(), 3)
        }
        validate_tex(&r.copy(true));
    }
}

#[test]
fn imaginary_units() {
    for (s, param, answer) in [("x=i", "", "{i}"), ("x=i", "i=5", "{5}"), ("(1+i)*x=2", "", "{1-i}"), ("x^2=2*i", "", "{1+i, -1-i}"), ("x^2=i", "", "{-√(i), +√(i)}")] {
        let r = run(Task::Equation, [s, param, "x", "-1", "1"], Domain::Complex, Default::default());
        assert_eq!(r.value, answer, "{s}");
        assert!(!r.approximate);
    }
}

#[test]
fn complex_exponentials() {
    for (s, needle) in [("exp(x)=i", "π/2+2kπ"), ("exp(i*x)=1", "2kπ"), ("2^x=-1", "(2k+1)πi"), ("exp(x)=exp(x)", "ℂ"), ("1/(exp(x)-x)=0", "∅")] {
        let r = search_complex([s, "", "x", "-1", "1"], ["-1", "1"], Default::default());
        assert!(!r.approximate && r.value.contains(needle), "{s} {}", r.value);
    }
    let poles = search_complex(["tan(x)=x", "", "x", "1", "2"], ["-1", "1"], Default::default());
    assert_eq!(poles.status, Status::NotFound);
}

#[test]
fn quartic_without_iteration() {
    for (s, n) in [("x^4-x^2-1=0", 2), ("x^4+2*x^2+2=0", 0), ("(x-3)^4-5*(x-3)^2+3=0", 4)] {
        let r = run(Task::Equation, [s, "", "x", "0", "0"], Domain::Auto, Default::default());
        assert_eq!(r.roots.len(), n, "{s} {}", r.value);
        assert_eq!(r.status, Status::Complete);
        assert!(!r.approximate);
        if n < 4 {
            assert_eq!(r.complex.len(), 4)
        }
    }
}
