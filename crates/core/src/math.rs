//! Compile once per expression, then evaluate without allocating at every graph sample.
use std::f64::consts::{E, PI, TAU};

type Binary = fn(f64, f64) -> f64;

#[derive(Clone, Copy)]
pub(crate) enum Op {
    Number(f64),
    Variable(usize),
    Unary(fn(f64) -> f64, &'static str),
    Binary(Binary, char),
}

pub struct Formula {
    pub(crate) literals: Vec<String>,
    pub(crate) code: Vec<Op>,
    pub variables: u32,
}

impl Formula {
    pub fn parse(text: &str, degrees: bool, answer: Option<f64>) -> Option<Self> {
        Self::compile(text, degrees, answer, false)
    }

    pub(crate) fn exact(text: &str) -> Option<Self> {
        Self::compile(text, false, None, true)
    }

    fn compile(text: &str, degrees: bool, answer: Option<f64>, capture: bool) -> Option<Self> {
        let mut bars = false;
        let s = text.split('|').enumerate().fold(String::new(), |mut s, (i, part)| {
            if i > 0 {
                bars = !bars;
                s.push_str(if bars { "abs(" } else { ")" });
            }
            s.push_str(part);
            s
        });
        if bars {
            return None;
        }
        let s = s
            .trim()
            .to_ascii_lowercase()
            .replace("log10(", "log(")
            .replace('²', "^2")
            .replace('³', "^3")
            .replace('√', "sqrt")
            .replace(['×', '·'], "*")
            .replace('÷', "/")
            .replace('−', "-")
            .replace('π', "pi")
            .replace('λ', "lambda")
            .replace(['θ', 'ϑ', 'φ'], "theta")
            .replace(',', ".");
        if s.len() > 512 || !s.is_ascii() {
            return None;
        }
        let mut p = Parser { s: s.as_bytes(), result: Self { code: Vec::new(), variables: 0, literals: vec![] }, degrees, answer, depth: 0, capture };
        p.expr(0)?;
        (p.s.is_empty() && p.result.code.len() <= 127).then_some(p.result)
    }

    pub fn eval(&self, vars: &[f64; 27]) -> f64 {
        // A valid postfix program with <=127 operations has at most 64 operands.
        let mut stack = [0.; 64];
        let mut n = 0;
        for op in &self.code {
            match *op {
                Op::Number(v) => {
                    stack[n] = v;
                    n += 1;
                }
                Op::Variable(i) => {
                    stack[n] = vars[i];
                    n += 1;
                }
                Op::Unary(f, _) => stack[n - 1] = f(stack[n - 1]),
                Op::Binary(f, _) => {
                    n -= 1;
                    stack[n - 1] = f(stack[n - 1], stack[n]);
                }
            }
            if !stack[n - 1].is_finite() {
                return f64::NAN;
            }
        }
        stack[0]
    }
}

pub fn scalar(text: &str, degrees: bool, answer: Option<f64>) -> Option<f64> {
    let f = Formula::parse(text, degrees, answer)?;
    if f.variables != 0 {
        return None;
    }
    let v = f.eval(&[0.; 27]);
    v.is_finite().then_some(v)
}

struct Parser<'a> {
    capture: bool,
    s: &'a [u8],
    result: Formula,
    degrees: bool,
    answer: Option<f64>,
    depth: u8,
}

impl Parser<'_> {
    fn peek(&mut self) -> u8 {
        self.s = self.s.trim_ascii_start();
        self.s.first().copied().unwrap_or(0)
    }
    fn eat(&mut self, c: u8) -> bool {
        if self.peek() != c {
            return false;
        }
        self.s = &self.s[1..];
        true
    }
    fn emit(&mut self, op: Op) {
        self.result.code.push(op)
    }
    fn expr(&mut self, min: u8) -> Option<()> {
        self.depth += 1;
        if self.depth > 40 {
            return None;
        }
        if self.eat(b'-') {
            self.expr(5)?;
            self.emit(Op::Unary(|x| -x, "-"))
        } else if self.eat(b'+') {
            self.expr(5)?
        } else {
            self.atom()?
        }
        loop {
            let symbol = self.peek() as char;
            let (left, right, op, implicit): (u8, u8, Binary, bool) = match self.peek() {
                b'!' => {
                    self.s = &self.s[1..];
                    self.emit(Op::Unary(factorial, "!"));
                    continue;
                }
                b'%' => {
                    self.s = &self.s[1..];
                    self.emit(Op::Unary(|x| x / 100., "%"));
                    continue;
                }
                b'+' => (1, 2, |x, y| x + y, false),
                b'-' => (1, 2, |x, y| x - y, false),
                b'*' => (3, 4, |x, y| x * y, false),
                b'/' => (3, 4, |x, y| x / y, false),
                b'^' => (6, 5, f64::powf, false),
                b'(' | b'a'..=b'z' => (3, 4, |x, y| x * y, true),
                _ => break,
            };
            if left < min {
                break;
            }
            if !implicit {
                self.s = &self.s[1..]
            }
            self.expr(right)?;
            self.emit(Op::Binary(op, if implicit { '*' } else { symbol }));
        }
        self.depth -= 1;
        Some(())
    }
    fn group(&mut self) -> Option<()> {
        if !self.eat(b'(') {
            return None;
        }
        self.expr(0)?;
        self.eat(b')').then_some(())
    }
    fn atom(&mut self) -> Option<()> {
        let first = self.peek();
        if first == b'(' {
            return self.group();
        }
        if first.is_ascii_digit() || first == b'.' {
            let mut n = self.s.iter().take_while(|c| c.is_ascii_digit() || **c == b'.').count();
            if self.s.get(n) == Some(&b'e') {
                let start = n + 1 + usize::from(matches!(self.s.get(n + 1), Some(b'+' | b'-')));
                let count = self.s[start..].iter().take_while(|c| c.is_ascii_digit()).count();
                if count > 0 {
                    n = start + count;
                }
            }
            let literal = std::str::from_utf8(&self.s[..n]).ok()?;
            if self.capture {
                self.result.literals.push(literal.into());
            }
            let v = literal.parse().ok()?;
            self.s = &self.s[n..];
            self.emit(Op::Number(v));
            return Some(());
        }
        if !first.is_ascii_lowercase() {
            return None;
        }
        let n = self.s.iter().take_while(|c| c.is_ascii_lowercase()).count();
        let name = std::str::from_utf8(&self.s[..n]).ok()?;
        let (f, label): (fn(f64) -> f64, &'static str) = match name {
            "sin" => (f64::sin, "sin"),
            "cos" => (f64::cos, "cos"),
            "tan" => (|x| if x.cos().abs() <= f64::EPSILON { f64::NAN } else { x.tan() }, "tan"),
            "asin" | "arcsin" => (f64::asin, "asin"),
            "acos" | "arccos" => (f64::acos, "acos"),
            "atan" | "arctan" => (f64::atan, "atan"),
            "sinh" => (f64::sinh, "sinh"),
            "cosh" => (f64::cosh, "cosh"),
            "tanh" => (f64::tanh, "tanh"),
            "sqrt" => (f64::sqrt, "sqrt"),
            "cbrt" => (f64::cbrt, "cbrt"),
            "log" => (f64::log10, "log"),
            "ln" => (f64::ln, "ln"),
            "exp" => (f64::exp, "exp"),
            "abs" => (f64::abs, "abs"),
            "floor" => (f64::floor, "floor"),
            "ceil" => (f64::ceil, "ceil"),
            "round" => (f64::round, "round"),
            "sign" => (|x| if x == 0. { 0. } else { x.signum() }, "sign"),
            _ => {
                let (op, len) = if name.starts_with("pi") {
                    (Op::Number(PI), 2)
                } else if name.starts_with("tau") {
                    (Op::Number(TAU), 3)
                } else if name.starts_with("lambda") {
                    // The slot for e is free because Euler's number is a literal.
                    self.result.variables |= 1 << 4;
                    (Op::Variable(4), 6)
                } else if name.starts_with("ans") {
                    (Op::Number(self.answer?), 3)
                } else if first == b'e' {
                    (Op::Number(E), 1)
                } else {
                    let (id, len) = if name.starts_with("theta") { (26, 5) } else { ((first - b'a') as usize, 1) };
                    self.result.variables |= 1 << id;
                    (Op::Variable(id), len)
                };
                if self.capture && matches!(op, Op::Number(_)) {
                    self.result.literals.push(name[..len].into());
                }
                self.s = &self.s[len..];
                self.emit(op);
                return Some(());
            }
        };
        self.s = &self.s[n..];
        self.group()?;
        if self.degrees && matches!(name, "sin" | "cos" | "tan") {
            self.emit(Op::Unary(f64::to_radians, "rad"))
        }
        self.emit(Op::Unary(f, label));
        if self.degrees && matches!(name, "asin" | "acos" | "atan" | "arcsin" | "arccos" | "arctan") {
            self.emit(Op::Unary(f64::to_degrees, "deg"))
        }
        Some(())
    }
}

fn factorial(x: f64) -> f64 {
    if !(0.0..=170.).contains(&x) || x.fract() != 0. {
        return f64::NAN;
    }
    (2..=x as u32).fold(1., |v, i| v * i as f64)
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn engineering_notation() {
        assert_eq!(scalar("|-3|² + √(16)", false, None), Some(13.));
        assert_eq!(scalar("log10(1000)", false, None), Some(3.));
        assert_eq!(scalar("tan(90)", true, None), None);
        assert_eq!(scalar("tan(pi/2)", false, None), None);
        assert_eq!(scalar("5!!", false, None), Some(factorial(120.)));
        assert_eq!(scalar("|-2", false, None), None);
    }
    #[test]
    fn scientific() {
        for (s, want) in
            [("-2^2", -4.), ("2^3^2", 512.), ("2^-2", 0.25), ("2sin(30)+5!", 121.), ("log(100)+ln(e)", 3.), ("sin(asin(0.7))", 0.7), ("1,2e-3", 0.0012), ("ans+1", 8.), ("2π", TAU), ("cbrt(-8)", -2.)]
        {
            assert!((scalar(s, true, Some(7.)).unwrap() - want).abs() < 1e-10, "{s}");
        }
        for bad in ["sqrt(-1)", "1/0", "171!", "x", "sin(", "3.3.4", "2+", "()", "1 2", "1e999"] {
            assert_eq!(scalar(bad, false, None), None, "{bad}");
        }
        assert!(scalar(&"-".repeat(500), false, None).is_none());
    }
}
