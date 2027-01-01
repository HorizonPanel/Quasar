//! Shared by search and the calculator widget: `2*(3+4)`, `sqrt(2)`, `15% of 80`.

pub fn eval(src: &str) -> Option<f64> {
    let s = src.trim().trim_end_matches('=').replace(',', ".").replace('×', "*").replace('÷', "/").replace(" of ", "*").replace(" z ", "*");
    if !s.chars().any(|c| c.is_ascii_digit()) && !s.contains("pi") && !s.contains('π') {
        return None;
    }
    // A bare number is not a calculation.
    if s.parse::<f64>().is_ok() {
        return None;
    }
    let mut p = P { c: s.chars().filter(|c| !c.is_whitespace()).collect(), i: 0, depth: 0 };
    let v = p.sum()?;
    (p.i == p.c.len() && v.is_finite()).then_some(v)
}

pub fn show(v: f64) -> String {
    if v == v.trunc() && v.abs() < 1e15 {
        return format!("{}", v as i64);
    }
    let s = format!("{v:.10}");
    let s = s.trim_end_matches('0').trim_end_matches('.');
    // What rounds away to nothing has no sign either: `1-0.9-0.1` is a hair below zero.
    if s == "-0" { "0" } else { s }.to_string()
}

#[derive(Default)]
pub struct Calculator {
    pub expression: String,
    pub submitted: bool,
}

impl Calculator {
    fn value(&self) -> Option<f64> {
        eval(&self.expression).or_else(|| self.expression.parse::<f64>().ok().filter(|v| v.is_finite()))
    }

    pub fn result(&self) -> Option<String> {
        self.value().map(|value| if value.abs() >= 1e15 || (value != 0.0 && value.abs() < 1e-10) { format!("{value:.9e}") } else { show(value) })
    }

    pub fn press(&mut self, key: char) {
        let key = match key {
            'C' => return *self = Self::default(),
            '=' => {
                self.submitted = !self.expression.is_empty();
                return;
            }
            '\x08' => {
                self.expression.pop();
                self.submitted = false;
                return;
            }
            ',' => '.',
            '*' => '×',
            '/' => '÷',
            'i' if self.expression.ends_with('p') => {
                self.expression.pop();
                'π'
            }
            'p' | 'π' => key,
            '0'..='9' | '.' | '(' | ')' | '+' | '-' | '×' | '÷' | '%' | '^' => key,
            _ => return,
        };
        if self.submitted {
            self.submitted = false;
            if key.is_ascii_digit() || matches!(key, '.' | '(' | 'p' | 'π') {
                self.expression.clear();
            } else if let Some(value) = self.value() {
                // Keep full precision when continuing a calculation.
                self.expression = if value < 0.0 { format!("({value})") } else { value.to_string() };
            }
        }
        if self.expression.len() < 512 {
            self.expression.push(key);
        }
    }
}

struct P {
    c: Vec<char>,
    i: usize,
    depth: u32,
}

impl P {
    fn peek(&self) -> Option<char> {
        self.c.get(self.i).copied()
    }
    fn eat(&mut self, c: char) -> bool {
        let ok = self.peek() == Some(c);
        self.i += ok as usize;
        ok
    }
    fn sum(&mut self) -> Option<f64> {
        self.depth += 1;
        if self.depth > 64 {
            return None;
        }
        let mut v = self.product()?;
        loop {
            if self.eat('+') {
                v += self.product()?
            } else if self.eat('-') {
                v -= self.product()?
            } else {
                self.depth -= 1;
                return Some(v);
            }
        }
    }
    fn product(&mut self) -> Option<f64> {
        let mut v = self.unary()?;
        loop {
            if self.eat('*') {
                v *= self.unary()?
            } else if self.eat('/') {
                v /= self.unary()?
            } else if matches!(self.peek(), Some('(' | 'π')) {
                v *= self.unary()?
            } else {
                return Some(v);
            }
        }
    }
    fn unary(&mut self) -> Option<f64> {
        let mut neg = false;
        while let Some(c @ ('-' | '+')) = self.peek() {
            neg ^= c == '-';
            self.i += 1;
        }
        let v = self.power()?;
        Some(if neg { -v } else { v })
    }
    fn power(&mut self) -> Option<f64> {
        let mut b = self.atom()?;
        while self.eat('%') {
            b /= 100.0;
        }
        if self.eat('^') {
            self.depth += 1;
            if self.depth > 64 {
                return None;
            }
            b = b.powf(self.unary()?);
            self.depth -= 1;
        }
        Some(b)
    }
    fn atom(&mut self) -> Option<f64> {
        if self.eat('π') {
            return Some(std::f64::consts::PI);
        }
        if self.eat('(') {
            let v = self.sum()?;
            return self.eat(')').then_some(v);
        }
        let s = self.i;
        while self.peek().is_some_and(|c| c.is_ascii_digit() || c == '.') {
            self.i += 1;
        }
        if self.i > s {
            return self.c[s..self.i].iter().collect::<String>().parse().ok();
        }
        while self.peek().is_some_and(|c| c.is_ascii_alphabetic()) {
            self.i += 1;
        }
        let name: String = self.c[s..self.i].iter().collect();
        match name.as_str() {
            "pi" => return Some(std::f64::consts::PI),
            "e" => return Some(std::f64::consts::E),
            _ => {}
        }
        if !self.eat('(') {
            return None;
        }
        let v = self.sum()?;
        if !self.eat(')') {
            return None;
        }
        Some(match name.as_str() {
            "sqrt" => v.sqrt(),
            "sin" => v.sin(),
            "cos" => v.cos(),
            "tan" => v.tan(),
            "ln" => v.ln(),
            "log" => v.log10(),
            "abs" => v.abs(),
            "round" => v.round(),
            _ => return None,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn widget_keys() {
        let mut calc = Calculator::default();
        for (keys, result) in [
            ("2*(3+4)=", Some("14")),
            ("-4=", Some("10")),
            ("1/3=", Some("0.3333333333")),
            ("*3=", Some("1")),
            ("1/0=", None),
            ("\x082=", Some("0.5")),
            ("1,5+2=", Some("3.5")),
            ("C", None),
            ("10^30=", Some("1.000000000e30")),
            ("20%*80=", Some("16")),
            ("-20=", Some("-4")),
            ("^2=", Some("16")),
        ] {
            for key in keys.chars() {
                calc.press(key);
            }
            assert_eq!(calc.result().as_deref(), result, "{keys}");
        }
    }
    #[test]
    fn basic_pi() {
        let mut calc = Calculator::default();
        for key in "2pi".chars() {
            calc.press(key);
        }
        assert_eq!(calc.expression, "2π");
        assert_eq!(calc.value(), Some(std::f64::consts::TAU));
        calc.press('\x08');
        assert_eq!(calc.expression, "2");
    }

    #[test]
    fn works() {
        let ok = |s: &str, v: &str| assert_eq!(eval(s).map(show).as_deref(), Some(v), "{s}");
        ok("2*(3+4)", "14");
        ok("2+3*4-1", "13");
        ok("-2^2", "-4");
        ok("15% of 80", "12");
        ok("1,5 * 2", "3");
        ok("0.1+0.2", "0.3");
        ok("sqrt(2)*10", "14.1421356237");
        ok("2(3)", "6");
        for bad in ["42", "disc", "3+", "1/0", "c++", "2026-", "x64"] {
            assert_eq!(eval(bad), None, "{bad}");
        }
        assert_eq!(eval(&"(".repeat(100_000)), None);
        assert_eq!(eval(&"2^".repeat(100_000)), None);
        ok("2^3^2", "512");
        ok("1-0.9-0.1", "0");
        ok("-sin(pi)", "0");
    }
}
