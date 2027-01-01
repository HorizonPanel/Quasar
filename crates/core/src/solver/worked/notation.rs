//! Closed math vocabulary shared by the screen and TeX writer.
#[derive(Clone, Debug)]
pub enum Math {
    Text(String),
    Row(Vec<Math>),
    Cases(Vec<Math>),
    Sections(Vec<(&'static str, Math)>),
    Matrix(Vec<Vec<Math>>),
    Group(Box<Math>),
    Root(Box<Math>),
    Fraction(Box<Math>, Box<Math>),
    Script(Box<Math>, Box<Math>, bool),
}
use Math::*;
pub fn escape(s: &str) -> String {
    let mut result = String::new();
    for c in s.chars() {
        match c {
            '\\' => result.push_str("\\backslash{}"),
            '^' => result.push_str("\\textasciicircum{}"),
            '~' => result.push_str("\\textasciitilde{}"),
            '%' | '#' | '$' | '&' | '_' | '{' | '}' => {
                result.push('\\');
                result.push(c)
            }
            _ if c.is_control() => result.push(' '),
            _ => result.push(c),
        }
    }
    result
}
struct Reader {
    src: Vec<char>,
    i: usize,
}
impl Reader {
    fn peek(&self) -> Option<char> {
        self.src.get(self.i).copied()
    }
    fn atom(&mut self, depth: usize) -> Math {
        let start = self.i;
        let Some(c) = self.peek() else { return Text(String::new()) };
        self.i += 1;
        if depth < 50 {
            if c == '(' {
                let m = self.row(depth + 1);
                if self.peek() == Some(')') {
                    self.i += 1;
                    return Group(Box::new(m));
                }
                return Row(vec![Text("(".into()), m]);
            }
            if c == '√' {
                return Root(self.atom(depth + 1).ungroup());
            }
        }
        if c.is_ascii_digit() {
            while self.peek().is_some_and(|v| v.is_ascii_digit() || v == '.') {
                self.i += 1
            }
        }
        if c.is_ascii_alphabetic() {
            while self.peek().is_some_and(|v| v.is_ascii_alphabetic()) {
                self.i += 1
            }
            if depth < 50 && self.peek() == Some('(') {
                let name: String = self.src[start..self.i].iter().collect();
                if matches!(name.as_str(), "sqrt" | "sin" | "cos" | "tan" | "ln" | "exp" | "abs" | "log" | "asin" | "acos" | "atan" | "arcsin" | "arctan" | "arccos" | "sinh" | "cosh" | "tanh") {
                    let arg = self.atom(depth + 1);
                    return match name.as_str() {
                        "sqrt" => Root(arg.ungroup()),
                        "exp" if matches!(arg, Group(_)) => {
                            let power = Script(Box::new(Text("e".into())), arg.ungroup(), false);
                            if matches!(self.peek(), Some('^' | '²' | '³' | '!')) {
                                Group(Box::new(power))
                            } else {
                                power
                            }
                        }
                        "arcsin" | "arctan" | "arccos" => Row(vec![Text(format!("a{}", &name[3..])), arg]),
                        "abs" => Row(vec![Text("|".into()), *arg.ungroup(), Text("|".into())]),
                        _ => Row(vec![Text(name), arg]),
                    };
                }
            }
        }
        let s: String = self.src[start..self.i].iter().collect();
        Text(match s.as_str() {
            "*" => "·".into(),
            "pi" => "π".into(),
            "theta" => "θ".into(),
            _ => s,
        })
    }
    fn power(&mut self, d: usize) -> Math {
        let mut a = self.atom(d);
        // Keep postfix factorials with their operand on either side of a fraction.
        let start = self.i;
        while self.peek() == Some('!') && self.src.get(self.i + 1) != Some(&'=') {
            self.i += 1;
        }
        if self.i > start {
            a = Row(vec![a, Text("!".repeat(self.i - start))]);
        }
        for _ in 0..8 {
            let Some(c @ ('^' | '_' | '²' | '³')) = self.peek() else { break };
            self.i += 1;
            let b = match c {
                '²' => Box::new(Text("2".into())),
                '³' => Box::new(Text("3".into())),
                '^' if d < 40 && matches!(self.peek(), Some('-' | '+')) => {
                    let sign = self.atom(d + 1);
                    Box::new(Row(vec![sign, self.power(d + 1)]))
                }
                '^' if d < 40 && self.peek().is_some_and(|v| v.is_ascii_alphanumeric()) => {
                    let pos = self.i;
                    let op = self.atom(d + 1);
                    if self.peek() == Some('^') {
                        self.i = pos;
                        self.power(d + 1).ungroup()
                    } else {
                        op.ungroup()
                    }
                }
                _ => self.atom(d + 1).ungroup(),
            };
            a = Script(Box::new(a), b, c == '_')
        }
        if self.peek() == Some('′') && matches!(a, Script(_, _, true)) {
            let pos = self.i;
            while self.peek() == Some('′') {
                self.i += 1
            }
            a = Script(Box::new(a), Box::new(Text("′".repeat(self.i - pos))), false)
        }
        a
    }
    fn row(&mut self, d: usize) -> Math {
        let mut items = vec![];
        while let Some(c) = self.peek() {
            if d > 0 && c == ')' {
                break;
            }
            let mut a = self.power(d);
            for _ in 0..8 {
                if self.peek() != Some('/') {
                    break;
                }
                self.i += 1;
                let denom = if d < 40 && matches!(self.peek(), Some('-' | '+')) { Row(vec![self.atom(d + 1), self.power(d + 1)]) } else { self.power(d) };
                a = Fraction(a.ungroup(), denom.ungroup())
            }
            items.push(a)
        }
        Row(items)
    }
}
impl Math {
    fn ungroup(self) -> Box<Self> {
        match self {
            Group(v) => v,
            _ => Box::new(self),
        }
    }
    pub fn read(s: String) -> Self {
        if s.len() > 8192 {
            return Text(s);
        }
        if s.contains(';') && s.contains('⇒') {
            return Cases(s.split(';').map(|v| Self::read(v.trim().into())).collect());
        }
        // Spaces around powers and quotients must not become operands.
        let mut src = Vec::new();
        let mut chars = s.chars().peekable();
        while let Some(c) = chars.next() {
            if c.is_whitespace() {
                while chars.peek().is_some_and(|c| c.is_whitespace()) {
                    chars.next();
                }
                if matches!(chars.peek(), Some('^' | '/' | '_' | '²' | '³')) || matches!(src.last(), Some('^' | '/' | '_' | '√')) {
                    continue;
                }
            }
            src.push(if c == '−' { '-' } else { c });
        }
        Reader { src, i: 0 }.row(0)
    }
    // Only the ODE writer knows which tuples are state vectors and
    // coefficient matrices. Leave arbitrary coordinate pairs untouched.
    pub(super) fn ode_array(&mut self, matrix: bool) {
        fn cells(m: &Math) -> Option<Vec<Math>> {
            let Group(group) = m else { return None };
            let Row(items) = group.as_ref() else { return None };
            let mut cells = vec![];
            for part in items.split(|s| matches!(s,Text(v) if v==",")) {
                let row = part.iter().filter(|s| !matches!(s,Text(v) if v.trim().is_empty())).cloned().collect::<Vec<_>>();
                if row.is_empty() {
                    return None;
                }
                cells.push(Row(row))
            }
            Some(cells)
        }
        let Row(parts) = self else { return };
        let Some(last) = parts.last_mut() else { return };
        let Some(items) = cells(last) else { return };
        if matrix {
            let rows = items
                .iter()
                .map(|m| {
                    let Row(v) = m else { return None };
                    if v.len() != 1 {
                        return None;
                    }
                    cells(&v[0])
                })
                .collect::<Option<Vec<_>>>();
            if let Some(rows) = rows.filter(|rows| rows.iter().all(|r| r.len() == rows.len())) {
                *last = Matrix(rows)
            }
        } else if items.len() > 1 {
            *last = Matrix(items.into_iter().map(|x| vec![x]).collect())
        }
    }
    pub fn plain(&self) -> String {
        match self {
            Matrix(rows) => format!(
                "({})",
                rows.iter()
                    .map(|r| {
                        let row = r.iter().map(Self::plain).collect::<Vec<_>>().join(", ");
                        if r.len() == 1 {
                            row
                        } else {
                            format!("({row})")
                        }
                    })
                    .collect::<Vec<_>>()
                    .join(", ")
            ),
            Sections(parts) => parts
                .iter()
                .map(|(key, m)| {
                    let body = match m {
                        Cases(rows) => rows.iter().map(Self::plain).collect::<Vec<_>>().join("\n"),
                        _ => m.plain(),
                    };
                    format!("{}\n{body}", crate::i18n::tr(key))
                })
                .collect::<Vec<_>>()
                .join("\n"),
            Cases(v) => v.iter().map(Self::plain).collect::<Vec<_>>().join("; "),
            Text(s) => s.clone(),
            Row(v) => v.iter().map(Self::plain).collect(),
            Group(a) => format!("({})", a.plain()),
            Root(a) => format!("√({})", a.plain()),
            Fraction(a, b) => format!("({})/({})", a.plain(), b.plain()),
            Script(a, b, false) if matches!(b.as_ref(),Text(s) if s.starts_with('′')) => format!("{}{}", a.plain(), b.plain()),
            Script(a, b, low) => format!("{}{}({})", a.plain(), if *low { '_' } else { '^' }, b.plain()),
        }
    }
    pub fn tex(&self) -> String {
        match self {
            Matrix(rows) => format!("\\begin{{pmatrix}}{}\\end{{pmatrix}}", rows.iter().map(|r| r.iter().map(Self::tex).collect::<Vec<_>>().join(" & ")).collect::<Vec<_>>().join(" \\\\ ")),
            Sections(parts) => {
                format!("\\begin{{aligned}}{}\\end{{aligned}}", parts.iter().map(|(key, m)| format!("\\text{{{}}} & {}", escape(crate::i18n::tr(key)), m.tex())).collect::<Vec<_>>().join(" \\\\ "))
            }
            Cases(v) => format!("\\begin{{cases}}{}\\end{{cases}}", v.iter().map(Self::tex).collect::<Vec<_>>().join(" \\\\ ")),
            Text(s) => match s.as_str() {
                "lim" | "sin" | "cos" | "tan" | "exp" | "ln" | "log" | "sinh" | "cosh" | "tanh" => format!("\\{s} "),
                "asin" | "acos" | "atan" => format!("\\arc{} ", &s[1..]),
                "arg" => "\\arg ".into(),
                _ => s
                    .chars()
                    .map(|c| {
                        match c {
                            '⁺' => "^{+}",
                            '⁻' => "^{-}",
                            '∼' => "\\sim ",
                            '∄' => "\\nexists ",
                            'π' => "\\pi ",
                            'λ' => "\\lambda ",
                            'θ' => "\\theta ",
                            'φ' => "\\varphi ",
                            '∞' => "\\infty ",
                            '∑' => "\\sum ",
                            '∫' => "\\int ",
                            'ρ' => "\\rho ",
                            'α' => "\\alpha ",
                            'β' => "\\beta ",
                            'ℚ' => "\\mathbb{Q}",
                            '′' => "^{\\prime}",
                            '″' => "^{\\prime\\prime}",
                            '…' => "\\ldots ",
                            'ℝ' => "\\mathbb{R}",
                            'ℂ' => "\\mathbb{C}",
                            'ℤ' => "\\mathbb{Z}",
                            '∅' => "\\varnothing ",
                            '≤' => "\\le ",
                            '≥' => "\\ge ",
                            '≠' => "\\ne ",
                            '⇔' => "\\iff ",
                            '⇒' => "\\Rightarrow ",
                            '→' => "\\to ",
                            '·' => "\\cdot ",
                            '∈' => "\\in ",
                            '∉' => "\\notin ",
                            '±' => "\\pm ",
                            '≈' => "\\approx ",
                            '⊂' => "\\subset ",
                            '∖' => "\\setminus ",
                            'μ' => "\\mu ",
                            '←' => "\\leftarrow ",
                            '₁' => "_{1}",
                            '₂' => "_{2}",
                            '₃' => "_{3}",
                            '₄' => "_{4}",
                            '₊' => "_{+}",
                            'Δ' => "\\Delta ",
                            'ε' => "\\epsilon ",
                            '−' => "-",
                            _ => return escape(&c.to_string()),
                        }
                        .to_string()
                    })
                    .collect(),
            },
            Row(v) => {
                let mut row = String::new();
                for item in v {
                    if matches!(item,Text(s) if s=="′") && row.ends_with("\\prime}") {
                        row.pop();
                        row.push_str("\\prime}");
                    } else {
                        row.push_str(&item.tex())
                    }
                }
                row
            }
            Group(a) => format!("\\left({}\\right)", a.tex()),
            Root(a) => format!("\\sqrt{{{}}}", a.tex()),
            Fraction(a, b) => format!("\\frac{{{}}}{{{}}}", a.tex(), b.tex()),
            Script(a, b, low) => {
                if let (Script(base, sub, true), false) = (a.as_ref(), *low) {
                    let upper = match b.as_ref() {
                        Text(s) if s.starts_with('′') => "\\prime".repeat(s.chars().count()),
                        _ => b.tex(),
                    };
                    format!("{}_{{{}}}^{{{}}}", base.tex(), sub.tex(), upper)
                } else {
                    format!("{{{}}}{}{{{}}}", a.tex(), if *low { '_' } else { '^' }, b.tex())
                }
            }
        }
    }
}

#[test]
fn factorials_stay_inside_fractions() {
    assert_eq!(Math::read("(2*n)!/n!".into()).tex(), r"\frac{\left(2\cdot n\right)!}{n!}");
    assert_eq!(Math::read("k!/m!".into()).tex(), r"\frac{k!}{m!}");
}
