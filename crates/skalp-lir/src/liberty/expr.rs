//! Liberty Boolean expressions
//!
//! A cell's `function`, and an `ff` group's `next_state`, `clocked_on`,
//! `clear` and `preset`, are Boolean expressions over pin names:
//!
//! | Operator        | Meaning                      |
//! |-----------------|------------------------------|
//! | `!a`, `a'`      | NOT                          |
//! | `a ^ b`         | XOR                          |
//! | `a & b`, `a * b`, `a b` | AND                  |
//! | `a \| b`, `a + b` | OR                         |
//! | `0`, `1`        | constants                    |
//!
//! NOT binds tightest, then XOR, then AND, then OR, as the Liberty
//! reference defines it.

use std::fmt;

/// A parsed Liberty Boolean expression
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum BoolExpr {
    /// A constant
    Const(bool),
    /// A pin (or an `ff` group's state variable), by name
    Var(String),
    /// NOT
    Not(Box<BoolExpr>),
    /// AND
    And(Box<BoolExpr>, Box<BoolExpr>),
    /// OR
    Or(Box<BoolExpr>, Box<BoolExpr>),
    /// XOR
    Xor(Box<BoolExpr>, Box<BoolExpr>),
}

/// An expression that could not be parsed
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExprError {
    /// The expression's text
    pub expression: String,
    /// What was wrong
    pub message: String,
}

impl fmt::Display for ExprError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "invalid Boolean expression `{}`: {}",
            self.expression, self.message
        )
    }
}

impl std::error::Error for ExprError {}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Token {
    Var(String),
    Const(bool),
    Not,
    Tick,
    And,
    Or,
    Xor,
    Open,
    Close,
}

impl BoolExpr {
    /// Parse a Liberty Boolean expression
    pub fn parse(text: &str) -> Result<Self, ExprError> {
        let error = |message: &str| ExprError {
            expression: text.to_string(),
            message: message.to_string(),
        };
        let tokens = tokenize(text).map_err(|m| error(&m))?;
        let mut parser = ExprParser { tokens, pos: 0 };
        let expr = parser.or().map_err(|m| error(&m))?;
        if parser.pos != parser.tokens.len() {
            return Err(error("unexpected text after the expression"));
        }
        Ok(expr)
    }

    /// The expression's value, with each variable's value given by `value`
    pub fn eval(&self, value: &dyn Fn(&str) -> bool) -> bool {
        match self {
            BoolExpr::Const(c) => *c,
            BoolExpr::Var(name) => value(name),
            BoolExpr::Not(a) => !a.eval(value),
            BoolExpr::And(a, b) => a.eval(value) && b.eval(value),
            BoolExpr::Or(a, b) => a.eval(value) || b.eval(value),
            BoolExpr::Xor(a, b) => a.eval(value) ^ b.eval(value),
        }
    }

    /// The names the expression reads, each once, in order of first use
    pub fn variables(&self) -> Vec<String> {
        fn walk(expr: &BoolExpr, out: &mut Vec<String>) {
            match expr {
                BoolExpr::Const(_) => {}
                BoolExpr::Var(name) => {
                    if !out.contains(name) {
                        out.push(name.clone());
                    }
                }
                BoolExpr::Not(a) => walk(a, out),
                BoolExpr::And(a, b) | BoolExpr::Or(a, b) | BoolExpr::Xor(a, b) => {
                    walk(a, out);
                    walk(b, out);
                }
            }
        }
        let mut out = Vec::new();
        walk(self, &mut out);
        out
    }

    /// The expression's truth table over `variables`: bit `i` of the result
    /// is its value when variable `k` is bit `k` of `i`. A name the
    /// expression reads that is not in `variables` is an error, as is more
    /// than six variables (the table is one `u64`).
    pub fn truth_table(&self, variables: &[&str]) -> Result<u64, ExprError> {
        let error = |message: String| ExprError {
            expression: format!("{self:?}"),
            message,
        };
        if variables.len() > 6 {
            return Err(error(format!(
                "{} variables do not fit a 64-row truth table",
                variables.len()
            )));
        }
        if let Some(unknown) = self
            .variables()
            .into_iter()
            .find(|v| !variables.contains(&v.as_str()))
        {
            return Err(error(format!(
                "`{unknown}` is not one of the table's variables"
            )));
        }
        let mut table = 0u64;
        for row in 0..(1u64 << variables.len()) {
            let value = |name: &str| {
                variables
                    .iter()
                    .position(|v| *v == name)
                    .is_some_and(|k| (row >> k) & 1 == 1)
            };
            if self.eval(&value) {
                table |= 1 << row;
            }
        }
        Ok(table)
    }
}

fn tokenize(text: &str) -> Result<Vec<Token>, String> {
    let mut tokens = Vec::new();
    let chars: Vec<char> = text.chars().collect();
    let mut i = 0;
    while i < chars.len() {
        let c = chars[i];
        i += 1;
        tokens.push(match c {
            ' ' | '\t' | '\n' | '\r' => continue,
            '!' => Token::Not,
            '\'' => Token::Tick,
            '&' | '*' => Token::And,
            '|' | '+' => Token::Or,
            '^' => Token::Xor,
            '(' => Token::Open,
            ')' => Token::Close,
            c if c.is_ascii_alphanumeric() || c == '_' => {
                let start = i - 1;
                while i < chars.len()
                    && (chars[i].is_ascii_alphanumeric()
                        || matches!(chars[i], '_' | '[' | ']' | '.'))
                {
                    i += 1;
                }
                let name: String = chars[start..i].iter().collect();
                match name.as_str() {
                    "0" => Token::Const(false),
                    "1" => Token::Const(true),
                    _ => Token::Var(name),
                }
            }
            other => return Err(format!("unexpected character `{other}`")),
        });
    }
    Ok(tokens)
}

struct ExprParser {
    tokens: Vec<Token>,
    pos: usize,
}

impl ExprParser {
    fn peek(&self) -> Option<&Token> {
        self.tokens.get(self.pos)
    }

    fn or(&mut self) -> Result<BoolExpr, String> {
        let mut left = self.and()?;
        while self.peek() == Some(&Token::Or) {
            self.pos += 1;
            left = BoolExpr::Or(Box::new(left), Box::new(self.and()?));
        }
        Ok(left)
    }

    fn and(&mut self) -> Result<BoolExpr, String> {
        let mut left = self.xor()?;
        loop {
            match self.peek() {
                Some(Token::And) => self.pos += 1,
                // Two operands side by side are ANDed
                Some(Token::Var(_) | Token::Const(_) | Token::Not | Token::Open) => {}
                _ => return Ok(left),
            }
            left = BoolExpr::And(Box::new(left), Box::new(self.xor()?));
        }
    }

    fn xor(&mut self) -> Result<BoolExpr, String> {
        let mut left = self.unary()?;
        while self.peek() == Some(&Token::Xor) {
            self.pos += 1;
            left = BoolExpr::Xor(Box::new(left), Box::new(self.unary()?));
        }
        Ok(left)
    }

    fn unary(&mut self) -> Result<BoolExpr, String> {
        let mut expr = match self.tokens.get(self.pos).cloned() {
            Some(Token::Not) => {
                self.pos += 1;
                BoolExpr::Not(Box::new(self.unary()?))
            }
            Some(Token::Open) => {
                self.pos += 1;
                let inner = self.or()?;
                if self.peek() != Some(&Token::Close) {
                    return Err("missing `)`".to_string());
                }
                self.pos += 1;
                inner
            }
            Some(Token::Var(name)) => {
                self.pos += 1;
                BoolExpr::Var(name)
            }
            Some(Token::Const(value)) => {
                self.pos += 1;
                BoolExpr::Const(value)
            }
            Some(other) => return Err(format!("unexpected {other:?}")),
            None => return Err("the expression ends early".to_string()),
        };
        while self.peek() == Some(&Token::Tick) {
            self.pos += 1;
            expr = BoolExpr::Not(Box::new(expr));
        }
        Ok(expr)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn table(text: &str, vars: &[&str]) -> u64 {
        BoolExpr::parse(text).unwrap().truth_table(vars).unwrap()
    }

    #[test]
    fn evaluates_the_operators() {
        assert_eq!(table("!A", &["A"]), 0b01);
        assert_eq!(table("A'", &["A"]), 0b01);
        assert_eq!(table("A&B", &["A", "B"]), 0b1000);
        assert_eq!(table("A*B", &["A", "B"]), 0b1000);
        assert_eq!(table("A B", &["A", "B"]), 0b1000);
        assert_eq!(table("A|B", &["A", "B"]), 0b1110);
        assert_eq!(table("A+B", &["A", "B"]), 0b1110);
        assert_eq!(table("A^B", &["A", "B"]), 0b0110);
        assert_eq!(table("1", &[]), 1);
        assert_eq!(table("0", &[]), 0);
    }

    #[test]
    fn not_binds_before_xor_before_and_before_or() {
        // A | B & C  is  A | (B & C)
        assert_eq!(
            table("A|B&C", &["A", "B", "C"]),
            table("A|(B&C)", &["A", "B", "C"])
        );
        // A & B ^ C  is  A & (B ^ C)
        assert_eq!(
            table("A&B^C", &["A", "B", "C"]),
            table("A&(B^C)", &["A", "B", "C"])
        );
        // !A & B  is  (!A) & B
        assert_eq!(table("!A&B", &["A", "B"]), 0b0100);
        // (A B)' is NAND
        assert_eq!(table("(A B)'", &["A", "B"]), 0b0111);
    }

    #[test]
    fn reads_the_forms_the_sky130_library_uses() {
        // sky130_fd_sc_hd__a21oi_1
        assert_eq!(
            table("(!A1&!B1) | (!A2&!B1)", &["A1", "A2", "B1"]),
            table("!((A1&A2)|B1)", &["A1", "A2", "B1"])
        );
        // sky130_fd_sc_hd__mux2_1
        assert_eq!(table("(A0&!S) | (A1&S)", &["S", "A0", "A1"]), 0b1110_0100);
    }

    #[test]
    fn rejects_bad_expressions() {
        assert!(BoolExpr::parse("A &").is_err());
        assert!(BoolExpr::parse("(A").is_err());
        assert!(BoolExpr::parse("A ) B").is_err());
        assert!(BoolExpr::parse("A # B").is_err());
        assert!(BoolExpr::parse("A").unwrap().truth_table(&["B"]).is_err());
    }
}
