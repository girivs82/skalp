//! Liberty syntax: groups, simple attributes and complex attributes
//!
//! A Liberty file is one `library (name) { ... }` group. A group holds
//! three kinds of statement:
//!
//! ```text
//! area : 3.75;                      // simple attribute
//! index_1 ("0.01, 0.02, 0.04");     // complex attribute
//! pin (A) { direction : input; }    // group, with arguments and a body
//! ```
//!
//! The parser keeps every statement, in file order, without interpreting
//! it: what a `pin` or an `ff` means is for the reader of the tree.

use std::fmt;

/// The value of an attribute
#[derive(Debug, Clone, PartialEq)]
pub enum Value {
    /// `name : value;` — the value's text, without quotes
    Simple(String),
    /// `name (a, b, c);` — each argument's text, without quotes
    Complex(Vec<String>),
}

/// A Liberty group: `kind (args) { attributes and groups }`
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Group {
    /// The group's keyword (`library`, `cell`, `pin`, `timing`, ...)
    pub kind: String,
    /// The arguments in its parentheses, without quotes
    pub args: Vec<String>,
    /// Its attributes, in file order
    pub attributes: Vec<(String, Value)>,
    /// The groups inside it, in file order
    pub groups: Vec<Group>,
}

impl Group {
    /// The group's first argument: its name, for a cell or a pin
    pub fn name(&self) -> &str {
        self.args.first().map(String::as_str).unwrap_or("")
    }

    /// The value of a simple attribute
    pub fn simple(&self, name: &str) -> Option<&str> {
        self.attributes.iter().find_map(|(n, v)| match v {
            Value::Simple(s) if n == name => Some(s.as_str()),
            _ => None,
        })
    }

    /// The value of a simple attribute, as a number
    pub fn number(&self, name: &str) -> Option<f64> {
        self.simple(name).and_then(|s| s.trim().parse().ok())
    }

    /// The arguments of a complex attribute
    pub fn complex(&self, name: &str) -> Option<&[String]> {
        self.attributes.iter().find_map(|(n, v)| match v {
            Value::Complex(args) if n == name => Some(args.as_slice()),
            _ => None,
        })
    }

    /// The groups of one kind inside this one
    pub fn groups_of<'a>(&'a self, kind: &'a str) -> impl Iterator<Item = &'a Group> + 'a {
        self.groups.iter().filter(move |g| g.kind == kind)
    }

    /// The first group of one kind inside this one
    pub fn group(&self, kind: &str) -> Option<&Group> {
        self.groups.iter().find(|g| g.kind == kind)
    }
}

/// A syntax error in a Liberty file
#[derive(Debug, Clone, PartialEq)]
pub struct LibertyParseError {
    /// What was wrong
    pub message: String,
    /// Line of the error, from 1
    pub line: usize,
}

impl fmt::Display for LibertyParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "Liberty syntax error at line {}: {}",
            self.line, self.message
        )
    }
}

impl std::error::Error for LibertyParseError {}

/// Parse a Liberty file into its top-level `library` group
pub fn parse_liberty(text: &str) -> Result<Group, LibertyParseError> {
    let mut parser = Parser {
        bytes: text.as_bytes(),
        pos: 0,
        line: 1,
    };
    parser.skip_blank();
    let name = parser.word()?;
    parser.skip_blank();
    if !parser.eat(b'(') {
        return Err(parser.error("expected `(` after the top-level group's keyword"));
    }
    let args = parser.arguments()?;
    parser.skip_blank();
    if !parser.eat(b'{') {
        return Err(parser.error("expected `{` to open the top-level group"));
    }
    let group = parser.group_body(name, args)?;
    parser.skip_blank();
    if parser.pos < parser.bytes.len() {
        return Err(parser.error("text after the end of the top-level group"));
    }
    Ok(group)
}

struct Parser<'a> {
    bytes: &'a [u8],
    pos: usize,
    line: usize,
}

impl<'a> Parser<'a> {
    fn error(&self, message: &str) -> LibertyParseError {
        LibertyParseError {
            message: message.to_string(),
            line: self.line,
        }
    }

    fn peek(&self) -> Option<u8> {
        self.bytes.get(self.pos).copied()
    }

    fn eat(&mut self, byte: u8) -> bool {
        if self.peek() == Some(byte) {
            self.pos += 1;
            true
        } else {
            false
        }
    }

    /// Text of the input between two byte offsets. Offsets are always at
    /// ASCII delimiters, so the slice is valid UTF-8 whenever the file is.
    fn text(&self, start: usize, end: usize) -> String {
        String::from_utf8_lossy(&self.bytes[start..end]).into_owned()
    }

    /// Skip spaces, newlines, comments and line continuations
    fn skip_blank(&mut self) {
        self.skip(true);
    }

    /// Skip spaces, comments and line continuations, but stop at a newline
    fn skip_in_line(&mut self) {
        self.skip(false);
    }

    fn skip(&mut self, newlines: bool) {
        while let Some(byte) = self.peek() {
            match byte {
                b'\n' if newlines => {
                    self.line += 1;
                    self.pos += 1;
                }
                b' ' | b'\t' | b'\r' => self.pos += 1,
                // A backslash at the end of a line continues the statement
                b'\\' if matches!(self.bytes.get(self.pos + 1), Some(b'\n' | b'\r')) => {
                    self.pos += 1;
                    self.eat(b'\r');
                    if self.eat(b'\n') {
                        self.line += 1;
                    }
                }
                b'/' if self.bytes.get(self.pos + 1) == Some(&b'*') => {
                    self.pos += 2;
                    while self.pos < self.bytes.len()
                        && !(self.bytes[self.pos] == b'*'
                            && self.bytes.get(self.pos + 1) == Some(&b'/'))
                    {
                        if self.bytes[self.pos] == b'\n' {
                            self.line += 1;
                        }
                        self.pos += 1;
                    }
                    self.pos = (self.pos + 2).min(self.bytes.len());
                }
                b'/' if self.bytes.get(self.pos + 1) == Some(&b'/') => {
                    while !matches!(self.peek(), None | Some(b'\n')) {
                        self.pos += 1;
                    }
                }
                _ => break,
            }
        }
    }

    /// A statement's keyword
    fn word(&mut self) -> Result<String, LibertyParseError> {
        let start = self.pos;
        while let Some(byte) = self.peek() {
            if byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'.' | b'-' | b'+') {
                self.pos += 1;
            } else {
                break;
            }
        }
        if start == self.pos {
            return Err(self.error("expected an attribute or group name"));
        }
        Ok(self.text(start, self.pos))
    }

    /// A quoted string, after its opening quote; a backslash-newline inside
    /// it joins two lines, as in a table's `values`
    fn quoted(&mut self) -> Result<String, LibertyParseError> {
        let mut out = Vec::new();
        loop {
            match self.peek() {
                None => return Err(self.error("unterminated string")),
                Some(b'"') => {
                    self.pos += 1;
                    break;
                }
                Some(b'\\') => {
                    self.pos += 1;
                    match self.peek() {
                        Some(b'\r') | Some(b'\n') => {
                            self.eat(b'\r');
                            if self.eat(b'\n') {
                                self.line += 1;
                            }
                        }
                        Some(other) => {
                            out.push(other);
                            self.pos += 1;
                        }
                        None => {}
                    }
                }
                Some(byte) => {
                    if byte == b'\n' {
                        self.line += 1;
                    }
                    out.push(byte);
                    self.pos += 1;
                }
            }
        }
        Ok(String::from_utf8_lossy(&out).into_owned())
    }

    /// The comma-separated arguments of a group or complex attribute, after
    /// its opening parenthesis, through its closing one
    fn arguments(&mut self) -> Result<Vec<String>, LibertyParseError> {
        let mut args = Vec::new();
        loop {
            self.skip_blank();
            match self.peek() {
                None => return Err(self.error("unterminated argument list")),
                Some(b')') => {
                    self.pos += 1;
                    break;
                }
                Some(b',') => self.pos += 1,
                Some(b'"') => {
                    self.pos += 1;
                    args.push(self.quoted()?);
                }
                Some(_) => {
                    let start = self.pos;
                    while !matches!(
                        self.peek(),
                        None | Some(b',' | b')' | b'\n' | b' ' | b'\t' | b'\r')
                    ) {
                        self.pos += 1;
                    }
                    args.push(self.text(start, self.pos));
                }
            }
        }
        Ok(args)
    }

    /// A simple attribute's value, after its colon, through its semicolon
    /// (or the end of the line, in files that leave the semicolon out)
    fn simple_value(&mut self) -> Result<String, LibertyParseError> {
        self.skip_in_line();
        let value = if self.eat(b'"') {
            self.quoted()?
        } else {
            let start = self.pos;
            while !matches!(self.peek(), None | Some(b';' | b'\n' | b'}')) {
                self.pos += 1;
            }
            self.text(start, self.pos).trim().to_string()
        };
        self.skip_in_line();
        self.eat(b';');
        Ok(value)
    }

    /// The statements of a group, after its opening brace, through its
    /// closing one
    fn group_body(&mut self, kind: String, args: Vec<String>) -> Result<Group, LibertyParseError> {
        let mut group = Group {
            kind,
            args,
            ..Group::default()
        };
        loop {
            self.skip_blank();
            match self.peek() {
                None => {
                    return Err(self.error(&format!("the `{}` group is never closed", group.kind)))
                }
                Some(b'}') => {
                    self.pos += 1;
                    return Ok(group);
                }
                Some(b';') => {
                    self.pos += 1;
                    continue;
                }
                _ => {}
            }
            let name = self.word()?;
            self.skip_in_line();
            if self.eat(b':') {
                let value = self.simple_value()?;
                group.attributes.push((name, Value::Simple(value)));
            } else if self.eat(b'(') {
                let args = self.arguments()?;
                self.skip_blank();
                if self.eat(b'{') {
                    group.groups.push(self.group_body(name, args)?);
                } else {
                    self.eat(b';');
                    group.attributes.push((name, Value::Complex(args)));
                }
            } else {
                return Err(self.error(&format!("expected `:` or `(` after `{name}`")));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_groups_and_both_kinds_of_attribute() {
        let lib = parse_liberty(
            r#"/* a comment */
            library ("demo") {
                time_unit : "1ns";
                capacitive_load_unit (1.0, "pf");
                cell ("inv_1") {
                    area : 3.75;
                    pin ("Y") {
                        direction : "output";
                        function : "!A";
                        timing () {
                            related_pin : "A";
                            cell_rise ("tmpl") {
                                index_1 ("0.01, 0.02");
                                values ("0.1, 0.2", \
                                        "0.3, 0.4");
                            }
                        }
                    }
                }
            }"#,
        )
        .unwrap();
        assert_eq!(lib.kind, "library");
        assert_eq!(lib.name(), "demo");
        assert_eq!(lib.simple("time_unit"), Some("1ns"));
        assert_eq!(
            lib.complex("capacitive_load_unit"),
            Some(&["1.0".to_string(), "pf".to_string()][..])
        );
        let cell = lib.group("cell").unwrap();
        assert_eq!(cell.number("area"), Some(3.75));
        let pin = cell.group("pin").unwrap();
        assert_eq!(pin.simple("function"), Some("!A"));
        let table = pin.group("timing").unwrap().group("cell_rise").unwrap();
        assert_eq!(table.name(), "tmpl");
        assert_eq!(
            table.complex("values"),
            Some(&["0.1, 0.2".to_string(), "0.3, 0.4".to_string()][..])
        );
    }

    #[test]
    fn accepts_unquoted_names_and_missing_semicolons() {
        let lib = parse_liberty(
            "library (demo) {\n  delay_model : table_lookup\n  cell (buf) { area : 1 }\n}\n",
        )
        .unwrap();
        assert_eq!(lib.name(), "demo");
        assert_eq!(lib.simple("delay_model"), Some("table_lookup"));
        assert_eq!(lib.group("cell").unwrap().number("area"), Some(1.0));
    }

    #[test]
    fn reports_the_line_of_an_unclosed_group() {
        let err = parse_liberty("library (demo) {\n  cell (a) {\n    area : 1;\n").unwrap_err();
        assert_eq!(err.line, 4);
        assert!(err.message.contains("never closed"), "{}", err.message);
    }
}
