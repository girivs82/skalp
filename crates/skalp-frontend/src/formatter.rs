//! Skalp source formatter using Wadler-Lindig pretty-printing
//!
//! Architecture: source -> rowan CST -> Doc IR -> layout -> formatted string
//!
//! The formatter walks the lossless concrete syntax tree produced by the parser,
//! builds an intermediate pretty-printing document (Doc), and then uses the
//! Wadler-Lindig algorithm to lay out the document within a configurable line width.

mod wrap;

use crate::parse;
use crate::syntax::{SyntaxElement, SyntaxKind, SyntaxNode, SyntaxToken};
use anyhow::Result;

// ============================================================================
// Configuration
// ============================================================================

/// Formatting options
pub struct FormatOptions {
    /// The width lines are wrapped to (default: 100). A line with nowhere
    /// to break stays longer.
    pub line_width: usize,
    /// Indentation width in spaces (default: 4)
    pub indent_width: i32,
}

impl Default for FormatOptions {
    fn default() -> Self {
        Self {
            line_width: 100,
            indent_width: 4,
        }
    }
}

// ============================================================================
// Pretty-printer document IR
// ============================================================================

#[derive(Clone, Debug)]
enum Doc {
    Nil,
    Text(String),
    /// A `//` comment: whatever comes next starts on a new line, or the
    /// comment would swallow it
    /// The flag is set for a comment that follows code on its line: such
    /// comments on neighbouring lines are brought to one column.
    LineComment(String, bool),
    HardLine,
    /// A line break inside a statement, where its author or the wrapping put
    /// one: unlike `HardLine` it does not start a statement
    ContinuationLine,
    /// The line break before a comment that follows a statement: back at
    /// the indentation of the last line that started one, however deep in
    /// continuations the comment was found
    StatementLine,
    Line,
    LineOrEmpty,
    Concat(Vec<Doc>),
    Nest(i32, Box<Doc>),
    Group(Box<Doc>),
}

fn nil() -> Doc {
    Doc::Nil
}

fn text(s: impl Into<String>) -> Doc {
    let s = s.into();
    if s.is_empty() {
        Doc::Nil
    } else {
        Doc::Text(s)
    }
}

fn hardline() -> Doc {
    Doc::HardLine
}

fn continuation_line() -> Doc {
    Doc::ContinuationLine
}

fn statement_line() -> Doc {
    Doc::StatementLine
}

fn line() -> Doc {
    Doc::Line
}

fn line_or_empty() -> Doc {
    Doc::LineOrEmpty
}

fn nest(indent: i32, doc: Doc) -> Doc {
    if matches!(doc, Doc::Nil) {
        return Doc::Nil;
    }
    Doc::Nest(indent, Box::new(doc))
}

fn group(doc: Doc) -> Doc {
    Doc::Group(Box::new(doc))
}

fn concat(docs: Vec<Doc>) -> Doc {
    let mut flat = Vec::new();
    for d in docs {
        match d {
            Doc::Nil => {}
            Doc::Concat(inner) => flat.extend(inner),
            other => flat.push(other),
        }
    }
    match flat.len() {
        0 => Doc::Nil,
        1 => flat.into_iter().next().unwrap(),
        _ => Doc::Concat(flat),
    }
}

fn intersperse(sep: Doc, docs: Vec<Doc>) -> Doc {
    let mut result = Vec::new();
    for (i, d) in docs.into_iter().enumerate() {
        if i > 0 {
            result.push(sep.clone());
        }
        result.push(d);
    }
    concat(result)
}

fn space() -> Doc {
    text(" ")
}

// ============================================================================
// Layout algorithm (Wadler-Lindig)
// ============================================================================

#[derive(Clone, Copy, PartialEq)]
enum Mode {
    Flat,
    Break,
}

fn layout(width: usize, doc: &Doc) -> String {
    let mut output = String::new();
    let mut column: usize = 0;
    let mut stack: Vec<(i32, Mode, &Doc)> = vec![(0, Mode::Break, doc)];
    // Set after a `//` comment until the line ends
    let mut line_must_end = false;
    // The indentation of the last line that started a statement
    let mut statement_indent = 0usize;

    while let Some((indent, mode, doc)) = stack.pop() {
        match doc {
            Doc::Nil => {}
            Doc::Text(s) | Doc::LineComment(s, _) => {
                if s.is_empty() {
                    continue;
                }
                if !line_must_end && matches!(doc, Doc::LineComment(_, true)) {
                    output.push(COMMENT_COLUMN);
                }
                if line_must_end {
                    trim_line_end(&mut output);
                    output.push('\n');
                    let spaces = indent.max(0) as usize;
                    for _ in 0..spaces {
                        output.push(' ');
                    }
                    column = spaces;
                }
                output.push_str(s);
                column += s.len();
                line_must_end = matches!(doc, Doc::LineComment(..));
            }
            Doc::HardLine | Doc::ContinuationLine | Doc::StatementLine => {
                line_must_end = false;
                trim_line_end(&mut output);
                output.push('\n');
                let spaces = match doc {
                    Doc::StatementLine => statement_indent,
                    _ => indent.max(0) as usize,
                };
                if matches!(doc, Doc::HardLine) {
                    statement_indent = spaces;
                }
                for _ in 0..spaces {
                    output.push(' ');
                }
                column = spaces;
            }
            Doc::Line => {
                if mode == Mode::Flat {
                    if !line_must_end {
                        output.push(' ');
                        column += 1;
                    }
                } else {
                    line_must_end = false;
                    trim_line_end(&mut output);
                    output.push('\n');
                    let spaces = indent.max(0) as usize;
                    for _ in 0..spaces {
                        output.push(' ');
                    }
                    column = spaces;
                }
            }
            Doc::LineOrEmpty => {
                if mode != Mode::Flat {
                    line_must_end = false;
                    trim_line_end(&mut output);
                    output.push('\n');
                    let spaces = indent.max(0) as usize;
                    for _ in 0..spaces {
                        output.push(' ');
                    }
                    column = spaces;
                }
            }
            Doc::Concat(docs) => {
                for d in docs.iter().rev() {
                    stack.push((indent, mode, d));
                }
            }
            Doc::Nest(n, inner) => {
                stack.push((indent + n, mode, inner));
            }
            Doc::Group(inner) => {
                if fits(width as i32 - column as i32, &[(indent, Mode::Flat, inner)]) {
                    stack.push((indent, Mode::Flat, inner));
                } else {
                    stack.push((indent, Mode::Break, inner));
                }
            }
        }
    }
    align_trailing_comments(&output)
}

/// Marks, in the laid-out text, where a comment that trails code begins
const COMMENT_COLUMN: char = '\u{E000}';

/// A line much longer than its neighbours keeps its comment next to it
/// instead of pushing all of theirs out
const COMMENT_COLUMN_REACH: usize = 30;

/// Bring the comments that trail code on consecutive lines of one
/// indentation to one column, and take the marks out.
fn align_trailing_comments(laid_out: &str) -> String {
    if !laid_out.contains(COMMENT_COLUMN) {
        return laid_out.to_string();
    }
    // (code, comment) of a line with a trailing comment
    let split = |line: &str| -> Option<(String, String)> {
        let (code, comment) = line.split_once(COMMENT_COLUMN)?;
        // A comment that ended up alone on its line has no column to take
        if code.trim().is_empty() {
            return None;
        }
        Some((code.trim_end().to_string(), comment.to_string()))
    };
    let indent_of = |line: &str| line.len() - line.trim_start_matches(' ').len();
    let width = |code: &str| code.chars().count();

    let lines: Vec<&str> = laid_out.split('\n').collect();
    let mut result: Vec<String> = Vec::with_capacity(lines.len());
    let mut i = 0;
    while i < lines.len() {
        let Some(first) = split(lines[i]) else {
            result.push(lines[i].replace(COMMENT_COLUMN, ""));
            i += 1;
            continue;
        };
        let mut run = vec![first];
        while let Some(next) = lines.get(i + run.len()) {
            match split(next) {
                Some(parts) if indent_of(next) == indent_of(lines[i]) => run.push(parts),
                _ => break,
            }
        }
        let shortest = run.iter().map(|(code, _)| width(code)).min().unwrap_or(0);
        let column = run
            .iter()
            .map(|(code, _)| width(code))
            .filter(|w| *w <= shortest + COMMENT_COLUMN_REACH)
            .max()
            .unwrap_or(shortest);
        for (code, comment) in &run {
            let padding = column.saturating_sub(width(code)) + 1;
            result.push(format!("{code}{}{comment}", " ".repeat(padding)));
        }
        i += run.len();
    }
    result.join("\n")
}

/// Drop the indentation a line was given when nothing followed it, so that
/// blank lines carry no spaces.
fn trim_line_end(output: &mut String) {
    let kept = output.trim_end_matches(' ').len();
    output.truncate(kept);
}

fn fits(mut remaining: i32, stack: &[(i32, Mode, &Doc)]) -> bool {
    let mut work: Vec<(i32, Mode, &Doc)> = stack.to_vec();
    while remaining >= 0 {
        let Some((indent, mode, doc)) = work.pop() else {
            return true;
        };
        match doc {
            Doc::Nil => {}
            Doc::Text(s) => remaining -= s.len() as i32,
            // A group with a line comment inside cannot be laid out flat
            Doc::LineComment(..) if mode == Mode::Flat => return false,
            Doc::LineComment(s, _) => remaining -= s.len() as i32,
            Doc::HardLine | Doc::ContinuationLine | Doc::StatementLine => return true,
            Doc::Line => {
                if mode == Mode::Flat {
                    remaining -= 1;
                } else {
                    return true;
                }
            }
            Doc::LineOrEmpty => {
                if mode != Mode::Flat {
                    return true;
                }
            }
            Doc::Concat(docs) => {
                for d in docs.iter().rev() {
                    work.push((indent, mode, d));
                }
            }
            Doc::Nest(n, inner) => {
                work.push((indent + n, mode, inner));
            }
            Doc::Group(inner) => {
                work.push((indent, Mode::Flat, inner));
            }
        }
    }
    false
}

// ============================================================================
// CST -> Doc conversion
// ============================================================================

struct Formatter {
    options: FormatOptions,
    depth: std::cell::Cell<usize>,
    /// Set of byte offsets (in the stripped CST) of comments that are standalone
    /// (on their own line in the original source, with only whitespace before them).
    standalone_comments: std::collections::HashSet<usize>,
    /// Off when the source itself holds the character that marks a
    /// comment's column in the layout
    aligns_comments: bool,
}

const MAX_FORMAT_DEPTH: usize = 128;

impl Formatter {
    fn new(options: FormatOptions, root: &SyntaxNode, original_source: &str) -> Self {
        let standalone_comments = Self::classify_comments(root, original_source);
        Self {
            options,
            depth: std::cell::Cell::new(0),
            standalone_comments,
            aligns_comments: !original_source.contains(COMMENT_COLUMN),
        }
    }

    /// Walk the CST tokens in document order and match them against the original
    /// source (skipping whitespace) to determine which comments are standalone.
    fn classify_comments(root: &SyntaxNode, source: &str) -> std::collections::HashSet<usize> {
        let mut result = std::collections::HashSet::new();
        let mut src_pos: usize = 0;

        fn visit(
            node: &SyntaxNode,
            source: &str,
            src_pos: &mut usize,
            result: &mut std::collections::HashSet<usize>,
        ) {
            for child in node.children_with_tokens() {
                match child {
                    SyntaxElement::Token(t) => {
                        let token_text = t.text();
                        // Skip whitespace in original source to find this token
                        while *src_pos < source.len() {
                            let remaining = &source[*src_pos..];
                            if remaining.starts_with(token_text) {
                                break;
                            }
                            // Advance past one character of whitespace
                            if let Some(ch) = remaining.chars().next() {
                                if ch.is_whitespace() {
                                    *src_pos += ch.len_utf8();
                                } else {
                                    // Unexpected non-whitespace; bail
                                    break;
                                }
                            } else {
                                break;
                            }
                        }

                        if t.kind() == SyntaxKind::Comment {
                            // Check if this line (up to src_pos) has only whitespace before //
                            let line_start = source[..*src_pos].rfind('\n').map_or(0, |p| p + 1);
                            let before = &source[line_start..*src_pos];
                            if before.chars().all(|c| c.is_whitespace()) {
                                let stripped_offset: usize = t.text_range().start().into();
                                result.insert(stripped_offset);
                            }
                        }

                        *src_pos += token_text.len();
                    }
                    SyntaxElement::Node(n) => visit(&n, source, src_pos, result),
                }
            }
        }

        visit(root, source, &mut src_pos, &mut result);
        result
    }

    fn format_node(&self, node: &SyntaxNode) -> Doc {
        let d = self.depth.get();
        if d >= MAX_FORMAT_DEPTH {
            return text(node.text().to_string());
        }
        self.depth.set(d + 1);
        let result = self.format_node_inner(node);
        self.depth.set(d);
        result
    }

    fn format_node_inner(&self, node: &SyntaxNode) -> Doc {
        use SyntaxKind::*;
        match node.kind() {
            SourceFile => self.fmt_source_file(node),

            EntityDecl => self.fmt_braced_block_with_body(node),
            ImplBlock => self.fmt_impl_block(node),
            StructDecl | EnumDecl | UnionDecl => self.fmt_braced_block_with_body(node),
            TraitDef | TraitImpl => self.fmt_braced_block_with_body(node),
            ModuleDecl | ProtocolDecl => self.fmt_braced_block_with_body(node),
            FunctionDecl => self.fmt_with_bodies(node),
            TypeAlias | DistinctTypeDecl | UseDecl => self.fmt_inline(node),

            // Entity/struct/enum inner lists (no braces on them)
            PortList | StructFieldList | UnionFieldList | EnumVariantList => {
                self.fmt_item_lines(node)
            }

            PortDecl | PortDirection => self.fmt_inline(node),
            GenericParamList | ArgList => self.fmt_angle_bracket_list(node),
            AttributeList => self.fmt_attribute_list(node),
            Attribute => self.fmt_inline(node),

            EventBlock => self.fmt_with_bodies(node),
            SignalDecl | VariableDecl | ConstantDecl => self.fmt_inline(node),

            IfStmt | MatchStmt | ForStmt => self.fmt_with_bodies(node),
            BlockStmt => self.fmt_block_stmt(node),
            LetStmt | AssignmentStmt | ExprStmt | ReturnStmt | FlowStmt | BarrierStmt => {
                self.fmt_inline(node)
            }

            GenerateForStmt | GenerateIfStmt | GenerateMatchStmt => self.fmt_with_bodies(node),

            MatchArmList => self.fmt_item_lines(node),
            MatchArm => self.fmt_with_bodies(node),

            MatchExpr => self.fmt_with_bodies(node),
            // `if c { a } else { b }` on one line stays there; written over
            // several lines it keeps one statement per line
            IfExpr => self.fmt_with_bodies(node),
            // Connections stay on the lines their author gave them: one
            // each, several of a kind together, or all on the instance's
            InstanceDecl => self.fmt_inline(node),

            ConnectionList => self.fmt_inline(node),
            TraitItemList => self.fmt_item_lines(node),

            SafetyGoalDecl | SafetyEntityDecl | SafetyTraitDecl | FmeaTraitDecl | HsiTraitDecl
            | FmedaLibraryDecl | FormalBlock | CovergroupDecl => {
                self.fmt_braced_block_with_body(node)
            }

            GlobalConstraintBlock
            | PhysicalConstraintBlock
            | TimingConstraintBlock
            | BankBlock
            | FloorplanBlock
            | RegionBlock
            | IoDefaultsBlock
            | GroupBlock
            | BoardDecl => self.fmt_constraint_block(node),

            AssertStmt | PropertyStmt | CoverStmt | SequenceStmt | AssumeStmt | ExpectStmt
            | ProveStmt | AssumeMacroStmt | CoverMacroStmt => self.fmt_inline(node),

            _ => self.fmt_inline(node),
        }
    }

    // ========================================================================
    // Helpers
    // ========================================================================

    fn children(&self, node: &SyntaxNode) -> Vec<SyntaxElement> {
        node.children_with_tokens()
            .filter(|child| !matches!(child.kind(), SyntaxKind::Whitespace))
            // An empty node (the parameter list of `f()`) has nothing to print
            .filter(|child| !child.text_range().is_empty())
            .collect()
    }

    fn fmt_token(&self, token: &SyntaxToken) -> Doc {
        if token.kind() == SyntaxKind::Comment {
            let comment = token.text().trim_end();
            if comment.starts_with("//") {
                let trails_code = self.aligns_comments && !self.comment_on_own_line(token);
                return Doc::LineComment(comment.to_string(), trails_code);
            }
            return text(comment);
        }
        text(token.text().to_string())
    }

    fn fmt_element(&self, elem: &SyntaxElement) -> Doc {
        match elem {
            SyntaxElement::Token(t) => self.fmt_token(t),
            SyntaxElement::Node(n) => self.format_node(n),
        }
    }

    fn last_token_kind(elem: &SyntaxElement) -> Option<SyntaxKind> {
        match elem {
            SyntaxElement::Token(t) => Some(t.kind()),
            SyntaxElement::Node(n) => n.last_token().map(|t| t.kind()),
        }
    }

    fn first_token_kind(elem: &SyntaxElement) -> Option<SyntaxKind> {
        match elem {
            SyntaxElement::Token(t) => Some(t.kind()),
            SyntaxElement::Node(n) => n.first_token().map(|t| t.kind()),
        }
    }

    /// Check if an ImplBlock node contains only ImplKw (parser split bug)
    fn is_impl_only_keyword(children: &[SyntaxElement]) -> bool {
        children.len() == 1 && children[0].kind() == SyntaxKind::ImplKw
    }

    /// Space decision that considers element kinds (not just token kinds).
    /// Suppresses space before GenericParamList/ArgList (angle brackets attached to name).
    fn should_space_between(left: &SyntaxElement, right: &SyntaxElement) -> bool {
        // No space before angle-bracket lists (generics: Adder<WIDTH>)
        if matches!(
            right.kind(),
            SyntaxKind::GenericParamList | SyntaxKind::ArgList
        ) {
            return false;
        }

        if let Some(decided) = Self::spacing_from_context(left, right) {
            return decided;
        }

        if let (Some(l), Some(r)) = (Self::last_token_kind(left), Self::first_token_kind(right)) {
            needs_space_between(l, r)
        } else {
            true
        }
    }

    fn last_token(elem: &SyntaxElement) -> Option<SyntaxToken> {
        match elem {
            SyntaxElement::Token(t) => Some(t.clone()),
            SyntaxElement::Node(n) => n.last_token(),
        }
    }

    fn first_token(elem: &SyntaxElement) -> Option<SyntaxToken> {
        match elem {
            SyntaxElement::Token(t) => Some(t.clone()),
            SyntaxElement::Node(n) => n.first_token(),
        }
    }

    /// Spacing that the two token kinds alone cannot decide, because the same
    /// tokens mean something else elsewhere: a number and its unit (`200MHz`,
    /// `0.5ns`, `20%`), the clock domain of a type (`clock<'clk>`,
    /// `bit[8]<'clk>`), and the colon of a `key: value` pair.
    fn spacing_from_context(left: &SyntaxElement, right: &SyntaxElement) -> Option<bool> {
        use SyntaxKind::*;
        let l = Self::last_token(left)?;
        let r = Self::first_token(right)?;
        let parent_kind = |token: &SyntaxToken| token.parent().map(|p| p.kind());
        let in_type = |token: &SyntaxToken| {
            matches!(
                parent_kind(token),
                Some(
                    ClockType
                        | ResetType
                        | BitType
                        | NatType
                        | IntType
                        | LogicType
                        | StreamType
                        | WidthSpec
                )
            )
        };

        // A unit written against its number stays against it. `%` is also the
        // remainder operator, so it is a unit only where a constraint value
        // is expected.
        let touching = l.text_range().end() == r.text_range().start();
        if touching && matches!(l.kind(), IntLiteral | FloatLiteral) {
            if r.kind() == Ident || r.kind().is_keyword() {
                return Some(false);
            }
            if r.kind() == Percent
                && matches!(
                    parent_kind(&r),
                    Some(ConstraintPair | ConstraintTuple | IntentValue | GenericParam)
                )
            {
                return Some(false);
            }
        }

        // Angle brackets directly in a type node hold its clock domain or its
        // width (`bit<'clk>`, `bit<8>`); they are not comparisons.
        if (matches!(r.kind(), Lt | Gt) && in_type(&r)) || (l.kind() == Lt && in_type(&l)) {
            return Some(false);
        }

        // `key: value`, whatever the value starts with (a string, a number,
        // a lifetime, a bracket).
        if l.kind() == Colon
            && matches!(
                parent_kind(&l),
                Some(
                    ConstraintPair
                        | DeviceSpec
                        | BoardDevice
                        | GenericParam
                        | Parameter
                        | StructField
                        | StructFieldInit
                        | Connection
                        | PortDecl
                        | BoardPin
                        | SignalDecl
                        | VariableDecl
                        | ConstantDecl
                        | LetStmt
                )
            )
        {
            return Some(true);
        }

        // Concatenation and replication keep their braces tight: `{a, b}`,
        // `{4{x}}`
        // and so does the list of a `use`: `use a::{b, c}`
        let in_concat = |token: &SyntaxToken| {
            matches!(
                parent_kind(token),
                Some(ConcatExpr | ReplicateExpr | UseTree)
            )
        };
        if (l.kind() == LBrace && in_concat(&l)) || (r.kind() == RBrace && in_concat(&r)) {
            return Some(false);
        }
        if r.kind() == LBrace && parent_kind(&r) == Some(ReplicateExpr) {
            return Some(false);
        }

        // An attribute's arguments and a generic call's stay against the
        // name: `#[implements(Goal)]`, `sqrt<F>(x)`
        if r.kind() == LParen {
            let generic_call =
                l.kind() == Gt && matches!(parent_kind(&l), Some(GenericParamList | ArgList));
            if generic_call || matches!(parent_kind(&r), Some(IntentValue | Attribute)) {
                return Some(false);
            }
        }

        // `c ? a : b`
        if (l.kind() == Colon && parent_kind(&l) == Some(TernaryExpr))
            || (r.kind() == Colon && parent_kind(&r) == Some(TernaryExpr))
        {
            return Some(true);
        }

        None
    }

    /// Whether a block expression is statements followed by its value, each
    /// a node of its own that can take a line. (A value the parser left as
    /// loose pieces stays on one line.)
    fn is_statements_then_value(block: &SyntaxNode) -> bool {
        use SyntaxKind::*;
        let children: Vec<SyntaxElement> = block
            .children_with_tokens()
            .filter(|c| !matches!(c.kind(), Whitespace | Comment | Semicolon))
            .collect();
        let Some((_value, statements)) = children.split_last() else {
            return false;
        };
        statements.iter().all(|c| {
            matches!(
                c.kind(),
                SignalDecl
                    | VariableDecl
                    | ConstantDecl
                    | LetStmt
                    | AssignmentStmt
                    | IfStmt
                    | MatchStmt
                    | ForStmt
                    | InstanceDecl
                    | ExprStmt
            )
        })
    }

    /// Whether this element begins a line in the source
    fn starts_source_line(elem: &SyntaxElement) -> bool {
        let mut token = Self::first_token(elem).and_then(|t| t.prev_token());
        while let Some(t) = token {
            if t.kind() != SyntaxKind::Whitespace {
                return false;
            }
            if t.text().contains('\n') {
                return true;
            }
            token = t.prev_token();
        }
        false
    }

    /// Kinds that sit inside a statement: an operand chain, a call, a list
    fn is_expression_or_list(kind: SyntaxKind) -> bool {
        use SyntaxKind::*;
        matches!(
            kind,
            BinaryExpr
                | UnaryExpr
                | TernaryExpr
                | CallExpr
                | FieldExpr
                | IndexExpr
                | PathExpr
                | CastExpr
                | IfExpr
                | MatchExpr
                | RangeExpr
                | ArgList
                | ParameterList
                | ConnectionList
                | Connection
                | StructFieldInit
        )
    }

    fn is_closing(kind: SyntaxKind) -> bool {
        matches!(
            kind,
            SyntaxKind::RBrace | SyntaxKind::RParen | SyntaxKind::RBracket | SyntaxKind::Gt
        )
    }

    /// Whether a comment sits on the line directly above this element: it
    /// describes the element, so nothing comes between them.
    fn follows_its_comment(elem: &SyntaxElement) -> bool {
        let mut newlines = 0;
        let mut token = Self::first_token(elem).and_then(|t| t.prev_token());
        while let Some(t) = token {
            if t.kind() != SyntaxKind::Whitespace {
                return newlines == 1 && t.kind() == SyntaxKind::Comment;
            }
            newlines += t.text().matches('\n').count();
            token = t.prev_token();
        }
        false
    }

    /// Whether the source has an empty line between this element and the one
    /// before it. The first element after an opening brace never has one.
    fn blank_line_before(elem: &SyntaxElement) -> bool {
        let mut newlines = 0;
        let mut token = Self::first_token(elem).and_then(|t| t.prev_token());
        while let Some(t) = token {
            if t.kind() != SyntaxKind::Whitespace {
                return newlines >= 2 && t.kind() != SyntaxKind::LBrace;
            }
            newlines += t.text().matches('\n').count();
            token = t.prev_token();
        }
        false
    }

    /// Check if a comment token should be on its own line.
    /// Uses the pre-classified standalone_comments set.
    fn comment_on_own_line(&self, token: &SyntaxToken) -> bool {
        let offset: usize = token.text_range().start().into();
        self.standalone_comments.contains(&offset)
    }

    /// Emit the children after index `start`: what the parser attached to a
    /// node after its closing brace, typically the comments that follow it. A
    /// comment on a line of its own stays on one, with the empty line above it
    /// when it had one.
    fn emit_after_close(&self, children: &[SyntaxElement], start: usize, docs: &mut Vec<Doc>) {
        for child in children.iter().skip(start) {
            match child {
                SyntaxElement::Token(t)
                    if t.kind() == SyntaxKind::Comment && self.comment_on_own_line(t) =>
                {
                    if Self::blank_line_before(child) {
                        docs.push(statement_line());
                    }
                    docs.push(statement_line());
                    docs.push(self.fmt_token(t));
                }
                SyntaxElement::Token(t)
                    if matches!(t.kind(), SyntaxKind::Semicolon | SyntaxKind::Comma) =>
                {
                    docs.push(self.fmt_token(t));
                }
                _ => {
                    docs.push(space());
                    docs.push(self.fmt_element(child));
                }
            }
        }
    }

    /// One item per line. Separators (`,` `;`) stay on the item they follow,
    /// as does a comment that shared its line; the empty lines that group
    /// the items are kept; `pub` stays with what it makes public.
    fn fmt_lines(&self, items: &[SyntaxElement]) -> Doc {
        let mut docs = Vec::new();
        let mut prev: Option<&SyntaxElement> = None;
        for item in items {
            match item {
                SyntaxElement::Token(t)
                    if matches!(t.kind(), SyntaxKind::Semicolon | SyntaxKind::Comma)
                        && prev.is_some() =>
                {
                    docs.push(self.fmt_token(t));
                }
                SyntaxElement::Token(t)
                    if t.kind() == SyntaxKind::Comment
                        && prev.is_some()
                        && !self.comment_on_own_line(t) =>
                {
                    docs.push(space());
                    docs.push(self.fmt_token(t));
                }
                _ if prev.is_some_and(|p| p.kind() == SyntaxKind::Visibility) => {
                    docs.push(space());
                    docs.push(self.fmt_element(item));
                }
                _ => {
                    if prev.is_some() && Self::blank_line_before(item) {
                        docs.push(hardline());
                    }
                    docs.push(hardline());
                    docs.push(self.fmt_element(item));
                }
            }
            prev = Some(item);
        }
        concat(docs)
    }

    /// `{`, the items one per line, `}`
    fn fmt_braced_lines(&self, items: &[SyntaxElement]) -> Doc {
        if items.is_empty() {
            return text("{}");
        }
        // A comment on the line of the opening brace stays there
        if let Some(SyntaxElement::Token(t)) = items.first() {
            if t.kind() == SyntaxKind::Comment && !self.comment_on_own_line(t) {
                return concat(vec![
                    text("{"),
                    space(),
                    self.fmt_token(t),
                    nest(self.options.indent_width, self.fmt_lines(&items[1..])),
                    hardline(),
                    text("}"),
                ]);
            }
        }
        concat(vec![
            text("{"),
            nest(self.options.indent_width, self.fmt_lines(items)),
            hardline(),
            text("}"),
        ])
    }

    /// The `if` expression this one is the `else` branch of, as `else if ...`
    /// or `else { if ... }`
    fn else_chain_parent(node: &SyntaxNode) -> Option<SyntaxNode> {
        use SyntaxKind::*;
        if node.kind() != IfExpr {
            return None;
        }
        // Before the `if`: `else`, or `else {`
        let mut before = node.first_token()?.prev_token();
        let mut seen_brace = false;
        loop {
            let token = before?;
            match token.kind() {
                Whitespace | Comment => {}
                LBrace if !seen_brace => seen_brace = true,
                ElseKw => break,
                _ => return None,
            }
            before = token.prev_token();
        }
        let parent = node.parent()?;
        let parent = if parent.kind() == BlockExpr {
            parent.parent()?
        } else {
            parent
        };
        (parent.kind() == IfExpr).then_some(parent)
    }

    /// Whether this `if` expression is a later link of an `else` chain that
    /// has already been broken over lines: the chain's first `if` then holds
    /// the continuation every link is indented by, and the links stay level.
    fn continues_else_chain(node: &SyntaxNode) -> bool {
        let Some(mut root) = Self::else_chain_parent(node) else {
            return false;
        };
        while let Some(above) = Self::else_chain_parent(&root) {
            root = above;
        }
        let from = root.text_range().start();
        let to = node.text_range().start();
        let offset = root.text_range().start();
        root.text()
            .slice(from - offset..to - offset)
            .contains_char('\n')
    }

    /// Whether the braces opening at `children[open]` hold a body laid out
    /// in lines: what they hold begins on the line after the brace, and the
    /// closing brace has a line of its own. (Braces that begin their content
    /// on their own line or close at the end of one, as the `else { if ...`
    /// and `} } }` of a chain written flat, are part of an expression the
    /// author broke by hand.)
    fn body_spans_lines(&self, children: &[SyntaxElement], open: usize) -> bool {
        let closes_own_line = children[open + 1..]
            .iter()
            .find(|c| c.kind() == SyntaxKind::RBrace)
            .is_none_or(Self::starts_source_line);
        if !closes_own_line {
            return false;
        }
        for child in &children[open + 1..] {
            match child {
                // A comment beside the brace says nothing about the body
                SyntaxElement::Token(t)
                    if t.kind() == SyntaxKind::Comment && !self.comment_on_own_line(t) => {}
                _ => return Self::starts_source_line(child),
            }
        }
        true
    }

    /// A statement, declaration or expression made of a header and braced
    /// bodies: `if`, `match`, `for`, `fn`, `on(...)`, `generate`, a match
    /// arm. The children are printed in the order they come, so none can be
    /// lost: a block, or a body in braces written over several lines, gets
    /// one statement per line; everything else stays on the header's line.
    fn fmt_with_bodies(&self, node: &SyntaxNode) -> Doc {
        use SyntaxKind::*;
        let children = self.children(node);
        let mut docs = Vec::new();
        // What follows a line break the author put in the header, indented
        // one step (as in `fmt_inline`)
        let mut continued: Option<Vec<Doc>> = None;
        // The `if` of `else { if ...` in a chain written flat: its own
        // `else` lines stay level with the chain's
        let step = if Self::continues_else_chain(node) {
            0
        } else {
            self.options.indent_width
        };
        let flush = |docs: &mut Vec<Doc>, continued: &mut Option<Vec<Doc>>| {
            if let Some(inner) = continued.take() {
                docs.push(if step == 0 {
                    concat(inner)
                } else {
                    nest(step, concat(inner))
                });
            }
        };
        let mut i = 0;
        let mut prev: Option<&SyntaxElement> = None;

        while i < children.len() {
            let child = &children[i];
            match child {
                SyntaxElement::Token(t)
                    if t.kind() == LBrace && self.body_spans_lines(&children, i) =>
                {
                    let close = children[i + 1..]
                        .iter()
                        .position(|c| c.kind() == RBrace)
                        .map_or(children.len(), |offset| i + 1 + offset);
                    if prev.is_some() {
                        continued.as_mut().unwrap_or(&mut docs).push(space());
                    }
                    // The arms of a match, and the statements of an `if`
                    // expression's branch, are the lines of the body
                    let mut items = Vec::new();
                    for item in &children[i + 1..close] {
                        match item {
                            SyntaxElement::Node(list)
                                if list.kind() == MatchArmList
                                    || (list.kind() == BlockExpr
                                        && Self::is_statements_then_value(list)) =>
                            {
                                items.extend(self.children(list));
                            }
                            _ => items.push(item.clone()),
                        }
                    }
                    continued
                        .as_mut()
                        .unwrap_or(&mut docs)
                        .push(self.fmt_braced_lines(&items));
                    prev = children.get(close).or(Some(child));
                    i = close + 1;
                    continue;
                }
                SyntaxElement::Node(block) if block.kind() == BlockStmt => {
                    // A statement's body is not part of its header
                    flush(&mut docs, &mut continued);
                    if prev.is_some() {
                        continued.as_mut().unwrap_or(&mut docs).push(space());
                    }
                    continued
                        .as_mut()
                        .unwrap_or(&mut docs)
                        .push(self.fmt_block_stmt(block));
                }
                SyntaxElement::Token(t) if t.kind() == Comment => {
                    if self.comment_on_own_line(t) {
                        // After the node's last token it belongs to what
                        // follows the node
                        let inside = children[i + 1..].iter().any(|c| c.kind() != Comment);
                        if !inside {
                            flush(&mut docs, &mut continued);
                        }
                        let line_break = if inside {
                            continuation_line
                        } else {
                            statement_line
                        };
                        let sink = continued.as_mut().unwrap_or(&mut docs);
                        if prev.is_some() && Self::blank_line_before(child) {
                            sink.push(line_break());
                        }
                        sink.push(line_break());
                    } else if prev.is_some() {
                        continued.as_mut().unwrap_or(&mut docs).push(space());
                    }
                    continued
                        .as_mut()
                        .unwrap_or(&mut docs)
                        .push(self.fmt_token(t));
                }
                _ => {
                    // `else` under a branch that closed on its own line is
                    // the usual `} else {`; under a one-line branch it is a
                    // chain the author laid out by hand
                    let after_broken_body = child.kind() == ElseKw
                        && prev.is_some_and(|p| {
                            p.kind() == BlockStmt
                                || (p.kind() == RBrace && Self::starts_source_line(p))
                        });
                    let continues = prev.is_some()
                        && !matches!(child.kind(), Comma | Semicolon | RBrace)
                        && !after_broken_body
                        && Self::starts_source_line(child);
                    if after_broken_body {
                        flush(&mut docs, &mut continued);
                    }
                    if continues {
                        // The author's line break in the header
                        let inner = continued.get_or_insert_with(Vec::new);
                        inner.push(continuation_line());
                        inner.push(self.fmt_element(child));
                        prev = Some(child);
                        i += 1;
                        continue;
                    }
                    if let Some(p) = prev {
                        let after_keyword =
                            matches!(p.kind(), IfKw | ElseKw | MatchKw | ForKw | InKw | WhileKw);
                        if after_keyword || Self::should_space_between(p, child) {
                            continued.as_mut().unwrap_or(&mut docs).push(space());
                        }
                    }
                    continued
                        .as_mut()
                        .unwrap_or(&mut docs)
                        .push(self.fmt_element(child));
                }
            }
            prev = Some(child);
            i += 1;
        }

        flush(&mut docs, &mut continued);
        concat(docs)
    }

    // ========================================================================
    // Default inline formatter
    // ========================================================================

    /// The children on one line, except where the author broke it: a line
    /// break inside an expression or a declaration is kept, and what follows
    /// it is indented one step until the bracket that closes the node.
    fn fmt_inline(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let last_code = children
            .iter()
            .rposition(|c| c.kind() != SyntaxKind::Comment);
        let closes = last_code.is_some_and(|i| Self::is_closing(children[i].kind()));
        // An operand chain or a list that begins a line is already indented
        // as a continuation; its own lines stay level with its first
        let begins_line = Self::is_expression_or_list(node.kind())
            && Self::starts_source_line(&SyntaxElement::Node(node.clone()));
        let step = if begins_line && !closes {
            0
        } else {
            self.options.indent_width
        };

        let mut outer: Vec<Doc> = Vec::new();
        let mut continued: Option<Vec<Doc>> = None;
        let flush = |outer: &mut Vec<Doc>, continued: &mut Option<Vec<Doc>>| {
            if let Some(docs) = continued.take() {
                outer.push(if step == 0 {
                    concat(docs)
                } else {
                    nest(step, concat(docs))
                });
            }
        };
        let mut prev: Option<&SyntaxElement> = None;

        for (index, child) in children.iter().enumerate() {
            // A comment on a line of its own
            if let SyntaxElement::Token(t) = child {
                if t.kind() == SyntaxKind::Comment && self.comment_on_own_line(t) {
                    // After the node's last token it belongs to what follows
                    // the node; inside the node it is part of the continuation
                    let inside = last_code.is_some_and(|last| index < last);
                    if !inside {
                        flush(&mut outer, &mut continued);
                    }
                    let target = if inside {
                        continued.get_or_insert_with(Vec::new)
                    } else {
                        &mut outer
                    };
                    let line_break = if inside {
                        continuation_line
                    } else {
                        statement_line
                    };
                    if prev.is_some() && Self::blank_line_before(child) {
                        target.push(line_break());
                    }
                    target.push(line_break());
                    target.push(self.fmt_token(t));
                    prev = Some(child);
                    continue;
                }
            }

            if let Some(p) = prev {
                let separator = matches!(child.kind(), SyntaxKind::Comma | SyntaxKind::Semicolon);
                if !separator && Self::starts_source_line(child) {
                    if Self::is_closing(child.kind()) {
                        flush(&mut outer, &mut continued);
                        outer.push(hardline());
                    } else {
                        let target = continued.get_or_insert_with(Vec::new);
                        if Self::blank_line_before(child) {
                            target.push(continuation_line());
                        }
                        target.push(continuation_line());
                    }
                } else if Self::should_space_between(p, child) {
                    continued.as_mut().unwrap_or(&mut outer).push(space());
                }
            }
            continued
                .as_mut()
                .unwrap_or(&mut outer)
                .push(self.fmt_element(child));
            prev = Some(child);
        }

        flush(&mut outer, &mut continued);
        concat(outer)
    }

    // ========================================================================
    // Source file
    // ========================================================================

    fn fmt_source_file(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let mut docs: Vec<Doc> = Vec::new();
        let mut prev_kind: Option<SyntaxKind> = None;
        let mut i = 0;

        while i < children.len() {
            let child = &children[i];
            let kind = child.kind();

            // Handle split ImplBlock: parser sometimes creates two nodes,
            // first with only ImplKw, second with Ident + body
            if kind == SyntaxKind::ImplBlock {
                if let SyntaxElement::Node(impl_node) = child {
                    let impl_children = self.children(impl_node);
                    if Self::is_impl_only_keyword(&impl_children)
                        && i + 1 < children.len()
                        && matches!(
                            children[i + 1].kind(),
                            SyntaxKind::ImplBlock | SyntaxKind::TraitImpl
                        )
                    {
                        // Merge: emit "impl" + space + what it implements
                        if !docs.is_empty() {
                            docs.push(hardline());
                            if !Self::follows_its_comment(child) {
                                docs.push(hardline());
                            }
                        }
                        docs.push(text("impl"));
                        docs.push(space());
                        // The second ImplBlock has Ident, LBrace, body, RBrace;
                        // a trait implementation is a node of its own kind
                        if let SyntaxElement::Node(body_node) = &children[i + 1] {
                            if body_node.kind() == SyntaxKind::ImplBlock {
                                docs.push(self.fmt_impl_body(body_node));
                            } else {
                                docs.push(self.format_node(body_node));
                            }
                        }
                        prev_kind = Some(SyntaxKind::ImplBlock);
                        i += 2;
                        continue;
                    }
                }
            }

            // `pub` is a node of its own before the declaration it belongs to
            if i > 0 && children[i - 1].kind() == SyntaxKind::Visibility {
                docs.push(space());
                docs.push(self.fmt_element(child));
                if kind != SyntaxKind::Comment {
                    prev_kind = Some(kind);
                }
                i += 1;
                continue;
            }
            let kind = match (kind, children.get(i + 1)) {
                (SyntaxKind::Visibility, Some(next)) => next.kind(),
                _ => kind,
            };

            // A comment directly above a declaration belongs to it
            let follows_its_comment = Self::follows_its_comment(child);
            // One-line declarations of a kind (type aliases) are grouped by
            // their author, not set apart one by one
            let one_liners = matches!(kind, SyntaxKind::TypeAlias | SyntaxKind::DistinctTypeDecl)
                && prev_kind == Some(kind)
                && !Self::blank_line_before(child);

            let is_use = kind == SyntaxKind::UseDecl;
            let prev_is_use = prev_kind == Some(SyntaxKind::UseDecl);
            let is_design_unit = is_design_unit_kind(kind);
            let prev_is_design = prev_kind.is_some_and(is_design_unit_kind);

            if !docs.is_empty() && kind != SyntaxKind::Comment {
                let attributed = matches!(
                    prev_kind,
                    Some(SyntaxKind::Attribute | SyntaxKind::AttributeList)
                );
                if (is_use && prev_is_use) || follows_its_comment || one_liners || attributed {
                    docs.push(hardline());
                } else if is_design_unit || prev_is_design || (is_use && !prev_is_use) {
                    docs.push(hardline());
                    docs.push(hardline());
                } else {
                    docs.push(hardline());
                }
            } else if !docs.is_empty() {
                // A comment: keep the empty line that sets it apart
                if Self::blank_line_before(child) {
                    docs.push(hardline());
                }
                docs.push(hardline());
            }

            docs.push(self.fmt_element(child));
            if kind != SyntaxKind::Comment {
                prev_kind = Some(kind);
            }
            i += 1;
        }

        if !docs.is_empty() {
            docs.push(hardline());
        }

        concat(docs)
    }

    // ========================================================================
    // Angle bracket list: <items> (for GenericParamList, ArgList)
    // ========================================================================

    fn fmt_angle_bracket_list(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let mut docs = Vec::new();
        let mut prev_kind: Option<SyntaxKind> = None;

        // A list written over several lines keeps one item per line; its
        // comments end their lines, so joining it would comment items out.
        let close = children
            .iter()
            .rposition(|c| c.kind() == SyntaxKind::Gt)
            .unwrap_or(children.len());
        let opens = children.first().is_some_and(|c| c.kind() == SyntaxKind::Lt);
        let spans_lines = children.get(close).is_some_and(|gt| {
            let end = gt.text_range().start() - node.text_range().start();
            node.text().slice(..end).contains_char('\n')
        });
        // Generic arguments (`Fifo<8, 16>`) wrapped over lines are joined as
        // before, unless a comment sits among them.
        let has_comment = node
            .descendants_with_tokens()
            .any(|e| e.kind() == SyntaxKind::Comment);
        let one_per_line = node.kind() == SyntaxKind::GenericParamList || has_comment;
        if opens && spans_lines && one_per_line {
            let mut body = Vec::new();
            for (index, item) in children[1..close].iter().enumerate() {
                match item {
                    SyntaxElement::Token(t) if t.kind() == SyntaxKind::Comma => {
                        body.push(text(","));
                    }
                    SyntaxElement::Token(t)
                        if t.kind() == SyntaxKind::Comment
                            && index > 0
                            && !self.comment_on_own_line(t) =>
                    {
                        body.push(space());
                        body.push(self.fmt_token(t));
                    }
                    _ => {
                        if index > 0 && Self::blank_line_before(item) {
                            body.push(hardline());
                        }
                        body.push(hardline());
                        body.push(self.fmt_element(item));
                    }
                }
            }
            docs.push(text("<"));
            docs.push(nest(self.options.indent_width, concat(body)));
            docs.push(hardline());
            docs.push(text(">"));
            for child in children.iter().skip(close + 1) {
                docs.push(space());
                docs.push(self.fmt_element(child));
            }
            return concat(docs);
        }

        for child in &children {
            let kind = child.kind();
            match kind {
                SyntaxKind::Lt => docs.push(text("<")),
                SyntaxKind::Gt => {
                    if prev_kind.is_some() && Self::starts_source_line(child) {
                        docs.push(hardline());
                    }
                    docs.push(text(">"));
                }
                SyntaxKind::Comma => docs.push(text(",")),
                _ => {
                    if prev_kind.is_some() && Self::starts_source_line(child) {
                        // The author's line break in a long list
                        docs.push(nest(
                            self.options.indent_width,
                            concat(vec![continuation_line(), self.fmt_element(child)]),
                        ));
                    } else {
                        // Space after comma, otherwise tight
                        if prev_kind == Some(SyntaxKind::Comma) {
                            docs.push(space());
                        }
                        docs.push(self.fmt_element(child));
                    }
                }
            }
            prev_kind = Some(kind);
        }

        concat(docs)
    }

    // ========================================================================
    // Braced block: header { body } where LBrace/RBrace are direct children
    // Used for entity, struct, enum, union, trait, module, protocol, etc.
    // ========================================================================

    fn fmt_braced_block_with_body(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let mut docs = Vec::new();
        let mut i = 0;

        // Header (everything before LBrace)
        while i < children.len() && children[i].kind() != SyntaxKind::LBrace {
            if !docs.is_empty() && Self::starts_source_line(&children[i]) {
                // The author's line break: a `where` clause under the name
                docs.push(hardline());
            } else if !docs.is_empty() && Self::should_space_between(&children[i - 1], &children[i])
            {
                docs.push(space());
            }
            docs.push(self.fmt_element(&children[i]));
            i += 1;
        }

        // { body }
        if i < children.len() {
            let close = children[i + 1..]
                .iter()
                .position(|c| c.kind() == SyntaxKind::RBrace)
                .map_or(children.len(), |offset| i + 1 + offset);
            let items = &children[i + 1..close];
            docs.push(space());
            if items.is_empty() {
                // An empty body keeps its two lines
                docs.push(text("{"));
                docs.push(hardline());
                docs.push(text("}"));
            } else {
                docs.push(self.fmt_braced_lines(items));
            }
            i = close + 1;
        }

        // What the parser attached after the closing brace
        self.emit_after_close(&children, i, &mut docs);

        concat(docs)
    }

    // ========================================================================
    // Constraint blocks: `@ { pin: "A1" }`, `constraint timing { ... }`,
    // `constraint physical { ... }` and the blocks inside it, `board X { ... }`
    // ========================================================================

    /// A block of `key: value` pairs and nested blocks. It stays on one line
    /// when it was written on one line (`in d: bit @ { input_delay: 2ns }`),
    /// and otherwise gets one item per line. The commas between items are
    /// optional in the language, so they are kept exactly where they were.
    fn fmt_constraint_block(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let indent = self.options.indent_width;
        let mut docs = Vec::new();

        let Some(open) = children.iter().position(|c| c.kind() == SyntaxKind::LBrace) else {
            return self.fmt_inline(node);
        };
        let close = children
            .iter()
            .rposition(|c| c.kind() == SyntaxKind::RBrace)
            .filter(|close| *close > open)
            .unwrap_or(children.len());

        // Header: `@`, `constraint timing`, `bank 0`, `region "west"`
        for i in 0..open {
            if i > 0 && Self::should_space_between(&children[i - 1], &children[i]) {
                docs.push(space());
            }
            docs.push(self.fmt_element(&children[i]));
        }
        if open > 0 {
            docs.push(space());
        }

        let items = &children[open + 1..close];
        let body_start = children[open].text_range().end();
        let body_end = children
            .get(close)
            .map_or(node.text_range().end(), |c| c.text_range().start());
        let on_one_line = !node
            .text()
            .slice(body_start - node.text_range().start()..body_end - node.text_range().start())
            .contains_char('\n');

        if items.is_empty() {
            docs.push(text("{}"));
        } else if on_one_line {
            docs.push(text("{"));
            for item in items {
                if item.kind() != SyntaxKind::Comma {
                    docs.push(space());
                }
                docs.push(self.fmt_element(item));
            }
            docs.push(space());
            docs.push(text("}"));
        } else {
            docs.push(text("{"));
            let mut body = Vec::new();
            for (index, item) in items.iter().enumerate() {
                match item {
                    SyntaxElement::Token(t) if t.kind() == SyntaxKind::Comma => {
                        body.push(text(","));
                    }
                    SyntaxElement::Token(t)
                        if t.kind() == SyntaxKind::Comment
                            && index > 0
                            && !self.comment_on_own_line(t) =>
                    {
                        body.push(space());
                        body.push(self.fmt_token(t));
                    }
                    _ => {
                        if index > 0 && Self::blank_line_before(item) {
                            body.push(hardline());
                        }
                        body.push(hardline());
                        body.push(self.fmt_element(item));
                    }
                }
            }
            docs.push(nest(indent, concat(body)));
            docs.push(hardline());
            docs.push(text("}"));
        }

        // Comments the parser attached after the closing brace
        for child in children.iter().skip(close + 1) {
            match child {
                SyntaxElement::Token(t)
                    if t.kind() == SyntaxKind::Comment && self.comment_on_own_line(t) =>
                {
                    if Self::blank_line_before(child) {
                        docs.push(hardline());
                    }
                    docs.push(hardline());
                    docs.push(self.fmt_token(t));
                }
                _ => {
                    docs.push(space());
                    docs.push(self.fmt_element(child));
                }
            }
        }

        concat(docs)
    }

    // ========================================================================
    // Impl block
    // ========================================================================

    fn fmt_impl_block(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);

        // If this is a split ImplBlock with only "impl", just emit "impl"
        // (source_file formatter handles merging, but handle standalone too)
        if Self::is_impl_only_keyword(&children) {
            return text("impl");
        }

        // Check if this ImplBlock has ImplKw (non-split case)
        let has_impl_kw = children.iter().any(|c| c.kind() == SyntaxKind::ImplKw);

        if has_impl_kw {
            // Normal case: impl Name { ... }
            self.fmt_impl_full(node)
        } else {
            // Split case: this is the body part (Ident, LBrace, body, RBrace)
            // When called standalone (not from source_file merger), prefix with "impl"
            concat(vec![text("impl"), space(), self.fmt_impl_body(node)])
        }
    }

    /// Format a complete impl block (has ImplKw)
    fn fmt_impl_full(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let mut docs = Vec::new();
        let mut i = 0;

        // Header: impl Name
        while i < children.len() && children[i].kind() != SyntaxKind::LBrace {
            if !docs.is_empty() && Self::should_space_between(&children[i - 1], &children[i]) {
                docs.push(space());
            }
            docs.push(self.fmt_element(&children[i]));
            i += 1;
        }

        self.fmt_impl_body_from(&children, &mut i, &mut docs);
        concat(docs)
    }

    /// Format an impl body-only node (no ImplKw, has Ident, LBrace, body, RBrace)
    fn fmt_impl_body(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let mut docs = Vec::new();
        let mut i = 0;

        // Name (everything before LBrace)
        while i < children.len() && children[i].kind() != SyntaxKind::LBrace {
            if !docs.is_empty() && Self::should_space_between(&children[i - 1], &children[i]) {
                docs.push(space());
            }
            docs.push(self.fmt_element(&children[i]));
            i += 1;
        }

        self.fmt_impl_body_from(&children, &mut i, &mut docs);
        concat(docs)
    }

    /// Shared: format { body } part of impl block with blank line handling
    fn fmt_impl_body_from(&self, children: &[SyntaxElement], i: &mut usize, docs: &mut Vec<Doc>) {
        let indent = self.options.indent_width;

        if *i < children.len() && children[*i].kind() == SyntaxKind::LBrace {
            docs.push(space());
            docs.push(text("{"));
            *i += 1;
        } else {
            return;
        }

        let mut body_docs = Vec::new();
        let mut prev_body_kind: Option<SyntaxKind> = None;

        while *i < children.len() && children[*i].kind() != SyntaxKind::RBrace {
            let kind = children[*i].kind();
            let is_block_item = is_block_level_kind(kind);
            let prev_was_block = prev_body_kind.is_some_and(is_block_level_kind);

            let same_line_comment = match &children[*i] {
                SyntaxElement::Token(t) => {
                    kind == SyntaxKind::Comment
                        && !body_docs.is_empty()
                        && !self.comment_on_own_line(t)
                }
                SyntaxElement::Node(_) => false,
            };
            let after_visibility = prev_body_kind == Some(SyntaxKind::Visibility);
            let separator = matches!(kind, SyntaxKind::Semicolon | SyntaxKind::Comma);

            if separator && !body_docs.is_empty() {
                // stays on the item it ends
            } else if same_line_comment || after_visibility {
                body_docs.push(space());
            } else {
                let keeps_blank = !body_docs.is_empty() && Self::blank_line_before(&children[*i]);
                let own_comment = Self::follows_its_comment(&children[*i]);
                if !body_docs.is_empty()
                    && !own_comment
                    && (is_block_item || prev_was_block || keeps_blank)
                {
                    body_docs.push(hardline());
                }
                body_docs.push(hardline());
            }
            body_docs.push(self.fmt_element(&children[*i]));
            if kind != SyntaxKind::Comment {
                prev_body_kind = Some(kind);
            }
            *i += 1;
        }

        if !body_docs.is_empty() {
            docs.push(nest(indent, concat(body_docs)));
        }
        docs.push(hardline());
        docs.push(text("}"));
        *i += 1; // skip RBrace

        // Trailing comments after }
        self.emit_after_close(children, *i, docs);
    }

    /// The items of a list whose braces belong to its parent (ports, struct
    /// fields, enum variants, match arms), one per line
    fn fmt_item_lines(&self, node: &SyntaxNode) -> Doc {
        let lines = self.fmt_lines(&self.children(node));
        // The parent has already started the first line
        match lines {
            Doc::Concat(mut docs) if matches!(docs.first(), Some(Doc::HardLine)) => {
                docs.remove(0);
                Doc::Concat(docs)
            }
            other => other,
        }
    }

    // ========================================================================
    // Event block: on(trigger) { stmts }
    // CST: OnKw, LParen, EventTriggerList, RParen, BlockStmt
    // ========================================================================

    // ========================================================================
    // If statement
    // CST: IfKw, condition (ParenExpr or expr), BlockStmt, [ElseKw, BlockStmt/IfStmt]
    // ========================================================================

    // ========================================================================
    // Match statement / expression
    // ========================================================================

    // ========================================================================
    // For statement
    // ========================================================================

    // ========================================================================
    // Block statement: { stmts }
    // CST: LBrace, statements..., RBrace
    // ========================================================================

    // ========================================================================
    // Block statement: { stmts }
    // CST: LBrace, statements..., RBrace, then what the parser attached
    // ========================================================================

    fn fmt_block_stmt(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let open = children
            .iter()
            .position(|c| c.kind() == SyntaxKind::LBrace)
            .map_or(0, |open| open + 1);
        let close = children
            .iter()
            .rposition(|c| c.kind() == SyntaxKind::RBrace)
            .filter(|close| *close >= open)
            .unwrap_or(children.len());

        let items = &children[open..close];
        let on_one_line = !items.is_empty()
            && children
                .get(close)
                .is_some_and(|brace| !Self::starts_source_line(brace))
            && items.iter().all(|item| !Self::starts_source_line(item));
        let body = if on_one_line {
            // Written on one line, it stays on one
            let mut inner = vec![text("{")];
            for item in items {
                if !matches!(item.kind(), SyntaxKind::Comma | SyntaxKind::Semicolon) {
                    inner.push(space());
                }
                inner.push(self.fmt_element(item));
            }
            inner.push(space());
            inner.push(text("}"));
            concat(inner)
        } else {
            self.fmt_braced_lines(items)
        };
        let mut docs = vec![body];
        self.emit_after_close(&children, close + 1, &mut docs);
        concat(docs)
    }

    // ========================================================================
    // Function declaration
    // ========================================================================

    // ========================================================================
    // Generate statements
    // ========================================================================

    // ========================================================================
    // Attribute list
    // ========================================================================

    fn fmt_attribute_list(&self, node: &SyntaxNode) -> Doc {
        let children = self.children(node);
        let mut attr_docs: Vec<Doc> = Vec::new();
        for child in &children {
            attr_docs.push(self.fmt_element(child));
        }
        intersperse(hardline(), attr_docs)
    }

    // ========================================================================
    // Helper: format { body } inline from children slice at LBrace position
    // ========================================================================
}

// ============================================================================
// Token classification helpers
// ============================================================================

fn is_name_like(kind: SyntaxKind) -> bool {
    use SyntaxKind::*;
    matches!(
        kind,
        Ident
            | IntLiteral
            | BinLiteral
            | HexLiteral
            | FloatLiteral
            | StringLiteral
            | RParen
            | RBracket
            | RBrace
            | TrueKw
            | FalseKw
            | SelfKw
            | SelfTypeKw
    )
}

fn is_design_unit_kind(kind: SyntaxKind) -> bool {
    use SyntaxKind::*;
    matches!(
        kind,
        EntityDecl
            | ImplBlock
            | StructDecl
            | EnumDecl
            | UnionDecl
            | TraitDef
            | TraitImpl
            | TypeAlias
            | DistinctTypeDecl
            | ModuleDecl
            | ProtocolDecl
            | FunctionDecl
            | SafetyGoalDecl
            | SafetyEntityDecl
            | SafetyTraitDecl
            | FmeaTraitDecl
            | HsiTraitDecl
            | FmedaLibraryDecl
            | FormalBlock
            | CovergroupDecl
            | GlobalConstraintBlock
            | PhysicalConstraintBlock
            | TimingConstraintBlock
            | BoardDecl
    )
}

fn is_block_level_kind(kind: SyntaxKind) -> bool {
    use SyntaxKind::*;
    matches!(
        kind,
        EventBlock
            | FunctionDecl
            | IfStmt
            | MatchStmt
            | ForStmt
            | FormalBlock
            | CovergroupDecl
            | GenerateForStmt
            | GenerateIfStmt
            | GenerateMatchStmt
    )
}

fn needs_space_between(left: SyntaxKind, right: SyntaxKind) -> bool {
    use SyntaxKind::*;

    // No space before ';', ','
    if matches!(right, Semicolon | Comma) {
        return false;
    }

    // Nothing inside empty braces
    if left == LBrace && right == RBrace {
        return false;
    }

    // No space after '(' or '[' or before ')' or ']'
    if matches!(left, LParen | LBracket) || matches!(right, RParen | RBracket) {
        return false;
    }

    // No space around '.' (field access)
    if left == Dot || right == Dot {
        return false;
    }

    // No space around '::' (path separator)
    if left == ColonColon || right == ColonColon {
        return false;
    }

    // No space before '(' after identifier/keyword (fn calls, on(...))
    if right == LParen && (is_name_like(left) || matches!(left, OnKw | ResetKw | ClockKw)) {
        return false;
    }

    // No space before '[' after identifier or type keyword (indexing, width specs)
    if right == LBracket && (is_name_like(left) || is_type_keyword(left)) {
        return false;
    }

    // No space inside #[ (attributes)
    if left == HashBracket {
        return false;
    }

    // No space after unary '!', '~' (but != needs space)
    if matches!(left, Bang | Tilde) && !matches!(right, Assign | Eq) {
        return false;
    }

    // Space around '=' (assignment)
    if left == Assign || right == Assign {
        return true;
    }

    // Space around '=>' (fat arrow)
    if left == FatArrow || right == FatArrow {
        return true;
    }

    // Space around '->' (arrow)
    if left == Arrow || right == Arrow {
        return true;
    }

    // Space around '|>' (pipeline)
    if left == Pipeline || right == Pipeline {
        return true;
    }

    // Space around binary operators
    if matches!(
        left,
        Plus | Minus
            | Star
            | Slash
            | Percent
            | Amp
            | Pipe
            | Caret
            | AmpAmp
            | PipePipe
            | Shl
            | Shr
            | Eq
            | Neq
            | Lt
            | Gt
            | Le
            | Ge
            | WidenAdd
    ) {
        return true;
    }
    if matches!(
        right,
        Plus | Minus
            | Star
            | Slash
            | Percent
            | Amp
            | Pipe
            | Caret
            | AmpAmp
            | PipePipe
            | Shl
            | Shr
            | Eq
            | Neq
            | Lt
            | Gt
            | Le
            | Ge
            | WidenAdd
    ) {
        return true;
    }

    // No space before ':'
    if right == Colon {
        return false;
    }
    // Space after ':' when followed by type name (keyword or identifier)
    if left == Colon && (right.is_keyword() || right == Ident) {
        return true;
    }
    // No space after ':' otherwise (e.g. bit slices 31:0)
    if left == Colon {
        return false;
    }

    // No space around '..' / '..='
    if matches!(left, DotDot | DotDotEq) || matches!(right, DotDot | DotDotEq) {
        return false;
    }

    // Space between word-like tokens
    if (left.is_keyword() || is_name_like(left)) && (right.is_keyword() || is_name_like(right)) {
        return true;
    }

    // Space after keyword before most tokens
    if left.is_keyword()
        && !matches!(
            right,
            Semicolon | Comma | RParen | RBracket | LParen | Dot | ColonColon | LBracket
        )
    {
        return true;
    }

    // Space before keyword after name-like tokens
    if right.is_keyword() && is_name_like(left) {
        return true;
    }

    true
}

fn is_type_keyword(kind: SyntaxKind) -> bool {
    use SyntaxKind::*;
    matches!(kind, BitKw | BoolKw | NatKw | IntKw | LogicKw | StringKw)
}

// ============================================================================
// Public API
// ============================================================================

/// Format skalp source code with default options
pub fn format_skalp(source: &str) -> Result<String> {
    format_skalp_with_options(source, &FormatOptions::default())
}

/// What a source says, apart from its layout: the syntax tree without white
/// space, and the comments in their order (a comment may hang on another
/// node once it has moved to a line of its own).
fn code_of(root: &SyntaxNode) -> (Vec<(SyntaxKind, String)>, Vec<String>) {
    let mut tree = Vec::new();
    let mut comments = Vec::new();
    for element in root.descendants_with_tokens() {
        match element {
            SyntaxElement::Node(node) => tree.push((node.kind(), String::new())),
            SyntaxElement::Token(token) => match token.kind() {
                SyntaxKind::Whitespace => {}
                SyntaxKind::Comment => comments.push(token.text().trim_end().to_string()),
                kind => tree.push((kind, token.text().to_string())),
            },
        }
    }
    (tree, comments)
}

/// Format skalp source code with custom options
pub fn format_skalp_with_options(source: &str, options: &FormatOptions) -> Result<String> {
    let (root, errors) = parse::parse_with_errors(source);

    if !errors.is_empty() {
        let msgs: Vec<String> = errors.iter().map(|e| format!("{:?}", e)).collect();
        anyhow::bail!(
            "Cannot format skalp source with parse errors: {}",
            msgs.join("; ")
        );
    }

    let unwrapped = lay_out(&root, source, options);

    // Formatting moves white space and nothing else. Should a fault in the
    // formatter ever lose or reorder a token, or lay the code out so that it
    // reads differently, the source is better left as it was.
    let same_code = |text: &str| {
        let (formatted, errors) = parse::parse_with_errors(text);
        errors.is_empty() && code_of(&root) == code_of(&formatted)
    };
    if !same_code(&unwrapped) {
        anyhow::bail!(
            "formatting would change the code, not just its layout; this is a fault in \
             the formatter, and the source is left as it is"
        );
    }

    // Lines over the width are broken where an author would break them and
    // laid out again; the same check holds for the result, and a wrapping
    // that fails it is not used.
    let wrapped = wrap::wrap_long_lines(
        unwrapped.clone(),
        options.line_width,
        |text| {
            let (root, errors) = parse::parse_with_errors(text);
            errors.is_empty().then_some(root)
        },
        |text| {
            let (root, errors) = parse::parse_with_errors(text);
            errors.is_empty().then(|| lay_out(&root, text, options))
        },
    );
    if wrapped != unwrapped && same_code(&wrapped) {
        return Ok(wrapped);
    }

    Ok(unwrapped)
}

/// The layout of a parsed source, before long lines are wrapped
fn lay_out(root: &SyntaxNode, source: &str, options: &FormatOptions) -> String {
    let formatter = Formatter::new(
        FormatOptions {
            line_width: options.line_width,
            indent_width: options.indent_width,
        },
        root,
        source,
    );
    let doc = formatter.format_node(root);
    layout(options.line_width, &doc)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_format_simple_entity() {
        let source =
            "entity Counter {\n    in clk: clock\n    in rst: reset\n    out count: nat[8]\n}\n";
        let result = format_skalp(source).unwrap();
        assert!(result.contains("entity Counter {"), "result:\n{}", result);
        assert!(result.contains("in clk: clock"), "result:\n{}", result);
        assert!(result.contains("out count: nat[8]"), "result:\n{}", result);
    }

    #[test]
    fn test_format_impl_block() {
        let source = r#"entity Counter {
    in clk: clock
    in rst: reset
    out count: nat[8]
}

impl Counter {
    signal counter: nat[8] = 0

    on(clk.rise) {
        if (rst) {
            counter = 0
        } else {
            counter = counter + 1
        }
    }

    count = counter
}
"#;
        let result = format_skalp(source).unwrap();
        assert!(result.contains("impl Counter {"), "result:\n{}", result);
        assert!(
            result.contains("signal counter: nat[8]"),
            "result:\n{}",
            result
        );
        assert!(result.contains("on(clk.rise) {"), "result:\n{}", result);
    }

    #[test]
    fn test_format_match_expression() {
        let source = r#"entity ALU {
    in a: bit[32]
    in b: bit[32]
    in op: bit[3]
    in clk: clock
    out result: bit[32]
}

impl ALU {
    signal result_comb: bit[32]

    result_comb = match op {
        0b000 => a + b,
        0b001 => a - b,
        _ => 0
    };

    on(clk.rise) {
        result = result_comb
    }
}
"#;
        let result = format_skalp(source).unwrap();
        assert!(result.contains("match op"), "result:\n{}", result);
        assert!(result.contains("=> a + b"), "result:\n{}", result);
    }

    #[test]
    fn test_format_if_else() {
        let source = r#"entity Test {
    in clk: clock
    in rst: reset
    out val: bit[8]
}

impl Test {
    on(clk.rise) {
        if (rst) {
            val = 0
        } else {
            val = 1
        }
    }
}
"#;
        let result = format_skalp(source).unwrap();
        assert!(result.contains("if"), "result:\n{}", result);
        assert!(result.contains("} else {"), "result:\n{}", result);
    }

    #[test]
    fn test_format_struct_enum() {
        let source = r#"struct PacketHeader {
    src_addr: nat[32]
    dst_addr: nat[32]
    length: nat[16]
}

enum State {
    Idle,
    Processing,
    Done,
    Error
}
"#;
        let result = format_skalp(source).unwrap();
        assert!(
            result.contains("struct PacketHeader {"),
            "result:\n{}",
            result
        );
        assert!(
            result.contains("    src_addr: nat[32]"),
            "result:\n{}",
            result
        );
        assert!(result.contains("enum State {"), "result:\n{}", result);
    }

    #[test]
    fn test_format_generic_entity() {
        let source = r#"entity FIFO<const WIDTH: nat = 8, const DEPTH: nat = 16> {
    in clk: clock
    in rst: reset(active_high)
    in wr_en: bit
    in wr_data: bit[WIDTH]
    out full: bit
}
"#;
        let result = format_skalp(source).unwrap();
        assert!(result.contains("entity FIFO"), "result:\n{}", result);
        assert!(result.contains("WIDTH"), "result:\n{}", result);
    }

    #[test]
    fn test_format_idempotent() {
        let source = r#"entity Counter {
    in clk: clock
    in rst: reset
    out count: nat[8]
}

impl Counter {
    signal counter: nat[8] = 0

    on(clk.rise) {
        if (rst) {
            counter = 0
        } else {
            counter = counter + 1
        }
    }

    count = counter
}
"#;
        let first = format_skalp(source).unwrap();
        let second = format_skalp(&first).unwrap();
        assert_eq!(
            first, second,
            "formatter is not idempotent.\nFirst:\n{}\nSecond:\n{}",
            first, second
        );
    }

    #[test]
    fn test_format_comments_preserved() {
        let source = "// This is a counter entity\nentity Counter {\n    in clk: clock\n    out count: nat[8]\n}\n";
        let result = format_skalp(source).unwrap();
        assert!(
            result.contains("// This is a counter entity"),
            "result:\n{}",
            result
        );
    }

    #[test]
    fn test_format_roundtrip_counter() {
        let source = std::fs::read_to_string(
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .unwrap()
                .parent()
                .unwrap()
                .join("examples/counter.sk"),
        )
        .unwrap();
        let result = format_skalp(&source).unwrap();
        let (_, errors) = crate::parse::parse_with_errors(&result);
        assert!(
            errors.is_empty(),
            "formatted output has parse errors: {:?}\nformatted:\n{}",
            errors,
            result
        );
    }

    #[test]
    fn test_format_roundtrip_advanced_types() {
        let source = std::fs::read_to_string(
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .unwrap()
                .parent()
                .unwrap()
                .join("examples/advanced_types.sk"),
        )
        .unwrap();
        let result = format_skalp(&source).unwrap();
        let (_, errors) = crate::parse::parse_with_errors(&result);
        assert!(
            errors.is_empty(),
            "formatted output has parse errors: {:?}\nformatted:\n{}",
            errors,
            result
        );
    }

    #[test]
    fn test_format_comment_own_line_in_body() {
        let source =
            "impl X {\n    signal s: bit[8]\n\n    // Comment on own line\n    signal t: bit\n}\n";
        let result = format_skalp(source).unwrap();
        // Comment should be on its own line, not merged with previous signal
        assert!(
            result.contains("bit[8]\n") && result.contains("// Comment on own line\n"),
            "Comment should be on own line.\nresult:\n{}",
            result
        );
        assert!(
            !result.contains("bit[8] // Comment"),
            "Comment should NOT be on same line as signal.\nresult:\n{}",
            result
        );
    }

    #[test]
    fn test_format_trailing_comment_same_line() {
        let source = "entity A {\n    out lt: bit  // less than\n    out eq: bit  // equal\n}\n";
        let result = format_skalp(source).unwrap();
        // Trailing comment on same line should stay on same line
        assert!(
            result.contains("bit // less than"),
            "Trailing comment should stay on same line.\nresult:\n{}",
            result
        );
    }

    #[test]
    fn test_format_roundtrip_hierarchical_alu() {
        let source = std::fs::read_to_string(
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .parent()
                .unwrap()
                .parent()
                .unwrap()
                .join("examples/hierarchical_alu.sk"),
        )
        .unwrap();
        let result = format_skalp(&source).unwrap();
        let (_, errors) = crate::parse::parse_with_errors(&result);
        assert!(
            errors.is_empty(),
            "formatted output has parse errors: {:?}\nformatted:\n{}",
            errors,
            result
        );
        // Verify idempotency
        let result2 = format_skalp(&result).unwrap();
        assert_eq!(
            result, result2,
            "formatter is not idempotent on hierarchical_alu.sk.\nFirst:\n{}\nSecond:\n{}",
            result, result2
        );
    }

    /// Formatting source that is already in the formatter's style changes
    /// nothing
    fn assert_unchanged(source: &str) {
        let result = format_skalp(source).unwrap();
        assert_eq!(result, source, "formatted:\n{result}");
    }

    const TIMED: &str = r#"entity Link<'fast: 200MHz, 'slow: 'fast / 2, 'aux: 12.5MHz> {
    in clk: clock<'fast>
    in clk_div: clock<'slow>
    in rst: reset<'fast>
    in rst_n: reset(active_low)<'slow>
    in d: bit[8]<'fast> @ { input_delay: 0.5ns..2ns }
    in mode: bit[2] @ { static }
    in flag: bit<'slow>
    in wide: int<16>
    out q: bit[8]<'fast> @ { output_delay: 20% }

    constraint timing { io_delay: 25% }
}

impl Link {
    #[multicycle(2)]
    signal r: bit[8]<'fast> = 0
    #[max_delay(3.5ns)]
    signal s: bit[8]<'fast> = 0

    on(clk.rise) {
        s = r
    }

    q = s
}
"#;

    #[test]
    fn test_format_keeps_timing_constraints() {
        assert_unchanged(TIMED);
    }

    #[test]
    fn test_format_repairs_spread_out_timing_syntax() {
        // What the formatter itself used to write
        let spread = r#"entity Link<'fast:200 MHz, 'slow:'fast / 2> {
    in clk: clock < 'fast >
    in rst: reset (active_low)
    in d: bit[8] < 'fast > @ {
        input_delay:0.5ns..2ns
    }
    constraint timing {
        io_delay:25%
    }
}
"#;
        let result = format_skalp(spread).unwrap();
        assert_eq!(
            result,
            r#"entity Link<'fast: 200 MHz, 'slow: 'fast / 2> {
    in clk: clock<'fast>
    in rst: reset(active_low)
    in d: bit[8]<'fast> @ {
        input_delay: 0.5ns..2ns
    }
    constraint timing {
        io_delay: 25%
    }
}
"#
        );
    }

    #[test]
    fn test_format_percent_is_a_unit_only_in_constraints() {
        let source = "impl A {\n    y = a%3\n}\n";
        let result = format_skalp(source).unwrap();
        assert!(result.contains("y = a % 3"), "result:\n{result}");
    }

    #[test]
    fn test_format_keeps_physical_constraints_and_boards() {
        assert_unchanged(
            r#"// The board this runs on
board Demo {
    device: "LIFCL-40"

    // 125 MHz oscillator
    in osc: clock @ { pin: "P24", io_standard: "LVCMOS33" }
    out led: bit[4] @ { pins: ["R5", "R4", "R8", "R9"], io_standard: "LVCMOS33" }
}

constraint physical {
    device: "LIFCL-40"
    bank 0 { voltage: 1.8, io_standard: "LVCMOS18" }
    floorplan {
        region "west" {
            area: (0%, 10%, 15%, 40%)
            instances: [ring, core, core.acc]
        }
    }
}

entity Blink {
    in clk: clock @ Demo.osc
    in rst: reset(active_high) @ {
        pin: "B1", // the push button

        pull: up
    }
    out led: bit[4] @ Demo.led[3:0]
}
"#,
        );
    }

    #[test]
    fn test_format_keeps_generic_parameters_with_comments_apart() {
        // Joined on one line, the comment would swallow the next parameter
        assert_unchanged(
            r#"entity Sim<
    // rounds of training
    const ROUNDS: nat = 1, // per level
    const DEPTH: nat = 16,
    'clk: 100MHz
> {
    in clk: clock<'clk>
}
"#,
        );
    }

    #[test]
    fn test_format_leaves_no_spaces_on_blank_lines() {
        let result = format_skalp(TIMED).unwrap();
        assert!(
            result.lines().all(|line| !line.ends_with(' ')),
            "result:\n{result:?}"
        );
    }

    #[test]
    fn test_format_line_comment_never_swallows_code() {
        // A struct literal and an `if` expression stay on one line; the
        // comments inside them must still end theirs
        let source = r#"impl A {
    p = Vec4 { x: a, w: 0x3F800000 // 1.0 in fp32
    }
    r = if fast() { a + b // parallel
    } else { a | b }
}
"#;
        let result = format_skalp(source).unwrap();
        for line in result.lines() {
            if let Some((_, after)) = line.split_once("//") {
                assert!(
                    !after.contains('}') && !after.contains("else"),
                    "code after a comment:\n{result}"
                );
            }
        }
        assert_eq!(format_skalp(&result).unwrap(), result);
    }

    #[test]
    fn test_format_keeps_function_bodies() {
        assert_unchanged(
            r#"/// Reverses four bits
pub fn bit_reverse_4(input: bit[4]) -> bit[4] {
    let mut result = 0 as bit[4];
    for i in 0..4 {
        result = result | ((input >> i) & 1) << (3 - i);
    }

    // the value
    return match result {
        0 => 15,
        _ => {
            let mut count: nat[6] = 0;
            if (count & 1) == 0 {
                count = count + 1;
            }

            count
        }
    };
}

pub fn zero() -> bit[4] {
    return 0
}
"#,
        );
    }

    #[test]
    fn test_format_keeps_comments_where_they_are() {
        assert_unchanged(
            r#"impl A {
    signal r: bit = 0 // the register
    signal s: bit = 0

    on(clk.rise) {
        match state {
            // filling the buffer
            0 => {
                r = 1
            }
            _ => {
                r = 0 // idle
            }
        }
        if (rst) {
            s = 0
        } else if (en) {
            s = r
        } else {
            s = s
        }
        // after the branches
        r = s
    }

    // the output
    q = if s {
        // high
        1
    } else {
        0
    }
}
"#,
        );
    }

    #[test]
    fn test_format_keeps_separators_as_written() {
        assert_unchanged(
            r#"enum Opcode {
    Nop = 0,  // no operation
    Draw = 1, // one triangle
    Flush = 2
}

struct Pixel {
    x: bit[16],
    y: bit[16],
}

impl Top {
    let u = Counter {
        clk: clk,
        // the enable is tied off
        enable: 1,
    }

    count = u.count
}
"#,
        );
    }

    #[test]
    fn test_format_keeps_type_aliases_grouped() {
        assert_unchanged(
            r#"// Signed
pub type i8 = Int<8, true>;
pub type i16 = Int<16, true>;

// Unsigned
pub type u8 = Int<8, false>;
"#,
        );
    }

    #[test]
    fn test_format_spaces_colons_by_their_meaning() {
        let source = "impl A {\n    r = c ? a : b\n    s = x[7:0]\n}\n\
                      fn f(m:[[bit[8]; 4]; 4]) -> bit[8] {\n    return m[0][0]\n}\n";
        let result = format_skalp(source).unwrap();
        assert!(result.contains("r = c ? a : b"), "result:\n{result}");
        assert!(result.contains("s = x[7:0]"), "result:\n{result}");
        assert!(
            result.contains("fn f(m: [[bit[8]; 4]; 4])"),
            "result:\n{result}"
        );
    }

    #[test]
    fn test_format_keeps_the_authors_lines() {
        assert_unchanged(
            r#"#[safety_mechanism(type = tmr)]
pub entity Narrow<const W_IN: nat, const W_OUT: nat>
where W_OUT <= W_IN {
    in x: bit[W_IN]
    out y: stream<bit[W_OUT]>
}

impl Narrow {
    signal wide: bit[48] = ({30'b0, p01, 6'b0}) +
        ({24'b0, p10, 12'b0}) +
        {{W_IN{x[W_IN - 1]}}, x}
    signal level: bit[3] = if over { 4 }
        else if under { 2 }
        else { 0 }
    signal origin: Vec4 = Vec4 {
        x: 0, y: 0,
        z: 0, w: 0x3F800000
    }
    signal root: fp<F> = sqrt<F>(x)

    inst mux = RefclkMux {}
    inst h = Halver { eclk: eclk }
    inst iddr = IDDRX4 {
        D: dl.Z, ECLK: eclk, SCLK: sclk,
        Q0: q0, Q1: q1,
    }
    inst ctrl = Controller<20, 9, 49,
        0, 114> {
        clk: clk
    }

    on(clk.rise) {
        if (over) { hits = hits + 1 } else { misses = misses + 1 }
        if (under) { // too low
            lows = lows + 1
        }
    }
}

impl Abs for fp32 {
    fn abs(self) -> fp32 {
        return self
    }
}
"#,
        );
    }

    #[test]
    fn test_format_aligns_trailing_comments() {
        let source = r#"entity A {
    in a: bit // one
    in wider: bit[8]   // two
    in c: bit

    out a_very_long_name_that_would_push_every_comment_out: bit[32] // far
    out q: bit // near
}
"#;
        let result = format_skalp(source).unwrap();
        assert_eq!(
            result,
            r#"entity A {
    in a: bit        // one
    in wider: bit[8] // two
    in c: bit

    out a_very_long_name_that_would_push_every_comment_out: bit[32] // far
    out q: bit // near
}
"#
        );
        assert_eq!(format_skalp(&result).unwrap(), result);
    }

    #[test]
    fn test_format_wraps_long_lines() {
        let source = r#"impl A {
    signal agg_fault: bit = cmd_tmr_fault | pwm_err | curr_tmr_err | wd_err | cmd_sm_fault | curr_sm_fault | ss_sm_fault
    signal ready: bit = if idle == 1 && pending == 1 && request_valid == 0 && quiet == 1 && refresh_due == 0 && update == 0 { 1 } else { 0 }
    signal pattern: bit[128] = {word ^ 16'hF00F, word ^ 16'h0FF0, word ^ 16'hAAAA, word ^ 16'h5555, word ^ 16'h3333, word ^ 16'hCCCC}
    signal level: bit[3] = if fault_overcurrent { 4 } else if fault_command { 2 } else if fault_watchdog_expired { 1 } else { 0 }
    inst iddr = IDDRX4 { D: delayed, ECLK: edge_clock, SCLK: system_clock, RST: reset, Q0: q0, Q1: q1, Q2: q2, Q3: q3 }
    inst dram = ChannelModel<255, 0, 0, 16, DQSCK_CLKS, DQ_SKEW_CLKS, 10, 12, 23, 6, 22, 70, 10, 2080, 10, 8> {
        clk: clk
    }
}
"#;
        let result = format_skalp(source).unwrap();
        assert_eq!(
            result,
            r#"impl A {
    signal agg_fault: bit = cmd_tmr_fault | pwm_err | curr_tmr_err | wd_err | cmd_sm_fault |
        curr_sm_fault | ss_sm_fault
    signal ready: bit = if idle == 1 && pending == 1 && request_valid == 0 && quiet == 1 &&
        refresh_due == 0 && update == 0 { 1 } else { 0 }
    signal pattern: bit[128] = {word ^ 16'hF00F, word ^ 16'h0FF0, word ^ 16'hAAAA, word ^ 16'h5555,
        word ^ 16'h3333, word ^ 16'hCCCC}
    signal level: bit[3] = if fault_overcurrent { 4 } else if fault_command { 2 }
        else if fault_watchdog_expired { 1 } else { 0 }
    inst iddr = IDDRX4 {
        D: delayed, ECLK: edge_clock, SCLK: system_clock, RST: reset, Q0: q0, Q1: q1, Q2: q2, Q3: q3
    }
    inst dram = ChannelModel<255, 0, 0, 16, DQSCK_CLKS, DQ_SKEW_CLKS, 10, 12, 23, 6, 22, 70, 10,
        2080, 10, 8> {
        clk: clk
    }
}
"#
        );
        // Wrapped code is laid out as if written that way: nothing left to do
        assert_eq!(format_skalp(&result).unwrap(), result);
        assert!(result.lines().all(|line| line.chars().count() <= 100));
    }

    #[test]
    fn test_format_wraps_to_the_given_width() {
        let source = "impl A {\n    total = first_operand + second_operand + third_operand\n}\n";
        assert_unchanged(source);
        let narrow = FormatOptions {
            line_width: 38,
            indent_width: 4,
        };
        assert_eq!(
            format_skalp_with_options(source, &narrow).unwrap(),
            "impl A {\n    total = first_operand +\n        second_operand + third_operand\n}\n"
        );
    }

    #[test]
    fn test_format_spreads_a_long_constraint_block() {
        let source = r#"entity Pins {
    inout gpio: bit[8] @ { pins: ["AD23", "AC24", "AC25", "AC26", "AB26", "AB23", "AB24", "AD26"], io_standard: "LVCMOS18H" }
    in clk: clock @ { pin: "P24", io_standard: "LVCMOS33" }
}
"#;
        assert_eq!(
            format_skalp(source).unwrap(),
            r#"entity Pins {
    inout gpio: bit[8] @ {
        pins: ["AD23", "AC24", "AC25", "AC26", "AB26", "AB23", "AB24", "AD26"],
        io_standard: "LVCMOS18H"
    }
    in clk: clock @ { pin: "P24", io_standard: "LVCMOS33" }
}
"#
        );
    }

    #[test]
    fn test_format_leaves_a_line_with_nowhere_to_break() {
        // A long comment is not code, and a long name cannot be cut
        assert_unchanged(
            "impl A {\n    x = y // a remark that runs on and on, far past the hundredth column of this line, and that is its author's business\n    a_name_that_is_much_too_long_for_its_own_good_and_runs_past_the_hundredth_column_of_this_line_all_by_itself = 1\n}\n",
        );
    }

    #[test]
    fn test_format_keeps_an_else_chain_level() {
        // Written flat, with the closing braces gathered at the end
        assert_unchanged(
            r#"impl A {
    let code: bit[8] = if unknown == 1 { 7 }
        else { if busy == 1 && known == 0 { 25 }
        else { if command == 1 && second == 0 &&
            (pending == 1 || pending == 2) { 17 }
        else { 0 } } }
    // the next statement's comment
    let next: bit = 0
}
"#,
        );
    }
}
