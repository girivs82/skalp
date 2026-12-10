//! Wrapping of lines longer than the line width.
//!
//! The formatter keeps the line breaks an author wrote (see `fmt_inline`),
//! so wrapping is done by writing the break a careful author would have:
//! a line that is too long gets one line break at the best place to break
//! it, the result is formatted again, and so on until every line fits or
//! has no place left to break. What a break looks like (the indentation of
//! the continuation, a block spread over lines) is therefore decided in one
//! place, and wrapped code is laid out exactly like code written that way.

use crate::syntax::{SyntaxKind, SyntaxNode, SyntaxToken};

/// Rounds of breaking and formatting; each round breaks every long line
/// once, so this bounds the pieces one line can be cut into
const MAX_ROUNDS: usize = 64;

/// Break the lines of `formatted` that are longer than `width`, with
/// `reformat` laying the text out again after each round of breaks. Returns
/// `formatted` itself when nothing is too long.
pub(super) fn wrap_long_lines(
    formatted: String,
    width: usize,
    parse: impl Fn(&str) -> Option<SyntaxNode>,
    reformat: impl Fn(&str) -> Option<String>,
) -> String {
    let mut text = formatted;
    for _ in 0..MAX_ROUNDS {
        let Some(root) = parse(&text) else {
            break;
        };
        let breaks = breaks_for_long_lines(&root, &text, width);
        if breaks.is_empty() {
            break;
        }
        let mut broken = text.clone();
        for offset in breaks.iter().rev() {
            broken.insert(*offset, '\n');
        }
        match reformat(&broken) {
            // A break the formatter joined again makes no progress
            Some(next) if next != text => text = next,
            _ => break,
        }
    }
    text
}

/// A place where a line may be broken
#[derive(Debug, Clone)]
struct Candidate {
    /// Where the line breaks go; an opened brace takes one after it and one
    /// before the brace that closes it
    offsets: Vec<usize>,
    /// How deep in brackets the place lies, counted from the line's start
    depth: i32,
    /// Lower breaks first among places of one depth
    rank: u8,
    /// The column the line would end at
    column: usize,
}

/// A last resort: after the `=` of a declaration, before a match arm's value
const RANK_LAST_RESORT: u8 = 9;

fn breaks_for_long_lines(root: &SyntaxNode, text: &str, width: usize) -> Vec<usize> {
    // The code tokens of each line
    let mut line_starts = vec![0usize];
    for (offset, byte) in text.bytes().enumerate() {
        if byte == b'\n' {
            line_starts.push(offset + 1);
        }
    }
    let line_of = |offset: usize| line_starts.partition_point(|start| *start <= offset) - 1;

    let mut lines: Vec<Vec<SyntaxToken>> = vec![Vec::new(); line_starts.len()];
    for token in root
        .descendants_with_tokens()
        .filter_map(|element| element.into_token())
    {
        if matches!(token.kind(), SyntaxKind::Whitespace | SyntaxKind::Comment) {
            continue;
        }
        let start: usize = token.text_range().start().into();
        lines[line_of(start)].push(token);
    }

    let mut breaks = Vec::new();
    for (line, tokens) in lines.iter().enumerate() {
        let Some(last) = tokens.last() else {
            continue;
        };
        let line_start = line_starts[line];
        let column_of = |offset: usize| text[line_start..offset].chars().count();
        let code_end: usize = last.text_range().end().into();
        // A token over several lines (a block comment is not code; a
        // string could be) is none of this line's business
        if line_of(code_end.saturating_sub(1)) != line || column_of(code_end) <= width {
            continue;
        }
        if let Some(candidate) = best_break(tokens, width, &column_of) {
            breaks.extend(candidate.offsets);
        }
    }
    breaks.sort_unstable();
    breaks.dedup();
    breaks
}

fn best_break(
    tokens: &[SyntaxToken],
    width: usize,
    column_of: &impl Fn(usize) -> usize,
) -> Option<Candidate> {
    let candidates = candidates(tokens, column_of);
    let order = |c: &Candidate| (c.rank == RANK_LAST_RESORT, c.depth, c.rank);

    // The outermost place that leaves a first line within the width; of
    // several alike, the last, so that the line is filled
    let fitting = || candidates.iter().filter(|c| c.column <= width);
    if let Some(best) = fitting().map(order).min() {
        return fitting().rfind(|c| order(c) == best).cloned();
    }
    // None fits: the first of the outermost shortens the line the most. (A
    // last resort that leaves the line too long is no help.)
    let overlong = candidates.iter().filter(|c| c.rank != RANK_LAST_RESORT);
    let best = overlong.clone().map(order).min()?;
    overlong.clone().find(|c| order(c) == best).cloned()
}

fn parent_kind(token: &SyntaxToken) -> Option<SyntaxKind> {
    token.parent().map(|parent| parent.kind())
}

/// Angle brackets are brackets only where they hold a list
fn is_angle_bracket(token: &SyntaxToken) -> bool {
    use SyntaxKind::*;
    matches!(token.kind(), Lt | Gt)
        && matches!(
            parent_kind(token),
            Some(
                GenericParamList
                    | ArgList
                    | WidthSpec
                    | ClockType
                    | ResetType
                    | BitType
                    | NatType
                    | IntType
                    | LogicType
                    | StreamType
            )
        )
}

fn opens(token: &SyntaxToken) -> bool {
    use SyntaxKind::*;
    matches!(token.kind(), LParen | LBracket | LBrace | HashBracket)
        || (token.kind() == Lt && is_angle_bracket(token))
}

fn closes(token: &SyntaxToken) -> bool {
    use SyntaxKind::*;
    matches!(token.kind(), RParen | RBracket | RBrace)
        || (token.kind() == Gt && is_angle_bracket(token))
}

/// Braces whose content takes lines of its own when it does not fit:
/// `inst x = E {`, the connections, `}`. (A concatenation is filled like
/// any list instead.)
fn spreads_over_lines(brace: &SyntaxToken) -> bool {
    use SyntaxKind::*;
    matches!(
        parent_kind(brace),
        Some(
            InstanceDecl
                | StructLiteral
                | BlockStmt
                | PhysicalConstraintBlock
                | TimingConstraintBlock
                | GlobalConstraintBlock
                | BankBlock
                | FloorplanBlock
                | RegionBlock
                | IoDefaultsBlock
                | GroupBlock
        )
    )
}

fn candidates(tokens: &[SyntaxToken], column_of: &impl Fn(usize) -> usize) -> Vec<Candidate> {
    use SyntaxKind::*;
    let end = |token: &SyntaxToken| -> usize { token.text_range().end().into() };
    let start = |token: &SyntaxToken| -> usize { token.text_range().start().into() };

    let mut found = Vec::new();
    let mut depth = 0i32;
    for (index, token) in tokens.iter().enumerate() {
        if closes(token) {
            depth -= 1;
        }
        let here = depth;
        if opens(token) {
            depth += 1;
        }
        // A break needs something after it on the line
        let Some(next) = tokens.get(index + 1) else {
            break;
        };
        let after = |rank: u8, depth: i32| Candidate {
            offsets: vec![end(token)],
            depth,
            rank,
            column: column_of(end(token)),
        };

        match token.kind() {
            // An opened brace whose content gets lines of its own
            LBrace if spreads_over_lines(token) => {
                let mut level = 0;
                let close = tokens[index + 1..].iter().find(|t| {
                    if t.kind() == LBrace {
                        level += 1;
                    } else if t.kind() == RBrace {
                        if level == 0 {
                            return true;
                        }
                        level -= 1;
                    }
                    false
                });
                if let Some(close) = close {
                    if start(close) > end(token) && next.kind() != RBrace {
                        found.push(Candidate {
                            offsets: vec![end(token), start(close)],
                            depth: here,
                            rank: 1,
                            column: column_of(end(token)),
                        });
                    }
                }
            }
            Comma => found.push(after(1, here)),
            // `if a { x } else if b { y } else { z }` as an expression:
            // each branch on a line
            RBrace if next.kind() == ElseKw && parent_kind(next) == Some(IfExpr) => {
                found.push(after(1, here));
            }
            Colon if parent_kind(token) == Some(TernaryExpr) => found.push(after(2, here)),
            PipePipe | AmpAmp if parent_kind(token) == Some(BinaryExpr) => {
                found.push(after(2, here));
            }
            Pipe | Caret | Amp | Plus | Minus | WidenAdd
                if parent_kind(token) == Some(BinaryExpr) =>
            {
                found.push(after(3, here));
            }
            Star | Slash | Percent | Shl | Shr | Eq | Neq | Lt | Gt | Le | Ge
                if parent_kind(token) == Some(BinaryExpr) =>
            {
                found.push(after(4, here));
            }
            Assign
                if matches!(
                    parent_kind(token),
                    Some(SignalDecl | VariableDecl | ConstantDecl | LetStmt | AssignmentStmt)
                ) =>
            {
                found.push(after(RANK_LAST_RESORT, here));
            }
            FatArrow if parent_kind(token) == Some(MatchArm) => {
                found.push(after(RANK_LAST_RESORT, here));
            }
            _ => {}
        }
    }
    found
}
