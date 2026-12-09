//! Building the temporal layer of an implementation: concurrent assertions
//! (`assert property`, `assume property`, `cover property`, `expect`),
//! formal blocks and covergroups, with the sequences and properties they
//! check.
//!
//! The syntax tree comes from `Parser::parse_temporal_expression`. A boolean
//! condition is an ordinary expression node; every temporal operator has its
//! own node kind.

use super::{HirBuilderContext, HirError};
use crate::hir::*;
use crate::syntax::{SyntaxKind, SyntaxNode, SyntaxNodeExt};
use indexmap::IndexMap;

/// A property as an assertion takes it: with the clock and `disable iff`
/// condition its clocking prefix gives, if it has one
pub(super) struct ClockedProperty {
    clock: Option<HirClockEdge>,
    disable_iff: Option<HirExpression>,
    property: HirProperty,
}

/// A verification item at the top level of an implementation
pub(super) enum ImplVerificationItem {
    /// A concurrent assertion
    Property(HirFormalProperty),
    /// An unclocked check of an entity with no clock whose property holds
    /// or fails within one evaluation (a boolean, or `a |-> b` of
    /// booleans): an immediate assertion, assumption or cover of the
    /// combinational logic
    Immediate(HirStatement),
}

/// The condition `property` checks, if it is decided within one
/// evaluation: a boolean, or an overlapping implication of booleans
/// (`a |-> b` checks `!a || b`)
fn combinational_condition(property: &HirProperty) -> Option<HirExpression> {
    match property {
        HirProperty::Sequence(HirSequence::Boolean(condition)) => Some(condition.clone()),
        HirProperty::Implication {
            antecedent: HirSequence::Boolean(antecedent),
            consequent,
            overlapping: true,
        } => Some(HirExpression::Binary(HirBinaryExpr {
            left: Box::new(HirExpression::Unary(HirUnaryExpr {
                op: HirUnaryOp::Not,
                operand: Box::new(antecedent.clone()),
            })),
            op: HirBinaryOp::LogicalOr,
            right: Box::new(combinational_condition(consequent)?),
            is_trait_op: false,
            impl_style: ImplStyle::default(),
        })),
        _ => None,
    }
}

/// What the temporal layer of the implementation being built knows
#[derive(Default)]
pub(super) struct TemporalScope {
    /// Named sequences and properties (`sequence name { ... }`,
    /// `property name { ... }`), by name
    declarations: IndexMap<String, SyntaxNode>,
    /// The declarations being expanded, innermost last, to catch a
    /// declaration that names itself
    expanding: Vec<String>,
    /// Clock ports of the entity: an unclocked property samples on the
    /// rising edge of the only one
    clocks: Vec<(String, PortId)>,
    /// Labels given so far, which must differ
    labels: IndexMap<String, ()>,
}

/// Whether `kind` is one of the temporal operator nodes (anything else in a
/// temporal expression is a boolean condition)
fn is_temporal_kind(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::TemporalExpr
            | SyntaxKind::ImplicationExpr
            | SyntaxKind::PropAlwaysExpr
            | SyntaxKind::PropEventuallyExpr
            | SyntaxKind::PropClockedExpr
            | SyntaxKind::PropUntilExpr
            | SyntaxKind::PropOrExpr
            | SyntaxKind::PropAndExpr
            | SyntaxKind::PropNotExpr
            | SyntaxKind::PropStrengthExpr
            | SyntaxKind::PropGroupExpr
            | SyntaxKind::SeqIntersectExpr
            | SyntaxKind::SeqThroughoutExpr
            | SyntaxKind::SeqDelayExpr
            | SyntaxKind::SeqRepeatExpr
    )
}

/// Whether `kind` is a postfix node that the parser leaves as a sibling of
/// the expression it applies to: `a.x` is `[IdentExpr(a), FieldExpr(.x)]`,
/// and building the `FieldExpr` builds the whole chain
fn is_postfix_kind(kind: SyntaxKind) -> bool {
    matches!(
        kind,
        SyntaxKind::FieldExpr | SyntaxKind::IndexExpr | SyntaxKind::CallExpr | SyntaxKind::CastExpr
    )
}

/// The operand nodes among `nodes`: a postfix chain counts once, as its
/// last node
fn group_operands(nodes: impl Iterator<Item = SyntaxNode>) -> Vec<SyntaxNode> {
    let mut operands: Vec<SyntaxNode> = Vec::new();
    for node in nodes {
        let extends_previous = is_postfix_kind(node.kind())
            && operands
                .last()
                .is_some_and(|previous| !is_temporal_kind(previous.kind()));
        if extends_previous {
            *operands.last_mut().expect("checked above") = node;
        } else {
            operands.push(node);
        }
    }
    operands
}

/// The operand nodes of a temporal node: its child nodes other than delays,
/// repetitions, clocking events and `disable iff`, with each postfix chain
/// counted once
fn operands(node: &SyntaxNode) -> Vec<SyntaxNode> {
    group_operands(node.children().filter(|n| {
        !matches!(
            n.kind(),
            SyntaxKind::DelayExpr
                | SyntaxKind::RepetitionExpr
                | SyntaxKind::ClockingEvent
                | SyntaxKind::DisableIff
                | SyntaxKind::VerificationBounds
        )
    }))
}

/// The text of the first token of `kind` directly in `node`
fn token_text(node: &SyntaxNode, kind: SyntaxKind) -> Option<String> {
    node.first_token_of_kind(kind).map(|t| t.text().to_string())
}

/// Whether `node` directly holds an identifier token reading `text`
fn has_ident(node: &SyntaxNode, text: &str) -> bool {
    node.children_with_tokens()
        .filter_map(|e| e.into_token())
        .any(|t| t.kind() == SyntaxKind::Ident && t.text() == text)
}

/// The integer literals directly in `node`, in order
fn int_literals(node: &SyntaxNode) -> Vec<u32> {
    node.children_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| t.kind() == SyntaxKind::IntLiteral)
        .filter_map(|t| t.text().replace('_', "").parse().ok())
        .collect()
}

/// The `name:` label of a formal property node: an identifier token
/// followed by a colon, both directly in the node
fn property_label(node: &SyntaxNode) -> Option<String> {
    let tokens: Vec<_> = node
        .children_with_tokens()
        .filter_map(|e| e.into_token())
        .filter(|t| !t.kind().is_trivia())
        .collect();
    tokens.windows(2).find_map(|pair| {
        (pair[0].kind() == SyntaxKind::Ident && pair[1].kind() == SyntaxKind::Colon)
            .then(|| pair[0].text().to_string())
    })
}

impl HirBuilderContext {
    fn temporal_error(&mut self, node: &SyntaxNode, message: impl Into<String>) {
        self.errors.push(HirError {
            message: message.into(),
            span: self.make_span(node),
        });
    }

    pub(super) fn next_formal_id(&mut self) -> u32 {
        let id = self.next_formal_id;
        self.next_formal_id += 1;
        id
    }

    /// Start the temporal scope of an implementation of an entity with
    /// `ports`, whose items are `items`: gather its named sequences and
    /// properties, including those inside formal blocks
    pub(super) fn enter_temporal_scope(&mut self, items: &SyntaxNode, ports: &[HirPort]) {
        let mut scope = TemporalScope {
            clocks: ports
                .iter()
                .filter(|p| matches!(p.port_type, HirType::Clock(_)))
                .map(|p| (p.name.clone(), p.id))
                .collect(),
            ..TemporalScope::default()
        };
        let mut declarations = Vec::new();
        for child in items.children() {
            match child.kind() {
                SyntaxKind::PropertyStmt | SyntaxKind::SequenceStmt => declarations.push(child),
                SyntaxKind::FormalBlock => declarations.extend(child.children().filter(|n| {
                    matches!(
                        n.kind(),
                        SyntaxKind::PropertyStmt | SyntaxKind::SequenceStmt
                    )
                })),
                _ => {}
            }
        }
        for declaration in declarations {
            let Some(name) = token_text(&declaration, SyntaxKind::Ident) else {
                continue;
            };
            if scope.declarations.contains_key(&name) {
                self.temporal_error(
                    &declaration,
                    format!("two sequences or properties are named `{name}`"),
                );
                continue;
            }
            scope.declarations.insert(name, declaration);
        }
        self.temporal_scope = scope;
    }

    /// End the temporal scope of the implementation
    pub(super) fn exit_temporal_scope(&mut self) {
        self.temporal_scope = TemporalScope::default();
    }

    /// Record the label `name` of a property or covergroup of the
    /// implementation; labels must differ
    fn claim_label(&mut self, node: &SyntaxNode, name: &str) {
        if self
            .temporal_scope
            .labels
            .insert(name.to_string(), ())
            .is_some()
        {
            self.temporal_error(
                node,
                format!("two properties or covergroups of this implementation are named `{name}`"),
            );
        }
    }

    /// The clock an unclocked property or covergroup samples on: the rising
    /// edge of the entity's only clock
    fn default_clock(&mut self, node: &SyntaxNode, what: &str) -> Option<HirClockEdge> {
        match self.temporal_scope.clocks.as_slice() {
            [(_, id)] => Some(HirClockEdge::Posedge(HirExpression::Port(*id))),
            [] => {
                self.temporal_error(
                    node,
                    format!(
                        "{what} needs a clock, and the entity has no clock port: \
                         write `@(posedge clk)` before it"
                    ),
                );
                None
            }
            clocks => {
                let names: Vec<_> = clocks.iter().map(|(n, _)| format!("`{n}`")).collect();
                self.temporal_error(
                    node,
                    format!(
                        "{what} needs a clock, and the entity has several ({}): \
                         say which with `@(posedge clk)`",
                        names.join(", ")
                    ),
                );
                None
            }
        }
    }

    /// Build a clocking event: `@(posedge clk)`, `@(negedge clk)`,
    /// `@(clk.rise)`, `@(clk.fall)`, or `@(clk)` for any edge
    fn build_clocking_event(&mut self, node: &SyntaxNode) -> Option<HirClockEdge> {
        let expr_node = operands(node).into_iter().next()?;
        // `clk.rise` / `clk.fall`: a FieldExpr after the clock it applies to
        if expr_node.kind() == SyntaxKind::FieldExpr {
            let field = expr_node
                .children_with_tokens()
                .filter_map(|e| e.into_token())
                .filter(|t| !t.kind().is_trivia())
                .last()
                .map(|t| t.text().to_string());
            if let (Some(field @ ("rise" | "fall")), Some(base)) =
                (field.as_deref(), expr_node.prev_sibling())
            {
                if has_ident(node, "posedge") || has_ident(node, "negedge") {
                    self.temporal_error(
                        node,
                        format!("give the edge once: `@(posedge clk)` or `@(clk.{field})`"),
                    );
                    return None;
                }
                let clock = self.build_expression(&base)?;
                return Some(if field == "rise" {
                    HirClockEdge::Posedge(clock)
                } else {
                    HirClockEdge::Negedge(clock)
                });
            }
        }
        let clock = self.build_expression(&expr_node)?;
        Some(if has_ident(node, "posedge") {
            HirClockEdge::Posedge(clock)
        } else if has_ident(node, "negedge") {
            HirClockEdge::Negedge(clock)
        } else {
            HirClockEdge::Edge(clock)
        })
    }

    /// The named sequence or property an operand names, if it is a bare
    /// identifier naming one
    fn named_declaration(&mut self, node: &SyntaxNode) -> Option<(String, SyntaxNode)> {
        if node.kind() != SyntaxKind::IdentExpr || node.children().next().is_some() {
            return None;
        }
        let name = token_text(node, SyntaxKind::Ident)?;
        let declaration = self.temporal_scope.declarations.get(&name)?.clone();
        if self.symbols.lookup(&name).is_some() {
            self.temporal_error(
                node,
                format!("`{name}` names both a sequence or property and a signal or port"),
            );
            return None;
        }
        Some((name, declaration))
    }

    /// Build a whole temporal expression (a `TemporalExpr` node, or the
    /// property inside one), with its clocking prefix
    pub(super) fn build_clocked_property(&mut self, node: &SyntaxNode) -> Option<ClockedProperty> {
        match node.kind() {
            SyntaxKind::TemporalExpr | SyntaxKind::PropGroupExpr => {
                let inner = node.children().next()?;
                self.build_clocked_property(&inner)
            }
            SyntaxKind::PropClockedExpr => {
                let clock = self
                    .build_clocking_event(&node.first_child_of_kind(SyntaxKind::ClockingEvent)?)?;
                let disable_iff = match node.first_child_of_kind(SyntaxKind::DisableIff) {
                    Some(disable) => {
                        let condition = group_operands(disable.children()).into_iter().next()?;
                        Some(self.build_expression(&condition)?)
                    }
                    None => None,
                };
                let body = operands(node).into_iter().next()?;
                let inner = self.build_clocked_property(&body)?;
                if inner.clock.is_some() {
                    self.temporal_error(node, "the property is given two clocks");
                    return None;
                }
                if disable_iff.is_some() && inner.disable_iff.is_some() {
                    self.temporal_error(node, "the property is given two `disable iff` conditions");
                    return None;
                }
                Some(ClockedProperty {
                    clock: Some(clock),
                    disable_iff: disable_iff.or(inner.disable_iff),
                    property: inner.property,
                })
            }
            _ => {
                if let Some((name, declaration)) = self.named_declaration(node) {
                    return self.expand_declaration(node, &name, &declaration);
                }
                Some(ClockedProperty {
                    clock: None,
                    disable_iff: None,
                    property: self.build_property_node(node)?,
                })
            }
        }
    }

    /// Expand the named sequence or property `name`, declared by
    /// `declaration`, where `node` names it
    fn expand_declaration(
        &mut self,
        node: &SyntaxNode,
        name: &str,
        declaration: &SyntaxNode,
    ) -> Option<ClockedProperty> {
        if self.temporal_scope.expanding.iter().any(|n| n == name) {
            let mut chain = self.temporal_scope.expanding.clone();
            chain.push(name.to_string());
            self.temporal_error(
                node,
                format!(
                    "`{name}` is defined in terms of itself ({})",
                    chain.join(" -> ")
                ),
            );
            return None;
        }
        let body = declaration.first_child_of_kind(SyntaxKind::TemporalExpr)?;
        self.temporal_scope.expanding.push(name.to_string());
        let built = self.build_clocked_property(&body);
        self.temporal_scope.expanding.pop();
        let built = built?;
        if declaration.kind() == SyntaxKind::SequenceStmt
            && !matches!(built.property, HirProperty::Sequence(_))
        {
            self.temporal_error(
                declaration,
                format!("sequence `{name}` holds a property, not a sequence: declare it with `property`"),
            );
            return None;
        }
        Some(built)
    }

    /// Build a property with no clocking prefix
    fn build_property_node(&mut self, node: &SyntaxNode) -> Option<HirProperty> {
        let ops = operands(node);
        match node.kind() {
            SyntaxKind::TemporalExpr | SyntaxKind::PropGroupExpr => {
                self.build_property_node(ops.first()?)
            }
            SyntaxKind::PropClockedExpr => {
                self.temporal_error(
                    node,
                    "a clocking event can only start the whole property of an assertion",
                );
                None
            }
            SyntaxKind::PropAlwaysExpr => Some(HirProperty::Always(Box::new(
                self.build_property_node(ops.first()?)?,
            ))),
            SyntaxKind::PropEventuallyExpr => Some(HirProperty::Eventually(Box::new(
                self.build_property_node(ops.first()?)?,
            ))),
            SyntaxKind::PropNotExpr => Some(HirProperty::Not(Box::new(
                self.build_property_node(ops.first()?)?,
            ))),
            SyntaxKind::PropAndExpr | SyntaxKind::PropOrExpr => {
                let left = self.build_property_node(ops.first()?);
                let right = self.build_property_node(ops.get(1)?);
                let (left, right) = (Box::new(left?), Box::new(right?));
                Some(if node.kind() == SyntaxKind::PropAndExpr {
                    HirProperty::And(left, right)
                } else {
                    HirProperty::Or(left, right)
                })
            }
            SyntaxKind::PropUntilExpr => {
                let left = self.build_property_node(ops.first()?);
                let right = self.build_property_node(ops.get(1)?);
                Some(HirProperty::Until {
                    left: Box::new(left?),
                    right: Box::new(right?),
                    strong: has_ident(node, "s_until"),
                })
            }
            SyntaxKind::PropStrengthExpr => {
                let strong = node.first_token_of_kind(SyntaxKind::StrongKw).is_some();
                match self.build_property_node(ops.first()?)? {
                    HirProperty::Until { left, right, .. } => Some(HirProperty::Until {
                        left,
                        right,
                        strong,
                    }),
                    _ => {
                        self.temporal_error(
                            node,
                            "`strong(...)` and `weak(...)` take an `until` property: \
                             `strong(a until b)`",
                        );
                        None
                    }
                }
            }
            SyntaxKind::ImplicationExpr => {
                let antecedent =
                    self.build_sequence_node(ops.first()?, "the left side of `|->` or `|=>`");
                let consequent = self.build_property_node(ops.get(1)?);
                Some(HirProperty::Implication {
                    antecedent: antecedent?,
                    consequent: Box::new(consequent?),
                    overlapping: node.first_token_of_kind(SyntaxKind::Implies).is_some(),
                })
            }
            _ => {
                if let Some((name, declaration)) = self.named_declaration(node) {
                    let built = self.expand_declaration(node, &name, &declaration)?;
                    if built.clock.is_some() || built.disable_iff.is_some() {
                        self.temporal_error(
                            node,
                            format!(
                                "`{name}` has its own clock or `disable iff`, so it can only be \
                                 asserted whole: `assert property ({name})`"
                            ),
                        );
                        return None;
                    }
                    return Some(built.property);
                }
                Some(HirProperty::Sequence(
                    self.build_sequence_node(node, "here")?,
                ))
            }
        }
    }

    /// Build a sequence; `role` names where it stands, for errors
    fn build_sequence_node(&mut self, node: &SyntaxNode, role: &str) -> Option<HirSequence> {
        let ops = operands(node);
        match node.kind() {
            SyntaxKind::SeqDelayExpr => {
                let delay =
                    self.build_cycle_range(&node.first_child_of_kind(SyntaxKind::DelayExpr)?)?;
                // `##n b` has one operand, `a ##n b` two
                let leading = node
                    .children()
                    .next()
                    .is_some_and(|n| n.kind() == SyntaxKind::DelayExpr);
                let (before, after) = if leading {
                    (None, ops.first()?)
                } else {
                    (Some(ops.first()?), ops.get(1)?)
                };
                let before = match before {
                    Some(before) => Some(Box::new(self.build_sequence_node(before, role)?)),
                    None => None,
                };
                let after = self.build_sequence_node(after, role)?;
                Some(HirSequence::Delay {
                    before,
                    delay,
                    after: Box::new(after),
                })
            }
            SyntaxKind::SeqRepeatExpr => {
                let sequence = self.build_sequence_node(ops.first()?, role)?;
                let repetition = node.first_child_of_kind(SyntaxKind::RepetitionExpr)?;
                let (kind, count) = self.build_repetition(&repetition)?;
                if kind != HirRepetitionKind::Consecutive
                    && !matches!(sequence, HirSequence::Boolean(_))
                {
                    self.temporal_error(
                        node,
                        "`[->n]` and `[=n]` repeat a boolean condition, not a sequence",
                    );
                    return None;
                }
                Some(HirSequence::Repetition {
                    sequence: Box::new(sequence),
                    kind,
                    count,
                })
            }
            SyntaxKind::SeqIntersectExpr => {
                let left = self.build_sequence_node(ops.first()?, "an operand of `intersect`");
                let right = self.build_sequence_node(ops.get(1)?, "an operand of `intersect`");
                Some(HirSequence::Intersect(Box::new(left?), Box::new(right?)))
            }
            SyntaxKind::SeqThroughoutExpr => {
                let condition =
                    self.build_sequence_node(ops.first()?, "the left side of `throughout`");
                let sequence =
                    self.build_sequence_node(ops.get(1)?, "the right side of `throughout`");
                match condition? {
                    HirSequence::Boolean(condition) => Some(HirSequence::Throughout {
                        condition,
                        sequence: Box::new(sequence?),
                    }),
                    _ => {
                        self.temporal_error(
                            node,
                            "the left side of `throughout` must be a boolean condition",
                        );
                        None
                    }
                }
            }
            kind if is_temporal_kind(kind) => match self.build_property_node(node)? {
                HirProperty::Sequence(sequence) => Some(sequence),
                _ => {
                    self.temporal_error(
                        node,
                        format!("a sequence is needed {role}, and this is a property"),
                    );
                    None
                }
            },
            _ => {
                if let Some((name, declaration)) = self.named_declaration(node) {
                    let built = self.expand_declaration(node, &name, &declaration)?;
                    return match built {
                        ClockedProperty {
                            clock: None,
                            disable_iff: None,
                            property: HirProperty::Sequence(sequence),
                        } => Some(sequence),
                        ClockedProperty {
                            property: HirProperty::Sequence(_),
                            ..
                        } => {
                            self.temporal_error(
                                node,
                                format!(
                                    "`{name}` has its own clock or `disable iff`, so it can only \
                                     be asserted whole: `assert property ({name})`"
                                ),
                            );
                            None
                        }
                        _ => {
                            self.temporal_error(
                                node,
                                format!("a sequence is needed {role}, and `{name}` is a property"),
                            );
                            None
                        }
                    };
                }
                Some(HirSequence::Boolean(self.build_expression(node)?))
            }
        }
    }

    /// Build the cycle range of a delay: `##n`, `##[m:n]`, `##[m:$]`
    fn build_cycle_range(&mut self, node: &SyntaxNode) -> Option<HirCycleRange> {
        let numbers = int_literals(node);
        let unbounded = node.first_token_of_kind(SyntaxKind::Dollar).is_some();
        let range = match (numbers.as_slice(), unbounded) {
            ([n], false) => HirCycleRange::exactly(*n),
            ([min], true) => HirCycleRange {
                min: *min,
                max: None,
            },
            ([min, max], false) => HirCycleRange {
                min: *min,
                max: Some(*max),
            },
            _ => {
                self.temporal_error(
                    node,
                    "a delay takes a number of cycles: `##n`, `##[m:n]` or `##[m:$]`",
                );
                return None;
            }
        };
        self.check_cycle_range(node, range)
    }

    /// A cycle range must not run backwards
    fn check_cycle_range(
        &mut self,
        node: &SyntaxNode,
        range: HirCycleRange,
    ) -> Option<HirCycleRange> {
        if range.max.is_some_and(|max| max < range.min) {
            self.temporal_error(
                node,
                format!(
                    "the range [{}:{}] runs backwards",
                    range.min,
                    range.max.unwrap_or_default()
                ),
            );
            return None;
        }
        Some(range)
    }

    /// Build a repetition: `[*n]`, `[*m:n]`, `[*m:$]`, `[*]`, `[+]`,
    /// `[->n]`, `[=n]`
    fn build_repetition(
        &mut self,
        node: &SyntaxNode,
    ) -> Option<(HirRepetitionKind, HirCycleRange)> {
        let kind = if node.first_token_of_kind(SyntaxKind::Arrow).is_some() {
            HirRepetitionKind::Goto
        } else if node
            .first_token_of_kind(SyntaxKind::RepeatEqualOpen)
            .is_some()
        {
            HirRepetitionKind::NonConsecutive
        } else {
            HirRepetitionKind::Consecutive
        };
        let numbers = int_literals(node);
        let unbounded = node.first_token_of_kind(SyntaxKind::Dollar).is_some();
        let count = match (numbers.as_slice(), unbounded) {
            // `[*]`: zero or more; `[+]`: one or more
            ([], _) => HirCycleRange {
                min: u32::from(
                    node.first_token_of_kind(SyntaxKind::RepeatPlusOpen)
                        .is_some(),
                ),
                max: None,
            },
            ([n], false) => HirCycleRange::exactly(*n),
            ([min], true) => HirCycleRange {
                min: *min,
                max: None,
            },
            ([min, max], false) => HirCycleRange {
                min: *min,
                max: Some(*max),
            },
            _ => {
                self.temporal_error(
                    node,
                    "a repetition takes a count: `[*n]`, `[*m:n]` or `[*m:$]`",
                );
                return None;
            }
        };
        self.check_cycle_range(node, count)
            .map(|count| (kind, count))
    }

    /// The message of a concurrent assertion: the string literal after its
    /// property
    fn assertion_message(&mut self, node: &SyntaxNode) -> Option<String> {
        let message = operands(node)
            .into_iter()
            .find(|n| !is_temporal_kind(n.kind()))?;
        match self.build_expression(&message)? {
            HirExpression::Literal(HirLiteral::String(text)) => Some(text),
            _ => {
                self.temporal_error(&message, "the message of an assertion must be a string");
                None
            }
        }
    }

    /// Build a concurrent assertion from `node`, whose property is its
    /// `TemporalExpr` child
    fn build_formal_property(
        &mut self,
        node: &SyntaxNode,
        kind: HirAssertionKind,
        class: HirFormalPropertyType,
    ) -> Option<HirFormalProperty> {
        let name = property_label(node);
        if let Some(name) = &name {
            self.claim_label(node, name);
        }
        let bounds = match node.first_child_of_kind(SyntaxKind::VerificationBounds) {
            Some(bounds) => Some(self.build_verification_bounds(&bounds)?),
            None => None,
        };
        let message = self.assertion_message(node);
        let temporal = node.first_child_of_kind(SyntaxKind::TemporalExpr)?;
        let built = self.build_clocked_property(&temporal)?;
        let clock = match built.clock {
            Some(clock) => clock,
            None => self.default_clock(node, "a concurrent assertion")?,
        };
        Some(HirFormalProperty {
            id: self.next_formal_id(),
            name,
            kind,
            class,
            clock,
            disable_iff: built.disable_iff,
            property: built.property,
            bounds,
            message,
        })
    }

    /// Build an `assume!(condition)` in a formal block: an assumption that
    /// holds in every cycle of the default clock
    fn build_assume_macro_as_property(&mut self, node: &SyntaxNode) -> Option<HirFormalProperty> {
        let arguments = group_operands(
            node.children()
                .filter(|n| n.kind() != SyntaxKind::SeveritySpec),
        );
        let condition = self.build_expression(arguments.first()?)?;
        let message = arguments
            .get(1)
            .and_then(|m| match self.build_expression(m) {
                Some(HirExpression::Literal(HirLiteral::String(text))) => Some(text),
                _ => None,
            });
        let clock = self.default_clock(node, "`assume!` in a formal block")?;
        Some(HirFormalProperty {
            id: self.next_formal_id(),
            name: None,
            kind: HirAssertionKind::Assume,
            class: HirFormalPropertyType::Assertion,
            clock,
            disable_iff: None,
            property: HirProperty::Sequence(HirSequence::Boolean(condition)),
            bounds: None,
            message,
        })
    }

    /// Build `bounded[max]` or `bounded[min:max]`
    fn build_verification_bounds(&mut self, node: &SyntaxNode) -> Option<HirVerificationBounds> {
        match int_literals(node).as_slice() {
            [max] => Some(HirVerificationBounds {
                min_depth: None,
                max_depth: *max,
            }),
            [min, max] if min <= max => Some(HirVerificationBounds {
                min_depth: Some(*min),
                max_depth: *max,
            }),
            _ => {
                self.temporal_error(
                    node,
                    "`bounded[...]` takes a depth `[max]` or a range `[min:max]` with min <= max",
                );
                None
            }
        }
    }

    /// Build the verification item `node` written at the top level of an
    /// implementation. In an entity with no clock port, an unclocked
    /// `assert property`, `assume property`, `cover property` or `expect`
    /// whose property is decided within one evaluation checks the
    /// combinational logic, so it becomes an immediate assertion; any other
    /// property needs a clock
    pub(super) fn build_impl_verification_item(
        &mut self,
        node: &SyntaxNode,
    ) -> Option<ImplVerificationItem> {
        if self.temporal_scope.clocks.is_empty()
            && matches!(
                node.kind(),
                SyntaxKind::AssertStmt
                    | SyntaxKind::ExpectStmt
                    | SyntaxKind::AssumeStmt
                    | SyntaxKind::CoverStmt
            )
        {
            let temporal = node.first_child_of_kind(SyntaxKind::TemporalExpr)?;
            let built = self.build_clocked_property(&temporal)?;
            if built.clock.is_none() {
                let Some(condition) = combinational_condition(&built.property) else {
                    self.default_clock(node, "a concurrent assertion over more than one cycle")?;
                    return None;
                };
                if built.disable_iff.is_some() {
                    self.temporal_error(
                        node,
                        "`disable iff` needs a clocked property, and the entity has no clock port",
                    );
                    return None;
                }
                if let Some(name) = property_label(node) {
                    self.claim_label(node, &name);
                }
                let message = self.assertion_message(node);
                return Some(ImplVerificationItem::Immediate(match node.kind() {
                    SyntaxKind::AssumeStmt => HirStatement::Assume(HirAssumeStatement {
                        id: self.next_assertion_id(),
                        condition,
                        message,
                    }),
                    SyntaxKind::CoverStmt => HirStatement::Cover(HirCoverStatement {
                        id: self.next_cover_id(),
                        condition,
                        message,
                    }),
                    _ => HirStatement::Assert(HirAssertStatement {
                        id: self.next_assertion_id(),
                        condition,
                        message,
                        severity: HirAssertionSeverity::Error,
                    }),
                }));
            }
        }
        self.build_verification_item(node)
            .map(ImplVerificationItem::Property)
    }

    /// Build the verification item `node` of an implementation or formal
    /// block, if it is one: a concurrent assertion or a formal property.
    /// Returns `None` for anything else, or when building fails (and then
    /// says why)
    pub(super) fn build_verification_item(
        &mut self,
        node: &SyntaxNode,
    ) -> Option<HirFormalProperty> {
        use HirAssertionKind::*;
        use HirFormalPropertyType as Class;
        match node.kind() {
            SyntaxKind::AssertStmt
                if node.first_child_of_kind(SyntaxKind::TemporalExpr).is_some() =>
            {
                self.build_formal_property(node, Assert, Class::Assertion)
            }
            SyntaxKind::ExpectStmt => self.build_formal_property(node, Assert, Class::Assertion),
            SyntaxKind::AssumeStmt => self.build_formal_property(node, Assume, Class::Assertion),
            SyntaxKind::CoverStmt => self.build_formal_property(node, Cover, Class::Assertion),
            SyntaxKind::ProveStmt => self.build_formal_property(node, Assert, Class::Assertion),
            SyntaxKind::BoundedProperty => {
                self.build_formal_property(node, Assert, Class::Assertion)
            }
            SyntaxKind::InvariantDecl => self.build_formal_property(node, Assert, Class::Invariant),
            SyntaxKind::SafetyProperty => self.build_formal_property(node, Assert, Class::Safety),
            SyntaxKind::LivenessProperty => {
                self.build_formal_property(node, Assert, Class::Liveness)
            }
            _ => None,
        }
    }

    /// Whether `node` is a concurrent assertion or formal property that
    /// [`Self::build_verification_item`] builds
    pub(super) fn is_verification_item(node: &SyntaxNode) -> bool {
        match node.kind() {
            SyntaxKind::AssertStmt => node.first_child_of_kind(SyntaxKind::TemporalExpr).is_some(),
            SyntaxKind::ExpectStmt
            | SyntaxKind::AssumeStmt
            | SyntaxKind::CoverStmt
            | SyntaxKind::ProveStmt
            | SyntaxKind::BoundedProperty
            | SyntaxKind::InvariantDecl
            | SyntaxKind::SafetyProperty
            | SyntaxKind::LivenessProperty => true,
            _ => false,
        }
    }

    /// Report a concurrent assertion written where only immediate ones may
    /// go (in an event block, function or generate body)
    pub(super) fn reject_procedural_concurrent_assertion(&mut self, node: &SyntaxNode) {
        self.temporal_error(
            node,
            "a concurrent assertion (`assert property`, `assume property`, `cover property`, \
             `expect`) or a property or sequence declaration goes at the top level of an `impl` \
             or in a `formal` block; inside `on(...)`, functions and generate bodies, use \
             `assert(condition)`",
        );
    }

    /// Build a formal block: `formal [name] { ... }`
    pub(super) fn build_formal_block(&mut self, node: &SyntaxNode) -> Option<HirFormalBlock> {
        let name = token_text(node, SyntaxKind::Ident);
        let mut properties = Vec::new();
        for child in node.children() {
            match child.kind() {
                SyntaxKind::PropertyStmt | SyntaxKind::SequenceStmt => {}
                SyntaxKind::AssumeMacroStmt => {
                    properties.extend(self.build_assume_macro_as_property(&child));
                }
                _ if Self::is_verification_item(&child) => {
                    properties.extend(self.build_verification_item(&child));
                }
                SyntaxKind::AssertStmt => self.temporal_error(
                    &child,
                    "a formal block holds concurrent assertions: write `assert property (...)`",
                ),
                _ => {}
            }
        }
        Some(HirFormalBlock {
            id: self.next_formal_id(),
            name,
            properties,
        })
    }

    /// Build a covergroup: `covergroup name [@(event)] { coverpoint ...; cross ...; }`
    pub(super) fn build_covergroup(&mut self, node: &SyntaxNode) -> Option<HirCovergroup> {
        let name = token_text(node, SyntaxKind::Ident)?;
        self.claim_label(node, &name);
        let sampling_event = match node.first_child_of_kind(SyntaxKind::ClockingEvent) {
            Some(event) => self.build_clocking_event(&event)?,
            None => self.default_clock(node, &format!("covergroup `{name}`"))?,
        };

        let mut coverpoints: Vec<HirCoverpoint> = Vec::new();
        let mut crosses = Vec::new();
        let mut ok = true;
        for child in node.children() {
            match child.kind() {
                SyntaxKind::CoverpointDecl => match self.build_coverpoint(&child) {
                    Some(point) => {
                        if coverpoints.iter().any(|p| p.name == point.name) {
                            self.temporal_error(
                                &child,
                                format!(
                                    "covergroup `{name}` has two coverpoints named `{}`: \
                                     label one `coverpoint other_name: ...`",
                                    point.name
                                ),
                            );
                            ok = false;
                        }
                        coverpoints.push(point);
                    }
                    None => ok = false,
                },
                SyntaxKind::CrossDecl => match self.build_cross(&child, &coverpoints) {
                    Some(cross) => crosses.push(cross),
                    None => ok = false,
                },
                _ => {}
            }
        }
        if coverpoints.is_empty() && ok {
            self.temporal_error(node, format!("covergroup `{name}` has no coverpoints"));
            return None;
        }
        ok.then(|| HirCovergroup {
            id: self.next_formal_id(),
            name,
            sampling_event,
            coverpoints,
            crosses,
        })
    }

    /// Build a coverpoint: `coverpoint [name:] expression [{ bins ... }]`
    fn build_coverpoint(&mut self, node: &SyntaxNode) -> Option<HirCoverpoint> {
        let label = property_label(node);
        let expr_node =
            group_operands(node.children().filter(|n| n.kind() != SyntaxKind::BinsDecl))
                .into_iter()
                .next()?;
        let name = match label {
            Some(label) => label,
            None if expr_node.kind() == SyntaxKind::IdentExpr => {
                token_text(&expr_node, SyntaxKind::Ident)?
            }
            None => {
                self.temporal_error(
                    node,
                    "a coverpoint of an expression needs a name: `coverpoint name: expression`",
                );
                return None;
            }
        };
        let expression = self.build_expression(&expr_node)?;
        let mut bins = Vec::new();
        for bins_node in node.children_of_kind(SyntaxKind::BinsDecl) {
            bins.push(self.build_bins(&bins_node)?);
        }
        Some(HirCoverpoint {
            id: self.next_formal_id(),
            name,
            expression,
            bins,
        })
    }

    /// Build a bins declaration: `bins name = values;`, with
    /// `ignore_bins` and `illegal_bins` alike
    fn build_bins(&mut self, node: &SyntaxNode) -> Option<HirBins> {
        let bins_type = if node.first_token_of_kind(SyntaxKind::IgnoreBinsKw).is_some() {
            HirBinsType::Ignore
        } else if node
            .first_token_of_kind(SyntaxKind::IllegalBinsKw)
            .is_some()
        {
            HirBinsType::Illegal
        } else {
            HirBinsType::Regular
        };
        // Postfix chains (`s.x`) count as their last node
        let mut elements: Vec<crate::syntax::SyntaxElement> = Vec::new();
        for element in node
            .children_with_tokens()
            .filter(|e| !e.kind().is_trivia())
        {
            let extends_previous = is_postfix_kind(element.kind())
                && matches!(elements.last(), Some(rowan::NodeOrToken::Node(_)));
            if extends_previous {
                *elements.last_mut().expect("checked above") = element;
            } else {
                elements.push(element);
            }
        }
        // The name is the identifier before `=`, with its array shape; the
        // values follow it
        let assign = elements
            .iter()
            .position(|e| e.kind() == SyntaxKind::Assign)?;
        let name = elements[..assign]
            .iter()
            .filter_map(|e| e.as_token())
            .find(|t| t.kind() == SyntaxKind::Ident)?
            .text()
            .to_string();
        let shape = if elements[..assign]
            .iter()
            .any(|e| e.kind() == SyntaxKind::LBracket)
        {
            match elements[..assign].iter().find_map(|e| e.as_node()) {
                Some(count) => HirBinsShape::Split(self.build_expression(count)?),
                None => HirBinsShape::PerValue,
            }
        } else {
            HirBinsShape::Single
        };
        if !matches!(shape, HirBinsShape::Single) && bins_type == HirBinsType::Ignore {
            self.temporal_error(node, "`ignore_bins` cannot be an array of bins");
            return None;
        }

        let mut values = Vec::new();
        let mut rest = elements[assign + 1..].iter().peekable();
        while let Some(element) = rest.next() {
            match element {
                rowan::NodeOrToken::Token(t)
                    if t.kind() == SyntaxKind::Ident && t.text() == "default" =>
                {
                    values.push(HirBinsValue::Default);
                }
                rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::LBracket => {
                    // `[low:high]`
                    let mut bounds = Vec::new();
                    for inner in rest.by_ref() {
                        match inner {
                            rowan::NodeOrToken::Node(n) => bounds.push(n.clone()),
                            rowan::NodeOrToken::Token(t) if t.kind() == SyntaxKind::RBracket => {
                                break
                            }
                            _ => {}
                        }
                    }
                    match bounds.as_slice() {
                        [low, high] => {
                            let low = self.build_expression(low)?;
                            let high = self.build_expression(high)?;
                            if let (
                                HirExpression::Literal(HirLiteral::Integer(l)),
                                HirExpression::Literal(HirLiteral::Integer(h)),
                            ) = (&low, &high)
                            {
                                if l > h {
                                    self.temporal_error(
                                        node,
                                        format!(
                                            "bins `{name}`: a range is `[min:max]` with min <= max"
                                        ),
                                    );
                                    return None;
                                }
                            }
                            values.push(HirBinsValue::Range(low, high));
                        }
                        [value] => values.push(HirBinsValue::Value(self.build_expression(value)?)),
                        _ => {
                            self.temporal_error(node, "a bins range is `[low:high]`");
                            return None;
                        }
                    }
                }
                rowan::NodeOrToken::Node(n) => {
                    values.push(HirBinsValue::Value(self.build_expression(n)?));
                }
                _ => {}
            }
        }
        if values.is_empty() {
            self.temporal_error(node, format!("bins `{name}` has no values"));
            return None;
        }
        if !matches!(shape, HirBinsShape::Single)
            && values.iter().any(|v| matches!(v, HirBinsValue::Default))
        {
            self.temporal_error(node, "an array of bins cannot hold `default`");
            return None;
        }
        Some(HirBins {
            id: self.next_formal_id(),
            name,
            bins_type,
            shape,
            values,
        })
    }

    /// Build a cross: `cross name = a, b;`, crossing the coverpoints named
    /// `a` and `b` of the covergroup, which come before it
    fn build_cross(
        &mut self,
        node: &SyntaxNode,
        coverpoints: &[HirCoverpoint],
    ) -> Option<HirCross> {
        let name = token_text(node, SyntaxKind::Ident)?;
        if node.first_child_of_kind(SyntaxKind::BinsDecl).is_some() {
            self.temporal_error(
                node,
                format!("bins of a cross (`{name}`) are not supported"),
            );
            return None;
        }
        let mut crossed = Vec::new();
        for point in group_operands(node.children()) {
            let point_name = (point.kind() == SyntaxKind::IdentExpr)
                .then(|| token_text(&point, SyntaxKind::Ident))
                .flatten();
            match point_name {
                Some(point_name) if coverpoints.iter().any(|p| p.name == point_name) => {
                    crossed.push(point_name)
                }
                Some(point_name) => {
                    self.temporal_error(
                        &point,
                        format!(
                            "cross `{name}` names `{point_name}`, which is no coverpoint before it"
                        ),
                    );
                    return None;
                }
                None => {
                    self.temporal_error(
                        &point,
                        format!("cross `{name}` crosses coverpoints by name"),
                    );
                    return None;
                }
            }
        }
        if crossed.len() < 2 {
            self.temporal_error(
                node,
                format!("cross `{name}` needs two or more coverpoints"),
            );
            return None;
        }
        Some(HirCross {
            id: self.next_formal_id(),
            name,
            coverpoints: crossed,
        })
    }
}
