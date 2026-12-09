//! The temporal layer: sequences, properties and concurrent assertions, from
//! source to HIR and to SystemVerilog Assertions

#[cfg(test)]
mod temporal_logic_tests {
    use skalp_codegen::generate_systemverilog_from_mir;
    use skalp_frontend::hir::{
        Hir, HirClockEdge, HirExpression, HirFormalProperty, HirProperty, HirRepetitionKind,
        HirSequence, HirStatement,
    };
    use skalp_frontend::parse_and_build_hir;
    use skalp_mir::MirCompiler;

    /// Build `source`, which must build
    fn build(source: &str) -> Hir {
        parse_and_build_hir(source).unwrap_or_else(|e| panic!("should build: {e:#}"))
    }

    /// Build `source`, which must fail; returns the errors
    fn build_error(source: &str) -> String {
        match parse_and_build_hir(source) {
            Ok(_) => panic!("should not build"),
            Err(e) => format!("{e:#}"),
        }
    }

    /// The SystemVerilog generated for `source`
    fn sv(source: &str) -> String {
        let hir = build(source);
        let mir = MirCompiler::new()
            .compile_to_mir(&hir)
            .unwrap_or_else(|e| panic!("should lower to MIR: {e}"));
        generate_systemverilog_from_mir(&mir).expect("should generate SystemVerilog")
    }

    /// The concurrent assertions of the only implementation, in order
    fn properties(hir: &Hir) -> Vec<&HirFormalProperty> {
        hir.implementations[0]
            .formal_blocks
            .iter()
            .flat_map(|b| &b.properties)
            .collect()
    }

    /// An entity with one clock and a few control inputs, whose
    /// implementation holds `body`
    fn design(body: &str) -> String {
        format!(
            r#"
entity Handshake {{
    in clk: clock
    in rst: bit
    in req: bit
    in ack: bit
    in grant: bit
    out busy: bit
}}
impl Handshake {{
    signal pending: bit = 0
    on(clk.rise) {{ pending = req && !ack }}
    busy = pending
{body}
}}
"#
        )
    }

    fn is_port(expr: &HirExpression) -> bool {
        matches!(expr, HirExpression::Port(_))
    }

    #[test]
    fn named_sequences_and_properties_expand_where_used() {
        let hir = build(&design(
            r#"
    sequence handshake { req ##[1:3] ack }
    property served { @(posedge clk) disable iff (rst) handshake |=> !req }
    assert property (served, "request not served");
"#,
        ));
        let props = properties(&hir);
        assert_eq!(props.len(), 1);
        let p = props[0];
        assert_eq!(p.message.as_deref(), Some("request not served"));
        assert!(matches!(&p.clock, HirClockEdge::Posedge(c) if is_port(c)));
        assert!(
            p.disable_iff.is_some(),
            "disable iff carried from the property"
        );
        let HirProperty::Implication {
            antecedent,
            consequent,
            overlapping,
        } = &p.property
        else {
            panic!("expected an implication, got {:?}", p.property)
        };
        assert!(!overlapping, "|=> is non-overlapping");
        let HirSequence::Delay {
            before: Some(_),
            delay,
            after: _,
        } = antecedent
        else {
            panic!("the sequence expands in place, got {antecedent:?}")
        };
        assert_eq!((delay.min, delay.max), (1, Some(3)));
        assert!(matches!(
            &**consequent,
            HirProperty::Sequence(HirSequence::Boolean(_))
        ));
    }

    #[test]
    fn repetition_operators() {
        let hir = build(&design(
            r#"
    cover property (req[*2] ##1 ack[->3] ##1 grant[=1:2]);
"#,
        ));
        let mut found = Vec::new();
        fn walk(seq: &HirSequence, found: &mut Vec<(HirRepetitionKind, u32, Option<u32>)>) {
            match seq {
                HirSequence::Delay { before, after, .. } => {
                    if let Some(b) = before {
                        walk(b, found);
                    }
                    walk(after, found);
                }
                HirSequence::Repetition {
                    sequence,
                    kind,
                    count,
                } => {
                    found.push((*kind, count.min, count.max));
                    walk(sequence, found);
                }
                HirSequence::Intersect(a, b) => {
                    walk(a, found);
                    walk(b, found);
                }
                HirSequence::Throughout { sequence, .. } => walk(sequence, found),
                HirSequence::Boolean(_) => {}
            }
        }
        let HirProperty::Sequence(seq) = &properties(&hir)[0].property else {
            panic!("a cover of a sequence")
        };
        walk(seq, &mut found);
        assert_eq!(
            found,
            vec![
                (HirRepetitionKind::Consecutive, 2, Some(2)),
                (HirRepetitionKind::Goto, 3, Some(3)),
                (HirRepetitionKind::NonConsecutive, 1, Some(2)),
            ]
        );
    }

    #[test]
    fn property_operators_and_precedence() {
        let hir = build(&design(
            r#"
    assert property (always eventually ack);
    assert property (req |-> ack until grant);
    assert property (strong(req until ack));
    assert property (not (req and ack) or grant);
"#,
        ));
        let props = properties(&hir);
        assert!(matches!(
            &props[0].property,
            HirProperty::Always(inner) if matches!(**inner, HirProperty::Eventually(_))
        ));
        // `until` binds tighter than `|->`
        assert!(matches!(
            &props[1].property,
            HirProperty::Implication { consequent, overlapping: true, .. }
                if matches!(**consequent, HirProperty::Until { strong: false, .. })
        ));
        assert!(matches!(
            &props[2].property,
            HirProperty::Until { strong: true, .. }
        ));
        // `or` is looser than `not`
        assert!(matches!(
            &props[3].property,
            HirProperty::Or(left, _) if matches!(**left, HirProperty::Not(_))
        ));
    }

    #[test]
    fn clocking_events() {
        let hir = build(&design(
            r#"
    assert property (@(negedge clk) req |-> ack);
    assert property (@(clk.fall) req |-> ack);
    assert property (@(clk.rise) req |-> ack);
    assert property (req |-> ack);
"#,
        ));
        let props = properties(&hir);
        assert!(matches!(props[0].clock, HirClockEdge::Negedge(_)));
        assert!(matches!(props[1].clock, HirClockEdge::Negedge(_)));
        assert!(matches!(props[2].clock, HirClockEdge::Posedge(_)));
        // With no clocking event, the rising edge of the only clock
        assert!(matches!(props[3].clock, HirClockEdge::Posedge(_)));
    }

    #[test]
    fn a_clock_is_required_when_there_are_several() {
        let err = build_error(
            r#"
entity TwoClocks {
    in a_clk: clock
    in b_clk: clock
    in req: bit
}
impl TwoClocks {
    assert property (req |=> !req);
}
"#,
        );
        assert!(err.contains("several"), "{err}");
        assert!(err.contains("`a_clk`") && err.contains("`b_clk`"), "{err}");
    }

    #[test]
    fn mistakes_are_reported() {
        let cases = [
            (
                "assert property (@(posedge clk) @(posedge clk) req);",
                "two clocks",
            ),
            (
                "sequence s { s ##1 req }\n    assert property (s);",
                "defined in terms of itself",
            ),
            (
                "covergroup p { coverpoint req; }\n    formal f { invariant p: req }",
                "named `p`",
            ),
            ("assert property (req ##[3:1] ack);", "range"),
            (
                "on(clk.rise) { assert property (req |=> ack); }",
                "top level of an `impl`",
            ),
        ];
        for (body, expected) in cases {
            let err = build_error(&design(body));
            assert!(
                err.contains(expected),
                "`{body}` should report `{expected}`, got: {err}"
            );
        }
    }

    #[test]
    fn unclocked_combinational_checks_in_clockless_entities_are_immediate() {
        let source = r#"
entity Add4 {
    in a: bit[4]
    in b: bit[4]
    out s: bit[5]
}
impl Add4 {
    s = {1'b0, a} + {1'b0, b}
    assert property (s >= {1'b0, a}, "no wrap");
    assume property (a != 15 |-> b != 15);
    cover property (s == 30);
}
"#;
        let hir = build(source);
        let implementation = &hir.implementations[0];
        assert!(
            implementation.formal_blocks.is_empty(),
            "no clock, so no concurrent assertions"
        );
        let kinds: Vec<_> = implementation
            .statements
            .iter()
            .filter_map(|s| match s {
                HirStatement::Assert(a) => Some(("assert", a.message.clone())),
                HirStatement::Assume(a) => Some(("assume", a.message.clone())),
                HirStatement::Cover(c) => Some(("cover", c.message.clone())),
                _ => None,
            })
            .collect();
        assert_eq!(
            kinds,
            vec![
                ("assert", Some("no wrap".to_string())),
                ("assume", None),
                ("cover", None),
            ]
        );

        let code = sv(source);
        assert!(
            code.contains("assert final ((s >= {1'b0, a})) else $error(\"no wrap\");"),
            "{code}"
        );
        // `a |-> b` of booleans checks `!a || b`
        assert!(
            code.contains("assume final ((!(a != 15) || (b != 15)));"),
            "{code}"
        );
        assert!(code.contains("cover final ((s == 30));"), "{code}");
    }

    #[test]
    fn unclocked_multi_cycle_checks_need_a_clock() {
        let err = build_error(
            r#"
entity NoClock {
    in a: bit
    out y: bit
}
impl NoClock {
    y = a
    assert property (a |=> y);
}
"#,
        );
        assert!(err.contains("more than one cycle needs a clock"), "{err}");
    }

    #[test]
    fn generates_systemverilog_assertions() {
        let code = sv(&design(
            r#"
    sequence handshake { req ##[1:3] ack }
    property served { @(posedge clk) disable iff (rst) handshake |=> !req }
    assert property (served, "request not served");
    assert property (req && !ack |-> ##1 req[*2] ##[1:$] ack);
    cover property (req ##1 ack[->2]);
    assume property (@(clk.rise) not (req and ack));
    expect property (always eventually ack);
    assert property (strong(req until ack));
"#,
        ));
        let expected = [
            "`ifndef SYNTHESIS",
            "assert property (@(posedge clk) disable iff (rst) (req ##[1:3] (ack)) |=> (!req)) else $error(\"request not served\");",
            "assert property (@(posedge clk) ((req && !ack)) |-> (##1 ((req)[*2]) ##[1:$] (ack)));",
            "cover property (@(posedge clk) req ##1 ((ack)[->2]));",
            "assume property (@(posedge clk) not ((req) and (ack)));",
            "assert property (@(posedge clk) always (s_eventually (ack)));",
            "assert property (@(posedge clk) (req) s_until (ack));",
            "`endif",
        ];
        for line in expected {
            assert!(code.contains(line), "missing `{line}` in:\n{code}");
        }
    }

    #[test]
    fn signals_read_only_by_assertions_are_kept() {
        let code = sv(&design(
            r#"
    signal both: bit
    both = req && ack
    assert property (!both);
"#,
        ));
        assert!(code.contains("assign both = (req && ack);"), "{code}");
        assert!(
            code.contains("assert property (@(posedge clk) !both);"),
            "{code}"
        );
    }
}
