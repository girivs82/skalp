//! Formal blocks: invariants, safety and liveness properties, bounded
//! checks, proofs and assumptions, from source to HIR and to SystemVerilog

#[cfg(test)]
mod formal_verification_tests {
    use skalp_codegen::generate_systemverilog_from_mir;
    use skalp_frontend::hir::{
        Hir, HirAssertionKind, HirFormalPropertyType, HirProperty, HirSequence,
    };
    use skalp_frontend::parse_and_build_hir;
    use skalp_mir::MirCompiler;

    fn build(source: &str) -> Hir {
        parse_and_build_hir(source).unwrap_or_else(|e| panic!("should build: {e:#}"))
    }

    fn build_error(source: &str) -> String {
        match parse_and_build_hir(source) {
            Ok(_) => panic!("should not build"),
            Err(e) => format!("{e:#}"),
        }
    }

    fn sv(source: &str) -> String {
        let hir = build(source);
        let mir = MirCompiler::new()
            .compile_to_mir(&hir)
            .unwrap_or_else(|e| panic!("should lower to MIR: {e}"));
        generate_systemverilog_from_mir(&mir).expect("should generate SystemVerilog")
    }

    /// A request counter whose implementation holds `body`
    fn design(body: &str) -> String {
        format!(
            r#"
entity ReqCounter {{
    in clk: clock
    in reset: bit
    in req: bit
    in ack: bit
    out count: bit[8]
}}
impl ReqCounter {{
    signal counter: bit[8] = 0
    on(clk.rise) {{
        if reset {{
            counter = 0
        }} else if req && !ack {{
            counter = counter + 1
        }}
    }}
    count = counter
{body}
}}
"#
        )
    }

    const PROTOCOL: &str = r#"
    formal handshake_rules {
        invariant reset_clears: reset |=> count == 0
        safety no_overflow: count != 255 |-> ##1 count != 0;
        liveness served: req |-> eventually ack
        bounded[50] quick: req |-> ##[1:10] ack;
        bounded[2:20] window: req |-> ##[1:5] ack;
        prove ordered: strong(req until ack) bounded[10];
        assume property (!reset || !req);
        assume!(!(req && reset), "no request in reset");
    }
"#;

    #[test]
    fn formal_block_properties() {
        let hir = build(&design(PROTOCOL));
        let blocks = &hir.implementations[0].formal_blocks;
        assert_eq!(blocks.len(), 1);
        let block = &blocks[0];
        assert_eq!(block.name.as_deref(), Some("handshake_rules"));

        let summary: Vec<_> = block
            .properties
            .iter()
            .map(|p| {
                (
                    p.name.as_deref(),
                    p.kind,
                    p.class,
                    p.bounds.map(|b| (b.min_depth, b.max_depth)),
                )
            })
            .collect();
        use HirAssertionKind::*;
        use HirFormalPropertyType as Class;
        assert_eq!(
            summary,
            [
                (Some("reset_clears"), Assert, Class::Invariant, None),
                (Some("no_overflow"), Assert, Class::Safety, None),
                (Some("served"), Assert, Class::Liveness, None),
                (Some("quick"), Assert, Class::Assertion, Some((None, 50))),
                (
                    Some("window"),
                    Assert,
                    Class::Assertion,
                    Some((Some(2), 20))
                ),
                (Some("ordered"), Assert, Class::Assertion, Some((None, 10))),
                (None, Assume, Class::Assertion, None),
                (None, Assume, Class::Assertion, None),
            ]
        );
        let props = &block.properties;
        assert!(matches!(
            &props[2].property,
            HirProperty::Implication { consequent, .. }
                if matches!(**consequent, HirProperty::Eventually(_))
        ));
        assert!(matches!(
            &props[5].property,
            HirProperty::Until { strong: true, .. }
        ));
        assert!(matches!(
            &props[7].property,
            HirProperty::Sequence(HirSequence::Boolean(_))
        ));
        assert_eq!(props[7].message.as_deref(), Some("no request in reset"));
    }

    #[test]
    fn assertions_outside_formal_blocks_form_an_unnamed_block() {
        let hir = build(&design(
            "    assert property (req |=> count != 0);\n    formal f { invariant i: count != 255 }",
        ));
        let names: Vec<_> = hir.implementations[0]
            .formal_blocks
            .iter()
            .map(|b| (b.name.clone(), b.properties.len()))
            .collect();
        assert_eq!(names, [(Some("f".to_string()), 1), (None, 1)]);
    }

    #[test]
    fn mistakes_are_reported() {
        let cases = [
            ("formal f { assert(req) }", "assert property"),
            ("formal f { bounded[9:3] b: req }", "min <= max"),
            (
                "formal f { invariant i: req }\n    formal g { invariant i: ack }",
                "named `i`",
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
    fn generates_systemverilog_for_formal_blocks() {
        let code = sv(&design(PROTOCOL));
        let expected = "`ifndef SYNTHESIS
    // Concurrent Assertions
    // Formal block: handshake_rules
    // invariant
    reset_clears: assert property (@(posedge clk) (reset) |=> ((count == 0)));
    // safety
    no_overflow: assert property (@(posedge clk) ((count != 255)) |-> (##1 ((count != 0))));
    // liveness
    served: assert property (@(posedge clk) (req) |-> (s_eventually (ack)));
    // bounded depth 50
    quick: assert property (@(posedge clk) (req) |-> (##[1:10] (ack)));
    // bounded depth 2..20
    window: assert property (@(posedge clk) (req) |-> (##[1:5] (ack)));
    // bounded depth 10
    ordered: assert property (@(posedge clk) (req) s_until (ack));
    assume property (@(posedge clk) (!reset || !req));
    assume property (@(posedge clk) !(req && reset)) else $error(\"no request in reset\");
`endif";
        assert!(code.contains(expected), "missing:\n{expected}\nin:\n{code}");
    }
}

/// Tests for SVA (SystemVerilog Assertions) code generation
/// These tests verify the HIR -> MIR -> SystemVerilog pipeline generates correct SVA
#[cfg(test)]
mod sva_generation_tests {
    use skalp_codegen::generate_systemverilog_from_mir;
    use skalp_frontend::parse_and_build_hir;
    use skalp_mir::{MirCompiler, OptimizationLevel};

    /// Test that assert! statements in event blocks generate immediate assertions
    #[test]
    fn test_assert_sva_generation() {
        let source = r#"
        entity AssertTest {
            in clk: clock
            in data: nat[8]
            out valid: bool
        }

        impl AssertTest {
            signal counter: nat[8] = 0

            on(clk.rise) {
                counter = counter + 1;
                assert!(counter < 255, "Counter must not overflow");
            }

            assign valid = counter > 0;
        }
        "#;

        // Parse and compile
        let hir = parse_and_build_hir(source).expect("Failed to parse");
        let compiler = MirCompiler::new().with_optimization_level(OptimizationLevel::None);
        let mir = compiler
            .compile_to_mir(&hir)
            .expect("Failed to compile to MIR");
        // Generate SystemVerilog
        let sv_code =
            generate_systemverilog_from_mir(&mir).expect("Failed to generate SystemVerilog");

        println!("Generated SystemVerilog:\n{}", sv_code);

        // Verify SVA assertion is generated
        assert!(
            sv_code.contains("assert(") || sv_code.contains("assert ("),
            "Should contain assert statement"
        );
    }

    /// Test that assume! statements generate SVA assumptions
    #[test]
    fn test_assume_sva_generation() {
        let source = r#"
        entity AssumeTest {
            in clk: clock
            in valid: bool
            in data: nat[8]
            out result: nat[8]
        }

        impl AssumeTest {
            signal stored: nat[8] = 0

            on(clk.rise) {
                assume!(valid, "Valid signal assumed true");
                if valid {
                    stored = data;
                }
            }

            assign result = stored;
        }
        "#;

        // Parse and compile
        let hir = parse_and_build_hir(source).expect("Failed to parse");
        let compiler = MirCompiler::new().with_optimization_level(OptimizationLevel::None);
        let mir = compiler
            .compile_to_mir(&hir)
            .expect("Failed to compile to MIR");
        // Generate SystemVerilog
        let sv_code =
            generate_systemverilog_from_mir(&mir).expect("Failed to generate SystemVerilog");

        println!("Generated SystemVerilog:\n{}", sv_code);

        // Verify SVA assumption is generated
        assert!(
            sv_code.contains("assume(") || sv_code.contains("assume ("),
            "Should contain assume statement"
        );
    }

    /// Test that cover! statements generate SVA cover points
    #[test]
    fn test_cover_sva_generation() {
        let source = r#"
        entity CoverTest {
            in clk: clock
            in state: nat[2]
            out active: bool
        }

        impl CoverTest {
            on(clk.rise) {
                cover!(state == 3, "all_bits_set");
            }

            assign active = state != 0;
        }
        "#;

        // Parse and compile
        let hir = parse_and_build_hir(source).expect("Failed to parse");
        let compiler = MirCompiler::new().with_optimization_level(OptimizationLevel::None);
        let mir = compiler
            .compile_to_mir(&hir)
            .expect("Failed to compile to MIR");
        // Generate SystemVerilog
        let sv_code =
            generate_systemverilog_from_mir(&mir).expect("Failed to generate SystemVerilog");

        println!("Generated SystemVerilog:\n{}", sv_code);

        // Verify SVA cover is generated
        assert!(
            sv_code.contains("cover(") || sv_code.contains("cover ("),
            "Should contain cover statement"
        );
    }

    /// Test assert and assume SVA statement types together
    #[test]
    fn test_mixed_sva_generation() {
        let source = r#"
        entity MixedSvaTest {
            in clk: clock
            in reset: bool
            in data: nat[8]
            out result: nat[8]
        }

        impl MixedSvaTest {
            signal counter: nat[8] = 0

            on(clk.rise) {
                // Assumptions about inputs - use < instead of = to avoid parser ambiguity
                assume!(data < 100, "Data assumed in range");

                if reset {
                    counter = 0;
                } else {
                    counter = counter + data;
                }

                // Assertions about internal state - use < instead of <=
                assert!(counter < 255, "Counter bounds check");
            }

            assign result = counter;
        }
        "#;

        // Parse and compile
        let hir = parse_and_build_hir(source).expect("Failed to parse");
        let compiler = MirCompiler::new().with_optimization_level(OptimizationLevel::None);
        let mir = compiler
            .compile_to_mir(&hir)
            .expect("Failed to compile to MIR");
        // Generate SystemVerilog
        let sv_code =
            generate_systemverilog_from_mir(&mir).expect("Failed to generate SystemVerilog");

        println!("Generated SystemVerilog:\n{}", sv_code);

        // Verify assert and assume SVA types are generated
        let has_assert = sv_code.contains("assert(") || sv_code.contains("assert (");
        let has_assume = sv_code.contains("assume(") || sv_code.contains("assume (");

        println!("Has assert: {}", has_assert);
        println!("Has assume: {}", has_assume);

        assert!(has_assert, "Should contain assert statements");
        assert!(has_assume, "Should contain assume statements");
    }
}
