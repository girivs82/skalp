//! Functional coverage: covergroups, coverpoints, bins and crosses, from
//! source to HIR and to SystemVerilog covergroups

#[cfg(test)]
mod coverage_infrastructure_tests {
    use skalp_codegen::generate_systemverilog_from_mir;
    use skalp_frontend::hir::{Hir, HirBinsType, HirBinsValue, HirClockEdge, HirCovergroup};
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

    /// A memory port whose implementation holds `body`
    fn design(body: &str) -> String {
        format!(
            r#"
entity MemPort {{
    in clk: clock
    in addr: bit[8]
    in data: bit[16]
    in valid: bit
    in write: bit
    out q: bit[16]
}}
impl MemPort {{
    signal r: bit[16] = 0
    on(clk.rise) {{ r = data }}
    q = r
{body}
}}
"#
        )
    }

    fn only_group(hir: &Hir) -> &HirCovergroup {
        let groups = &hir.implementations[0].covergroups;
        assert_eq!(groups.len(), 1);
        &groups[0]
    }

    #[test]
    fn coverpoints_bins_and_crosses() {
        let hir = build(&design(
            r#"
    covergroup mem_cg @(posedge clk) {
        coverpoint addr {
            bins low = [0:63];
            bins high = {[64:239], 255};
            ignore_bins reserved = {240, 241, 242};
            illegal_bins forbidden = [250:254];
        }
        coverpoint data { bins zero = {0}; bins rest = default; }
        coverpoint access: valid && write;
        cross addr_x_access = addr, access;
    }
"#,
        ));
        let group = only_group(&hir);
        assert_eq!(group.name, "mem_cg");
        assert!(matches!(group.sampling_event, HirClockEdge::Posedge(_)));

        let names: Vec<_> = group.coverpoints.iter().map(|c| c.name.as_str()).collect();
        assert_eq!(names, ["addr", "data", "access"]);

        let addr = &group.coverpoints[0];
        let kinds: Vec<_> = addr
            .bins
            .iter()
            .map(|b| (b.name.as_str(), b.bins_type, b.values.len()))
            .collect();
        assert_eq!(
            kinds,
            [
                ("low", HirBinsType::Regular, 1),
                ("high", HirBinsType::Regular, 2),
                ("reserved", HirBinsType::Ignore, 3),
                ("forbidden", HirBinsType::Illegal, 1),
            ]
        );
        assert!(matches!(addr.bins[0].values[0], HirBinsValue::Range(..)));
        assert!(matches!(addr.bins[1].values[1], HirBinsValue::Value(_)));
        assert!(matches!(
            group.coverpoints[1].bins[1].values[..],
            [HirBinsValue::Default]
        ));
        assert!(
            group.coverpoints[2].bins.is_empty(),
            "no bins: one bin for each value"
        );

        assert_eq!(group.crosses.len(), 1);
        assert_eq!(group.crosses[0].name, "addr_x_access");
        assert_eq!(group.crosses[0].coverpoints, ["addr", "access"]);
    }

    #[test]
    fn samples_on_the_only_clock_by_default() {
        let hir = build(&design(
            "    covergroup cg { coverpoint addr; }\n    covergroup cg2 @(negedge clk) { coverpoint data; }",
        ));
        let groups = &hir.implementations[0].covergroups;
        assert!(matches!(groups[0].sampling_event, HirClockEdge::Posedge(_)));
        assert!(matches!(groups[1].sampling_event, HirClockEdge::Negedge(_)));
    }

    #[test]
    fn mistakes_are_reported() {
        let cases = [
            (
                "covergroup cg { coverpoint addr; cross x = addr, nothing; }",
                "nothing",
            ),
            (
                "covergroup cg { coverpoint addr { bins b = [9:2]; } }",
                "[min:max]",
            ),
            (
                "covergroup cg { coverpoint addr; }\n    covergroup cg { coverpoint data; }",
                "named `cg`",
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
    fn a_covergroup_needs_a_clock() {
        let err = build_error(
            r#"
entity Comb {
    in a: bit[4]
    out y: bit[4]
}
impl Comb {
    y = a
    covergroup cg { coverpoint a; }
}
"#,
        );
        assert!(err.contains("needs a clock"), "{err}");
    }

    #[test]
    fn generates_systemverilog_covergroups() {
        let code = sv(&design(
            r#"
    covergroup mem_cg @(posedge clk) {
        coverpoint addr {
            bins low = [0:63];
            bins high = {[64:239], 255};
            ignore_bins reserved = {240, 241, 242};
            illegal_bins rest = default;
        }
        coverpoint access: valid && write;
        cross x = addr, access;
    }
"#,
        ));
        let expected = "`ifndef SYNTHESIS
    covergroup mem_cg_cg @(posedge clk);
        addr: coverpoint addr {
            bins low = {[0:63]};
            bins high = {[64:239], 255};
            ignore_bins reserved = {240, 241, 242};
            illegal_bins rest = default;
        }
        access: coverpoint (valid && write);
        x: cross addr, access;
    endgroup
    mem_cg_cg mem_cg = new();
`endif";
        assert!(code.contains(expected), "missing:\n{expected}\nin:\n{code}");
    }

    #[test]
    fn coverage_and_assertions_together() {
        let code = sv(&design(
            r#"
    assert property (write |-> valid);
    cover property (valid && write);
    covergroup cg { coverpoint addr { bins all[] = [0:255]; } }
"#,
        ));
        assert!(
            code.contains("cover property (@(posedge clk) (valid && write));"),
            "{code}"
        );
        assert!(code.contains("covergroup cg_cg @(posedge clk);"), "{code}");
    }
}
