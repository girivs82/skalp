fn main() {
    let path = std::env::args().nth(1).unwrap();
    let ent = std::env::args().nth(2).unwrap();
    let ctx =
        skalp_frontend::parse_and_build_compilation_context(std::path::Path::new(&path)).unwrap();
    let c = skalp_mir::MirCompiler::new();
    let h = c.prepare_hir(&ctx.main_hir, &ctx.module_hirs).unwrap();
    for e in h.entities.iter().filter(|e| e.name == ent) {
        for i in h.implementations.iter().filter(|i| i.entity == e.id) {
            for s in &i.signals {
                println!(
                    "SIG {:?} {} {:?} = {:?}",
                    s.id, s.name, s.signal_type, s.initial_value
                );
            }
            for a in &i.assignments {
                println!("ASG {:?} = {:?}", a.lhs, a.rhs);
            }
            for inst in &i.instances {
                println!(
                    "INST {} -> {:?} {:?}",
                    inst.name,
                    inst.entity,
                    inst.connections
                        .iter()
                        .map(|c| (&c.port, &c.expr))
                        .collect::<Vec<_>>()
                );
            }
        }
    }
}
