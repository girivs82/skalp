//! Finishing a chip's layout with the PDK's own scripts
//!
//! A chip's layout is not done when its wires are: a seal ring goes
//! round it, and the free area of every layer is filled to the density
//! the process asks, diffusion and poly included. These are shapes the
//! foundry defines, and an open PDK ships the scripts that draw them
//! (IHP's `sealring.py` and `filler.py` for KLayout). The build does
//! not draw them again: it runs those scripts on the layout it wrote,
//! one step after the other, each step reading the layout the one
//! before it left.
//!
//! A step is a command line as the user would type it, with the build's
//! own values put in where it names them in braces:
//!
//! - `{in}`: the layout the step reads (the build's GDS, then the
//!   output of the step before);
//! - `{out}`: the layout it is to write;
//! - `{width}`, `{height}`: the chip's size in microns.
//!
//! The words of a step are split at spaces before the values are put
//! in, so a path with a space in it stays one word; nothing is given to
//! a shell. The program of a step (KLayout) must be installed where the
//! build runs, with whatever its script needs in the environment.

use super::{AsicError, Result};
use std::path::{Path, PathBuf};
use std::process::Command;

/// What a step did
#[derive(Debug, Clone, PartialEq)]
pub struct StepReport {
    /// The command as it was run
    pub command: Vec<String>,
    /// The layout it wrote
    pub output: PathBuf,
    pub seconds: f64,
}

/// The words of a step with the build's values put in
pub fn step_command(
    step: &str,
    input: &Path,
    output: &Path,
    (width_um, height_um): (f64, f64),
) -> Result<Vec<String>> {
    let values = [
        ("{in}", input.display().to_string()),
        ("{out}", output.display().to_string()),
        ("{width}", format!("{width_um}")),
        ("{height}", format!("{height_um}")),
    ];
    let mut words = Vec::new();
    for word in step.split_whitespace() {
        let mut put = word.to_string();
        for (name, value) in &values {
            put = put.replace(name, value);
        }
        // What is still in braces is a name this build has no value for
        if let Some(open) = put.find('{') {
            if let Some(close) = put[open..].find('}') {
                let named = &put[open..=open + close];
                return Err(AsicError::Design(format!(
                    "the finishing step `{step}` names `{named}`: a step can name {{in}}, \
                     {{out}}, {{width}} and {{height}}"
                )));
            }
        }
        words.push(put);
    }
    if words.is_empty() {
        return Err(AsicError::Design("a finishing step is empty".into()));
    }
    if !step.contains("{in}") || !step.contains("{out}") {
        return Err(AsicError::Design(format!(
            "the finishing step `{step}` must name the layout it reads as {{in}} and the one it \
             writes as {{out}}"
        )));
    }
    Ok(words)
}

/// Run the finishing steps on `layout`, each on the output of the one
/// before: step n of several writes `<stem>_step<n>.gds` beside
/// `finished`, the last writes `finished`.
pub fn run_steps(
    steps: &[String],
    layout: &Path,
    finished: &Path,
    size_um: (f64, f64),
) -> Result<Vec<StepReport>> {
    let mut reports = Vec::with_capacity(steps.len());
    let mut input = layout.to_path_buf();
    for (index, step) in steps.iter().enumerate() {
        let output = if index + 1 == steps.len() {
            finished.to_path_buf()
        } else {
            let stem = finished
                .file_stem()
                .map(|stem| stem.to_string_lossy().into_owned())
                .unwrap_or_else(|| "finished".to_string());
            finished.with_file_name(format!("{stem}_step{}.gds", index + 1))
        };
        let command = step_command(step, &input, &output, size_um)?;
        // A layout left from an earlier build is not this step's work
        if output.exists() {
            std::fs::remove_file(&output).map_err(|e| {
                AsicError::Design(format!("cannot replace {}: {e}", output.display()))
            })?;
        }
        let began = std::time::Instant::now();
        let ran = Command::new(&command[0])
            .args(&command[1..])
            .output()
            .map_err(|e| {
                AsicError::Design(format!(
                    "finishing step {} could not start `{}`: {e}. The step runs a program of \
                     the PDK's flow on the layout; it must be installed where the build runs",
                    index + 1,
                    command[0]
                ))
            })?;
        let said = || {
            let text = format!(
                "{}{}",
                String::from_utf8_lossy(&ran.stdout),
                String::from_utf8_lossy(&ran.stderr)
            );
            let lines: Vec<&str> = text
                .lines()
                .filter(|line| !line.trim().is_empty())
                .collect();
            let last = &lines[lines.len().saturating_sub(12)..];
            if last.is_empty() {
                "it printed nothing".to_string()
            } else {
                format!("its last lines:\n{}", last.join("\n"))
            }
        };
        if !ran.status.success() {
            return Err(AsicError::Design(format!(
                "finishing step {} failed ({}): `{}`; {}",
                index + 1,
                ran.status,
                command.join(" "),
                said()
            )));
        }
        if !output.is_file() {
            return Err(AsicError::Design(format!(
                "finishing step {} ended well but wrote no {}: `{}`; {}",
                index + 1,
                output.display(),
                command.join(" "),
                said()
            )));
        }
        reports.push(StepReport {
            command,
            output: output.clone(),
            seconds: began.elapsed().as_secs_f64(),
        });
        input = output;
    }
    Ok(reports)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_steps_words_take_the_builds_values() {
        let command = step_command(
            "klayout -zz -r seal.py -rd width={height} -rd height={width} -rd input={in} -rd \
             output={out}",
            Path::new("/work/my chip/design_routed.gds"),
            Path::new("/work/my chip/design_chip.gds"),
            (880.0, 1040.5),
        )
        .expect("a step");
        assert_eq!(
            command,
            [
                "klayout",
                "-zz",
                "-r",
                "seal.py",
                "-rd",
                "width=1040.5",
                "-rd",
                "height=880",
                "-rd",
                // A path with a space stays one word
                "input=/work/my chip/design_routed.gds",
                "-rd",
                "output=/work/my chip/design_chip.gds",
            ]
        );
        let message = |step: &str| {
            step_command(step, Path::new("a"), Path::new("b"), (1.0, 1.0))
                .expect_err("no step")
                .to_string()
        };
        assert!(message("fill {in} {out} {depth}").contains("names `{depth}`"));
        assert!(message("fill {in}").contains("the one it writes as {out}"));
        assert!(message("  ").contains("is empty"));
    }

    #[cfg(unix)]
    #[test]
    fn steps_run_one_on_the_other_and_a_step_that_fails_is_said() {
        let dir = tempfile::tempdir().expect("a directory");
        let layout = dir.path().join("design_routed.gds");
        std::fs::write(&layout, b"layout").expect("written");
        let finished = dir.path().join("design_chip.gds");
        // Two steps: the second reads what the first wrote
        let reports = run_steps(
            &["cp {in} {out}".to_string(), "cp {in} {out}".to_string()],
            &layout,
            &finished,
            (100.0, 100.0),
        )
        .expect("both run");
        let between = dir.path().join("design_chip_step1.gds");
        assert_eq!(reports.len(), 2);
        assert_eq!(reports[0].output, between);
        assert_eq!(reports[1].command[1], between.display().to_string());
        assert_eq!(reports[1].output, finished);
        assert_eq!(std::fs::read(&finished).expect("read"), b"layout");

        let message = |step: &str| {
            run_steps(&[step.to_string()], &layout, &finished, (100.0, 100.0))
                .expect_err("the step fails")
                .to_string()
        };
        // A step that fails, with what it printed
        let failed = message("ls {in} {out}.missing");
        assert!(failed.contains("finishing step 1 failed"), "{failed}");
        assert!(failed.contains("its last lines:"), "{failed}");
        // (the layout of the run before is gone, not taken for this one's)
        assert!(!finished.exists());
        // A step that ends well and writes nothing
        let nothing = message("test {in} != {out}");
        assert!(nothing.contains("ended well but wrote no"), "{nothing}");
        // A program that is not there
        let absent = message("no-such-layout-tool {in} {out}");
        assert!(
            absent.contains("could not start `no-such-layout-tool`"),
            "{absent}"
        );
    }
}
