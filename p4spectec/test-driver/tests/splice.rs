//! Splicing errors and warnings of AsciiDoc skeletons
//!
//! Each fixture under `tests/p4spectec/splice/neg` is a skeleton
//! that must fail to splice against `tests/p4spectec/splice/minimal.spectec`;
//! each under `tests/p4spectec/splice/warn` must splice with a warning,
//! and each under `tests/p4spectec/splice/pos` must splice.
//! The warnings and any error are compared with the snapshot `<stem>.snap` beside the skeleton,
//! and a spliced text with the snapshot `<stem>.out.snap`.

use std::path::PathBuf;

use p4spectec::{diagnostic::RenderConfig, specdoc::splicer};

use p4spectec_test::harness::{
    Outcome,
    fixture::{check, check_text, fixtures, must_pass},
};

// = Suites

/// One directory of skeletons under `tests/p4spectec/`.
struct Fixtures {
    /// Holds the skeletons, relative to `tests/p4spectec/`.
    dir: &'static str,
    /// Names the specification the skeletons splice against, relative to `tests/p4spectec/`.
    spec: &'static str,
    /// Names whether splicing must pass or fail.
    outcome: Outcome,
    /// Requires a passing splice to report a warning.
    warns: bool,
}

impl Fixtures {
    /// Splices each skeleton, requires the outcome of the fixtures,
    /// and compares the warnings and any error with the skeleton's snapshot.
    fn check(&self) {
        for path in fixtures(self.dir, &[".adoc"]) {
            let paths_spec = [PathBuf::from(self.spec)];
            // Resolve names as the splice command does
            let spec_el = must_pass(&path, "resolution", p4spectec::resolve(&paths_spec));
            let spec_pl = must_pass(&path, "PL conversion", p4spectec::prosify(&paths_spec));
            let text = std::fs::read_to_string(&path).unwrap();
            let text_path = path.to_string_lossy();
            let (result, mut reports) =
                splicer::splice_strings_with_warnings(&spec_el, &spec_pl, &[(&text_path, &text)]);
            match (self.outcome, result) {
                (Outcome::Pass, Ok(_)) if self.warns && reports.is_empty() => {
                    panic!("{}: splicing reported no warning", path.display())
                }
                (Outcome::Pass, Ok(texts)) => {
                    check_text(&path.with_extension("out.snap"), &texts.concat());
                }
                (Outcome::Fail, Err(report)) => reports.push(*report),
                (Outcome::Fail, Ok(_)) => {
                    panic!("{}: splicing unexpectedly passed", path.display())
                }
                (Outcome::Pass, Err(report)) => {
                    panic!("{}: splicing failed: {report}", path.display())
                }
            }
            check(&path.with_extension("snap"), &reports, &RenderConfig::default());
        }
    }
}

// = Tests

const NEG: Fixtures = Fixtures {
    dir: "splice/neg",
    spec: "splice/minimal.spectec",
    outcome: Outcome::Fail,
    warns: false,
};

#[test]
fn neg() {
    NEG.check();
}

const WARN: Fixtures = Fixtures {
    dir: "splice/warn",
    spec: "splice/minimal.spectec",
    outcome: Outcome::Pass,
    warns: true,
};

#[test]
fn warn() {
    WARN.check();
}

const POS: Fixtures = Fixtures {
    dir: "splice/pos",
    spec: "splice/minimal.spectec",
    outcome: Outcome::Pass,
    warns: false,
};

#[test]
fn pos() {
    POS.check();
}
