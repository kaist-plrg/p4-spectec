//! Module errors of specification sources
//!
//! Each fixture under `tests/p4spectec/resolve/neg` must parse and fail to resolve;
//! its error is compared with the snapshot `<stem>.snap` beside it.
//! Each fixture under `tests/p4spectec/resolve/pos` must resolve.

use p4spectec::{diagnostic::RenderConfig, frontend::parse::parse_files, pass};

use p4spectec_test::harness::{
    Outcome,
    fixture::{check, fixtures, must_pass},
};

// = Suites

/// One directory under `tests/p4spectec/`.
struct Fixtures {
    /// Holds the fixtures, relative to `tests/p4spectec/`.
    dir: &'static str,
    /// Names whether resolution must pass or fail.
    outcome: Outcome,
}

impl Fixtures {
    /// Resolves each fixture, requires the outcome of the fixtures,
    /// and compares any error with the fixture's snapshot.
    fn check(&self) {
        for path in fixtures(self.dir, &[".spectec"]) {
            let mut spec_el = must_pass(&path, "parsing", parse_files([&path]));
            let mut reports = Vec::new();
            match (self.outcome, pass::resolve::convert(&mut spec_el)) {
                (Outcome::Pass, Ok(_)) => {}
                (Outcome::Fail, Err(report)) => reports.push(*report),
                (Outcome::Fail, Ok(_)) => {
                    panic!("{}: resolution unexpectedly passed", path.display())
                }
                (Outcome::Pass, Err(report)) => {
                    panic!("{}: resolution failed: {report}", path.display())
                }
            }
            check(&path.with_extension("snap"), &reports, &RenderConfig::default());
        }
    }
}

// = Tests

const NEG: Fixtures = Fixtures { dir: "resolve/neg", outcome: Outcome::Fail };

#[test]
fn neg() {
    NEG.check();
}

const POS: Fixtures = Fixtures { dir: "resolve/pos", outcome: Outcome::Pass };

#[test]
fn pos() {
    POS.check();
}
