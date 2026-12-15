//! AsciiDoc rendering warnings of specification sources
//!
//! Each fixture under `tests/p4spectec/specdoc/neg` must convert to PL without warnings
//! and warn when rendered as AsciiDoc;
//! its warnings are compared with the snapshot `<stem>.snap` beside it.
//! Each fixture under `tests/p4spectec/specdoc/pos` is rendered as EL AsciiDoc, EL LaTeX,
//! and PL AsciiDoc, and the three texts are compared with its snapshot.

use p4spectec::{
    diagnostic::RenderConfig,
    specdoc::{adoc, collisions::Collisions, latex},
};

use p4spectec_test::harness::fixture::{check, check_text, fixtures, must_pass};

// = Suites

/// One directory under `tests/p4spectec/`.
struct Fixtures {
    /// Holds the fixtures, relative to `tests/p4spectec/`.
    dir: &'static str,
}

impl Fixtures {
    /// Renders each fixture in every presentation and compares the texts with its snapshot.
    fn check_texts(&self) {
        for path in fixtures(self.dir, &[".spectec"]) {
            let paths = std::slice::from_ref(&path);
            let spec_el = must_pass(&path, "resolution", p4spectec::resolve(paths));
            let spec_pl = must_pass(&path, "PL conversion", p4spectec::prosify(paths));
            let collisions = Collisions::of_el(&spec_el);
            let anchor_ctx = latex::AnchorContext::default();
            let mut texts_adoc = Vec::new();
            let mut texts_latex = Vec::new();
            for file_el in &spec_el {
                for def in &file_el.defs {
                    texts_adoc.push(adoc::el::render_def(&collisions, &file_el.module, def));
                    let result = latex::render_def(&anchor_ctx, &collisions, &file_el.module, def);
                    texts_latex.push(must_pass(&path, "LaTeX rendering", result));
                }
            }
            let text_pl = adoc::pl::render_spec(&mut Vec::new(), &spec_pl);
            let text = format!(
                "== adoc-el\n\n{}\n\n== latex-el\n\n{}\n\n== adoc-pl\n\n{}",
                texts_adoc.join("\n\n"),
                texts_latex.join("\n\n"),
                text_pl,
            );
            check_text(&path.with_extension("snap"), &text);
        }
    }

    /// Renders each fixture as AsciiDoc, which must warn, and compares the warnings with its snapshot.
    fn check(&self) {
        for path in fixtures(self.dir, &[".spectec"]) {
            // Conversion must pass without warnings before rendering warns
            let (result, warnings) = p4spectec::prosify_with_warnings(std::slice::from_ref(&path));
            let spec_pl = must_pass(&path, "PL conversion", result);
            assert!(warnings.is_empty(), "{}: conversion warned", path.display());
            let mut warnings = Vec::new();
            adoc::pl::render_spec(&mut warnings, &spec_pl);
            assert!(!warnings.is_empty(), "{}: AsciiDoc rendered without warnings", path.display());
            check(&path.with_extension("snap"), &warnings, &RenderConfig::default());
        }
    }
}

// = Tests

const NEG: Fixtures = Fixtures { dir: "specdoc/neg" };

#[test]
fn neg() {
    NEG.check();
}

const POS: Fixtures = Fixtures { dir: "specdoc/pos" };

#[test]
fn pos() {
    POS.check_texts();
}
