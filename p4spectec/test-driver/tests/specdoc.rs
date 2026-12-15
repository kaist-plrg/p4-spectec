//! Document renderings of specification sources
//!
//! Each fixture under `tests/p4spectec/specdoc/pos` is rendered as EL AsciiDoc, EL LaTeX,
//! and PL AsciiDoc, and the three texts are compared with its snapshot.

use p4spectec::specdoc::{adoc, collisions::Collisions, latex};

use p4spectec_test::harness::fixture::{check_text, fixtures, must_pass};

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
}

// = Tests

const POS: Fixtures = Fixtures { dir: "specdoc/pos" };

#[test]
fn pos() {
    POS.check_texts();
}
