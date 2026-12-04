//! `PlannedStatement::span`: each planned statement points back at the exact
//! source bytes it came from.

#![allow(clippy::unwrap_used, clippy::expect_used)]

use kaish_kernel::plan_program;
use rstest::rstest;

fn spanned_text(source: &str) -> Vec<&str> {
    plan_program(source)
        .expect("source parses")
        .into_iter()
        .map(|planned| &source[planned.span])
        .collect()
}

#[rstest]
#[case::single("echo hi", &["echo hi"])]
#[case::semicolons("a; b ;c", &["a", "b", "c"])]
#[case::chain_is_one_statement("a && b || c | d; e", &["a && b || c | d", "e"])]
#[case::continued_chain("a &&\n  b ||\n  c\nd", &["a &&\n  b ||\n  c", "d"])]
#[case::comments_and_blank_lines("# lead\n\na # trailing\n\n# between\nb\n", &["a", "b"])]
#[case::crlf("a\r\nb\r\n", &["a", "b"])]
#[case::background("a & b", &["a &", "b"])]
#[case::compound(
    "if a; then b; fi; for x in 1 2; do c; done",
    &["if a; then b; fi", "for x in 1 2; do c; done"]
)]
#[case::substitution("x=$(a; b) && echo $x", &["x=$(a; b) && echo $x"])]
#[case::quoted_separators(r#"echo "a; b" 'c && d'; e"#, &[r#"echo "a; b" 'c && d'"#, "e"])]
#[case::heredoc(
    "cat <<EOF && echo x\nbody; not a statement\nEOF\necho y",
    &["cat <<EOF && echo x\nbody; not a statement\nEOF", "echo y"]
)]
#[case::heredoc_strip_tabs("cat <<-EOF\n\tbody\n\tEOF\necho y", &["cat <<-EOF\n\tbody\n\tEOF", "echo y"])]
#[case::heredoc_at_end_of_input("cat <<EOF\nbody\nEOF", &["cat <<EOF\nbody\nEOF"])]
// Both bodies follow the shared introducer line, so the first range reaches
// over the second statement's start to include its own body.
#[case::two_heredocs_on_one_line(
    "cat <<A ; cat <<B\none\nA\ntwo\nB\necho z",
    &["cat <<A ; cat <<B\none\nA", "cat <<B\none\nA\ntwo\nB", "echo z"]
)]
#[case::line_continuation("echo a \\\n  b; c", &["echo a \\\n  b", "c"])]
#[case::function("f() { a; b; }\nf", &["f() { a; b; }", "f"])]
fn span_covers_the_statement_text(#[case] source: &str, #[case] expected: &[&str]) {
    assert_eq!(spanned_text(source), expected);
}

#[test]
fn span_indices_match_statement_order() {
    let plans = plan_program("a\n\n# c\nb; c").expect("source parses");
    let spans: Vec<_> = plans.iter().map(|planned| (planned.index, planned.span.clone())).collect();
    assert_eq!(spans, [(0, 0..1), (1, 7..8), (2, 10..11)]);
}

#[test]
fn span_serializes_as_start_and_end() {
    let plans = plan_program("echo hi").expect("source parses");
    let json = serde_json::to_value(&plans[0]).expect("serializes");
    assert_eq!(json["span"], serde_json::json!({"start": 0, "end": 7}));
}
