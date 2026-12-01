//! Regression tests for the 0.20.0 pre-release review findings: bare `echo`,
//! refused `sort -k` modifiers, the `NAME=-value` parse error, and typed
//! `.data` after a spill.

#![allow(clippy::unwrap_used, clippy::expect_used)]

use kaish_kernel::{Kernel, KernelConfig, OutputLimitConfig};
use rstest::rstest;

fn kernel() -> Kernel {
    Kernel::new(KernelConfig::isolated()).expect("kernel")
}

#[rstest]
#[case::bare("echo", "\n")]
#[case::empty_string("echo \"\"", "\n")]
#[case::blank_line_between("echo a; echo; echo b", "a\n\nb\n")]
#[case::no_newline("echo -n", "")]
#[tokio::test]
async fn echo_prints_a_newline_like_gnu(#[case] script: &str, #[case] expected: &str) {
    let result = kernel().execute(script).await.expect("execute");
    assert_eq!(&*result.text_out(), expected);
}

#[tokio::test]
async fn echo_empty_string_counts_one_byte() {
    let result = kernel().execute("echo \"\" | wc -c").await.expect("execute");
    assert_eq!(result.text_out().trim(), "1");
}

#[rstest]
#[case::month('M')]
#[case::human('h')]
#[case::dictionary('d')]
#[case::ignore_nonprinting('i')]
#[case::random('R')]
#[tokio::test]
async fn sort_refuses_unsupported_key_modifiers(#[case] modifier: char) {
    let script = format!("printf 'Jan\\nDec\\n' | sort -k1,1{modifier}");
    let result = kernel().execute(&script).await.expect("execute");
    assert_ne!(result.code, 0, "sort -k1,1{modifier} must fail: {}", result.text_out());
    assert!(
        result.err.contains(&format!("key modifier '{modifier}'")),
        "error must name the modifier: {}",
        result.err
    );
}

#[tokio::test]
async fn sort_numeric_reads_a_digitless_prefix_as_zero() {
    let result = kernel().execute("printf 'a 1\\nb -.\\n' | sort -k2n").await.expect("execute");
    assert_eq!(&*result.text_out(), "b -.\na 1\n");
}

#[rstest]
#[case::plain("CFLAGS=-O2 cmd", "CFLAGS=\"-O2\"")]
#[case::export("export CFLAGS=-O2", "CFLAGS=\"-O2\"")]
#[case::local("f() { local X=-n; }", "X=\"-n\"")]
#[case::argument("echo foo=-n", "foo=\"-n\"")]
#[tokio::test]
async fn dash_value_after_equals_names_the_quoted_fix(#[case] script: &str, #[case] fix: &str) {
    let error = kernel().execute(script).await.expect_err("must not parse");
    let message = error.to_string();
    assert!(message.contains("must be quoted"), "{message}");
    assert!(message.contains(fix), "{message}");
}

#[tokio::test]
async fn quoted_dash_value_assigns() {
    let result = kernel().execute("export C=\"-O2\"; echo \"$C\"").await.expect("execute");
    assert_eq!(&*result.text_out(), "-O2\n");
}

#[tokio::test]
async fn spilled_result_drops_typed_data() {
    let config = KernelConfig::isolated()
        .with_output_limit(OutputLimitConfig::agent().in_memory());
    let kernel = Kernel::new(config).expect("kernel");
    let result = kernel.execute("seq 1 5000").await.expect("execute");
    assert!(result.did_spill, "seq 1 5000 must exceed the agent limit");
    assert!(result.data.is_none(), "a spilled result must not keep the full typed payload");
}
