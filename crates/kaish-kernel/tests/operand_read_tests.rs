//! Text builtins read a file operand and stdin through one path, so one kind
//! of failure gives one exit code from either source.

#![allow(clippy::unwrap_used, clippy::expect_used)]
#![cfg(feature = "localfs")]

mod common;

use common::kernel_at;
use rstest::rstest;

#[rstest]
#[case::uniq("uniq", 1)]
#[case::tac("tac", 1)]
#[case::head("head", 1)]
#[case::tail("tail", 1)]
#[case::cut("cut -f 1", 1)]
#[case::sed("sed s/a/b/", 1)]
#[case::awk("awk '{print}'", 1)]
#[case::sort("sort", 2)]
#[case::grep("grep a", 2)]
#[tokio::test]
async fn binary_input_fails_alike_from_a_file_and_from_stdin(#[case] tool: &str, #[case] code: i64) {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("bin"), b"a\xff\n").unwrap();
    let kernel = kernel_at(dir.path());
    for script in [format!("{tool} bin"), format!("{tool} < bin"), format!("cat bin | {tool}")] {
        let result = kernel.execute(&script).await.unwrap();
        assert_eq!(result.code, code, "{script}: {}", result.err);
        assert!(!result.err.is_empty(), "{script}: no message");
    }
}

#[rstest]
#[case::file("uniq missing", "missing")]
#[case::checksum_list("checksum -c missing", "missing")]
#[tokio::test]
async fn a_missing_file_is_named(#[case] script: &str, #[case] name: &str) {
    let dir = tempfile::tempdir().unwrap();
    let result = kernel_at(dir.path()).execute(script).await.unwrap();
    assert_ne!(result.code, 0);
    assert!(result.err.contains(name), "{}", result.err);
}

/// `checksum -c` exits 1 for a mismatch, so a list it cannot read is a 2.
#[tokio::test]
async fn an_unreadable_checksum_list_is_not_a_mismatch() {
    let dir = tempfile::tempdir().unwrap();
    let result = kernel_at(dir.path()).execute("checksum -c missing").await.unwrap();
    assert_eq!(result.code, 2, "{}", result.err);
}

/// `scatter` binds its own flags before any worker runs. A value it could not
/// evaluate was dropped, and the default limit applied.
#[rstest]
#[case::float_spelling("--limit 1.0", "positive integer")]
#[case::leading_zero("--limit 007", "leading zero")]
#[case::word_argument("--limit $1", "positive integer")]
#[tokio::test]
async fn scatter_refuses_a_limit_it_used_to_drop(#[case] flags: &str, #[case] reason: &str) {
    let dir = tempfile::tempdir().unwrap();
    let script = format!("f() {{ seq 1 2 | scatter {flags} | echo x | gather; }}; f five");
    let result = kernel_at(dir.path()).execute(&script).await.unwrap();
    assert_ne!(result.code, 0, "{:?}", result.text_out());
    assert!(result.err.contains(reason), "{}", result.err);
}

#[tokio::test]
async fn scatter_reads_a_positional_parameter() {
    let dir = tempfile::tempdir().unwrap();
    let script = "f() { seq 1 2 | scatter --as $1 | echo \"got $N\" | gather --lines; }; f N";
    let result = kernel_at(dir.path()).execute(script).await.unwrap();
    assert_eq!((result.text_out().trim(), result.code), ("got 1\ngot 2", 0), "{}", result.err);
}

/// Execution runs the function, so the builtin's own validation is wrong for it.
#[rstest]
#[case::same_program(&["sed() { echo mine; }; sed zzz"])]
#[case::later_run(&["sed() { echo mine; }", "sed zzz"])]
#[tokio::test]
async fn a_function_named_like_a_builtin_is_not_validated_as_it(#[case] runs: &[&str]) {
    let dir = tempfile::tempdir().unwrap();
    let kernel = kernel_at(dir.path());
    let mut last = None;
    for script in runs {
        last = Some(kernel.execute(script).await.unwrap());
    }
    assert_eq!(last.unwrap().text_out().trim(), "mine");
}
