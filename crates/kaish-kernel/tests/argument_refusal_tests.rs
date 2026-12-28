//! Builtins refuse an argument they cannot use, naming the value and the fix.
//!
//! Each case here once panicked, wrapped, or fell back to a default.

// Test-fixture code: unwrap/expect on known-good setup is the idiom here.
#![allow(clippy::unwrap_used, clippy::expect_used)]
#![cfg(feature = "localfs")]

mod common;

use common::{kernel_at, run};
use rstest::rstest;

/// Run `script` in a fresh directory; return (stdout, stderr, exit code).
async fn run_all(script: &str) -> (String, String, i64) {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("f.txt"), "alpha\nbeta\n").unwrap();
    let result = kernel_at(dir.path()).execute(script).await.expect("kernel execute");
    (result.text_out().trim().to_string(), result.err.clone(), result.code)
}

#[rstest]
#[case::infinite("sleep inf", "inf")]
#[case::not_a_number("sleep NaN", "NaN")]
#[case::too_large("sleep 1e300", "1e300")]
#[case::too_large_suffixed("sleep 1e300h", "1e300h")]
#[case::negative("sleep -- -1", "-1")]
#[case::leading_zero("sleep 010", "010")]
#[case::unknown_suffix("sleep 5x", "5x")]
#[tokio::test]
async fn sleep_refuses_an_unusable_duration(#[case] script: &str, #[case] value: &str) {
    let (_, err, code) = run_all(script).await;
    assert_eq!(code, 2, "{err}");
    assert!(err.contains(value), "names the value: {err}");
    assert!(err.contains("500ms"), "shows a valid form: {err}");
}

#[rstest]
#[case("sleep 0")]
#[case("sleep 0.01")]
#[case("sleep 0.01s")]
#[case("sleep 5ms")]
#[case("sleep 0.0000001d")]
#[tokio::test]
async fn sleep_accepts_every_unit(#[case] script: &str) {
    let (_, err, code) = run_all(script).await;
    assert_eq!(code, 0, "{err}");
}

/// A present operand that is not a path must not read as "no operand":
/// `cd` then goes to $HOME, and `uniq`/`sed`/`grep` read stdin.
#[rstest]
#[case::cd_list("xs=[a b]; cd $xs", "list")]
#[case::cd_record("r={a: 1}; cd $r", "record")]
#[case::cd_null("n=$(fromjson 'null'); cd $n", "null")]
#[case::uniq_list("xs=[a b]; echo hi | uniq $xs", "list")]
#[case::sed_null("n=$(fromjson 'null'); echo hi | sed s/h/j/ $n", "null")]
#[case::grep_list("xs=[a b]; echo a | grep a $xs", "list")]
#[case::grep_null("n=$(fromjson 'null'); echo a | grep a $n", "null")]
#[case::grep_count_null("n=$(fromjson 'null'); echo a | grep -c a $n", "null")]
#[tokio::test]
async fn a_path_operand_of_the_wrong_type_is_refused(#[case] script: &str, #[case] kind: &str) {
    let (out, err, code) = run_all(script).await;
    assert_ne!(code, 0, "stdout {out:?}");
    assert!(err.contains(kind) && err.contains("path"), "{err}");
}

#[tokio::test]
async fn cd_to_a_list_stays_in_the_directory() {
    let dir = tempfile::tempdir().unwrap();
    let kernel = kernel_at(dir.path());
    let (before, _) = run(&kernel, "pwd").await;
    let (after, _) = run(&kernel, "xs=[a b]; cd $xs; pwd").await;
    assert_eq!(after, before);
}

/// The number `0.10` displays as `0.1`, which names a different file.
#[tokio::test]
async fn a_numeric_path_operand_keeps_its_spelling() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::create_dir(dir.path().join("0.10")).unwrap();
    std::fs::write(dir.path().join("1.50"), "alpha\n").unwrap();
    let kernel = kernel_at(dir.path());
    assert_eq!(run(&kernel, "grep alpha 1.50").await, ("alpha".to_string(), 0));
    let (cwd, code) = run(&kernel, "cd 0.10 && pwd").await;
    assert_eq!(code, 0);
    assert!(cwd.ends_with("/0.10"), "{cwd}");
}

#[rstest]
#[case("kaish-output-limit set 18446744073709551615K")]
#[case("kaish-output-limit head 18014398509481984K")]
#[case("kaish-output-limit tail 17592186044416M")]
#[case("set -o output-limit=18014398509481984K")]
#[tokio::test]
async fn an_output_limit_that_overflows_is_refused(#[case] script: &str) {
    let (out, err, code) = run_all(script).await;
    assert_eq!(code, 2, "stdout {out:?}");
    assert!(err.contains("largest size"), "{err}");
}

/// `set` and `kaish-output-limit` print one size the same way.
#[tokio::test]
async fn a_zero_output_limit_prints_as_zero() {
    // A zero limit caps this output too; the preview still holds the line.
    let (out, _, _) = run_all("set -o output-limit=0; set").await;
    assert!(out.contains("output-limit=0") && !out.contains("0M"), "{out}");
}

#[tokio::test]
async fn grep_refuses_an_unknown_binary_mode() {
    let (_, err, code) = run_all("grep --binary=bogus alpha f.txt").await;
    assert_eq!(code, 2, "{err}");
    assert!(err.contains("bogus") && err.contains("without-match"), "{err}");
}

#[rstest]
#[case("quit")]
#[case("none")]
#[case("text")]
#[case("without-match")]
#[tokio::test]
async fn grep_accepts_each_binary_mode(#[case] mode: &str) {
    let (out, err, code) = run_all(&format!("grep --binary={mode} alpha f.txt")).await;
    assert_eq!((out.as_str(), code), ("alpha", 0), "{err}");
}

/// `rm $null` must not remove a file that happens to be called `null`, and no
/// operand is touched when a later one is refused.
#[rstest]
#[case::rm("rm keep $n")]
#[case::touch("touch new $n")]
#[case::mkdir("mkdir new $n")]
#[case::tee("echo x | tee new $n")]
#[case::mv("mv keep $n")]
#[case::cp("cp keep $n")]
#[case::sed_in_place("sed -i s/a/b/ keep $n")]
#[case::stat("stat keep $n")]
#[case::grep_several("grep a keep $n")]
#[case::grep_recursive("grep -r a keep $n")]
#[case::vfs_reset("kaish-vfs reset $n")]
#[case::vfs_diff("kaish-vfs diff $n")]
#[tokio::test]
async fn a_refused_path_operand_changes_nothing(
    #[case] command: &str,
    #[values("n=$(fromjson 'null')", "n=[a b]")] assignment: &str,
) {
    let dir = tempfile::tempdir().unwrap();
    for name in ["keep", "null", "[\"a\",\"b\"]"] {
        std::fs::write(dir.path().join(name), "a\n").unwrap();
    }
    let kernel = kernel_at(dir.path());
    let result = kernel.execute(&format!("{assignment}; {command}")).await.unwrap();
    assert_ne!(result.code, 0, "{command}: {:?}", result.text_out());
    assert!(result.err.contains("path"), "{command}: {}", result.err);
    let mut names: Vec<String> = std::fs::read_dir(dir.path())
        .unwrap()
        .map(|entry| entry.unwrap().file_name().into_string().unwrap())
        .collect();
    names.sort();
    assert_eq!(names, ["[\"a\",\"b\"]", "keep", "null"], "{command}");
    assert_eq!(std::fs::read_to_string(dir.path().join("keep")).unwrap(), "a\n", "{command}");
}

#[tokio::test]
async fn numeric_path_operands_keep_their_spelling_in_every_position() {
    let dir = tempfile::tempdir().unwrap();
    let kernel = kernel_at(dir.path());
    let script = "mkdir 0.10; echo alpha > 1.50; echo beta > f; cp 1.50 2.50; touch 3.50; rm 2.50; \
                  grep -l alpha 1.50 f; ls";
    let (out, code) = run(&kernel, script).await;
    assert_eq!((out.as_str(), code), ("1.50\n0.10\n1.50\n3.50\nf", 0));
}

#[rstest]
#[case::null("n=$(fromjson 'null'); echo a | grep --binary $n a")]
#[case::list("n=[a b]; echo a | grep --binary $n a")]
#[case::sleep_extra_operand("sleep 0 1")]
#[case::size_with_a_leading_zero("kaish-output-limit set 010")]
#[case::size_with_a_sign("kaish-output-limit set +64")]
#[case::check_a_null_file("n=$(fromjson 'null'); checksum --check $n")]
#[tokio::test]
async fn bad_values_are_usage_errors(#[case] script: &str) {
    let (out, err, code) = run_all(script).await;
    assert_eq!(code, 2, "stdout {out:?}, stderr {err}");
}
