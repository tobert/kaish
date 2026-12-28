//! `base64`, `tr`, and `xxd` work through their input in pieces so a timeout
//! can stop them. The pieces must not show: a boundary in the middle of a
//! base64 group, a wrapped line, or a character changes nothing.

#![allow(clippy::unwrap_used, clippy::expect_used)]
#![cfg(feature = "localfs")]

mod common;

use common::{kernel_at, run};
use rstest::rstest;
use tempfile::tempdir;

/// The piece size the builtins use (`CHECKPOINT_BYTES`).
const PIECE: usize = 16 * 1024;

/// Text whose three-byte characters land across every piece boundary.
fn wide_text(length: usize) -> String {
    let mut text = String::from("x");
    while text.len() < length {
        text.push('会');
    }
    text
}

#[rstest]
#[case::under(PIECE - 1)]
#[case::exact(PIECE)]
#[case::over(PIECE + 1)]
#[case::several(PIECE * 3 + 2)]
#[tokio::test]
async fn codecs_round_trip_across_pieces(
    #[case] length: usize,
    #[values("base64 in.txt | base64 -d", "base64 -w 0 in.txt | base64 -d", "xxd -p in.txt | xxd -r -p")]
    script: &str,
) {
    let dir = tempdir().unwrap();
    let text = wide_text(length);
    std::fs::write(dir.path().join("in.txt"), &text).unwrap();
    let (out, code) = run(&kernel_at(dir.path()), script).await;
    assert_eq!(code, 0);
    assert!(out == text, "{script}: {} bytes in, {} bytes out", text.len(), out.len());
}

#[tokio::test]
async fn encoded_lines_keep_their_width_across_pieces() {
    let dir = tempdir().unwrap();
    std::fs::write(dir.path().join("in.txt"), "a".repeat(PIECE * 3)).unwrap();
    let kernel = kernel_at(dir.path());
    for (script, width) in [("base64 in.txt", 76), ("base64 -w 5 in.txt", 5), ("xxd -p in.txt", 60)] {
        let (out, _) = run(&kernel, script).await;
        let lines: Vec<&str> = out.lines().collect();
        let (last, full) = lines.split_last().unwrap();
        assert!(full.iter().all(|line| line.len() == width), "{script}");
        assert!(!last.is_empty() && last.len() <= width, "{script}");
    }
    let (out, _) = run(&kernel, "base64 -w 0 in.txt").await;
    assert_eq!(out.len(), PIECE * 4);
    assert!(!out.contains('='), "padding inside the text: the pieces were encoded apart");
}

#[rstest]
#[case::translate("tr '会' 'k' < in.txt", |text: &str| text.replace('会', "k"))]
#[case::delete("tr -d '会' < in.txt", |text: &str| text.replace('会', ""))]
#[case::squeeze("tr -s '会' < in.txt", |_: &str| "x会".to_string())]
#[case::complement("tr -cd 'x' < in.txt", |_: &str| "x".to_string())]
#[tokio::test]
async fn tr_crosses_pieces(#[case] script: &str, #[case] expected: fn(&str) -> String) {
    let dir = tempdir().unwrap();
    let text = wide_text(PIECE * 2 + 5);
    std::fs::write(dir.path().join("in.txt"), &text).unwrap();
    let (out, code) = run(&kernel_at(dir.path()), script).await;
    assert_eq!(code, 0);
    assert!(out == expected(&text), "{script}: {} bytes out", out.len());
}

#[rstest]
#[case::first_of_a_repeated_character_wins("echo aab | tr aa xy", "xxb")]
#[case::short_set2_repeats_its_last("echo abcd | tr abcd xy", "xyyy")]
#[tokio::test]
async fn tr_maps_by_position(#[case] script: &str, #[case] expected: &str) {
    let dir = tempdir().unwrap();
    assert_eq!(run(&kernel_at(dir.path()), script).await, (expected.to_string(), 0));
}

/// Each record is its own pattern, so awk's compiled-regex cache starts over
/// several times. Every match must still use its own pattern.
#[tokio::test]
async fn awk_matches_with_more_patterns_than_it_caches() {
    let dir = tempdir().unwrap();
    let (out, code) = run(
        &kernel_at(dir.path()),
        r#"seq 1000 | awk '{ if ($1 ~ ("^" $1 "$")) own++; if ($1 ~ /^7+$/) sevens++ } END { print own, sevens }'"#,
    )
    .await;
    assert_eq!((out.as_str(), code), ("1000 3", 0));
}

#[rstest]
#[case::word("cut -f abc", "abc")]
#[case::zero("cut -c 0", "positions start at 1")]
#[case::zero_in_a_range("cut -c 0-2", "positions start at 1")]
#[case::backwards("cut -f 3-1", "ends before it starts")]
#[case::bare_dash("cut -c '-'", "no start and no end")]
#[case::empty_entry("cut -f '1,,2'", "not a position")]
#[case::signed("cut -f +2", "not a position")]
#[case::empty_delimiter("cut -d '' -f 2", "single character")]
#[tokio::test]
async fn cut_refuses_a_bad_list(#[case] script: &str, #[case] reason: &str) {
    let dir = tempdir().unwrap();
    let kernel = kernel_at(dir.path());
    let result = kernel.execute(&format!("printf 'a\\tb\\tc\\n' | {script}")).await.unwrap();
    assert_eq!(result.code, 2, "{script}: {:?}", result.text_out());
    assert!(result.err.contains(reason), "{script}: {}", result.err);
}

/// Every order of the input gives one order out, and `-u` keeps lines whose
/// digit runs match but whose text differs.
#[rstest]
#[case("1a", "01")]
#[case("01", "1a")]
#[tokio::test]
async fn version_sort_orders_by_what_is_left_over(#[case] first: &str, #[case] second: &str) {
    let dir = tempdir().unwrap();
    let kernel = kernel_at(dir.path());
    for flags in ["-V", "-Vu"] {
        let script = format!("printf '{first}\n{second}\n1b\n' | sort {flags}");
        assert_eq!(run(&kernel, &script).await, ("01
1a
1b".to_string(), 0), "{script}");
    }
}

/// `-q` and `-l` stop at the first match, and `-c` counts all of them.
#[rstest]
#[case::quiet("grep -q x in.txt", "", 0)]
#[case::quiet_no_match("grep -q z in.txt", "", 1)]
#[case::names("grep -l x in.txt", "in.txt", 0)]
#[case::names_no_match("grep -l z in.txt", "", 1)]
#[case::count("grep -c x in.txt", "40000", 0)]
#[case::count_inverted("grep -vc x in.txt", "0", 1)]
#[case::count_limited("grep -c -m 7 x in.txt", "7", 0)]
#[tokio::test]
async fn grep_summary_modes(#[case] script: &str, #[case] expected: &str, #[case] code: i64) {
    let dir = tempdir().unwrap();
    std::fs::write(dir.path().join("in.txt"), "xxxxxxxxx\n".repeat(40000)).unwrap();
    assert_eq!(run(&kernel_at(dir.path()), script).await, (expected.to_string(), code));
}
