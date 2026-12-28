//! `kaish -c` when whatever reads its output goes away.

// Test-fixture code: unwrap/expect on known-good setup is the idiom here.
#![allow(clippy::unwrap_used, clippy::expect_used)]
#![cfg(unix)]

use std::io::Read;
use std::process::{Command, Stdio};

/// 128 + SIGPIPE, as a shell killed by the closed pipe reports.
const BROKEN_PIPE: i32 = 141;

/// Run `kaish -c source` with a stdout whose reader closes after one byte.
fn run_with_closed_stdout(dir: &std::path::Path, source: &str) -> (Option<i32>, String) {
    let mut child = Command::new(env!("CARGO_BIN_EXE_kaish"))
        .current_dir(dir)
        .args(["-c", source])
        .stdin(Stdio::null())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let mut first = [0u8; 1];
    child.stdout.take().unwrap().read_exact(&mut first).unwrap();
    let mut stderr = String::new();
    child.stderr.take().unwrap().read_to_string(&mut stderr).unwrap();
    (child.wait().unwrap().code(), stderr)
}

#[test]
fn a_closed_stdout_ends_the_run_quietly() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("big"), "line\n".repeat(400_000)).unwrap();
    let (code, stderr) = run_with_closed_stdout(dir.path(), "cat big");
    assert_eq!(stderr, "");
    assert_eq!(code, Some(BROKEN_PIPE));
}

#[test]
fn a_closed_stdout_stops_binary_output_too() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("big"), vec![0xffu8; 2_000_000]).unwrap();
    let (code, stderr) = run_with_closed_stdout(dir.path(), "cat big");
    assert_eq!(stderr, "");
    assert_eq!(code, Some(BROKEN_PIPE));
}

/// bash dies at the failed write, so nothing after it runs.
#[test]
fn statements_after_the_failed_write_do_not_run() {
    let dir = tempfile::tempdir().unwrap();
    std::fs::write(dir.path().join("big"), "line\n".repeat(400_000)).unwrap();
    let (code, _) = run_with_closed_stdout(dir.path(), "cat big\necho ran > marker");
    assert_eq!(code, Some(BROKEN_PIPE));
    assert!(!dir.path().join("marker").exists());
}

/// Output that cannot be written is an error, never a silent success.
#[cfg(target_os = "linux")]
#[test]
fn a_full_stdout_is_reported() {
    let full = std::fs::OpenOptions::new().write(true).open("/dev/full").unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_kaish"))
        .args(["-c", "echo hi"])
        .stdin(Stdio::null())
        .stdout(full)
        .output()
        .unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(1), "{stderr}");
    assert!(stderr.contains("cannot write stdout"), "{stderr}");
}
