//! Kernel-routed integration tests for the `ps` builtin.
//!
//! `ps` now lives in the `kaish-tools-host` crate (keeps procfs out of the
//! kernel) and runs against the portable `ToolCtx` surface. It reads `/proc`,
//! so these are Linux + `host` only. Driving through `kernel.execute` validates
//! registration and the full dispatch path.

// Test-fixture code: unwrap/expect on known-good setup is the idiom here.
#![allow(clippy::unwrap_used, clippy::expect_used)]
#![cfg(all(target_os = "linux", feature = "host", feature = "localfs"))]

use kaish_kernel::{Kernel, KernelConfig};

fn host_kernel() -> Kernel {
    Kernel::new(KernelConfig::repl()).expect("failed to create kernel")
}

#[tokio::test]
async fn ps_lists_processes() {
    let kernel = host_kernel();
    let result = kernel.execute("ps -a").await.unwrap();
    assert!(result.ok(), "ps -a should succeed: {:?}", result);
    // The test process itself must show up somewhere in the listing.
    assert!(
        !result.text_out().trim().is_empty(),
        "ps -a should list at least one process"
    );
}

#[tokio::test]
async fn ps_json_is_an_array() {
    let kernel = host_kernel();
    let result = kernel.execute("ps -a --json").await.unwrap();
    assert!(result.ok(), "ps -a --json should succeed: {:?}", result);

    let parsed: serde_json::Value =
        serde_json::from_str(result.text_out().trim()).expect("ps --json must emit valid JSON");
    assert!(parsed.is_array(), "ps --json should be a JSON array: {parsed}");
    assert!(
        !parsed.as_array().unwrap().is_empty(),
        "ps --json array should be non-empty"
    );
}

#[tokio::test]
async fn ps_filters_by_pid() {
    let kernel = host_kernel();
    let pid = std::process::id();
    let result = kernel.execute(&format!("ps -a -p {pid} --json")).await.unwrap();
    let rows: serde_json::Value = serde_json::from_str(&result.text_out()).unwrap();
    assert_eq!(rows.as_array().map(Vec::len), Some(1), "{rows}");
}

/// Ignoring a filter prints every process as if it had matched.
#[rstest::rstest]
#[case::key_value("ps pid=1", "pid=1", "-p")]
#[case::word("ps aux", "aux", "-u")]
#[case::pid_text("ps -p abc", "abc", "process ID")]
#[case::pid_too_large("ps -p 4294967297", "4294967297", "process ID")]
#[case::pid_leading_zero("ps -p 007", "007", "process ID")]
#[tokio::test]
async fn ps_refuses_a_filter_it_cannot_apply(
    #[case] script: &str,
    #[case] value: &str,
    #[case] fix: &str,
) {
    let result = host_kernel().execute(script).await.unwrap();
    assert_eq!(result.code, 2, "{result:?}");
    assert!(result.err.contains(value) && result.err.contains(fix), "{}", result.err);
}
