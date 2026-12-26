//! `kaish-clear` run while the interpreter holds scope frames it will pop.

use kaish_kernel::{ExecuteOptions, Kernel, KernelConfig};

#[tokio::test]
async fn clear_inside_a_loop_leaves_the_loop_working() {
    let kernel = Kernel::new(KernelConfig::isolated()).unwrap();
    let out = kernel.execute("X=1; for i in a b; do kaish-clear >/dev/null; echo \"$i\"; done; echo done").await.unwrap();
    assert!(out.ok(), "{out:?}");
    assert!(out.text_out().ends_with("done\n"), "{out:?}");
    let x = kernel.execute("echo \"[${X:-gone}]\"").await.unwrap();
    assert_eq!(x.text_out(), "[gone]\n");
}

/// A per-call variable overlay is a frame the kernel pops after the call.
#[tokio::test]
async fn clear_under_a_variable_overlay_ends_normally() {
    let kernel = Kernel::new(KernelConfig::isolated()).unwrap();
    let vars = [("OVERLAY".to_string(), kaish_kernel::ast::Value::String("v".into()))].into_iter().collect();
    let out = kernel.execute_with_options("kaish-clear", ExecuteOptions::new().with_vars(vars)).await.unwrap();
    assert!(out.ok(), "{out:?}");
    assert_eq!(kernel.execute("echo still-here").await.unwrap().text_out(), "still-here\n");
}

/// The left side of `&&` runs with errexit held off, and the interpreter
/// counts that back down afterwards.
#[tokio::test]
async fn clear_on_the_left_of_and_runs_the_right() {
    let kernel = Kernel::new(KernelConfig::isolated()).unwrap();
    let out = kernel.execute("kaish-clear >/dev/null && echo right").await.unwrap();
    assert_eq!(out.text_out(), "right\n", "{out:?}");
}
