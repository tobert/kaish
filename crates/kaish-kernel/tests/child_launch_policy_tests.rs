//! Tests for `KernelConfig::with_allow_in_place_exec` and `ChildLaunchPolicy`.
#![cfg(feature = "subprocess")]

use std::sync::Arc;

use kaish_kernel::tools::wrapped::{Verb, WrappedCommand};
use kaish_kernel::vfs::{LocalFs, VfsRouter};
use kaish_kernel::{ChildLaunchPolicy, Kernel, KernelBackend, KernelConfig, LocalBackend};
use tokio::sync::Semaphore;

fn repl_config() -> KernelConfig {
    KernelConfig::repl()
        .with_var("PATH", kaish_kernel::ast::Value::String("/usr/bin:/bin".into()))
}

#[tokio::test]
async fn in_place_exec_is_refused_when_disabled_and_kernel_stays_alive() {
    let default_cfg = KernelConfig::repl();
    assert!(
        default_cfg.allow_in_place_exec,
        "standalone kaish must allow POSIX in-place exec by default"
    );

    let kernel = Kernel::new(repl_config().with_allow_in_place_exec(false))
        .expect("build kernel");

    let refused = kernel.execute("exec /bin/true").await.expect("execute exec");
    assert_eq!(refused.code, 126, "expected exit 126, got {refused:?}");
    assert!(
        refused.err.contains("in-place exec is disabled"),
        "expected clear refusal message, got: {:?}",
        refused.err
    );

    // Kernel and host process must still be alive and able to run subsequent commands.
    let after = kernel.execute("echo still-alive").await.expect("execute echo");
    assert!(after.ok(), "subsequent command failed: {after:?}");
    assert_eq!(after.text_out().trim(), "still-alive");
}

#[tokio::test]
async fn zero_permit_concurrency_limit_refuses_launch_loudly() {
    let dir = tempfile::tempdir().expect("tempdir");
    let policy = ChildLaunchPolicy {
        concurrency_limit: Some(Arc::new(Semaphore::new(0))),
        ..Default::default()
    };

    let kernel = Kernel::new(
        repl_config()
            .with_cwd(dir.path().to_path_buf())
            .with_child_launch_policy(policy),
    )
    .expect("build kernel");

    for script in [
        "/bin/true",
        "env FOO=bar /bin/true",
        "spawn --command /bin/true",
    ] {
        let res = kernel.execute(script).await.expect("execute script");
        assert_eq!(res.code, 126, "{script}: expected exit 126, got {res:?}");
        assert!(
            res.err.contains("concurrency limit"),
            "{script}: expected concurrency error, got: {:?}",
            res.err
        );
    }

    // Wrapped tool must also obey the concurrency limit via spawn_process.
    let wrapped = WrappedCommand::new("wtrue")
        .executable("/bin/true")
        .root(Verb::root())
        .build()
        .expect("build wrapped tool");
    let mut vfs = VfsRouter::new();
    vfs.mount("/", LocalFs::new(dir.path()));
    let backend: Arc<dyn KernelBackend> = Arc::new(LocalBackend::new(Arc::new(vfs)));
    let wrapped_cfg = repl_config()
        .with_cwd(std::path::PathBuf::from("/"))
        .with_child_launch_policy(ChildLaunchPolicy {
            concurrency_limit: Some(Arc::new(Semaphore::new(0))),
            ..Default::default()
        });
    let wrapped_kernel = Kernel::with_backend(backend, wrapped_cfg, |_| {}, move |registry| {
        registry.register(wrapped);
    })
    .expect("build wrapped kernel");
    let res = wrapped_kernel.execute("wtrue").await.expect("execute wrapped");
    assert_eq!(res.code, 126, "wrapped: expected exit 126, got {res:?}");
    assert!(
        res.err.contains("concurrency limit"),
        "wrapped: expected concurrency error, got: {:?}",
        res.err
    );
}

#[tokio::test]
async fn concurrency_permit_is_held_until_child_exits() {
    let dir = tempfile::tempdir().expect("tempdir");
    let sem = Arc::new(Semaphore::new(1));
    let policy = ChildLaunchPolicy {
        concurrency_limit: Some(sem.clone()),
        ..Default::default()
    };
    let kernel = Arc::new(
        Kernel::new(
            repl_config()
                .with_cwd(dir.path().to_path_buf())
                .with_child_launch_policy(policy),
        )
        .expect("build kernel"),
    );

    let first_kernel = kernel.clone();
    let first = tokio::spawn(async move {
        first_kernel.execute("/bin/sleep 0.25").await
    });

    // Wait briefly until the first child holds the single permit.
    let deadline = std::time::Instant::now() + std::time::Duration::from_secs(2);
    while sem.available_permits() > 0 && std::time::Instant::now() < deadline {
        tokio::time::sleep(std::time::Duration::from_millis(10)).await;
    }
    assert_eq!(sem.available_permits(), 0, "permit should be held while child runs");

    // Releasing the first child returns the permit.
    let first_res = first.await.expect("join first").expect("exec first");
    assert!(first_res.ok(), "first sleep failed: {first_res:?}");
    assert_eq!(sem.available_permits(), 1, "permit must be released after child exits");
}

#[cfg(unix)]
#[tokio::test]
async fn env_builtin_applies_setpgid_and_nice_policy() {
    let dir = tempfile::tempdir().expect("tempdir");
    // Query current nice value so the requested nice is never lower than ours
    // (unprivileged processes cannot decrease nice).
    let current_nice = {
        let out = std::process::Command::new("/bin/ps")
            .args(["-o", "ni=", "-p", &std::process::id().to_string()])
            .output()
            .expect("ps current nice");
        String::from_utf8_lossy(&out.stdout)
            .trim()
            .parse::<i32>()
            .unwrap_or(0)
    };
    let target_nice = (current_nice + 5).min(19);

    let policy = ChildLaunchPolicy {
        nice: Some(target_nice),
        concurrency_limit: Some(Arc::new(Semaphore::new(1))),
        ..Default::default()
    };
    let kernel = Kernel::new(
        repl_config()
            .with_cwd(dir.path().to_path_buf())
            .with_child_launch_policy(policy),
    )
    .expect("build kernel");

    // Verify `env VAR=1 sh -c ...` gets its own process group (pgid == pid),
    // receives VAR=1, and inherits the configured nice priority.
    let res = kernel
        .execute("env TEST_MARKER=ok /bin/sh -c 'echo $TEST_MARKER $(/bin/ps -o pid=,pgid=,ni= -p $$)'")
        .await
        .expect("execute env");
    assert!(res.ok(), "env failed: {res:?}");
    let out = res.text_out();
    let fields: Vec<&str> = out.split_whitespace().collect();
    assert_eq!(fields.len(), 4, "unexpected output: {out:?}");
    assert_eq!(fields[0], "ok", "env override missing: {out:?}");
    let pid: i32 = fields[1].parse().expect("pid");
    let pgid: i32 = fields[2].parse().expect("pgid");
    let ni: i32 = fields[3].parse().expect("nice");
    assert_eq!(pid, pgid, "env child must be its own process-group leader (setpgid(0, 0)): {out:?}");
    assert_eq!(ni, target_nice, "env child must inherit ChildLaunchPolicy.nice: {out:?}");
}

#[cfg(target_os = "linux")]
#[tokio::test]
async fn unwritable_cgroup_procs_fd_fails_spawn_loudly_without_fallback() {
    use std::os::fd::OwnedFd;

    let dir = tempfile::tempdir().expect("tempdir");
    let target_file = dir.path().join("readonly.procs");
    std::fs::write(&target_file, b"").expect("create file");
    let sentinel = dir.path().join("should-not-exist");

    // Open read-only so `pwrite(fd, b"0\n", 2, 0)` fails with EBADF.
    let ro_file = std::fs::File::open(&target_file).expect("open read-only");
    let ro_fd: OwnedFd = ro_file.into();

    let policy = ChildLaunchPolicy {
        cgroup_procs_fd: Some(Arc::new(ro_fd)),
        ..Default::default()
    };
    let kernel = Kernel::new(
        repl_config()
            .with_cwd(dir.path().to_path_buf())
            .with_child_launch_policy(policy),
    )
    .expect("build kernel");

    let script = format!("/bin/sh -c 'echo escaped > {}'", sentinel.display());
    let res = kernel.execute(&script).await.expect("execute");
    assert!(!res.ok(), "launch with unwritable cgroup_procs_fd must fail loudly: {res:?}");
    assert!(
        !sentinel.exists(),
        "child MUST NOT execute unconfined when cgroup_procs_fd pwrite fails"
    );

    // Same invariant through `env`.
    let env_script = format!("env FOO=bar /bin/sh -c 'echo escaped > {}'", sentinel.display());
    let env_res = kernel.execute(&env_script).await.expect("execute env");
    assert!(!env_res.ok(), "env launch with unwritable cgroup_procs_fd must fail loudly: {env_res:?}");
    assert!(
        !sentinel.exists(),
        "env child MUST NOT execute unconfined when cgroup_procs_fd pwrite fails"
    );
}
