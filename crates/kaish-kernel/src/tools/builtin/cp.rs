//! cp — Copy files and directories.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};
use std::path::{Path, PathBuf};

use crate::backend::{BackendError, KernelBackend};
use crate::interpreter::ExecResult;
use crate::operation::KernelOperation;
use crate::tools::{exec_context, cas_overwrite, schema_from_clap, ToolCtx, GlobalFlags, RefusedFlag, Tool, ToolArgs, ToolSchema};

/// Cp tool: copy files and directories.
pub struct Cp;

/// clap-derived argv layer for cp.
#[derive(Parser, Debug)]
#[command(name = "cp", about = "Copy files and directories")]
struct CpArgs {
    /// Copy directories recursively (-r)
    #[arg(short = 'r', long = "recursive")]
    recursive: bool,


    /// Keep a destination that exists, even a dangling symlink, and exit 0:
    /// `cp -n SRC DST`. With `-r`, each file inside a directory is checked.
    #[arg(short = 'n', long = "no-clobber", visible_alias = "no_clobber")]
    no_clobber: bool,

    /// Copy a symlink as a link with the same target; never follow it.
    #[arg(short = 'P', long = "no-dereference")]
    no_dereference: bool,

    /// Follow every symlink, including inside -r; a dangling link is an error.
    #[arg(short = 'L', long = "dereference")]
    dereference: bool,

    #[command(flatten)]
    global: GlobalFlags,

    /// Source files followed by the destination path or directory.
    paths: Vec<String>,
}

/// Flags cp rejects on purpose; see [`Tool::refused_flags`].
pub(crate) const REFUSED_FLAGS: &[RefusedFlag] = &[
    RefusedFlag::new(
        &["-p", "--preserve"],
        "kaish cannot copy a file's mode, owner, or times; no builtin sets them from another file. Run `cp SRC DST`; the copy gets the current time.",
    ),
    RefusedFlag::new(
        &["-a", "--archive"],
        "kaish cannot copy a file's mode, owner, or times. Run `cp -rP SRC DST` to copy the tree and keep symlinks as links.",
    ),
    RefusedFlag::new(
        &["-f", "--force"],
        "cp already replaces an existing destination. Run `cp SRC DST`.",
    ),
    RefusedFlag::new(
        &["-i", "--interactive"],
        "kaish never prompts. Run `cp -n SRC DST` to keep an existing destination.",
    ),
];

#[async_trait]
impl Tool for Cp {
    fn name(&self) -> &str {
        "cp"
    }

    fn refused_flags(&self) -> &[RefusedFlag] {
        REFUSED_FLAGS
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &CpArgs::command(),
            "cp",
            "Copy files and directories",
            [
                ("Copy a file", "cp src.txt dest.txt"),
                ("Copy directory recursively", "cp -r src/ backup/"),
                ("Copy a symlink itself, not its target", "cp -P link.txt dest.txt"),
                ("Follow every symlink found while copying a tree", "cp -rL src/ backup/"),
            ],
        )
        .with_operations([KernelOperation::FsOverwrite.as_str()])
            .with_effect(crate::tools::ToolEffect::Write)
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("cp: {e}")),
        };
        let parsed = match CpArgs::try_parse_from(
            std::iter::once("cp".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("cp: {e}")),
        };
        parsed.global.apply(ctx);

        let recursive = parsed.recursive;
        let no_clobber = parsed.no_clobber;
        // `-p`/`--preserve` is intentionally NOT accepted: the backend cannot
        // set mode or owner, and cp writes the copy with a new mtime, so the
        // flag would be a silent no-op. clap rejects it and REFUSED_FLAGS
        // names the fix.

        if parsed.no_dereference && parsed.dereference {
            return ExecResult::failure(
                2,
                "cp: -P/--no-dereference and -L/--dereference are mutually exclusive",
            );
        }
        let link_mode = if parsed.dereference {
            LinkMode::Dereference
        } else if parsed.no_dereference {
            LinkMode::NoDereference
        } else {
            LinkMode::Default
        };

        // POSIX: `cp SRC DST` for one source, `cp SRC... DIR/` for many.
        // Last positional is the destination.
        let (sources, dest_value) = match args.positional.split_last() {
            Some((last, rest)) if !rest.is_empty() => (rest, last),
            _ => return ExecResult::failure(2, "cp: missing file operand (need source and destination)"),
        };
        let dest = match crate::interpreter::value_to_text_sink_named(dest_value, "a path") {
            Ok(d) => d,
            Err(e) => return ExecResult::failure(1, format!("cp: {e}")),
        };
        let sources = match crate::interpreter::values_to_text_sink_named(sources, "a path") {
            Ok(s) => s,
            Err(e) => return ExecResult::failure(1, format!("cp: {e}")),
        };
        let dst_path = ctx.resolve_path(&dest);

        // Multiple sources require destination to be an existing directory.
        if sources.len() > 1 {
            let is_dir = ctx
                .backend
                .stat(Path::new(&dst_path))
                .await
                .map(|info| info.is_dir())
                .unwrap_or(false);
            if !is_dir {
                return ExecResult::failure(
                    1,
                    format!("cp: target '{}' is not a directory", dest),
                );
            }
        }

        // Under trash (and without `-n`), snapshot every existing regular file
        // that will be overwritten — direct clobbers, into-directory clobbers
        // (`cp SRC DIR/`), and recursive directory merges (`cp -r SRC/ DST/`).
        let mut snapshots = if !no_clobber && ctx.scope.trash_enabled() {
            let mut targets: Vec<(String, bool)> = Vec::new();
            let dst_is_dir = ctx
                .backend
                .stat(Path::new(&dst_path))
                .await
                .map(|info| info.is_dir())
                .unwrap_or(false);
            let mut active_ancestors = std::collections::HashSet::new();
            for source in &sources {
                let src_resolved = ctx.resolve_path(source);
                collect_cp_clobbers(
                    &*ctx.backend,
                    &src_resolved,
                    &dst_path,
                    dst_is_dir,
                    recursive,
                    link_mode,
                    &mut active_ancestors,
                    &mut targets,
                )
                .await;
            }
            if targets.is_empty() {
                crate::tools::GateExpectations::new()
            } else {
                match ctx.snapshot_overwrites("cp", &targets).await {
                    Ok(s) => s,
                    Err(blocked) => return blocked,
                }
            }
        } else {
            crate::tools::GateExpectations::new()
        };

        let mut last_err: Option<String> = None;
        for source in &sources {
            let src_path = ctx.resolve_path(source);
            if let Err(e) = copy_path(
                &*ctx.backend,
                &src_path,
                &dst_path,
                recursive,
                no_clobber,
                &mut snapshots,
                link_mode,
            )
            .await
            {
                last_err = Some(format!("cp: {}", e));
            }
        }
        match last_err {
            Some(msg) => ExecResult::failure(1, msg),
            None => ExecResult::success(""),
        }
    }
}

/// How `cp` treats a symlink, chosen by `-P`/`-L`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LinkMode {
    /// A non-recursive copy follows its source; `-r` never follows.
    Default,
    /// `-P`: never follow.
    NoDereference,
    /// `-L`: always follow; a dangling link is an error.
    Dereference,
}

impl LinkMode {
    /// Whether the top-level source is followed. Under `-r`, coreutils
    /// treats it like a tree child.
    fn follows_top_level(self, recursive: bool) -> bool {
        match self {
            LinkMode::Dereference => true,
            LinkMode::NoDereference => false,
            LinkMode::Default => !recursive,
        }
    }
}

/// Prefix a backend error with the path it happened to, keeping its variant.
/// `LocalFs` never names the path in its own message (the OS's bare errno
/// text); `MemoryFs`/`OverlayFs` sometimes already do, which the body below
/// accounts for.
///
/// Prefixes the variant's own payload, not `err`'s `Display` — `Display`
/// already carries the variant's phrase (`"not found: {0}"`), so building
/// `msg` from it and feeding `msg` back into the same variant doubled that
/// phrase (`cp /nope x` read "not found: /nope: not found: nope").
fn name_error(path: &Path, err: BackendError) -> BackendError {
    let path_str = path.display().to_string();
    // A backend like MemoryFs/OverlayFs already names this same path inside
    // `inner` — just possibly normalized without kaish's own leading `/`
    // (kaish-vfs's own fix stops it from also restating the kind's phrase,
    // but the path itself is legitimately there). Prefixing unconditionally
    // repeated it: `cp /nope x` read "not found: /nope: nope". Only prefix
    // when `inner` doesn't already end in the path — never for an empty
    // `inner`, where "ends with" is vacuously true and prefixing is exactly
    // what supplies the path at all.
    let with_path = |inner: String| -> String {
        if !inner.is_empty() && (inner == path_str || path_str.ends_with(inner.as_str())) {
            inner
        } else {
            format!("{path_str}: {inner}")
        }
    };
    match err {
        BackendError::NotFound(inner) => BackendError::NotFound(with_path(inner)),
        BackendError::AlreadyExists(inner) => BackendError::AlreadyExists(with_path(inner)),
        BackendError::PermissionDenied(inner) => BackendError::PermissionDenied(with_path(inner)),
        BackendError::IsDirectory(inner) => BackendError::IsDirectory(with_path(inner)),
        BackendError::NotDirectory(inner) => BackendError::NotDirectory(with_path(inner)),
        BackendError::Io(inner) => BackendError::Io(with_path(inner)),
        BackendError::InvalidOperation(inner) => BackendError::InvalidOperation(with_path(inner)),
        // No payload to carry the path in, or context already present.
        other => other,
    }
}

/// Enumerate existing destination regular files that `copy_path` will
/// overwrite so `set -o trash` can snapshot every clobbered target up front.
/// `active_ancestors` tracks canonical source directories currently on the
/// recursion stack so `-rL` symlink cycles stop while DAG links still visit
/// each destination branch.
#[allow(clippy::too_many_arguments)]
fn collect_cp_clobbers<'a>(
    backend: &'a dyn KernelBackend,
    src: &'a Path,
    dst: &'a Path,
    dst_is_dir: bool,
    recursive: bool,
    link_mode: LinkMode,
    active_ancestors: &'a mut std::collections::HashSet<PathBuf>,
    out: &'a mut Vec<(String, bool)>,
) -> std::pin::Pin<Box<dyn std::future::Future<Output = ()> + Send + 'a>> {
    Box::pin(async move {
        let src_info = if link_mode.follows_top_level(recursive) {
            backend.stat(src).await
        } else {
            backend.lstat(src).await
        };
        let Ok(src_info) = src_info else {
            return;
        };
        if src_info.is_dir() {
            if !recursive || !dst_is_dir {
                return;
            }
            let canon = backend
                .canonicalize(src, false)
                .await
                .unwrap_or_else(|_| src.to_path_buf());
            if !active_ancestors.insert(canon.clone()) {
                return;
            }
            if let Ok(entries) = backend.list(src).await {
                for entry in entries {
                    let src_child = src.join(&entry.name);
                    let dst_child = dst.join(&entry.name);
                    let child_is_dir = if entry.is_symlink() {
                        if link_mode == LinkMode::Dereference {
                            backend
                                .stat(&src_child)
                                .await
                                .map(|i| i.is_dir())
                                .unwrap_or(false)
                        } else {
                            false
                        }
                    } else {
                        entry.is_dir()
                    };
                    if child_is_dir {
                        let dst_child_is_dir = backend
                            .stat(&dst_child)
                            .await
                            .map(|i| i.is_dir())
                            .unwrap_or(false);
                        if dst_child_is_dir {
                            collect_cp_clobbers(
                                backend,
                                &src_child,
                                &dst_child,
                                true,
                                true,
                                link_mode,
                                active_ancestors,
                                out,
                            )
                            .await;
                        }
                    } else if backend
                        .stat(&dst_child)
                        .await
                        .map(|i| !i.is_dir())
                        .unwrap_or(false)
                    {
                        // `stat` follows a destination link: `cp` writes through it,
                        // so the link's target is the file that gets clobbered.
                        out.push((dst_child.to_string_lossy().into_owned(), false));
                    }
                }
            }
            active_ancestors.remove(&canon);
        } else {
            let final_dst = if dst_is_dir {
                let Some(filename) = src.file_name() else {
                    return;
                };
                dst.join(filename)
            } else {
                dst.to_path_buf()
            };
            // `stat` follows a destination link: `cp` writes through it.
            if backend
                .stat(&final_dst)
                .await
                .map(|i| !i.is_dir())
                .unwrap_or(false)
            {
                out.push((final_dst.to_string_lossy().into_owned(), false));
            }
        }
    })
}

/// Copy a path to destination, optionally recursively.
async fn copy_path(
    backend: &dyn KernelBackend,
    src: &Path,
    dst: &Path,
    recursive: bool,
    no_clobber: bool,
    snapshots: &mut crate::tools::GateExpectations,
    link_mode: LinkMode,
) -> Result<(), BackendError> {
    let info = if link_mode.follows_top_level(recursive) {
        // Following: a dangling link is an error that names the link.
        backend.stat(src).await.map_err(|e| name_error(src, e))?
    } else {
        backend.lstat(src).await?
    };

    // Only lstat reports a symlink; the source is copied as a link.
    if info.is_symlink() {
        return copy_symlink_source(backend, src, dst, no_clobber).await;
    }

    if info.is_dir() {
        if !recursive {
            return Err(BackendError::InvalidOperation(format!(
                "{}: is a directory (use -r to copy)",
                src.display()
            )));
        }
        let mut active_ancestors = std::collections::HashSet::new();
        copy_dir_recursive(
            backend,
            src,
            dst,
            no_clobber,
            snapshots,
            link_mode,
            &mut active_ancestors,
        )
        .await
    } else {
        // Check if destination is a directory
        let final_dst = match backend.stat(dst).await {
            Ok(dst_info) if dst_info.is_dir() => {
                // Copy into directory with same filename
                let filename = src.file_name().ok_or_else(|| {
                    BackendError::InvalidOperation("invalid source path".to_string())
                })?;
                dst.join(filename)
            }
            _ => dst.to_path_buf(),
        };

        // -n asks whether a name is taken, so lstat: a dangling link at
        // `final_dst` still counts as "there" (same rule mv -n uses).
        if no_clobber && backend.lstat(&final_dst).await.is_ok() {
            return Ok(()); // Silently skip existing files
        }

        let data = backend
            .read_with_purpose(src, None, crate::backend::ReadPurpose::Edit)
            .await?;
        // CAS against the gate snapshot when this target was snapshotted, then
        // update the expected bytes so a repeated destination in the same `cp`
        // (`cp d1/x d2/x dst/`) does not trip a false concurrent-change error.
        cas_overwrite(backend, &final_dst, &data, snapshots.get(&final_dst)).await?;
        if snapshots.contains_key(&final_dst) {
            snapshots.insert(
                final_dst,
                crate::tools::OverwriteExpectation::Bytes(data),
            );
        }
        Ok(())
    }
}

/// Copy a top-level symlink source to `dst`, resolving `dst` the same way
/// the plain-file path does: into the directory under `src`'s filename when
/// `dst` already exists as one, else exactly at `dst`.
async fn copy_symlink_source(
    backend: &dyn KernelBackend,
    src: &Path,
    dst: &Path,
    no_clobber: bool,
) -> Result<(), BackendError> {
    let final_dst = match backend.stat(dst).await {
        Ok(dst_info) if dst_info.is_dir() => {
            let filename = src.file_name().ok_or_else(|| {
                BackendError::InvalidOperation("invalid source path".to_string())
            })?;
            dst.join(filename)
        }
        _ => dst.to_path_buf(),
    };
    recreate_symlink(backend, src, &final_dst, no_clobber).await
}

/// Recreate the symlink at `src` verbatim at the exact path `dst` — same
/// target string, `read_link` then `symlink`, never opened.
async fn recreate_symlink(
    backend: &dyn KernelBackend,
    src: &Path,
    dst: &Path,
    no_clobber: bool,
) -> Result<(), BackendError> {
    // -n asks whether a name is already taken, so lstat: a dangling link at
    // `dst` still counts as "there" (same rule mv -n uses).
    if no_clobber && backend.lstat(dst).await.is_ok() {
        return Ok(());
    }
    let target = backend.read_link(src).await?;
    // Clear a prior entry at dst first: `symlink` errors AlreadyExists, and
    // cp (like mv/`ln -f`) replaces what's there rather than refusing.
    match backend.remove(dst, false).await {
        Ok(()) => {}
        Err(BackendError::NotFound(_)) => {}
        Err(e) => return Err(e),
    }
    backend.symlink(&target, dst).await
}

/// Recursively copy a directory.
fn copy_dir_recursive<'a>(
    backend: &'a dyn KernelBackend,
    src: &'a Path,
    dst: &'a Path,
    no_clobber: bool,
    snapshots: &'a mut crate::tools::GateExpectations,
    link_mode: LinkMode,
    active_ancestors: &'a mut std::collections::HashSet<PathBuf>,
) -> std::pin::Pin<Box<dyn std::future::Future<Output = Result<(), BackendError>> + Send + 'a>> {
    Box::pin(async move {
        let canon = if link_mode == LinkMode::Dereference {
            let c = backend
                .canonicalize(src, false)
                .await
                .unwrap_or_else(|_| src.to_path_buf());
            if !active_ancestors.insert(c.clone()) {
                return Err(BackendError::InvalidOperation(format!(
                    "{}: symlink cycle detected",
                    src.display()
                )));
            }
            Some(c)
        } else {
            None
        };

        // Create destination directory
        let result: Result<(), BackendError> = async {
            backend.mkdir(dst).await?;

            let entries = backend.list(src).await?;

            for entry in entries {
                let src_child: PathBuf = src.join(&entry.name);
                let dst_child: PathBuf = dst.join(&entry.name);

                // `list()` lstats, so a link child is a link; only -L follows it.
                // Recreating it is also what keeps a link cycle from looping.
                if entry.is_symlink() && link_mode != LinkMode::Dereference {
                    recreate_symlink(backend, &src_child, &dst_child, no_clobber).await?;
                    continue;
                }

                let is_dir = if entry.is_symlink() {
                    // -L: a dangling link is an error that names the link.
                    backend
                        .stat(&src_child)
                        .await
                        .map_err(|e| name_error(&src_child, e))?
                        .is_dir()
                } else {
                    entry.is_dir()
                };

                if is_dir {
                    copy_dir_recursive(
                        backend,
                        &src_child,
                        &dst_child,
                        no_clobber,
                        snapshots,
                        link_mode,
                        active_ancestors,
                    )
                    .await?;
                } else {
                    // lstat, as above: a dangling link at `dst_child` holds its name.
                    if no_clobber && backend.lstat(&dst_child).await.is_ok() {
                        continue; // Skip existing files
                    }
                    let data = backend
                        .read_with_purpose(&src_child, None, crate::backend::ReadPurpose::Edit)
                        .await?;
                    cas_overwrite(backend, &dst_child, &data, snapshots.get(&dst_child)).await?;
                    if snapshots.contains_key(&dst_child) {
                        snapshots.insert(
                            dst_child,
                            crate::tools::OverwriteExpectation::Bytes(data),
                        );
                    }
                }
            }

            Ok(())
        }
        .await;

        if let Some(c) = canon {
            active_ancestors.remove(&c);
        }
        result
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::backend::WriteMode;
    use crate::tools::ExecContext;
    use crate::ast::Value;
    use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
    use std::sync::Arc;

    async fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(Path::new("file.txt"), b"hello world")
            .await
            .unwrap();
        mem.write(Path::new("dir/nested.txt"), b"nested content")
            .await
            .unwrap();
        mem.write(Path::new("dir/sub/deep.txt"), b"deep content")
            .await
            .unwrap();
        mem.mkdir(Path::new("emptydir")).await.unwrap();
        mem.mkdir(Path::new("destdir")).await.unwrap();
        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_cp_file() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/file.txt".into()));
        args.positional.push(Value::String("/copy.txt".into()));

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok());

        // Verify copy exists with same content
        let data = ctx.backend.read(Path::new("/copy.txt"), None).await.unwrap();
        assert_eq!(data, b"hello world");

        // Original still exists
        assert!(ctx.backend.exists(Path::new("/file.txt")).await);
    }

    #[tokio::test]
    async fn test_cp_file_into_dir() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/file.txt".into()));
        args.positional.push(Value::String("/destdir".into()));

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok());

        // File should be copied into destdir with same name
        let data = ctx.backend.read(Path::new("/destdir/file.txt"), None).await.unwrap();
        assert_eq!(data, b"hello world");
    }

    #[tokio::test]
    async fn test_cp_r_recreates_symlink_in_tree() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("nested.txt"), Path::new("/dir/alias.txt"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));
        args.flags.insert("r".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "{}", result.err);

        let entry = ctx.backend.lstat(Path::new("/dircopy/alias.txt")).await.unwrap();
        assert!(entry.is_symlink(), "the copied entry must still be a symlink");
        let target = ctx.backend.read_link(Path::new("/dircopy/alias.txt")).await.unwrap();
        assert_eq!(target, Path::new("nested.txt"));
        // The link target itself must be untouched, real content — not a
        // link the copy dereferenced and re-linked to somewhere new.
        let data = ctx.backend.read(Path::new("/dircopy/nested.txt"), None).await.unwrap();
        assert_eq!(data, b"nested content");
    }

    #[tokio::test]
    async fn test_cp_r_recreates_dangling_symlink_in_tree() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("nowhere"), Path::new("/dir/orphan"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));
        args.flags.insert("r".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "a dangling link inside -r must not error: {}", result.err);

        let target = ctx.backend.read_link(Path::new("/dircopy/orphan")).await.unwrap();
        assert_eq!(target, Path::new("nowhere"));
    }

    #[tokio::test]
    async fn test_cp_r_recreates_symlink_to_dir_as_link() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("/emptydir"), Path::new("/dir/linkdir"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));
        args.flags.insert("r".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "{}", result.err);

        let entry = ctx.backend.lstat(Path::new("/dircopy/linkdir")).await.unwrap();
        assert!(
            entry.is_symlink(),
            "a link-to-dir inside the tree must be recreated as a link, never descended into"
        );
    }

    #[tokio::test]
    async fn test_cp_r_symlink_cycle_does_not_loop() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("loop"), Path::new("/dir/loop"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));
        args.flags.insert("r".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "a symlink cycle inside -r must not loop or error: {}", result.err);
        let entry = ctx.backend.lstat(Path::new("/dircopy/loop")).await.unwrap();
        assert!(entry.is_symlink());
    }

    #[tokio::test]
    async fn test_cp_p_top_level_symlink_never_follows() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("file.txt"), Path::new("/link.txt"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/link.txt".into()));
        args.positional.push(Value::String("/dst.txt".into()));
        args.flags.insert("no-dereference".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "{}", result.err);

        let entry = ctx.backend.lstat(Path::new("/dst.txt")).await.unwrap();
        assert!(entry.is_symlink(), "cp -P must copy the link itself, not the file");
    }

    #[tokio::test]
    async fn test_cp_l_dereferences_inside_r() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("nested.txt"), Path::new("/dir/alias.txt"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));
        args.flags.insert("r".to_string());
        args.flags.insert("dereference".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "{}", result.err);

        let entry = ctx.backend.lstat(Path::new("/dircopy/alias.txt")).await.unwrap();
        assert!(!entry.is_symlink(), "cp -L must materialize the link as a real file");
        let data = ctx.backend.read(Path::new("/dircopy/alias.txt"), None).await.unwrap();
        assert_eq!(data, b"nested content");
    }

    // -n keeps a name that is taken, and a dangling link holds its name.
    #[tokio::test]
    async fn test_cp_n_keeps_a_dangling_link_at_the_destination() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("missing.txt"), Path::new("/dst.txt"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/file.txt".into()));
        args.positional.push(Value::String("/dst.txt".into()));
        args.flags.insert("n".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "{}", result.err);

        assert!(
            !ctx.backend.exists(Path::new("/missing.txt")).await,
            "cp -n wrote through the dangling link and made its target"
        );
        let entry = ctx.backend.lstat(Path::new("/dst.txt")).await.unwrap();
        assert!(entry.is_symlink(), "cp -n replaced the link");
    }

    #[tokio::test]
    async fn test_cp_rn_keeps_a_dangling_link_inside_a_copied_directory() {
        let mut ctx = make_ctx().await;
        ctx.backend.mkdir(Path::new("/dircopy")).await.unwrap();
        ctx.backend
            .symlink(Path::new("missing.txt"), Path::new("/dircopy/nested.txt"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));
        args.flags.insert("r".to_string());
        args.flags.insert("n".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "{}", result.err);

        assert!(
            !ctx.backend.exists(Path::new("/dircopy/missing.txt")).await,
            "cp -rn wrote through the dangling link and made its target"
        );
        let entry = ctx.backend.lstat(Path::new("/dircopy/nested.txt")).await.unwrap();
        assert!(entry.is_symlink(), "cp -rn replaced the link");
    }

    #[tokio::test]
    async fn test_cp_np_keeps_a_dangling_link_at_the_destination() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("file.txt"), Path::new("/src_link.txt"))
            .await
            .unwrap();
        ctx.backend
            .symlink(Path::new("missing.txt"), Path::new("/dst_link.txt"))
            .await
            .unwrap();

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/src_link.txt".into()));
        args.positional.push(Value::String("/dst_link.txt".into()));
        args.flags.insert("no-dereference".to_string());
        args.flags.insert("n".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok(), "{}", result.err);

        assert!(!ctx.backend.exists(Path::new("/missing.txt")).await);
        let entry = ctx.backend.lstat(Path::new("/dst_link.txt")).await.unwrap();
        assert!(entry.is_symlink(), "cp -nP replaced the link");
        let target = ctx.backend.read_link(Path::new("/dst_link.txt")).await.unwrap();
        assert_eq!(target, Path::new("missing.txt"), "cp -nP retargeted the link");
    }

    // A link to a directory is a directory for -n too: the copy lands inside
    // it unless that name is taken.
    #[tokio::test]
    async fn test_cp_n_through_a_link_to_a_directory() {
        let mut ctx = make_ctx().await;
        ctx.backend
            .symlink(Path::new("emptydir"), Path::new("/link_to_dir"))
            .await
            .unwrap();

        let copy = || {
            let mut args = ToolArgs::new();
            args.positional.push(Value::String("/file.txt".into()));
            args.positional.push(Value::String("/link_to_dir".into()));
            args.flags.insert("n".to_string());
            args
        };

        let args = copy();
        assert!(Cp.execute(args, &mut ctx).await.ok());
        let data = ctx.backend.read(Path::new("/link_to_dir/file.txt"), None).await.unwrap();
        assert_eq!(data, b"hello world", "a new name is copied");

        ctx.backend
            .write(Path::new("/link_to_dir/file.txt"), b"original", WriteMode::Overwrite)
            .await
            .unwrap();
        let args = copy();
        assert!(Cp.execute(args, &mut ctx).await.ok());
        let data = ctx.backend.read(Path::new("/link_to_dir/file.txt"), None).await.unwrap();
        assert_eq!(data, b"original", "a name that exists is kept");
    }

    #[tokio::test]
    async fn test_cp_p_and_l_together_is_a_usage_error() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/file.txt".into()));
        args.positional.push(Value::String("/dst.txt".into()));
        args.flags.insert("no-dereference".to_string());
        args.flags.insert("dereference".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert_eq!(result.code, 2);
    }

    #[tokio::test]
    async fn test_cp_dir_without_r_fails() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));

        let result = Cp.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("directory"));
    }

    #[tokio::test]
    async fn test_cp_r_recursive() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy".into()));
        args.flags.insert("r".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok());

        // Verify recursive copy
        assert!(ctx.backend.exists(Path::new("/dircopy")).await);
        assert!(ctx.backend.exists(Path::new("/dircopy/nested.txt")).await);
        assert!(ctx.backend.exists(Path::new("/dircopy/sub/deep.txt")).await);

        let data = ctx.backend.read(Path::new("/dircopy/nested.txt"), None).await.unwrap();
        assert_eq!(data, b"nested content");
    }

    #[tokio::test]
    async fn test_cp_recursive_flag() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/dir".into()));
        args.positional.push(Value::String("/dircopy2".into()));
        args.flags.insert("recursive".to_string());

        let result = Cp.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(ctx.backend.exists(Path::new("/dircopy2")).await);
    }

    #[tokio::test]
    async fn test_cp_nonexistent_source() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/nonexistent".into()));
        args.positional.push(Value::String("/dest".into()));

        let result = Cp.execute(args, &mut ctx).await;
        assert!(!result.ok());
        // `name_error` prefixes the backend error's own payload with the
        // path it happened to. `MemoryFs` already names that same path
        // inside the payload (kaish-vfs's own not-found fix), so an
        // unconditional prefix repeated it: "not found: /nonexistent:
        // nonexistent". One occurrence of the phrase, and one of the path.
        assert_eq!(
            result.err.matches("not found").count(),
            1,
            "doubled phrase: {}",
            result.err
        );
        assert_eq!(
            result.err.matches("nonexistent").count(),
            1,
            "doubled path: {}",
            result.err
        );
    }

    #[tokio::test]
    async fn test_cp_missing_args() {
        let mut ctx = make_ctx().await;

        // No args
        let result = Cp.execute(ToolArgs::new(), &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("source"));

        // Only source
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/file.txt".into()));
        let result = Cp.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("destination"));
    }
}
