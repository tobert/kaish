//! Pipeline execution for kaish.
//!
//! Executes a sequence of commands connected by pipes, where the stdout
//! of each command becomes the stdin of the next.
//!
//! Also handles scatter/gather pipelines for parallel execution.

use std::sync::Arc;

use std::collections::HashMap;
use std::path::{Path, PathBuf};

use crate::arithmetic;
use crate::ast::{Arg, Command, Expr, PipelineStage, Redirect, RedirectKind, Value};
use crate::dispatch::{CommandDispatcher, PipelinePosition};
use crate::interpreter::{apply_output_format, ControlFlow, ExecResult, OutputFormat, PathError};
use crate::tools::StdinState;
use crate::tools::{global_flag_value_is_truthy, ExecContext, ToolArgs, ToolRegistry, ToolSchema};
use tokio::io::AsyncWriteExt;

use super::pipe_stream::pipe_stream_default;
use super::scatter::{
    parse_gather_options, parse_scatter_options, ScatterGatherRunner,
};

/// Whether `--json` is on, read from a command's raw AST args.
///
/// Used only for `run_scatter_gather`'s own option-parsing error path (GH
/// #222): scatter/gather's arguments are pulled out and parsed directly by
/// the pipeline runner rather than via `Tool::execute()`, so a parse failure
/// can happen before there's ever a `ToolArgs` to read a `--json` flag off of
/// through the usual `GlobalFlags::apply_from_args` route every other
/// builtin's dispatch takes.
///
/// The `--json=VALUE` form is judged by the same
/// [`global_flag_value_is_truthy`] rule as every binder. Nothing is evaluated
/// this early, so only a literal can be judged; a value that needs the
/// interpreter (`--json=$MODE`) counts as on, matching the validator's choice
/// — an error rendered as JSON the caller did not ask for costs less than an
/// error hidden from a caller who did.
fn has_json_flag(args: &[Arg]) -> bool {
    let mut past_double_dash = false;
    for arg in args {
        match arg {
            Arg::DoubleDash => past_double_dash = true,
            _ if past_double_dash => {}
            Arg::LongFlag(name) if name == "json" => return true,
            Arg::Named { key, value } if key == "json" => {
                let on = match value {
                    Expr::Literal(v) => global_flag_value_is_truthy(v),
                    _ => true,
                };
                if on {
                    return true;
                }
            }
            _ => {}
        }
    }
    false
}

/// Apply `--json` to a `run_scatter_gather` early-return error.
///
/// Mirrors the kernel's `finalize_output` seam (kernel.rs::execute_command)
/// for the one path that bypasses it entirely: scatter/gather's own
/// option-parsing errors return straight out of `run_scatter_gather` before
/// either tool's `Tool::execute()` — and thus `finalize_output` — ever runs
/// (GH #222). Every early return in `run_scatter_gather` funnels through this
/// one function, so it is the single place the format gets applied — not
/// three separate copies threaded through each `return` site.
pub(super) fn finalize_scatter_gather_error(result: ExecResult, format: Option<OutputFormat>) -> ExecResult {
    match format {
        Some(format) => apply_output_format(result, format),
        None => result,
    }
}

/// A command that faults becomes its failed result: the output it produced
/// before the fault, then the full cause chain, exit 1.
pub(crate) fn fault_result(error: anyhow::Error) -> ExecResult {
    let mut result = error
        .downcast_ref::<crate::error::FaultWithOutput>()
        .map(|carrier| carrier.output.clone())
        .unwrap_or_default();
    result.code = 1;
    if !result.err.is_empty() && !result.err.ends_with('\n') {
        result.err.push('\n');
    }
    result.err.push_str(&ExecResult::terminate_diagnostic(format!("{error:#}")));
    result
}

/// A stderr redirect moves `err` away from the job's stream, which is only
/// right if none of it was published: the redirect turned publishing off
/// before the stage ran (`redirects_stderr`).
fn assert_stderr_unpublished(result: &ExecResult) {
    assert_eq!(
        result.stderr_published_len, 0,
        "stderr reached the job's stream before its redirect moved it"
    );
}

/// Whether redirects send stdout away from its pipeline position: to a
/// file (`>`, `>>`, `&>`) or to stderr (`>&2`).
fn redirects_stdout(redirects: &[Redirect]) -> bool {
    redirect_sinks(redirects).stdout != Sink::Stdout
}

/// Whether redirects send stderr away from being the job's stderr: to a
/// file (`2>`, `&>`) or into stdout (`2>&1`). `>&2` alone adds content INTO
/// stderr, so the stage's own stderr still belongs on the job's stream
/// (`stdout_sent_to_stderr_reaches_the_stderr_stream`).
fn redirects_stderr(redirects: &[Redirect]) -> bool {
    redirect_sinks(redirects).stderr != Sink::Stderr
}

/// Whether stderr ends in the command's own stdout (`2>&1` while fd 1 is
/// still stdout) — the one case where a stage's stdout gains bytes only
/// once the WHOLE stage has finished and `apply_redirects` has run, after any
/// live leaf publish already sent the pre-merge stdout.
fn merges_stderr_into_stdout(redirects: &[Redirect]) -> bool {
    redirect_sinks(redirects).stderr == Sink::Stdout
}

/// Where a file descriptor points while redirects are applied.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Sink {
    /// The command's own stdout: the pipe, the capture, or the terminal.
    Stdout,
    /// The command's own stderr.
    Stderr,
    /// The file opened by the redirect at this index in `RedirectSinks::files`.
    File(usize),
}

/// Where fd 1 and fd 2 point once every redirect has applied, and the file
/// redirects in the order they open.
struct RedirectSinks<'a> {
    stdout: Sink,
    stderr: Sink,
    files: Vec<&'a Redirect>,
}

/// Resolve redirects left to right, as bash does: `2>&1` copies wherever
/// fd 1 points at that moment. `> f 2>&1` sends both streams to `f`;
/// `2>&1 > f` sends stderr to the old stdout and stdout to `f`.
fn redirect_sinks(redirects: &[Redirect]) -> RedirectSinks<'_> {
    let mut sinks = RedirectSinks { stdout: Sink::Stdout, stderr: Sink::Stderr, files: Vec::new() };
    for redirect in redirects {
        let file = Sink::File(sinks.files.len());
        match redirect.kind {
            RedirectKind::MergeStderr => sinks.stderr = sinks.stdout,
            RedirectKind::MergeStdout => sinks.stdout = sinks.stderr,
            RedirectKind::StdoutOverwrite | RedirectKind::StdoutAppend => {
                sinks.files.push(redirect);
                sinks.stdout = file;
            }
            RedirectKind::Stderr => {
                sinks.files.push(redirect);
                sinks.stderr = file;
            }
            RedirectKind::Both => {
                sinks.files.push(redirect);
                sinks.stdout = file;
                sinks.stderr = file;
            }
            // Input redirects feed stdin; `open_redirects` handles them.
            RedirectKind::Stdin | RedirectKind::HereDoc(_) | RedirectKind::HereString => {}
        }
    }
    sinks
}

/// Whether a redirect writes a file: `>`, `>>`, `2>`, or `&>`.
fn is_output_file(kind: &RedirectKind) -> bool {
    matches!(
        kind,
        RedirectKind::StdoutOverwrite | RedirectKind::StdoutAppend | RedirectKind::Stderr | RedirectKind::Both
    )
}

/// Whether a redirect feeds stdin: `<`, `<<`, or `<<<`.
pub(crate) fn is_input(kind: &RedirectKind) -> bool {
    matches!(kind, RedirectKind::Stdin | RedirectKind::HereDoc(_) | RedirectKind::HereString)
}

/// An output target opened before the command ran.
struct OpenedFile {
    /// The target as written, for messages.
    path: String,
    /// The target resolved against the cwd.
    resolved: PathBuf,
    append: bool,
}

/// The output targets a command's redirects opened, in the order
/// `redirect_sinks` lists them.
#[derive(Default)]
pub(crate) struct OpenedRedirects {
    files: Vec<OpenedFile>,
    /// The stdin the first input redirect replaced, put back when the
    /// command finishes so its unread input does not outlive it.
    displaced_stdin: Option<Box<StdinState>>,
}

/// A redirect that failed to open. The command does not run.
pub(crate) struct RedirectOpenError {
    /// The targets opened to the left of the failing redirect.
    opened: OpenedRedirects,
    /// Index of the failing redirect; the ones before it are in effect.
    failed_at: usize,
    message: String,
}

impl RedirectOpenError {
    /// The redirects in effect when the open failed: those to its left.
    fn in_effect<'a>(&self, redirects: &'a [Redirect]) -> &'a [Redirect] {
        &redirects[..self.failed_at]
    }

    /// The failed command's result, with the error sent where stderr
    /// pointed when the open failed.
    pub(crate) async fn into_result(mut self, redirects: &[Redirect], ctx: &mut ExecContext) -> ExecResult {
        // The command never ran; the stdin its input redirect displaced
        // goes back so the failure leaves the session's stdin alone.
        if let Some(displaced) = self.opened.displaced_stdin.take() {
            ctx.restore_stdin_state(*displaced);
        }
        let in_effect = self.in_effect(redirects);
        apply_redirects(ExecResult::failure(1, self.message), in_effect, &self.opened, ctx).await
    }

    /// The failed command's result before any redirect applies, the
    /// redirects in effect, and the targets they opened: what
    /// [`finish_redirects`] takes.
    pub(crate) fn into_parts(self, redirects: &[Redirect]) -> (ExecResult, &[Redirect], OpenedRedirects) {
        let in_effect = self.in_effect(redirects);
        (ExecResult::failure(1, self.message), in_effect, self.opened)
    }
}

/// Evaluate and open every redirect target, left to right, before the
/// command runs, as bash does.
///
/// `<`, `<<`, and `<<<` set `ctx`'s stdin. `>`, `2>`, and `&>` truncate
/// their target; `>>` opens it for append. A missing parent directory is
/// an error, never created. The same file as `<` input and as an output
/// target is refused before anything opens. On failure, the targets opened
/// so far stay opened (truncated), as in bash.
pub(crate) async fn open_redirects(
    redirects: &[Redirect],
    ctx: &mut ExecContext,
    dispatcher: &dyn CommandDispatcher,
) -> Result<OpenedRedirects, RedirectOpenError> {
    // Every target is evaluated before any opens, so the same-file check
    // sees them all before a truncation can destroy the input.
    let mut targets: Vec<Option<String>> = Vec::with_capacity(redirects.len());
    let mut evaluation_failure: Option<(usize, String)> = None;
    for (index, redirect) in redirects.iter().enumerate() {
        let target = match (&redirect.kind, &redirect.target) {
            (RedirectKind::MergeStderr | RedirectKind::MergeStdout, _) => None,
            (RedirectKind::HereDoc(_), Expr::Literal(Value::String(body))) => Some(body.clone()),
            (_, expr) => match eval_redirect_target(expr, ctx, dispatcher).await {
                Ok(target) => Some(target),
                Err(e) => {
                    evaluation_failure = Some((index, format!("redirect: {e}")));
                    break;
                }
            },
        };
        targets.push(target);
    }

    if let Some(message) = same_file_hazard(redirects, &targets, ctx).await {
        return Err(RedirectOpenError { opened: OpenedRedirects::default(), failed_at: 0, message });
    }

    let mut opened = OpenedRedirects::default();
    for (index, (redirect, target)) in redirects.iter().zip(&targets).enumerate() {
        let outcome = match (&redirect.kind, target) {
            (RedirectKind::MergeStderr | RedirectKind::MergeStdout, _) => Ok(()),
            (RedirectKind::Stdin, Some(path)) => {
                let resolved = ctx.resolve_path(path);
                match ctx
                    .backend
                    .read_with_purpose(&resolved, None, crate::backend::ReadPurpose::Content)
                    .await
                {
                    Ok(data) => {
                        redirect_stdin(ctx, &mut opened, data);
                        Ok(())
                    }
                    Err(e) => Err(redirect_error(path, &e)),
                }
            }
            (RedirectKind::HereDoc(_), Some(body)) => {
                redirect_stdin(ctx, &mut opened, body.clone());
                Ok(())
            }
            // A here-string gets a trailing newline, as in bash.
            (RedirectKind::HereString, Some(word)) => {
                redirect_stdin(ctx, &mut opened, format!("{word}\n"));
                Ok(())
            }
            (kind, Some(path)) if is_output_file(kind) => {
                let append = *kind == RedirectKind::StdoutAppend;
                open_output(ctx, path, append).await.map(|file| opened.files.push(file))
            }
            (kind, None) => unreachable!("redirect {kind:?} has no evaluated target"),
            (kind, Some(_)) => unreachable!("redirect {kind:?} is neither input nor output"),
        };
        if let Err(message) = outcome {
            return Err(RedirectOpenError { opened, failed_at: index, message });
        }
    }
    if let Some((failed_at, message)) = evaluation_failure {
        return Err(RedirectOpenError { opened, failed_at, message });
    }
    Ok(opened)
}

/// Make `data` the command's stdin. The first input redirect sets the
/// session's stdin sources aside, along with structured data and the
/// sideband from an upstream stage: `<` wins over them, as in bash.
fn redirect_stdin(ctx: &mut ExecContext, opened: &mut OpenedRedirects, data: impl Into<Vec<u8>>) {
    if opened.displaced_stdin.is_none() {
        opened.displaced_stdin = Some(Box::new(ctx.take_stdin_state()));
    }
    ctx.set_stdin(data);
}

/// The refusal for a file that is both `<` input and an output target.
/// `>`, `2>`, and `&>` would empty the input before the command reads it;
/// `>>` would feed the command its own output (`cat < f >> f` never ends).
/// Only an input that exists is compared, so a missing input reports its
/// own error when it opens. Paths compare after symlinks and `.`/`..`
/// resolve, not as spelled.
async fn same_file_hazard(redirects: &[Redirect], targets: &[Option<String>], ctx: &ExecContext) -> Option<String> {
    let mut inputs = Vec::new();
    for (redirect, target) in redirects.iter().zip(targets) {
        if let (RedirectKind::Stdin, Some(path)) = (&redirect.kind, target)
            && let Ok(canonical) = ctx.backend.canonicalize(&ctx.resolve_path(path), false).await
        {
            inputs.push(canonical);
        }
    }
    if inputs.is_empty() {
        return None;
    }
    for (redirect, target) in redirects.iter().zip(targets) {
        if let (true, Some(path)) = (is_output_file(&redirect.kind), target)
            && let Some(canonical) = canonical_target(ctx, path).await
            && inputs.contains(&canonical)
        {
            return Some(same_file_message(path, &redirect.kind));
        }
    }
    None
}

/// The same-file refusal's text, shared with the validator's E023.
pub(crate) fn same_file_message(path: &str, kind: &RedirectKind) -> String {
    match kind {
        RedirectKind::StdoutAppend => format!(
            "redirect: {path} is both input and output (>> feeds the command its own output); \
             write to a temp file, then append that to {path}"
        ),
        other => {
            let operator = match other {
                RedirectKind::Stderr => "2>",
                RedirectKind::Both => "&>",
                _ => ">",
            };
            format!(
                "redirect: {path} is both input and output ({operator} empties it before it is read); \
                 write to a temp file, then mv it over {path}"
            )
        }
    }
}

/// `path` with every symlink and `.`/`..` resolved, the final component
/// allowed to be missing. `None` when an intermediate component is missing:
/// such a path names no existing file, so it cannot share one with the other
/// side, and opening it reports the error.
async fn canonical_target(ctx: &ExecContext, path: &str) -> Option<PathBuf> {
    ctx.backend.canonicalize(&ctx.resolve_path(path), true).await.ok()
}

/// Open an output target: refuse a missing parent directory, then truncate
/// (`>`) or append nothing (`>>`), which creates a missing file.
///
/// Backends create missing parents on write (`write`, `tee`, and `cp` rely
/// on it), so the parent check lives here, not in the backend.
async fn open_output(ctx: &ExecContext, path: &str, append: bool) -> Result<OpenedFile, String> {
    use crate::backend::{BackendError, WriteMode};
    let resolved = ctx.resolve_path(path);
    let missing_directory = |directory: Option<&Path>| match directory {
        Some(directory) => format!(
            "redirect: {path}: no such file or directory; create the directory first: mkdir -p {}",
            crate::backend::write_parent::hint_path(directory)
        ),
        None => format!("redirect: {path}: no such file or directory"),
    };
    let canonical = match ctx.backend.canonicalize(&resolved, true).await {
        Ok(canonical) => canonical,
        Err(BackendError::NotFound(_)) => {
            if let Some(hint) = unmounted_write_hint(ctx, path, &resolved).await {
                return Err(hint);
            }
            let directory = missing_directory_of(ctx, path, &resolved).await
                .map_err(|error| redirect_error(path, &error))?;
            return Err(missing_directory(directory.as_deref()));
        }
        Err(e) => return Err(redirect_error(path, &e)),
    };
    // A dangling symlink's target can sit in a missing directory too.
    if let Some(parent) = canonical.parent() {
        match ctx.backend.stat_write_parent(parent).await {
            Ok(entry) if entry.is_dir() => {}
            Ok(_) => return Err(format!("redirect: {path}: not a directory")),
            Err(BackendError::NotFound(_)) => {
                if let Some(hint) = unmounted_write_hint(ctx, path, &resolved).await {
                    return Err(hint);
                }
                return Err(missing_directory(Some(parent)));
            }
            Err(error) => {
                if let Some(hint) = unmounted_write_hint(ctx, path, &resolved).await {
                    return Err(hint);
                }
                return Err(redirect_error(path, &error));
            }
        }
    }
    let opened = if append {
        ctx.backend.append(&resolved, b"").await
    } else {
        ctx.backend.write(&resolved, b"", WriteMode::Overwrite).await
    };
    if let Err(error) = opened {
        if matches!(error, BackendError::NotFound(_))
            && let Some(hint) = unmounted_write_hint(ctx, path, &resolved).await
        {
            return Err(hint);
        }
        return Err(redirect_error(path, &error));
    }
    Ok(OpenedFile { path: path.to_string(), resolved, append })
}

/// Name an actual writable mount when no mount covers the failed target.
async fn unmounted_write_hint(ctx: &ExecContext, path: &str, resolved: &Path) -> Option<String> {
    let mounts = ctx.backend.mounts();
    if mounts.is_empty() || mounts.iter().any(|mount| resolved.starts_with(&mount.path)) {
        return None;
    }
    Some(format!("redirect: {path}: outside a mounted filesystem; {}",
        crate::backend::write_parent::mounted_path_hint(ctx.backend.as_ref(), resolved).await))
}

/// The directory `mkdir -p` must create for `path` to open, or `None` when
/// it cannot be named with certainty. Checks the spelled parent, then one
/// symlink hop at `path`; a name is returned only once `stat_write_parent`
/// confirms it is missing, so the hint never names a directory that exists.
async fn missing_directory_of(
    ctx: &ExecContext, path: &str, resolved: &Path,
) -> crate::backend::BackendResult<Option<PathBuf>> {
    use crate::backend::BackendError;
    let is_missing = |directory: PathBuf| async move {
        match ctx.backend.stat_write_parent(&ctx.resolve_path(&directory.to_string_lossy())).await {
            Ok(_) => Ok(None),
            Err(BackendError::NotFound(_)) => Ok(Some(directory)),
            Err(error) => Err(error),
        }
    };
    let spelled_parent = Path::new(path).parent().filter(|parent| !parent.as_os_str().is_empty());
    if let Some(parent) = spelled_parent.or_else(|| resolved.parent())
        && let Some(directory) = is_missing(parent.to_path_buf()).await?
    {
        return Ok(Some(directory));
    }
    let link_target = match ctx.backend.read_link(resolved).await {
        Ok(target) => target,
        // No readable link target: keep the canonicalization failure.
        Err(_) => return Ok(None),
    };
    let Some(target_parent) = link_target.parent().filter(|parent| !parent.as_os_str().is_empty()) else {
        return Ok(None);
    };
    let directory = if target_parent.is_absolute() {
        target_parent.to_path_buf()
    } else {
        spelled_parent.map_or_else(|| target_parent.to_path_buf(), |parent| parent.join(target_parent))
    };
    is_missing(directory).await
}

/// `redirect: PATH: REASON`, the reason taken from the error's kind so the
/// message names the path once and carries no backend wording.
fn redirect_error(path: &str, error: &crate::backend::BackendError) -> String {
    use crate::backend::BackendError;
    let reason = match error {
        BackendError::NotFound(_) => "no such file or directory",
        BackendError::AlreadyExists(_) => "file exists",
        BackendError::PermissionDenied(_) => "permission denied",
        BackendError::IsDirectory(_) => "is a directory",
        BackendError::NotDirectory(_) => "not a directory",
        BackendError::ReadOnly => "read-only filesystem",
        BackendError::Io(detail) | BackendError::InvalidOperation(detail) => detail.as_str(),
        other => return format!("redirect: {path}: {other}"),
    };
    format!("redirect: {path}: {reason}")
}

/// Collect stdout and stderr bytes in recorded [`ExecResult::chunks`] write
/// order (falling back to stdout-then-stderr when no `stream_order` spans are
/// present).
fn merge_ordered_bytes(result: &ExecResult) -> Vec<u8> {
    let chunks = result.chunks();
    let total: usize = chunks.iter().map(|c| c.bytes.len()).sum();
    let mut merged = Vec::with_capacity(total);
    for chunk in chunks {
        merged.extend_from_slice(&chunk.bytes);
    }
    merged
}

/// Apply redirects to an execution result: move stdout and stderr to the
/// fds `redirect_sinks` resolves, then write each opened target.
///
/// `open_redirects` already opened every target, so a `>` target was
/// truncated before the command ran; only a target that received bytes is
/// written here. `f() { echo a > O; }; f > O` keeps the function's `a`.
pub(crate) async fn apply_redirects(
    mut result: ExecResult,
    redirects: &[Redirect],
    opened: &OpenedRedirects,
    ctx: &ExecContext,
) -> ExecResult {
    let sinks = redirect_sinks(redirects);
    assert_eq!(
        sinks.files.len(),
        opened.files.len(),
        "every file redirect in effect must have been opened"
    );
    let (stdout_sink, stderr_sink) = (sinks.stdout, sinks.stderr);
    let mut data: Vec<Vec<u8>> = vec![Vec::new(); opened.files.len()];

    if stdout_sink == stderr_sink {
        // Both streams land in the same sink (`2>&1`, `1>&2`, `&> file`):
        // join them in recorded write order via `ExecResult::chunks()` (GH #485).
        match stdout_sink {
            Sink::Stdout => {
                if !result.err.is_empty() {
                    assert_stderr_unpublished(&result);
                    let was_bytes = result.is_bytes();
                    let saved_data = result.data.take();
                    let merged = merge_ordered_bytes(&result);
                    result.clear_stdout();
                    result.data = saved_data;
                    result.err.clear();
                    if was_bytes {
                        result.set_out_bytes(merged);
                    } else {
                        result.set_out(String::from_utf8_lossy(&merged).into_owned());
                    }
                }
            }
            Sink::Stderr => {
                if result.is_bytes() {
                    // Binary stdout can't be folded into text stderr without
                    // corruption — fail loud instead.
                    return ExecResult::failure(
                        1,
                        "redirect: cannot merge binary stdout into stderr (1>&2) — \
                         redirect it to a file or pipe through base64/xxd",
                    );
                }
                if result.stderr_published_len == 0 {
                    let merged = merge_ordered_bytes(&result);
                    result.clear_stdout();
                    result.err = String::from_utf8_lossy(&merged).into_owned();
                } else {
                    // Published stderr cannot move; stdout follows it.
                    let text = result.text_out().into_owned();
                    result.clear_stdout();
                    result.err.push_str(&text);
                }
            }
            Sink::File(index) => {
                assert_stderr_unpublished(&result);
                if result.err.is_empty()
                    || (result.stream_order().is_none() && result.output().is_some())
                {
                    // Fast/streaming path when there is no interleaved stderr to
                    // weave in: stream structured OutputData straight into bytes
                    // without materializing a full intermediate String.
                    if let Some(bytes) = result.out_bytes() {
                        data[index].extend_from_slice(bytes);
                    } else if let Some(output) = result.take_output_for_stream() {
                        if let Err(e) = output.write_canonical(&mut data[index], None) {
                            return ExecResult::failure(1, format!("redirect: {e}"));
                        }
                    } else {
                        data[index].extend_from_slice(result.text_out().as_bytes());
                    }
                    if !result.err.is_empty() {
                        data[index].extend_from_slice(result.err.as_bytes());
                    }
                } else {
                    let merged = merge_ordered_bytes(&result);
                    data[index].extend_from_slice(&merged);
                }
                result.clear_stdout();
                result.err.clear();
            }
        }
    } else if stdout_sink != Sink::Stdout {
        if stdout_sink == Sink::Stderr && result.is_bytes() {
            // Binary stdout can't be folded into text stderr without
            // corruption — fail loud instead.
            return ExecResult::failure(
                1,
                "redirect: cannot merge binary stdout into stderr (1>&2) — \
                 redirect it to a file or pipe through base64/xxd",
            );
        }
        // A binary result moves its raw bytes; structured output serializes
        // straight to bytes (`take_output_for_stream`), as a pipe does.
        let stdout: Vec<u8> = if let Some(bytes) = result.out_bytes() {
            bytes.to_vec()
        } else if let Some(output) = result.take_output_for_stream() {
            let mut buf = Vec::new();
            if let Err(e) = output.write_canonical(&mut buf, None) {
                return ExecResult::failure(1, format!("redirect: {e}"));
            }
            buf
        } else {
            result.text_out().into_owned().into_bytes()
        };
        // stdout went elsewhere: drop out/output AND the .data sideband, or a
        // structured result leaks past `x=$(cmd > f)` and `cmd >&2 | consumer`.
        result.clear_stdout();
        let stderr = if stderr_sink == Sink::Stderr {
            String::new()
        } else {
            assert_stderr_unpublished(&result);
            std::mem::take(&mut result.err)
        };
        match stdout_sink {
            // `1>&2` over a text result: the bytes are valid UTF-8.
            Sink::Stderr => {
                let text = String::from_utf8_lossy(&stdout);
                if result.stderr_published_len == 0 {
                    result.err.insert_str(0, &text);
                } else {
                    result.err.push_str(&text);
                }
            }
            Sink::File(index) => data[index].extend_from_slice(&stdout),
            Sink::Stdout => unreachable!("handled by the enclosing branch"),
        }
        match stderr_sink {
            Sink::Stdout => result.push_out(&stderr),
            Sink::File(index) => data[index].extend_from_slice(stderr.as_bytes()),
            Sink::Stderr => {}
        }
    } else if stderr_sink != Sink::Stderr && !result.err.is_empty() {
        assert_stderr_unpublished(&result);
        let stderr = std::mem::take(&mut result.err);
        match stderr_sink {
            Sink::Stdout => unreachable!("handled by stdout_sink == stderr_sink"),
            Sink::File(index) => data[index].extend_from_slice(stderr.as_bytes()),
            Sink::Stderr => {}
        }
    }

    for (file, bytes) in opened.files.iter().zip(&data) {
        if bytes.is_empty() {
            continue;
        }
        let written = if file.append {
            ctx.backend.append(&file.resolved, bytes).await
        } else {
            ctx.backend.write(&file.resolved, bytes, crate::backend::WriteMode::Overwrite).await
        };
        if let Err(e) = written {
            return ExecResult::failure(1, redirect_error(&file.path, &e));
        }
    }
    // No trailing materialize. Every reader of a result goes through
    // `text_out()` / `out_bytes()` / `take_output_for_stream()`, and the first
    // of those already renders `.output` when `.out` is empty — so folding the
    // tree in here bought nothing and cost the structured form. Keeping it
    // means an embedder can render an `ls` listing itself, and the pipe's own
    // `take_output_for_stream()` fast path (which requires `.out` empty) can
    // actually fire.
    result
}

/// Evaluate a redirect target expression to get the file path (or heredoc body).
///
/// Takes the `dispatcher` explicitly rather than reading `ctx.dispatcher`, so
/// command substitution (`$(...)`) in the target runs on the *same* dispatcher
/// the runner already uses — `cat < $(echo f)`, `echo x > $(echo f)`, and
/// `$(...)` inside a heredoc body. `ctx.dispatcher` is only populated when the
/// kernel is Arc-attached (`into_arc`); a bare `Kernel::execute` — every test,
/// and any embedder holding a `Kernel` by value — left it `None`, so a `$()`
/// target silently fell back to the sync evaluator that can't run it (GH #90).
/// The runner always holds a real dispatcher; thread it through so the behavior
/// no longer depends on how the kernel was constructed.
async fn eval_redirect_target(
    expr: &Expr,
    ctx: &mut ExecContext,
    dispatcher: &dyn CommandDispatcher,
) -> Result<String, String> {
    // A numeral whose source text does not round-trip through its own typed
    // `Display` — `> -0` wrote a file named `0`, while `--plan` reported the
    // target as `-0`. `plan_redirect_target` reads `raw` for exactly this, so
    // read it here too or the plan document describes a write that never
    // happens. A literal needs no evaluation, so there is nothing to skip.
    if let Expr::NumericLiteral { raw, .. } = expr {
        return Ok(raw.clone());
    }
    let value = dispatcher
        .eval_expr(expr, ctx)
        .await
        .map_err(|e| format!("{e:#}"))?;
    // Decision D: a bare collection can't be a redirect target either — same
    // process-boundary guard as external argv (see `structured_boundary_error`).
    if let Some(msg) = crate::interpreter::structured_boundary_error("a redirect target", &value) {
        return Err(msg);
    }
    // Text sink: binary goes loud rather than becoming a file literally named
    // `[binary: N bytes]` — the same guard external argv and env export use.
    crate::interpreter::value_to_text_sink_named(&value, "a redirect target").map_err(|e| e.to_string())
}

/// Run a stage whose redirects `open_redirects` already opened, then apply
/// the redirects in effect to its result.
///
/// A failed open skips dispatch; the error goes through the redirects to its
/// left and the leaf publish still runs, as for a dispatch failure — `cmd <
/// missing 2>file &` sends the error to the file, not to the job's stream.
async fn run_opened_stage(
    stage: &PipelineStage,
    opened: Result<OpenedRedirects, RedirectOpenError>,
    ctx: &mut ExecContext,
    dispatcher: &dyn CommandDispatcher,
) -> ControlFlow {
    let redirects = stage.redirects();
    let (flow, in_effect, opened) = match opened {
        Ok(opened) => (Box::pin(dispatch_redirected(stage, ctx, dispatcher)).await, redirects, opened),
        Err(failure) => {
            let (result, in_effect, opened) = failure.into_parts(redirects);
            (ControlFlow::Normal(result), in_effect, opened)
        }
    };
    // An `exit` stays an exit through the redirects, and its code wins over
    // a redirect that fails to write (the error text still reaches `err`),
    // as for a redirected compound statement.
    let exit_code = match &flow {
        ControlFlow::Exit { code, .. } => Some(*code),
        _ => None,
    };
    let mut result = Box::pin(finish_redirects(flow.into_absorbed_result(), in_effect, opened, ctx)).await;
    match exit_code {
        Some(code) => {
            result.code = code;
            ControlFlow::Exit { code, result }
        }
        None => ControlFlow::Normal(result),
    }
}

/// Send a result through the redirects in effect and write each opened
/// target. The last step for anything `open_redirects` opened for: a
/// command stage, and a redirected compound statement.
pub(crate) async fn finish_redirects(
    mut result: ExecResult,
    in_effect: &[Redirect],
    mut opened: OpenedRedirects,
    ctx: &mut ExecContext,
) -> ExecResult {
    // Discard the redirect's remainder and restore the input it displaced.
    if let Some(displaced) = opened.displaced_stdin.take() {
        ctx.restore_stdin_state(*displaced);
    }
    // `2>&1` moves this stage's stderr into its stdout, but only once
    // `apply_redirects` runs below — capture what stdout held before
    // that, so only the newly merged bytes get published (whatever was
    // there already reached the stream via the leaf's own live publish).
    // Stdout that went elsewhere was never published live, so none of
    // what ends up in stdout is prior.
    let prior_out: Option<(Vec<u8>, Vec<u8>)> = (ctx.will_publish_job_stdout()
        && merges_stderr_into_stdout(in_effect))
    .then(|| {
        let out = match result.out_bytes() {
            _ if redirects_stdout(in_effect) => Vec::new(),
            Some(bytes) => bytes.to_vec(),
            None => result.text_out().into_owned().into_bytes(),
        };
        let err = result.err.as_bytes().to_vec();
        (out, err)
    });

    result = apply_redirects(result, in_effect, &opened, ctx).await;

    if let Some((prior_out, merged_err)) = prior_out {
        ctx.publish_job_stdout_suffix(&prior_out, &merged_err, &result)
            .await;
    }
    result
}

/// The stream state [`mask_redirected_streams`] replaced, put back by
/// [`MaskedStreams::restore`].
pub(crate) struct MaskedStreams {
    stream_output: bool,
    stream_stderr: bool,
    held_pipe: Option<super::pipe_stream::PipeWriter>,
}

/// Keep output off the streams `redirects` replace until the redirects
/// apply.
///
/// A redirected stdout or stderr goes to its target, not to a job's stream,
/// and a redirected stdout does not reach the pipe: both are decided before
/// the stage runs, or an external command or a nested dispatch inside a
/// function writes live to the wrong place before the redirect applies.
pub(crate) fn mask_redirected_streams(redirects: &[Redirect], ctx: &mut ExecContext) -> MaskedStreams {
    let mut masked = MaskedStreams {
        stream_output: ctx.background_stream_output,
        stream_stderr: ctx.background_stream_stderr,
        held_pipe: None,
    };
    if redirects_stdout(redirects) {
        ctx.background_stream_output = false;
        masked.held_pipe = ctx.pipe_stdout.take();
    }
    if redirects_stderr(redirects) {
        ctx.background_stream_stderr = false;
    }
    masked
}

impl MaskedStreams {
    /// Put back what [`mask_redirected_streams`] replaced.
    pub(crate) fn restore(self, ctx: &mut ExecContext) {
        ctx.background_stream_output = self.stream_output;
        ctx.background_stream_stderr = self.stream_stderr;
        if self.held_pipe.is_some() {
            ctx.pipe_stdout = self.held_pipe;
        }
    }
}

/// Dispatch a stage with its output kept off the streams its redirects
/// replace.
async fn dispatch_redirected(
    stage: &PipelineStage,
    ctx: &mut ExecContext,
    dispatcher: &dyn CommandDispatcher,
) -> ControlFlow {
    let masked = mask_redirected_streams(stage.redirects(), ctx);
    let result = match dispatch_stage(stage, ctx, dispatcher).await {
        Ok(flow) => flow,
        Err(e) => ControlFlow::Normal(fault_result(e)),
    };
    masked.restore(ctx);
    result
}

/// Run one stage through the dispatcher.
async fn dispatch_stage(
    stage: &PipelineStage,
    ctx: &mut ExecContext,
    dispatcher: &dyn CommandDispatcher,
) -> anyhow::Result<ControlFlow> {
    match stage {
        PipelineStage::Command(cmd) => dispatcher.dispatch_flow(cmd, ctx).await,
        // A compound stage is a subshell: its `exit` ended inside `dispatch_stmt`.
        PipelineStage::Compound(stmt) => Ok(ControlFlow::Normal(dispatcher.dispatch_stmt(stmt, ctx).await?)),
    }
}

/// Runs pipelines by spawning tasks and connecting them via channels.
#[derive(Clone)]
pub struct PipelineRunner {
    tools: Arc<ToolRegistry>,
}

impl PipelineRunner {
    /// Create a new pipeline runner with the given tool registry.
    pub fn new(tools: Arc<ToolRegistry>) -> Self {
        Self { tools }
    }

    /// Execute a pipeline of commands.
    ///
    /// Each command's stdout becomes the next command's stdin.
    /// If the pipeline contains scatter/gather, delegates to ScatterGatherRunner.
    /// Returns the result of the last command in the pipeline.
    ///
    /// The `dispatcher` handles the full command resolution chain (user tools,
    /// builtins, scripts, external commands, backend tools). The runner handles
    /// I/O routing: stdin redirects, piping between commands, and output redirects.
    pub async fn run(
        &self,
        stages: &[PipelineStage],
        ctx: &mut ExecContext,
        dispatcher: &dyn CommandDispatcher,
    ) -> ExecResult {
        // This entry point has no script to end: an `exit` stops here.
        self.run_flow(stages, ctx, dispatcher).await.into_absorbed_result()
    }

    /// Like [`Self::run`], but a lone command's `exit` (a function or
    /// `source` that ran it) comes back as `ControlFlow::Exit`. Every other
    /// shape absorbs it: a multi-stage pipeline's stages and a scatter's
    /// workers are subshells.
    pub async fn run_flow(
        &self,
        stages: &[PipelineStage],
        ctx: &mut ExecContext,
        dispatcher: &dyn CommandDispatcher,
    ) -> ControlFlow {
        if stages.is_empty() {
            return ControlFlow::Normal(ExecResult::success(""));
        }

        // Check for scatter/gather pipeline. Scatter splits work across
        // workers that each run a slice of the pipeline as plain commands, so
        // a compound stage anywhere in that pipeline has no place to run.
        // Refuse it by name rather than dropping the parallelism silently.
        if let Some((scatter_idx, gather_idx)) = find_scatter_gather(stages) {
            let commands: Vec<Command> = match stages
                .iter()
                .map(|s| s.as_command().cloned())
                .collect::<Option<Vec<_>>>()
            {
                Some(commands) => commands,
                None => {
                    return ControlFlow::Normal(ExecResult::failure(
                        2,
                        "scatter/gather cannot share a pipeline with an if/for/while/case \
                         stage. Run the compound on its own and pipe its output in.",
                    ))
                }
            };
            return ControlFlow::Normal(
                Box::pin(self.run_scatter_gather(&commands, scatter_idx, gather_idx, ctx, dispatcher))
                    .await,
            );
        }

        Box::pin(self.run_stage_sequence(stages, ctx, dispatcher)).await
    }

    /// Execute commands sequentially without scatter/gather detection.
    ///
    /// Used by `ScatterGatherRunner` for pre_scatter, post_gather, and parallel
    /// workers. Breaks the async recursion chain (`run` → scatter → `run`).
    pub async fn run_sequential(
        &self,
        commands: &[Command],
        ctx: &mut ExecContext,
        dispatcher: &dyn CommandDispatcher,
    ) -> ExecResult {
        let stages: Vec<PipelineStage> = commands
            .iter()
            .cloned()
            .map(PipelineStage::Command)
            .collect();
        // Scatter workers and their pre/post stages are subshells: an `exit` stops here.
        self.run_stage_sequence(&stages, ctx, dispatcher).await.into_absorbed_result()
    }

    /// Execute pipeline stages sequentially without scatter/gather detection.
    async fn run_stage_sequence(
        &self,
        stages: &[PipelineStage],
        ctx: &mut ExecContext,
        dispatcher: &dyn CommandDispatcher,
    ) -> ControlFlow {
        if stages.is_empty() {
            return ControlFlow::Normal(ExecResult::success(""));
        }

        if stages.len() == 1 {
            // Single stage, no piping needed
            let mut flow = Box::pin(self.run_single(&stages[0], ctx, dispatcher)).await;
            let result = flow.result_mut();
            // A lone command is a pipeline of one, and bash reports it:
            // `false; echo ${PIPESTATUS[0]}` is `1`. Writing it only for the
            // multi-stage case would leave the previous pipeline's codes
            // visible here — stale answers to a question the author just asked.
            ctx.scope.set_pipestatus(&[result.code]);
            return flow;
        }

        // Multi-stage pipeline: every stage is a subshell, so an `exit` ends only its stage.
        ControlFlow::Normal(Box::pin(self.run_pipeline(stages, ctx, dispatcher)).await)
    }

    /// Run a scatter/gather pipeline.
    async fn run_scatter_gather(
        &self,
        commands: &[Command],
        scatter_idx: usize,
        gather_idx: usize,
        ctx: &mut ExecContext,
        dispatcher: &dyn CommandDispatcher,
    ) -> ExecResult {
        // Split pipeline into parts
        let pre_scatter = &commands[..scatter_idx];
        let scatter_cmd = &commands[scatter_idx];
        let parallel = &commands[scatter_idx + 1..gather_idx];
        let gather_cmd = &commands[gather_idx];
        let post_gather = &commands[gather_idx + 1..];

        // scatter/gather's own option-parsing below returns `ExecResult`s
        // directly, bypassing `Tool::execute()` and thus the normal
        // per-command `finalize_output` seam (kernel.rs::execute_command)
        // that every other builtin's `--json` goes through. Detect `--json`
        // up front from the raw AST (not a built `ToolArgs`): the very first
        // fallible step below (`build_tool_args`) can itself fail, in which
        // case there is no `ToolArgs` yet to read a flag off of via the usual
        // `GlobalFlags::apply_from_args` route. Every early return in this
        // function funnels through `finalize_scatter_gather_error` below so
        // this is the ONE place the format gets applied (GH #222).
        let format = (has_json_flag(&scatter_cmd.args) || has_json_flag(&gather_cmd.args))
            .then_some(OutputFormat::Json);

        // The runner reads scatter's items from the stage before it and never
        // opens scatter's own redirects, so refuse them rather than drop them.
        if !scatter_cmd.redirects.is_empty() {
            let input = scatter_cmd.redirects.iter().find_map(|redirect| match (&redirect.kind, &redirect.target) {
                (RedirectKind::Stdin, Expr::Literal(Value::String(path))) => Some(path.as_str()),
                _ => None,
            });
            let fix = match input {
                Some(path) => format!("pipe its input in: cat {path} | scatter | ..."),
                None => "remove the redirect from scatter".to_string(),
            };
            return finalize_scatter_gather_error(
                ExecResult::failure(2, format!("scatter: takes no redirects in a scatter ... gather pipeline; {fix}")),
                format,
            );
        }

        // Parse options from scatter and gather commands
        // These are builtins with simple key=value syntax, no schema-driven parsing needed.
        // build_tool_args is fallible: a bad/subscripted collection access in a
        // scatter/gather flag value (`scatter --as ${u[nope]}`) must fail loud here,
        // not silently coalesce to a dropped flag (the now-closed reduced-sync-path
        // swallow; its arithmetic half was GH #183). Mirrors run_single's
        // dispatch-error handling.
        let scatter_schema = self.tools.get("scatter").map(|t| t.schema());
        let gather_schema = self.tools.get("gather").map(|t| t.schema());
        let scatter_args = match build_tool_args(&scatter_cmd.args, ctx, scatter_schema.as_ref()).await {
            Ok(args) => args,
            Err(e) => {
                return finalize_scatter_gather_error(ExecResult::failure(1, format!("scatter: {e}")), format);
            }
        };
        let gather_args = match build_tool_args(&gather_cmd.args, ctx, gather_schema.as_ref()).await {
            Ok(args) => args,
            Err(e) => {
                return finalize_scatter_gather_error(ExecResult::failure(1, format!("gather: {e}")), format);
            }
        };
        let scatter_opts = match parse_scatter_options(&scatter_args) {
            Ok(opts) => opts,
            Err(e) => {
                return finalize_scatter_gather_error(ExecResult::failure(2, format!("scatter: {e}")), format);
            }
        };
        let gather_opts = match parse_gather_options(&gather_args) {
            Ok(opts) => opts,
            Err(e) => {
                return finalize_scatter_gather_error(ExecResult::failure(2, format!("gather: {e}")), format);
            }
        };

        // We need an `Arc<dyn CommandDispatcher>` to hand to `ScatterGatherRunner`.
        // `fork_attached` produces a subkernel whose cancellation token is a
        // child of the parent's, so a parent timeout/cancel cascades into
        // the scatter pipeline (and into worker children via further forks).
        let sequential_dispatcher: Arc<dyn CommandDispatcher> = dispatcher.fork_attached().await;

        let runner = ScatterGatherRunner::new(self.tools.clone(), sequential_dispatcher);
        runner
            .run(
                pre_scatter,
                scatter_opts,
                parallel,
                gather_opts,
                &gather_cmd.redirects,
                post_gather,
                ctx,
            )
            .await
    }

    /// Run a single command.
    ///
    /// The dispatcher handles arg parsing, schema lookup, output format, and execution.
    /// The runner handles stdin setup (redirects + pipeline) and output redirects.
    ///
    /// Stdin arrives on `ctx` — from a redirect set up here, or from the
    /// session. A pipeline's stages go through `run_pipeline` instead, which
    /// wires each stage's `pipe_stdin` directly.
    async fn run_single(
        &self,
        stage: &PipelineStage,
        ctx: &mut ExecContext,
        dispatcher: &dyn CommandDispatcher,
    ) -> ControlFlow {
        // Set pipeline position for stdio inheritance decisions
        ctx.pipeline_position = PipelinePosition::Only;

        let opened = Box::pin(open_redirects(stage.redirects(), ctx, dispatcher)).await;
        Box::pin(run_opened_stage(stage, opened, ctx, dispatcher)).await
    }

    /// Run a multi-command pipeline concurrently.
    ///
    /// Each stage runs in its own tokio task, connected by bounded pipe streams
    /// (64KB ring buffers with backpressure). This provides:
    /// - Bounded memory usage (no buffering entire outputs)
    /// - Backpressure (fast producers wait for slow consumers)
    /// - Early termination (e.g., `seq 1 1000000 | head -n 5`)
    ///
    /// Structured data (`stdin_data`) is passed via oneshot channels alongside pipes.
    /// A compound stage (`for … done | wc -l`) is the one exception to the
    /// streaming description above: it buffers. `dispatch_stmt` keeps the
    /// stage's pipe writer here rather than handing it to the statement, so
    /// the loop runs to completion and its whole output is written to the pipe
    /// at once — `for … done | head -1` therefore runs every iteration where
    /// bash would stop early. The writer now travels on the threaded context
    /// (GH #369), so this is a remaining behavior gap rather than a missing
    /// mechanism.
    async fn run_pipeline(
        &self,
        stages: &[PipelineStage],
        ctx: &mut ExecContext,
        dispatcher: &dyn CommandDispatcher,
    ) -> ExecResult {
        let stage_count = stages.len();
        let last_idx = stage_count - 1;

        // Create N-1 pipe pairs connecting adjacent stages
        let mut pipe_writers: Vec<Option<super::pipe_stream::PipeWriter>> = Vec::new();
        let mut pipe_readers: Vec<Option<super::pipe_stream::PipeReader>> = Vec::new();

        for _ in 0..last_idx {
            let (writer, reader) = pipe_stream_default();
            pipe_writers.push(Some(writer));
            pipe_readers.push(Some(reader));
        }

        // Create N-1 oneshot channels for structured data sideband
        let mut data_senders: Vec<Option<tokio::sync::oneshot::Sender<Option<Value>>>> = Vec::new();
        let mut data_receivers: Vec<Option<tokio::sync::oneshot::Receiver<Option<Value>>>> = Vec::new();

        for _ in 0..last_idx {
            let (tx, rx) = tokio::sync::oneshot::channel();
            data_senders.push(Some(tx));
            data_receivers.push(Some(rx));
        }

        // Detached handles, deliberately — a `JoinSet` would be wrong here.
        //
        // GH #190 asked for `JoinSet` so a dropped set aborts what it owns.
        // The drop path is reachable: the REPL races `execute` against SIGINT
        // and drops the loser, and any embedder wrapping `execute` in a
        // `timeout` does the same. On that path aborting is the WORSE
        // cleanup. A detached stage stays alive long enough for the cancel
        // that follows to reach `wait_or_kill`, which SIGTERMs the child's
        // process GROUP, waits the grace, then SIGKILLs the group. An abort
        // drops the `Child` instead and falls back to `kill_on_drop`, a bare
        // SIGKILL of the direct child pid — so a stage's grandchildren
        // survive a Ctrl-C that used to kill them.
        //
        // The leak the issue worried about is bounded: every stage is joined
        // below, and the `fork_attached` cancellation cascade owns the
        // teardown on the one path that skips the join.
        let mut handles: Vec<tokio::task::JoinHandle<(ExecResult, ExecContext)>> = Vec::with_capacity(stage_count);
        let mut last_dispatcher: Option<Arc<dyn CommandDispatcher>> = None;
        // Rescue slot for stage 0's moved stdin: if stage 0 panics mid-flight,
        // its drop guard deposits whatever unread stdin remains here so the
        // caller's session stdin is never silently lost.
        let stage0_stdin_rescue: Arc<std::sync::Mutex<Option<crate::tools::StdinState>>> =
            Arc::new(std::sync::Mutex::new(None));
        for (i, stage) in stages.iter().enumerate() {
            let mut stage_ctx = ctx.child_for_pipeline();
            let stage = stage.clone();

            // Fork attached: each concurrent pipeline stage needs independent
            // mutable state, but cancellation should still cascade from the
            // parent (so a request timeout kills externals running in any
            // stage, not just the foreground one).
            let task_dispatcher: Arc<dyn CommandDispatcher> = dispatcher.fork_attached().await;
            if i == last_idx {
                last_dispatcher = Some(task_dispatcher.clone());
            }

            // Redirect targets expand against the stage's original input.
            // open_redirects sets it aside only after the target is evaluated.
            // Only arm the panic rescue slot when stage 0 has no input redirect;
            // otherwise a panic inside the redirected stage would deposit the
            // redirect file's bytes into the caller's session stdin.
            let has_input_redirect = stage.redirects().iter().any(|r| is_input(&r.kind));
            let stdin_rescue = if i == 0 {
                stage_ctx.restore_stdin_state(ctx.take_stdin_state());
                (!has_input_redirect).then(|| stage0_stdin_rescue.clone())
            } else {
                stage_ctx.pipe_stdin = pipe_readers[i - 1].take();
                stage_ctx.stdin_data_rx = data_receivers[i - 1].take();
                None
            };

            // Wire pipe_stdout: last stage writes to ExecResult, others write to pipe
            if i < last_idx {
                stage_ctx.pipe_stdout = pipe_writers[i].take();
            }

            // Set pipeline position
            stage_ctx.pipeline_position = match i {
                0 => PipelinePosition::First,
                n if n == last_idx => PipelinePosition::Last,
                _ => PipelinePosition::Middle,
            };

            let data_sender = if i < last_idx { data_senders[i].take() } else { None };
            let reads_from_pipe = i > 0;

            // Propagate the embedder's trace context across the spawn boundary
            // so each concurrent stage's spans stay in the same trace.
            let handle: tokio::task::JoinHandle<(ExecResult, ExecContext)> =
                tokio::spawn(crate::telemetry::bind_current_context(async move {
                struct Stage0StdinGuard {
                    ctx: Option<ExecContext>,
                    rescue: Option<Arc<std::sync::Mutex<Option<crate::tools::StdinState>>>>,
                }
                impl Drop for Stage0StdinGuard {
                    fn drop(&mut self) {
                        if let (Some(mut ctx), Some(rescue)) = (self.ctx.take(), self.rescue.take())
                            && let Ok(mut slot) = rescue.lock()
                        {
                            *slot = Some(ctx.take_stdin_state());
                        }
                    }
                }
                let mut guard = Stage0StdinGuard {
                    ctx: Some(stage_ctx),
                    rescue: stdin_rescue,
                };
                #[allow(clippy::expect_used)]
                let stage_ctx = guard.ctx.as_mut().expect("stage_ctx present until return");
                // A consumer resolves the sideband after draining its pipe;
                // awaiting it before dispatch could block a streaming producer.
                // Open the stage's redirects inside its own task, after its
                // stdin is wired, as each stage of a bash pipeline expands its
                // redirect targets in its own subshell: a target's `$(cat)`
                // reads this stage's stdin. A failure fails only this stage,
                // through the normal join/collection path.
                let opened = open_redirects(stage.redirects(), stage_ctx, &*task_dispatcher).await;

                // The stage's own (forked) dispatcher runs it: the borrowed
                // `dispatcher` can't cross the spawn boundary, and
                // `stage_ctx.dispatcher` is `None` on a bare kernel (GH #90).
                // A stage is a subshell: its `exit` ends the stage, not the script.
                let mut result = run_opened_stage(&stage, opened, stage_ctx, &*task_dispatcher)
                    .await
                    .into_absorbed_result();

                // Close the read end now that the stage (redirects included)
                // is done reading, so the stage writing into it gets a broken
                // pipe, the way `head -1` gives one. Held until the join
                // instead, a stage that stops before reading everything (a
                // usage error, say) leaves its writer blocked on a full pipe,
                // and the join waits on that writer first. Stage 0 keeps its
                // reader: that is the session's stdin, returned at the join.
                if reads_from_pipe {
                    stage_ctx.pipe_stdin = None;
                }

                // Every stage publishes its own stderr live, regardless of
                // pipeline position — bash never pipes stderr between
                // stages, unlike stdout.
                stage_ctx.publish_job_stderr(&mut result).await;

                // Flush buffered stderr to the kernel's stderr stream.
                // This delivers error output from intermediate pipeline stages
                // in real-time (via the kernel drain) instead of silently discarding it.
                // Redirects like 2>&1 have already cleared result.err, so merged
                // stderr goes through the pipe as expected.
                if !result.err.is_empty() {
                    if let Some(ref stderr) = stage_ctx.stderr {
                        // Numbered first, so the stage's stdout and the
                        // stderr it hands the channel keep their order.
                        result.stamp_stream_order(&stage_ctx.output_sequence);
                        stderr.write_result_stderr(&result);
                        result.err.clear();
                        result.stderr_published_len = 0;
                        let mut order = kaish_types::StreamOrder::recorded(&result, &stage_ctx.output_sequence);
                        order.remove_stream(kaish_types::StreamKind::Stderr);
                        result.set_stream_order(order);
                    } else {
                        // Only a hand-built context lacks the stream.
                        tracing::warn!("pipeline stage stderr dropped: no stderr stream");
                    }
                }

                // Send structured data to the next stage via the oneshot BEFORE
                // the pipe write. The consumer's `resolve_stdin` drains the pipe
                // FIRST and only THEN awaits this oneshot, so by the time it
                // reads the sideband the value is already here — sending before
                // the (possibly backpressured) pipe write keeps that ordering.
                if let Some(tx) = data_sender {
                    let _ = tx.send(result.data.clone());
                }

                // Write output to pipe for next stage (if not last).
                // Consumer is now unblocked and can drain concurrently.
                if let Some(mut pipe_out) = stage_ctx.pipe_stdout.take() {
                    // A binary result flows through the pipe as raw bytes;
                    // structured output serializes straight to a byte buffer
                    // (`write_canonical`) rather than building the full
                    // canonical `String` first — same lazy path the `>`/`>>`
                    // file redirects use via `take_output_for_stream`. Either
                    // way the next stage gets exactly what was produced — no
                    // lossy round-trip.
                    let bytes: Vec<u8> = if let Some(b) = result.out_bytes() {
                        b.to_vec()
                    } else if let Some(output) = result.take_output_for_stream() {
                        let mut buf = Vec::new();
                        // `Vec<u8>`'s `Write` impl is infallible; a serialize
                        // error here would only come from a future non-memory
                        // writer, so fall back to the same lossy text form the
                        // non-streaming branch already uses rather than
                        // dropping the stage's output outright.
                        if output.write_canonical(&mut buf, None).is_err() {
                            buf = output.to_canonical_string().into_bytes();
                        }
                        buf
                    } else {
                        result.text_out().into_owned().into_bytes()
                    };
                    if !bytes.is_empty() {
                        // Write result to pipe; ignore broken pipe (reader dropped early)
                        let _ = pipe_out.write_all(&bytes).await;
                        let _ = pipe_out.shutdown().await;
                    }
                    // Drop pipe_out signals EOF to next stage's reader
                }

                #[allow(clippy::expect_used)]
                let stage_ctx = guard.ctx.take().expect("stage_ctx present on return");
                (result, stage_ctx)
            }));

            handles.push(handle);
        }

        // Await all stages and return last stage's result.
        // Sync the last stage's scope back to the parent context so that
        // variable assignments in the last pipeline stage are visible
        // (e.g., `echo "Alice" | read NAME`).
        let mut last_result = ExecResult::success("");
        let mut panics: Vec<String> = Vec::new();
        // Every stage's code, by stage index. A stage that panicked never
        // produced one; it reads as 1, the same status the panic gives the
        // pipeline below, so the list never has a hole and never claims a
        // stage succeeded because its task died.
        let mut codes: Vec<i64> = vec![1; handles.len()];

        for (i, handle) in handles.into_iter().enumerate() {
            match handle.await {
                Ok((result, mut stage_ctx)) => {
                    codes[i] = result.code;
                    // Redirect cleanup already restored the stage's original
                    // input. Return every unread source to its caller.
                    if i == 0 {
                        ctx.restore_stdin_state(stage_ctx.take_stdin_state());
                    }
                    if i == last_idx {
                        last_result = result;
                        // The last stage returns every session change, the
                        // same as a statement run on its own.
                        ctx.scope = stage_ctx.scope;
                        ctx.cwd = stage_ctx.cwd;
                        ctx.prev_cwd = stage_ctx.prev_cwd;
                        ctx.aliases = stage_ctx.aliases;
                        ctx.ignore_config = stage_ctx.ignore_config;
                        ctx.output_limit = stage_ctx.output_limit;
                        if let Some(ref last_disp) = last_dispatcher
                            && let Some(tools) = last_disp.snapshot_user_tools().await
                        {
                            dispatcher.restore_user_tools(tools).await;
                        }
                    }
                }
                Err(e) => {
                    if i == 0
                        && let Ok(mut slot) = stage0_stdin_rescue.lock()
                        && let Some(stdin_state) = slot.take()
                    {
                        ctx.restore_stdin_state(stdin_state);
                    }
                    panics.push(format!("stage {}: {}", i, e));
                }
            }
        }


        // AFTER the loop: `ctx.scope` is REPLACED by the last stage's scope at
        // `i == last_idx` above, so anything written before that is thrown away.
        ctx.scope.set_pipestatus(&codes);

        // ANY stage panicking overrides `last_result`, regardless of which
        // stage.
        if !panics.is_empty() {
            last_result = ExecResult::failure(
                1,
                format!("pipeline stage(s) panicked: {}", panics.join("; ")),
            );
        }

        last_result
    }
}

/// Extract parameter types from a tool schema.
///
/// Returns a map from param name → param type (e.g., "verbose" → "bool", "output" → "string").
/// Build a map from flag name → (canonical param name, param type).
///
/// Includes both primary names and aliases (with dashes stripped).
/// For short flags like `-n` aliased to `lines`, maps `"n"` → `("lines", "int", 1)`.
/// The third tuple slot is `consumes`: how many positionals the flag pulls
/// per occurrence (1 for standard `--flag value`, 2 for jq's `--arg NAME VAL`).
///
/// Positional params (`positional: true`) are excluded — they're not flags,
/// and including them would mis-route `cat --paths foo.txt` from positional
/// to named, regressing builtins that read from `args.positional`.
/// Walk leading positionals to select the active subcommand leaf of a schema.
///
/// A flat tool (`schema.subcommands` empty) returns the root immediately —
/// today's single-leaf behavior. For a subcommand-aware tool each leading
/// positional, in order, must name a child (by `name` or a command-level
/// alias) to descend; the first positional that names no child is the leaf's
/// own argument, and selection stops there. Multi-level trees fall out by
/// construction (`block edit insert` → two descents).
///
/// Routing is **literal-only**: a subcommand selector must be a bareword or
/// quoted string (both parse to `Expr::Literal(Value::String)`). A *computed*
/// positional (`$(…)`, `$VAR`, a glob) sitting where a subcommand is required
/// is an **error**, not a silent guess — kaish can't see its value at parse
/// time, so picking a leaf from it would misroute the flags that bind against
/// the leaf's params. The fix is to spell the subcommand out, or use the
/// `--flag=value` form (which binds without any schema lookup).
///
/// Returned leaf borrows from `schema`, so its `params`/`subcommands` outlive
/// any `schema_param_lookup` taken from it.
///
/// **Global value flags.** A space-form value flag declared on the *root*
/// (e.g. kj's global `--confirm <token>`) can legitimately precede the
/// subcommand path. Its value is a positional in the AST, so routing must not
/// mistake it for a subcommand selector — `select_leaf` skips the value of any
/// root-declared non-bool flag it sees. Leaf-specific value flags can't precede
/// their own subcommand by construction, so only the root's flags need this.
pub fn select_leaf<'a>(schema: &'a ToolSchema, args: &[Arg]) -> anyhow::Result<&'a ToolSchema> {
    // Names + aliases of root-declared value (non-bool, non-positional) flags,
    // whose space-form value is a positional we must skip while routing.
    let root_lookup = schema_param_lookup(schema);
    let is_root_value_flag = |name: &str| -> bool {
        root_lookup.get(name).is_some_and(|(_, typ, ..)| !is_bool_type(typ))
    };

    let mut node = schema;
    let mut skip_next_positional = false;
    for arg in args {
        match arg {
            // Tokens past `--` are raw data, never subcommand selectors.
            Arg::DoubleDash => break,
            // A root value flag in space form consumes the next positional as
            // its value — don't route on that positional.
            Arg::LongFlag(name) if is_root_value_flag(name) => skip_next_positional = true,
            Arg::ShortFlag(name) if is_root_value_flag(name) => skip_next_positional = true,
            Arg::Positional(expr) => {
                if skip_next_positional {
                    skip_next_positional = false;
                    continue; // this positional is the preceding flag's value
                }
                if node.subcommands.is_empty() {
                    break; // leaf reached — remaining positionals are its args
                }
                match classify_subcommand_positional(expr) {
                    SubcommandWord::Word(word) => {
                        match node.subcommands.iter().find(|c| c.matches_command(word)) {
                            Some(child) => node = child, // descend
                            None => break,               // not a subcommand → leaf's own arg
                        }
                    }
                    // A non-string literal (number/bool) can't be a subcommand
                    // name but its value *is* known; treat it as the leaf's own
                    // positional and stop — no misroute risk.
                    SubcommandWord::OtherLiteral => break,
                    SubcommandWord::Computed(kind) => anyhow::bail!(
                        "{}: a subcommand name is required here, but got {kind}. \
                         Subcommands must be literal words — spell it out \
                         (e.g. `{} <subcommand> …`) or use the `--flag=value` form.",
                        node.name,
                        schema.name
                    ),
                }
            }
            // Flags are skipped during routing; they bind against the leaf.
            _ => {}
        }
    }
    Ok(node)
}

/// How a positional reads when a subcommand selector is expected.
enum SubcommandWord<'a> {
    /// A literal word that may name a child.
    Word(&'a str),
    /// A literal but non-string value — a known value, never a subcommand.
    OtherLiteral,
    /// A value computed at runtime; `kind` describes it for the error.
    Computed(&'static str),
}

fn classify_subcommand_positional(expr: &Expr) -> SubcommandWord<'_> {
    match expr {
        Expr::Literal(Value::String(s)) => SubcommandWord::Word(s),
        Expr::Literal(_) => SubcommandWord::OtherLiteral,
        // A subcommand name, not a path — the raw `~`/`~user` text, same as
        // the plain-`Literal` case above (this classifier never expands).
        Expr::TildePath(s) => SubcommandWord::Word(s),
        Expr::CommandSubst(_) | Expr::Command(_) => SubcommandWord::Computed("a command substitution `$(…)`"),
        Expr::VarRef(_)
        | Expr::VarWithDefault { .. }
        | Expr::VarLength(_)
        | Expr::Positional(_)
        | Expr::AllArgs
        | Expr::ArgCount
        | Expr::CurrentPid
        | Expr::LastExitCode => SubcommandWord::Computed("a variable reference"),
        Expr::Interpolated(_) | Expr::HereDocBody { .. } => SubcommandWord::Computed("an interpolated string"),
        Expr::GlobPattern(_) => SubcommandWord::Computed("a glob pattern"),
        Expr::Arithmetic(_) => SubcommandWord::Computed("an arithmetic expansion"),
        _ => SubcommandWord::Computed("a value computed at runtime"),
    }
}

pub fn schema_param_lookup(schema: &ToolSchema) -> HashMap<String, (&str, &str, usize, bool)> {
    let mut map = HashMap::new();
    for p in schema.params.iter().filter(|p| !p.positional) {
        map.insert(p.name.clone(), (p.name.as_str(), p.param_type.as_str(), p.consumes, p.repeatable));
        for alias in &p.aliases {
            let stripped = alias.trim_start_matches('-');
            map.insert(stripped.to_string(), (p.name.as_str(), p.param_type.as_str(), p.consumes, p.repeatable));
        }
    }
    map
}

/// Index of the first operand in `args`, for a tool whose schema sets
/// [`ToolSchema::options_end_at_operand`]; `None` when every word is an option
/// or an option's value.
///
/// The operand is the first positional or `key=value` word that is not the
/// value of a value-taking option. The tool's own options sit before it and
/// the wrapped command starts at it. The runtime and validation binders both
/// call this, so they cannot disagree about where the command begins.
pub fn operand_boundary(args: &[Arg], schema: &ToolSchema) -> Option<usize> {
    wrapper_option_layout(args, schema).0
}

/// Return the first operand and the words consumed by preceding options.
/// Every word shape can be an option value; an unconsumed `--` ends options.
pub(crate) fn wrapper_option_layout(args: &[Arg], schema: &ToolSchema) -> (Option<usize>, Vec<usize>) {
    let lookup = schema_param_lookup(schema);
    let mut owed = 0usize;
    let mut values = Vec::new();
    for (index, arg) in args.iter().enumerate() {
        if owed > 0 {
            values.push(index);
            owed -= 1;
            continue;
        }
        match arg {
            // `-k=v` is one operand word, never an option of the wrapper.
            Arg::Positional(_) | Arg::ShortNamed { .. } | Arg::WordAssign { .. } => {
                return (Some(index), values);
            }
            Arg::DoubleDash => return ((index + 1 < args.len()).then_some(index + 1), values),
            Arg::Named { .. } => {}
            Arg::ShortFlag(name) => owed = short_flag_values_owed(name, &lookup),
            Arg::LongFlag(name) => {
                owed = match lookup.get(name.as_str()) {
                    Some(&(_, kind, consumes, _)) if !is_bool_type(kind) => consumes.max(1),
                    _ => 0,
                };
            }
        }
    }
    (None, values)
}

/// How many following words a short-flag token takes as values, by the rules
/// the binders use: a whole-name match, else the first value-taking letter,
/// which takes the rest of the token (glued) or, as the last letter, the next
/// word.
fn short_flag_values_owed(name: &str, lookup: &HashMap<String, (&str, &str, usize, bool)>) -> usize {
    if let Some(&(_, kind, consumes, _)) = lookup.get(name) {
        return if is_bool_type(kind) { 0 } else { consumes.max(1) };
    }
    let letters: Vec<char> = name.chars().collect();
    for (position, letter) in letters.iter().enumerate() {
        if let Some(&(_, kind, consumes, _)) = lookup.get(letter.to_string().as_str()) {
            if !is_bool_type(kind) {
                return if position + 1 == letters.len() { consumes.max(1) } else { 0 };
            }
        }
    }
    0
}

/// Check if a type is considered boolean.
pub fn is_bool_type(param_type: &str) -> bool {
    matches!(param_type.to_lowercase().as_str(), "bool" | "boolean")
}

/// Reduced [`crate::kernel::ArgValueSource`] for `build_tool_args` below:
/// evaluates via this module's own synchronous `eval_simple_expr` (no
/// recursion into the async pipeline, so no command substitution) and never
/// expands globs or tilde — `build_tool_args`'s historical "reduced sync"
/// contract (see its doc comment), preserved exactly. Only the STRUCTURAL
/// flag/positional binding now comes from the one shared
/// `crate::kernel::bind_tool_args` core (GH #188).
struct SyncEvalSource<'a> {
    ctx: &'a ExecContext,
}

#[async_trait::async_trait]
impl crate::kernel::ArgValueSource for SyncEvalSource<'_> {
    async fn eval(&self, expr: &Expr) -> anyhow::Result<Option<Value>> {
        eval_simple_expr(expr, self.ctx).map_err(|e| anyhow::anyhow!(e))
    }

    async fn expand_glob(&self, _pattern: &str) -> anyhow::Result<Option<Vec<String>>> {
        // This reduced context has never expanded globs (bare patterns bind
        // as literal text via `eval_simple_expr`'s `GlobPattern` arm) —
        // scatter/gather's own flag values (`--as`, `--limit`, `--timeout`)
        // are never file globs, so there's nothing to fix here (GH #188
        // scoped this out; see the PR description).
        Ok(None)
    }

}

/// Build ToolArgs from AST Args, evaluating expressions — the reduced sync
/// wrapper around the shared `crate::kernel::bind_tool_args` core. Used by
/// scatter/gather's own option parsing (`run_scatter_gather`, below —
/// before any worker forks, so it can't recurse back into
/// `PipelineRunner::run` for command substitution) and the `#[cfg(test)]`
/// `BackendDispatcher` (`dispatch.rs`).
///
/// GH #188: this used to be a hand-rolled twin of `Kernel::build_args_async`'s
/// flag/positional-binding logic that could — and did — drift from it (no
/// undeclared-space-flag guard, no glued-short-flag handling, no
/// `consumes`/`repeatable` accumulation). Now it's a thin wrapper: the
/// binding logic itself is shared via `SyncEvalSource`, and only
/// expression evaluation differs (this context can't run `$(...)`).
pub async fn build_tool_args(
    args: &[Arg],
    ctx: &ExecContext,
    schema: Option<&ToolSchema>,
) -> Result<ToolArgs, String> {
    crate::kernel::bind_tool_args(args, schema, &SyncEvalSource { ctx })
        .await
        .map_err(|e| e.to_string())
}

/// Message for a `$(...)` used directly as a scatter/gather flag value
/// (`--limit $(...)`) — also reused when a `$((...))` flag value reaches
/// one (`--limit $(( $(...) ))`), so the two spellings behave alike.
fn command_subst_flag_value_message() -> String {
    "command substitution `$(...)` is not supported in a scatter/gather flag value here; \
     assign it to a variable first (e.g. `n=$(...); scatter --limit $n`)"
        .to_string()
}

/// Message for a `$(...)` inside an interpolated flag value
/// (`--as "W$(...)"`) — also reused when a quoted `$((...))` reaches one.
fn command_subst_interpolated_value_message() -> String {
    "command substitution `$(...)` is not supported inside a scatter/gather \
     flag's interpolated value here; assign it to a variable first"
        .to_string()
}

/// Simple expression evaluation for args (without full scope access).
///
/// `Ok(None)` means an unset bare variable, which drops the argument. Every
/// other expression this context cannot evaluate, like command substitution,
/// is an `Err`; the match names every variant so a new one cannot be dropped. `Err` means a genuine failure — a [`PathError`]
/// (undefined-subscripted-root, a missing key, a shape mismatch), a bad
/// `$((...))` arithmetic expansion, or an unsupported `$(...)`/`$(cmd)` — and
/// MUST propagate loud, the same as the async `build_args_async`/
/// `eval_expr_async` (`kernel.rs`) and the sync interpreter (`eval.rs`) treat
/// it. Before this, every arm here discarded the error via
/// `.ok()`/`if let Ok(..)`, so a bad subscript OR a bad arithmetic expansion
/// in a scatter/gather flag value silently dropped the argument instead of
/// failing (now closed; the arithmetic swallow was GH #183).
pub(crate) fn eval_simple_expr(expr: &Expr, ctx: &ExecContext) -> Result<Option<Value>, String> {
    match expr {
        Expr::Literal(value) => Ok(Some(eval_literal(value, ctx))),
        // This reduced context has never expanded tilde (see
        // `SyncEvalSource`'s doc comment) — scatter/gather's own flag
        // values are never paths, so the raw `~`/`~user/path` text binds
        // literally, same as before `Expr::TildePath` existed as its own
        // variant.
        Expr::TildePath(raw) => Ok(Some(Value::String(raw.clone()))),
        Expr::VarRef(path) => match ctx.scope.resolve_path(path) {
            Ok(v) => Ok(Some(v)),
            // Unset BARE variable: coalesces (skip-the-arg) — this reduced
            // context's bash-compatible convention. Bare-only on purpose: an
            // undefined root under a SUBSCRIPTED path is loud below, the same
            // split `resolve_length` draws — `scatter --as ${x[key]}` with a
            // typo'd root must not silently drop the flag (kaibo review
            // finding, PR #85).
            Err(PathError::UndefinedRoot(_)) if path.segments.len() <= 1 => Ok(None),
            Err(PathError::UndefinedRoot(_)) => Err(format!(
                "{}: undefined variable",
                crate::interpreter::format_path(path)
            )),
            // A loud path error (absence or shape) carries its own actionable
            // message — never swallowed.
            Err(PathError::Absence(msg)) | Err(PathError::Shape(msg)) => Err(msg),
        },
        Expr::Interpolated(parts) => Ok(Some(Value::String(eval_string_parts_sync(parts, ctx)?))),
        // Bare (unquoted whole-token) forms — `scatter --limit ${#tags}`,
        // `scatter --as ${cfg[name]:-N}` — reuse the same shared path resolver
        // the async path calls (`eval_expr_async`'s `VarLength`/`VarWithDefault`
        // arms), so length/default semantics agree between the two paths.
        Expr::VarLength(path) => {
            crate::interpreter::resolve_length(&ctx.scope, path).map(|n| Some(Value::Int(n)))
        }
        Expr::VarWithDefault { path, default } => {
            match crate::interpreter::resolve_default(&ctx.scope, path)? {
                Some(value) => Ok(Some(value)),
                None => Ok(Some(Value::String(eval_string_parts_sync(default, ctx)?))),
            }
        }
        Expr::GlobPattern(s) => Ok(Some(Value::String(s.clone()))),
        // Bare arithmetic expansion (`scatter --limit $((1+1))`) — mirrors
        // the async `eval_expr_async`'s `Expr::Arithmetic` arm (kernel.rs),
        // which already propagates loud. This used to fall into the
        // catch-all `_ => Ok(None)` below (silently "not representable
        // here"), so a bare `$((...))` flag value never bound at all — a
        // valid `--limit $((1+1))` silently ran unlimited, and a bad
        // `--limit $((1/0))` silently did too, instead of failing (GH #183).
        //
        // A `$(...)` reachable inside the expression (`$(( $(echo 2) ))`)
        // can't run here either — the sync evaluator's own internal
        // refusal for that case is not user-facing wording, so it's
        // checked for and reported the same as the bare `$(...)` arm below.
        Expr::Arithmetic(expr_str) => {
            let parsed = arithmetic::parse(expr_str).map_err(|e| format!("arithmetic error: {e}"))?;
            if parsed.contains_command_subst() {
                Err(command_subst_flag_value_message())
            } else {
                arithmetic::eval_sync(&parsed, &ctx.scope)
                    .map(|n| Some(Value::Int(n)))
                    .map_err(|e| format!("arithmetic error: {e}"))
            }
        }
        Expr::HereDocBody { parts, strip_tabs } => {
            // Heredoc body materialization for redirect targets. `<<-` tab
            // stripping applies to the literal source, not to tabs from a
            // `$var` value — matching the interpreter's eval path.
            let mut asm = crate::interpreter::HeredocAssembler::new(*strip_tabs);
            for sp in parts {
                match &sp.part {
                    crate::ast::StringPart::Literal(s) => asm.push_literal(s),
                    other => {
                        let s = eval_string_parts_sync(std::slice::from_ref(other), ctx)?;
                        asm.push_interpolated(&s);
                    }
                }
            }
            Ok(Some(Value::String(asm.into_string())))
        }
        // Command substitution can't be evaluated here (this reduced sync
        // binder runs before any worker forks, so it can't recurse through
        // the async pipeline) — but that must fail loud, not silently
        // coalesce to a bare boolean flag/dropped value the way an unset
        // bare variable does. `scatter --limit $(echo 5)` used to silently
        // run at the default limit instead of erroring.
        Expr::CommandSubst(_) | Expr::Command(_) => Err(command_subst_flag_value_message()),
        Expr::NumericLiteral { value, .. } => Ok(Some(value.clone())),
        // An unset `$1` is the empty string, as everywhere else.
        Expr::Positional(n) => {
            Ok(Some(Value::String(ctx.scope.get_positional(*n).unwrap_or_default().to_string())))
        }
        Expr::AllArgs => Ok(Some(Value::String(ctx.scope.all_args().join(" ")))),
        Expr::ArgCount => Ok(Some(Value::Int(ctx.scope.arg_count() as i64))),
        Expr::LastExitCode => Ok(Some(Value::Int(ctx.scope.last_result().code))),
        Expr::CurrentPid => Ok(Some(Value::Int(ctx.scope.pid() as i64))),
        Expr::ListLiteral(_) | Expr::RecordLiteral(_) => {
            Err("a list or record literal is not supported here; \
                 assign it to a variable first"
                .to_string())
        }
        // Conditions, not values: the parser never puts one in an argument.
        Expr::Not(_) | Expr::BinaryOp { .. } | Expr::Test(_) | Expr::Arith(_) => {
            Err("a condition cannot be used as a value".to_string())
        }
    }
}

/// Evaluate a literal value.
fn eval_literal(value: &Value, _ctx: &ExecContext) -> Value {
    value.clone()
}

/// Evaluate string parts synchronously (for pipeline context).
///
/// Command substitutions are skipped as they require async. A [`PathError`]
/// (absence or shape) from a subscripted `$var`, `${…:-default}`, or `${#…}`
/// propagates loud via `Err` — matching the async `eval_string_part_async`
/// (`kernel.rs`) and the sync `Interpreter::eval_interpolated` (`eval.rs`).
/// An unset BARE root still expands to empty (bash-compatible), unchanged.
fn eval_string_parts_sync(parts: &[crate::ast::StringPart], ctx: &ExecContext) -> Result<String, String> {
    let mut result = String::new();
    for part in parts {
        match part {
            crate::ast::StringPart::Literal(s) => result.push_str(s),
            crate::ast::StringPart::Var(path) => match ctx.scope.resolve_path(path) {
                // Text sink: binary goes loud, never the `[binary: N bytes]`
                // placeholder — matches the async `eval_string_part_async`
                // (kernel.rs) and sync `eval_interpolated` (eval.rs).
                Ok(value) => result.push_str(
                    &crate::interpreter::value_to_text_sink(&value).map_err(|e| e.to_string())?,
                ),
                // Unconditional (even subscripted) on purpose: in STRING
                // context both primary sites — async `eval_string_part_async`
                // (kernel.rs) and sync `eval_interpolated` (eval.rs) — expand
                // an undefined root to empty, bash-compatibly ("a${nope[k]}b"
                // → "ab"). The bare-only restriction applies to the
                // whole-token `Expr::VarRef` arm above, matching the primary
                // sites' loud whole-token behavior.
                Err(PathError::UndefinedRoot(_)) => {}
                Err(PathError::Absence(msg)) | Err(PathError::Shape(msg)) => return Err(msg),
            },
            crate::ast::StringPart::VarWithDefault { path, default } => {
                match crate::interpreter::resolve_default(&ctx.scope, path)? {
                    Some(value) => result.push_str(
                        &crate::interpreter::value_to_text_sink(&value).map_err(|e| e.to_string())?,
                    ),
                    None => result.push_str(&eval_string_parts_sync(default, ctx)?),
                }
            }
            crate::ast::StringPart::VarLength(path) => {
                // Element/key count for collections, byte count for binary;
                // unset BARE root → 0 (bash parity). A shape/absence error on a
                // SUBSCRIPTED path now propagates loud instead of silently
                // omitting the length (the fixed "silent 0" gap).
                let len = crate::interpreter::resolve_length(&ctx.scope, path)?;
                result.push_str(&len.to_string());
            }
            crate::ast::StringPart::Positional(n) => {
                if let Some(s) = ctx.scope.get_positional(*n) {
                    result.push_str(s);
                }
            }
            crate::ast::StringPart::AllArgs => {
                result.push_str(&ctx.scope.all_args().join(" "));
            }
            crate::ast::StringPart::ArgCount => {
                result.push_str(&ctx.scope.arg_count().to_string());
            }
            crate::ast::StringPart::Arithmetic(expr) => {
                // Loud on purpose (GH #183): this used to be `if let Ok(..)`,
                // silently omitting the digits on error — a quoted
                // `--limit "$((1/0))"` used to surface only as scatter's own
                // generic int-parse complaint on the resulting "", masking
                // the real arithmetic error. Matches the bare
                // `Expr::Arithmetic` arm above and the async
                // `eval_string_part_async` (kernel.rs).
                //
                // A `$(...)` reachable inside the expression can't run here
                // either (see the bare `Expr::Arithmetic` arm above) — check
                // for it and report the same message as the `CommandSubst`
                // arm below, rather than the sync evaluator's internal
                // refusal.
                let parsed = arithmetic::parse(expr).map_err(|e| format!("arithmetic error: {e}"))?;
                if parsed.contains_command_subst() {
                    return Err(command_subst_interpolated_value_message());
                }
                let value = arithmetic::eval_sync(&parsed, &ctx.scope)
                    .map_err(|e| format!("arithmetic error: {e}"))?;
                result.push_str(&value.to_string());
            }
            crate::ast::StringPart::CommandSubst(_) => {
                // Command substitution can't run in this reduced sync
                // context (see `eval_simple_expr`'s CommandSubst arm) — fail
                // loud instead of silently splicing in nothing.
                // `scatter --as "W$(suffix)"` used to bind the plain "W"
                // with the substitution silently dropped.
                return Err(command_subst_interpolated_value_message());
            }
            crate::ast::StringPart::LastExitCode => {
                result.push_str(&ctx.scope.last_result().code.to_string());
            }
            crate::ast::StringPart::CurrentPid => {
                result.push_str(&ctx.scope.pid().to_string());
            }
        }
    }
    Ok(result)
}

/// Find scatter and gather commands in a pipeline.
///
/// Returns Some((scatter_index, gather_index)) if both are found with scatter before gather.
/// Returns None if the pipeline doesn't have a valid scatter/gather pattern.
fn find_scatter_gather(stages: &[PipelineStage]) -> Option<(usize, usize)> {
    let named = |name: &str| {
        stages
            .iter()
            .position(|s| s.as_command().is_some_and(|c| c.name == name))
    };
    let scatter_idx = named("scatter")?;
    let gather_idx = named("gather")?;

    // Gather must come after scatter
    if gather_idx > scatter_idx {
        Some((scatter_idx, gather_idx))
    } else {
        None
    }
}

#[cfg(test)]
mod select_leaf_tests {
    use super::*;
    use crate::tools::ParamSchema;

    /// `kj`-shaped tree: kj → context (alias ctx) → {list (alias ls), create}.
    /// Root carries a global `--confirm <token>` value flag and a `--verbose`
    /// bool; `create` carries a leaf `--type` value flag — enough to exercise
    /// global-flag skipping and leaf binding.
    fn kj_schema() -> ToolSchema {
        ToolSchema::new("kj", "kaijutsu")
            .param(ParamSchema::new("confirm", "string"))
            .param(ParamSchema::new("verbose", "bool"))
            .subcommand(
                ToolSchema::new("context", "context ops")
                    .with_command_aliases(["ctx"])
                    .subcommand(ToolSchema::new("list", "list").with_command_aliases(["ls"]))
                    .subcommand(
                        ToolSchema::new("create", "create").param(
                            ParamSchema::new("type", "string").with_aliases(["t"]),
                        ),
                    ),
            )
    }

    fn word(s: &str) -> Arg {
        Arg::Positional(Expr::Literal(Value::String(s.to_string())))
    }

    #[test]
    fn flat_tool_returns_root() {
        let schema = ToolSchema::new("cat", "concat")
            .param(ParamSchema::required("path", "string", "f").positional());
        let leaf = select_leaf(&schema, &[word("foo.txt")]).expect("flat ok");
        assert_eq!(leaf.name, "cat");
    }

    #[test]
    fn single_hop() {
        let schema = kj_schema();
        let leaf = select_leaf(&schema, &[word("context")]).expect("ok");
        assert_eq!(leaf.name, "context");
    }

    #[test]
    fn two_hops() {
        let schema = kj_schema();
        let leaf = select_leaf(&schema, &[word("context"), word("create")]).expect("ok");
        assert_eq!(leaf.name, "create");
        assert!(leaf.params.iter().any(|p| p.name == "type"), "leaf has --type");
    }

    #[test]
    fn alias_hops_route() {
        let schema = kj_schema();
        // `kj ctx ls` → context.list via command aliases.
        let leaf = select_leaf(&schema, &[word("ctx"), word("ls")]).expect("ok");
        assert_eq!(leaf.name, "list");
    }

    #[test]
    fn unknown_subcommand_stops_at_current_node() {
        let schema = kj_schema();
        // `context nonesuch` — `nonesuch` names no child, so context is the leaf
        // and `nonesuch` is context's own positional. No error.
        let leaf = select_leaf(&schema, &[word("context"), word("nonesuch")]).expect("ok");
        assert_eq!(leaf.name, "context");
    }

    #[test]
    fn root_bool_flag_before_path_does_not_disrupt_routing() {
        let schema = kj_schema();
        // `kj --verbose context create` — a root bool flag is skipped, both
        // positionals route to create.
        let args = vec![Arg::LongFlag("verbose".into()), word("context"), word("create")];
        let leaf = select_leaf(&schema, &args).expect("ok");
        assert_eq!(leaf.name, "create");
    }

    #[test]
    fn root_value_flag_space_form_before_path_skips_its_value() {
        let schema = kj_schema();
        // `kj --confirm token context create` — `token` is --confirm's value,
        // NOT a subcommand selector; routing skips it and reaches create.
        let args = vec![
            Arg::LongFlag("confirm".into()),
            word("token"),
            word("context"),
            word("create"),
        ];
        let leaf = select_leaf(&schema, &args).expect("ok");
        assert_eq!(leaf.name, "create");
    }

    #[test]
    fn leaf_value_flag_after_path_routes_to_leaf() {
        let schema = kj_schema();
        // `kj context create --type x` — the natural form: path first, leaf flag
        // after. Routing reaches create; --type then binds against create.
        let args = vec![
            word("context"),
            word("create"),
            Arg::LongFlag("type".into()),
            word("x"),
        ];
        let leaf = select_leaf(&schema, &args).expect("ok");
        assert_eq!(leaf.name, "create");
        assert!(leaf.params.iter().any(|p| p.name == "type"));
    }

    #[test]
    fn double_dash_stops_routing() {
        let schema = kj_schema();
        // `kj -- context` — after `--`, `context` is raw data, not a subcommand.
        let leaf = select_leaf(&schema, &[Arg::DoubleDash, word("context")]).expect("ok");
        assert_eq!(leaf.name, "kj");
    }

    #[test]
    fn computed_subcommand_selector_errors() {
        let schema = kj_schema();
        // `kj $(echo context)` — a command substitution where a subcommand name
        // is required must fail loud, not silently pick a leaf.
        let args = vec![Arg::Positional(Expr::CommandSubst(vec![
            crate::ast::Stmt::Command(crate::ast::Command {
                name: "echo".into(),
                args: vec![],
                redirects: vec![],
            }),
        ]))];
        let err = select_leaf(&schema, &args).expect_err("must error");
        let msg = err.to_string();
        assert!(msg.contains("subcommand name is required"), "got: {msg}");
        assert!(msg.contains("command substitution"), "names the cause: {msg}");
    }

    #[test]
    fn variable_subcommand_selector_errors() {
        let schema = kj_schema();
        let args = vec![Arg::Positional(Expr::VarRef(crate::ast::VarPath::simple("sub")))];
        let err = select_leaf(&schema, &args).expect_err("must error");
        assert!(err.to_string().contains("variable reference"), "got: {err}");
    }

    #[test]
    fn computed_positional_after_leaf_is_fine() {
        let schema = kj_schema();
        // `kj context list $(echo x)` — once at a leaf (list has no children),
        // a computed positional is just an argument; routing already stopped.
        let args = vec![
            word("context"),
            word("list"),
            Arg::Positional(Expr::CommandSubst(vec![crate::ast::Stmt::Command(
                crate::ast::Command { name: "echo".into(), args: vec![], redirects: vec![] },
            )])),
        ];
        let leaf = select_leaf(&schema, &args).expect("ok");
        assert_eq!(leaf.name, "list");
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::dispatch::BackendDispatcher;
    use crate::tools::register_builtins;
    use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
    use std::path::Path;

    async fn make_runner_and_ctx() -> (PipelineRunner, ExecContext, BackendDispatcher) {
        let mut tools = ToolRegistry::new();
        register_builtins(&mut tools);
        let tools = Arc::new(tools);
        let runner = PipelineRunner::new(tools.clone());
        let dispatcher = BackendDispatcher::new(tools.clone());

        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(Path::new("test.txt"), b"hello\nworld\nfoo").await.unwrap();
        vfs.mount("/", mem);
        let ctx = ExecContext::with_vfs_and_tools(Arc::new(vfs), tools);

        (runner, ctx, dispatcher)
    }

    /// Wrap plain commands as pipeline stages.
    fn stages(commands: impl IntoIterator<Item = Command>) -> Vec<PipelineStage> {
        commands.into_iter().map(PipelineStage::Command).collect()
    }

    fn make_cmd(name: &str, args: Vec<&str>) -> Command {
        Command {
            name: name.to_string(),
            args: args.iter().map(|s| Arg::Positional(Expr::Literal(Value::String(s.to_string())))).collect(),
            redirects: vec![],
        }
    }

    #[tokio::test]
    async fn test_single_command() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;
        let cmd = make_cmd("echo", vec!["hello"]);

        let result = runner.run(&stages([cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "hello");
    }

    #[tokio::test]
    async fn test_pipeline_echo_grep() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // echo "hello\nworld" | grep pattern="world"
        let echo_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("hello\nworld".to_string())))],
            redirects: vec![],
        };
        let grep_cmd = Command {
            name: "grep".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("world".to_string())))],
            redirects: vec![],
        };

        let result = runner.run(&stages([echo_cmd, grep_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "world");
    }

    #[tokio::test]
    async fn test_pipeline_cat_grep() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // cat /test.txt | grep pattern="hello"
        let cat_cmd = make_cmd("cat", vec!["/test.txt"]);
        let grep_cmd = Command {
            name: "grep".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("hello".to_string())))],
            redirects: vec![],
        };

        let result = runner.run(&stages([cat_cmd, grep_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok());
        assert!(result.text_out().contains("hello"));
    }

    #[tokio::test]
    async fn test_command_not_found() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;
        let cmd = make_cmd("nonexistent", vec![]);

        let result = runner.run(&stages([cmd]), &mut ctx, &dispatcher).await;
        assert!(!result.ok());
        assert_eq!(result.code, 127);
        // Exit 127 is the constant here; the wording is not. With `subprocess`
        // compiled in, the name was looked for on PATH and genuinely missed.
        // Without it, kaish never looked, so claiming "not found" would assert
        // something it cannot know — it reports the build instead.
        #[cfg(feature = "subprocess")]
        assert!(
            result.err.contains("not found"),
            "expected a not-found report, got {:?}",
            result.err
        );
        #[cfg(not(feature = "subprocess"))]
        assert!(
            result.err.contains("external commands are"),
            "expected the unavailable-externals report, got {:?}",
            result.err
        );
    }

    #[tokio::test]
    async fn test_pipeline_continues_on_failure() {
        // Standard shell semantics: pipeline runs all commands,
        // exit code comes from the last command
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // cat /nonexistent | grep "hello"
        // cat fails but grep still runs (on empty input), grep returns 1 (no match)
        let cat_cmd = make_cmd("cat", vec!["/nonexistent"]);
        let grep_cmd = Command {
            name: "grep".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("hello".to_string())))],
            redirects: vec![],
        };

        let result = runner.run(&stages([cat_cmd, grep_cmd]), &mut ctx, &dispatcher).await;
        // Exit code comes from last command (grep), not from cat
        assert!(!result.ok());
    }

    #[tokio::test]
    async fn test_pipeline_last_command_exit_code() {
        // echo hello | cat — both succeed, pipeline succeeds
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        let echo_cmd = make_cmd("echo", vec!["hello"]);
        let cat_cmd = make_cmd("cat", vec![]);

        let result = runner.run(&stages([echo_cmd, cat_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok());
        assert!(result.text_out().contains("hello"));
    }

    #[tokio::test]
    async fn test_empty_pipeline() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;
        let result = runner.run(&stages([]), &mut ctx, &dispatcher).await;
        assert!(result.ok());
    }

    // === Scatter/Gather Tests ===

    #[test]
    fn test_find_scatter_gather_both_present() {
        let commands = vec![
            make_cmd("echo", vec!["a"]),
            make_cmd("scatter", vec![]),
            make_cmd("process", vec![]),
            make_cmd("gather", vec![]),
        ];
        let result = find_scatter_gather(&stages(commands));
        assert_eq!(result, Some((1, 3)));
    }

    #[test]
    fn test_find_scatter_gather_no_scatter() {
        let commands = vec![
            make_cmd("echo", vec!["a"]),
            make_cmd("gather", vec![]),
        ];
        let result = find_scatter_gather(&stages(commands));
        assert!(result.is_none());
    }

    #[test]
    fn test_find_scatter_gather_no_gather() {
        let commands = vec![
            make_cmd("echo", vec!["a"]),
            make_cmd("scatter", vec![]),
        ];
        let result = find_scatter_gather(&stages(commands));
        assert!(result.is_none());
    }

    #[test]
    fn test_find_scatter_gather_wrong_order() {
        let commands = vec![
            make_cmd("gather", vec![]),
            make_cmd("scatter", vec![]),
        ];
        let result = find_scatter_gather(&stages(commands));
        assert!(result.is_none());
    }

    #[tokio::test]
    async fn test_scatter_gather_simple() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // split "a b c" | scatter | echo ${ITEM} | gather
        let split_cmd = Command {
            name: "split".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("a b c".to_string())))],
            redirects: vec![],
        };
        let scatter_cmd = make_cmd("scatter", vec![]);
        let process_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::VarRef(crate::ast::VarPath::simple("ITEM")))],
            redirects: vec![],
        };
        let gather_cmd = make_cmd("gather", vec![]);

        let result = runner.run(&stages([split_cmd, scatter_cmd, process_cmd, gather_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok(), "scatter with structured data should succeed: {}", result.err);
        // Each echo should output the item
        assert!(result.text_out().contains("a"));
        assert!(result.text_out().contains("b"));
        assert!(result.text_out().contains("c"));
    }

    #[tokio::test]
    async fn test_scatter_gather_empty_input() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // echo "" | scatter | echo ${ITEM} | gather
        let echo_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("".to_string())))],
            redirects: vec![],
        };
        let scatter_cmd = make_cmd("scatter", vec![]);
        let process_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::VarRef(crate::ast::VarPath::simple("ITEM")))],
            redirects: vec![],
        };
        let gather_cmd = make_cmd("gather", vec![]);

        let result = runner.run(&stages([echo_cmd, scatter_cmd, process_cmd, gather_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok());
        assert!(result.text_out().trim().is_empty());
    }

    #[tokio::test]
    async fn test_scatter_gather_with_structured_stdin() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // Set structured stdin data (as if piped from split/seq)
        let data = Value::Json(serde_json::json!(["x", "y", "z"]));
        ctx.set_stdin_with_data("x\ny\nz".to_string(), Some(data));

        let scatter_cmd = make_cmd("scatter", vec![]);
        let process_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::VarRef(crate::ast::VarPath::simple("ITEM")))],
            redirects: vec![],
        };
        let gather_cmd = make_cmd("gather", vec![]);

        let result = runner.run(&stages([scatter_cmd, process_cmd, gather_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok(), "scatter with structured stdin should succeed: {}", result.err);
        assert!(result.text_out().contains("x"));
        assert!(result.text_out().contains("y"));
        assert!(result.text_out().contains("z"));
    }

    #[tokio::test]
    async fn test_scatter_gather_json_input() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // Structured JSON array input (as if from split/seq)
        let data = Value::Json(serde_json::json!(["one", "two", "three"]));
        ctx.set_stdin_with_data(r#"["one", "two", "three"]"#.to_string(), Some(data));

        let scatter_cmd = make_cmd("scatter", vec![]);
        let process_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::VarRef(crate::ast::VarPath::simple("ITEM")))],
            redirects: vec![],
        };
        let gather_cmd = make_cmd("gather", vec![]);

        let result = runner.run(&stages([scatter_cmd, process_cmd, gather_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok(), "scatter with JSON data should succeed: {}", result.err);
        assert!(result.text_out().contains("one"));
        assert!(result.text_out().contains("two"));
        assert!(result.text_out().contains("three"));
    }

    #[tokio::test]
    async fn test_scatter_gather_with_post_gather() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // split "a b" | scatter | echo ${ITEM} | gather | grep "a"
        let split_cmd = Command {
            name: "split".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("a b".to_string())))],
            redirects: vec![],
        };
        let scatter_cmd = make_cmd("scatter", vec![]);
        let process_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::VarRef(crate::ast::VarPath::simple("ITEM")))],
            redirects: vec![],
        };
        let gather_cmd = make_cmd("gather", vec![]);
        let grep_cmd = Command {
            name: "grep".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("a".to_string())))],
            redirects: vec![],
        };

        let result = runner.run(&stages([split_cmd, scatter_cmd, process_cmd, gather_cmd, grep_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok(), "scatter with post_gather should succeed: {}", result.err);
        assert!(result.text_out().contains("a"));
        assert!(!result.text_out().contains("b"));
    }

    #[tokio::test]
    async fn test_scatter_custom_var_name() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // Provide structured data (as if from split/seq)
        let data = Value::Json(serde_json::json!(["test1", "test2"]));
        ctx.set_stdin_with_data("test1\ntest2".to_string(), Some(data));

        // scatter --as URL | echo ${URL} | gather
        let scatter_cmd = Command {
            name: "scatter".to_string(),
            args: vec![Arg::Named {
                key: "as".to_string(),
                value: Expr::Literal(Value::String("URL".to_string())),
            }],
            redirects: vec![],
        };
        let process_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::VarRef(crate::ast::VarPath::simple("URL")))],
            redirects: vec![],
        };
        let gather_cmd = make_cmd("gather", vec![]);

        let result = runner.run(&stages([scatter_cmd, process_cmd, gather_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok(), "scatter with custom var should succeed: {}", result.err);
        assert!(result.text_out().contains("test1"));
        assert!(result.text_out().contains("test2"));
    }

    // === Backend Routing Tests ===

    #[tokio::test]
    async fn test_pipeline_routes_through_backend() {
        use crate::backend::testing::MockBackend;
        use std::sync::atomic::Ordering;

        // Create mock backend
        let (backend, call_count) = MockBackend::new();
        let backend: std::sync::Arc<dyn crate::backend::KernelBackend> = std::sync::Arc::new(backend);

        // Create context with mock backend
        let mut ctx = crate::tools::ExecContext::with_backend(backend);

        // BackendDispatcher routes through backend.call_tool()
        let tools = std::sync::Arc::new(ToolRegistry::new());
        let runner = PipelineRunner::new(tools.clone());
        let dispatcher = BackendDispatcher::new(tools);

        // Single command should route through backend
        let cmd = make_cmd("test-tool", vec!["arg1"]);
        let result = runner.run(&stages([cmd]), &mut ctx, &dispatcher).await;

        assert!(result.ok(), "Mock backend should return success");
        assert_eq!(call_count.load(Ordering::SeqCst), 1, "call_tool should be invoked once");
        assert!(result.text_out().contains("mock executed"), "Output should be from mock backend");
    }

    #[tokio::test]
    async fn test_multi_command_pipeline_routes_through_backend() {
        use crate::backend::testing::MockBackend;
        use std::sync::atomic::Ordering;

        let (backend, call_count) = MockBackend::new();
        let backend: std::sync::Arc<dyn crate::backend::KernelBackend> = std::sync::Arc::new(backend);
        let mut ctx = crate::tools::ExecContext::with_backend(backend);

        let tools = std::sync::Arc::new(ToolRegistry::new());
        let runner = PipelineRunner::new(tools.clone());
        let dispatcher = BackendDispatcher::new(tools);

        // Pipeline with 3 commands
        let cmd1 = make_cmd("tool1", vec![]);
        let cmd2 = make_cmd("tool2", vec![]);
        let cmd3 = make_cmd("tool3", vec![]);

        let result = runner.run(&stages([cmd1, cmd2, cmd3]), &mut ctx, &dispatcher).await;

        assert!(result.ok());
        assert_eq!(call_count.load(Ordering::SeqCst), 3, "call_tool should be invoked for each command");
    }

    /// GH #93 item 4: the test-only `BackendDispatcher` used to hand-roll the
    /// `ToolResult` -> `ExecResult` conversion (wrapping `data` unconditionally
    /// as `Value::Json`), diverging from the production path in kernel.rs,
    /// which goes through `ExecResult::from(tool_result)` and unwraps JSON
    /// scalars into native `Value` variants via `json_to_value_no_envelope`.
    /// A scalar `data` payload is where the two paths visibly disagreed.
    #[tokio::test]
    async fn backend_dispatcher_scalar_data_matches_production_unwrap() {
        use crate::backend::testing::MockBackend;
        use crate::backend::ToolResult;

        let (mock, _calls) = MockBackend::new();
        let backend = mock.with_tool_result(|_name| Ok(ToolResult::with_data("", serde_json::json!(42))));
        let backend: Arc<dyn crate::backend::KernelBackend> = Arc::new(backend);
        let mut ctx = ExecContext::with_backend(backend);

        let dispatcher = BackendDispatcher::new(Arc::new(ToolRegistry::new()));
        let cmd = make_cmd("embedder_tool", vec![]);

        let result = dispatcher.dispatch(&cmd, &mut ctx).await.expect("dispatch");
        assert_eq!(
            result.data,
            Some(Value::Int(42)),
            "a scalar ToolResult.data must unwrap to a native Value, matching \
             the production From<ToolResult> path — not stay Value::Json(42)"
        );
    }

    /// Companion to the scalar test above: an object shaped like the binary
    /// byte-envelope must stay a plain structured record (`Value::Json`), not
    /// get auto-decoded into `Value::Bytes`. Pins the same guarantee
    /// `json_to_value_no_envelope` gives the production path, now that the
    /// test dispatcher shares that exact conversion.
    #[tokio::test]
    async fn backend_dispatcher_envelope_shaped_data_stays_structured() {
        use crate::backend::testing::MockBackend;
        use crate::backend::ToolResult;

        let envelope = kaish_types::bytes_to_envelope(&[1u8, 2, 3]);
        let (mock, _calls) = MockBackend::new();
        let backend = mock.with_tool_result(move |_name| Ok(ToolResult::with_data("", envelope.clone())));
        let backend: Arc<dyn crate::backend::KernelBackend> = Arc::new(backend);
        let mut ctx = ExecContext::with_backend(backend);

        let dispatcher = BackendDispatcher::new(Arc::new(ToolRegistry::new()));
        let cmd = make_cmd("embedder_tool", vec![]);

        let result = dispatcher.dispatch(&cmd, &mut ctx).await.expect("dispatch");
        assert!(
            matches!(result.data, Some(Value::Json(_))),
            "envelope-shaped external data must stay structured, not silently \
             decode to Value::Bytes: got {:?}",
            result.data
        );
    }

    /// GH #93 item 3: `did_spill`/`original_code` must survive the
    /// ToolResult <-> ExecResult seam. The old hand-rolled conversion in the
    /// test dispatcher never touched either field, so a capped backend-tool
    /// result silently looked uncapped by the time it reached the kernel.
    #[tokio::test]
    async fn backend_dispatcher_preserves_did_spill_and_original_code() {
        use crate::backend::testing::MockBackend;
        use crate::backend::ToolResult;

        let (mock, _calls) = MockBackend::new();
        let backend = mock.with_tool_result(|_name| {
            Ok(ToolResult::success("truncated...")
                .with_did_spill(true)
                .with_original_code(Some(0)))
        });
        let backend: Arc<dyn crate::backend::KernelBackend> = Arc::new(backend);
        let mut ctx = ExecContext::with_backend(backend);

        let dispatcher = BackendDispatcher::new(Arc::new(ToolRegistry::new()));
        let cmd = make_cmd("embedder_tool", vec![]);

        let result = dispatcher.dispatch(&cmd, &mut ctx).await.expect("dispatch");
        assert!(result.did_spill, "did_spill must survive the backend seam");
        assert_eq!(result.original_code, Some(0), "original_code must survive the backend seam");
    }

    // === Schema-Aware Argument Parsing Tests ===

    use crate::tools::{ParamSchema, ToolSchema};

    fn make_test_schema() -> ToolSchema {
        ToolSchema::new("test-tool", "A test tool for schema-aware parsing")
            .param(ParamSchema::required("query", "string", "Search query"))
            .param(ParamSchema::optional("limit", "int", Value::Int(10), "Max results"))
            .param(ParamSchema::optional("verbose", "bool", Value::Bool(false), "Verbose output"))
            .param(ParamSchema::optional("output", "string", Value::String("stdout".into()), "Output destination"))
            .with_positional_mapping()
    }

    fn make_minimal_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        vfs.mount("/", MemoryFs::new());
        ExecContext::new(Arc::new(vfs))
    }

    /// A throwaway dispatcher for opening redirects whose targets are
    /// literals — they never evaluate a `$()`, so an empty-registry backend
    /// dispatcher suffices to satisfy the signature.
    fn test_dispatcher() -> BackendDispatcher {
        BackendDispatcher::new(Arc::new(ToolRegistry::new()))
    }

    #[tokio::test]
    async fn stdout_merge_preserves_published_stderr_prefix() {
        let ctx = make_minimal_ctx();
        let mut result = ExecResult::success("out\n");
        result.err = "sent\npending\n".into();
        result.stderr_published_len = "sent\n".len();
        let redirects = [Redirect {
            kind: RedirectKind::MergeStdout,
            target: Expr::Literal(Value::Int(2)),
        }];
        let result = apply_redirects(result, &redirects, &OpenedRedirects::default(), &ctx).await;
        assert_eq!(result.err, "sent\npending\nout\n");
        assert_eq!(result.stderr_published_len, "sent\n".len());
        assert_eq!(&result.err[result.stderr_published_len..], "pending\nout\n");
        assert_eq!(result.text_out(), "");
    }

    /// Open `redirects`, then apply them to `result`, as the runner does
    /// around a command.
    async fn open_and_apply(result: ExecResult, redirects: &[Redirect], ctx: &mut ExecContext) -> ExecResult {
        let opened = match open_redirects(redirects, ctx, &test_dispatcher()).await {
            Ok(opened) => opened,
            Err(failure) => panic!("redirects failed to open: {}", failure.message),
        };
        apply_redirects(result, redirects, &opened, ctx).await
    }

    #[tokio::test]
    async fn test_schema_aware_string_arg() {
        // --query "test" should become named: {"query": "test"}
        let args = vec![
            Arg::LongFlag("query".to_string()),
            Arg::Positional(Expr::Literal(Value::String("test".to_string()))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.flags.is_empty(), "No flags should be set");
        assert!(tool_args.positional.is_empty(), "No positionals - consumed by --query");
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("test".to_string())),
            "--query should consume 'test' as its value"
        );
    }

    #[tokio::test]
    async fn test_schema_aware_bool_flag() {
        // --verbose should remain a flag since schema says bool
        let args = vec![
            Arg::LongFlag("verbose".to_string()),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.flags.contains("verbose"), "--verbose should be a flag");
        assert!(tool_args.named.is_empty(), "No named args");
        assert!(tool_args.positional.is_empty(), "No positionals");
    }

    #[tokio::test]
    async fn test_schema_aware_mixed() {
        // mcp_tool file.txt --output out.txt --verbose
        // file.txt maps to "query" (first unfilled non-bool schema param)
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("file.txt".to_string()))),
            Arg::LongFlag("output".to_string()),
            Arg::Positional(Expr::Literal(Value::String("out.txt".to_string()))),
            Arg::LongFlag("verbose".to_string()),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.positional.is_empty(), "file.txt consumed as query param");
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("file.txt".to_string()))
        );
        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("out.txt".to_string()))
        );
        assert!(tool_args.flags.contains("verbose"));
    }

    #[tokio::test]
    async fn test_schema_aware_multiple_string_args() {
        // --query "test" --output "result.json" --verbose --limit 5
        let args = vec![
            Arg::LongFlag("query".to_string()),
            Arg::Positional(Expr::Literal(Value::String("test".to_string()))),
            Arg::LongFlag("output".to_string()),
            Arg::Positional(Expr::Literal(Value::String("result.json".to_string()))),
            Arg::LongFlag("verbose".to_string()),
            Arg::LongFlag("limit".to_string()),
            Arg::Positional(Expr::Literal(Value::Int(5))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.positional.is_empty(), "All positionals consumed");
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("test".to_string()))
        );
        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("result.json".to_string()))
        );
        assert_eq!(
            tool_args.named.get("limit"),
            Some(&Value::Int(5))
        );
        assert!(tool_args.flags.contains("verbose"));
    }

    #[tokio::test]
    async fn test_schema_aware_double_dash() {
        // --output out.txt -- --this-is-data
        // After --, everything is positional
        let args = vec![
            Arg::LongFlag("output".to_string()),
            Arg::Positional(Expr::Literal(Value::String("out.txt".to_string()))),
            Arg::DoubleDash,
            Arg::Positional(Expr::Literal(Value::String("--this-is-data".to_string()))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("out.txt".to_string()))
        );
        // After --, the --this-is-data is treated as a positional (it's a Positional in the args)
        assert_eq!(
            tool_args.positional,
            vec![Value::String("--this-is-data".to_string())]
        );
    }

    /// GH #116: the sync twin of kernel.rs's async `build_args_async` WordAssign
    /// fallback must also go loud on binary rather than silently reassembling
    /// the `[binary: N bytes]` placeholder into `key=value` (e.g. `dd if=$BIN`
    /// reached via a scatter/gather flag value, which routes through this sync
    /// evaluator instead of the async binder).
    #[tokio::test]
    async fn word_assign_binary_value_is_loud_not_placeholder() {
        let args = vec![Arg::WordAssign {
            key: "if".to_string(),
            value: Expr::Literal(Value::Bytes(vec![0xff, 0x00, 0xfe])),
        }];
        let ctx = make_minimal_ctx();

        // schema=None ⇒ accepts_word_assign is false ⇒ falls to the
        // stringify-to-positional branch under test.
        let err = build_tool_args(&args, &ctx, None).await.expect_err("binary WordAssign must error");
        assert!(
            err.contains("cannot be used as"),
            "error should name the binary problem, got {err:?}"
        );
    }

    /// GH #189 item 1: pin the CURRENT (pre-`--`) behavior first — a
    /// word-assign-accepting tool (`export`, keyed off the root schema name)
    /// binds a bare `key=value` as a named assignment. This is unchanged by
    /// the fix below; only the post-`--` case changes.
    #[tokio::test]
    async fn word_assign_before_double_dash_binds_named_for_export() {
        let args = vec![Arg::WordAssign {
            key: "A".to_string(),
            value: Expr::Literal(Value::String("1".to_string())),
        }];
        let schema = ToolSchema::new("export", "export");
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");
        assert_eq!(tool_args.named.get("A"), Some(&Value::String("1".to_string())));
        assert!(tool_args.positional.is_empty());
    }

    /// GH #189 item 1: `export -- A=1` must NOT bind `A=1` as a named
    /// assignment — `--` marks everything after it as literal data, and the
    /// WordAssign arm used to ignore `past_double_dash` entirely (only the
    /// flag arms checked it). Before the fix, this test's ONLY visible
    /// difference from the one above was replacing `WordAssign` with
    /// `[DoubleDash, WordAssign]` — the fix degrades the value to a
    /// stringified `"A=1"` positional instead, matching how every other
    /// tool treats a `key=value` after `--`.
    #[tokio::test]
    async fn word_assign_after_double_dash_is_positional_even_for_export() {
        let args = vec![
            Arg::DoubleDash,
            Arg::WordAssign {
                key: "A".to_string(),
                value: Expr::Literal(Value::String("1".to_string())),
            },
        ];
        let schema = ToolSchema::new("export", "export");
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");
        assert!(
            tool_args.named.is_empty(),
            "past `--`, A=1 must not become a named assignment: {:?}",
            tool_args.named
        );
        assert_eq!(tool_args.positional, vec![Value::String("A=1".to_string())]);
    }

    /// GH #189 item 3: `--flag=true` on an UNDECLARED flag (this is exactly
    /// `--json`'s situation — `clap_schema::is_skipped` deliberately excludes
    /// it from every builtin's reflected schema) must flagify at bind time:
    /// land in `flags`, not `named` as a literal `Value::Bool` a clap `bool`
    /// field's `SetTrue` action rejects (`seq --json=true` used to exit 2).
    /// Before this fix, only the ~20 builtins that called
    /// `ToolArgs::flagify_bool_named` themselves got this normalization.
    #[tokio::test]
    async fn named_true_on_undeclared_flag_flagifies() {
        let args = vec![Arg::Named {
            key: "json".to_string(),
            value: Expr::Literal(Value::Bool(true)),
        }];
        let schema = make_test_schema(); // declares query/limit/verbose/output, not "json"
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");
        assert!(tool_args.flags.contains("json"), "flags: {:?}", tool_args.flags);
        assert!(!tool_args.named.contains_key("json"), "named: {:?}", tool_args.named);
    }

    /// `--flag=false` on an undeclared flag drops entirely — absence and
    /// explicit false are the same thing, matching `ToolArgs::flagify_bool_named`.
    #[tokio::test]
    async fn named_false_on_undeclared_flag_drops() {
        let args = vec![Arg::Named {
            key: "json".to_string(),
            value: Expr::Literal(Value::Bool(false)),
        }];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");
        assert!(!tool_args.flags.contains("json"));
        assert!(!tool_args.named.contains_key("json"));
    }

    /// A schema-DECLARED bool param (`verbose`) behaves the same as an
    /// undeclared one: `--verbose=true` flagifies instead of landing in
    /// `named`.
    #[tokio::test]
    async fn named_true_on_declared_bool_param_flagifies() {
        let args = vec![Arg::Named {
            key: "verbose".to_string(),
            value: Expr::Literal(Value::Bool(true)),
        }];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");
        assert!(tool_args.flags.contains("verbose"));
        assert!(!tool_args.named.contains_key("verbose"));
    }

    /// A schema-declared VALUE-taking flag's own `=true` literal
    /// (`spawn --command=true`, `output` here — both string-typed in
    /// `make_test_schema`) must NOT flagify — `true` is the flag's actual
    /// value, not a bool-flag presence marker, and clap's `Option<String>`
    /// field for it accepts `--output=true` fine.
    #[tokio::test]
    async fn named_true_on_declared_value_flag_keeps_value() {
        let args = vec![Arg::Named {
            key: "output".to_string(),
            value: Expr::Literal(Value::Bool(true)),
        }];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");
        assert_eq!(tool_args.named.get("output"), Some(&Value::Bool(true)));
        assert!(!tool_args.flags.contains("output"));
    }

    /// The fix must not depend on a schema being present at all — a
    /// completely schemaless invocation (`schema=None`, e.g. a shell
    /// function call) sees an empty `param_lookup`, so `--flag=true` still
    /// flagifies rather than landing in `named`.
    #[tokio::test]
    async fn named_true_with_no_schema_flagifies() {
        let args = vec![Arg::Named {
            key: "verbose".to_string(),
            value: Expr::Literal(Value::Bool(true)),
        }];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, None).await.expect("build_tool_args");
        assert!(tool_args.flags.contains("verbose"));
        assert!(!tool_args.named.contains_key("verbose"));
    }

    #[tokio::test]
    async fn test_no_schema_fallback() {
        // Without schema, all --flags are treated as bool flags
        let args = vec![
            Arg::LongFlag("query".to_string()),
            Arg::Positional(Expr::Literal(Value::String("test".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, None).await.expect("build_tool_args");

        // Without schema, --query is a flag and "test" is a positional
        assert!(tool_args.flags.contains("query"), "--query should be a flag");
        assert_eq!(
            tool_args.positional,
            vec![Value::String("test".to_string())],
            "'test' should be a positional"
        );
    }

    /// GH #188: `--unknown value` under a `map_positionals` schema (real
    /// MCP/backend tools) is ambiguous — kaish can't tell an undeclared
    /// flag's space-form value from a bool flag sitting before a genuine
    /// positional. The pre-#188 reduced sync twin silently defaulted
    /// `--unknown` to a bool flag and mapped "value" onto the first unfilled
    /// param (`query`) instead — exactly the "no undeclared-space-flag
    /// guard" divergence from `Kernel::build_args_async`'s real behavior
    /// that unifying the two binders closes. Production's ambiguous-value
    /// guard (`kernel::bind_tool_args`) now fires here too.
    #[tokio::test]
    async fn test_unknown_flag_ambiguous_space_value_now_errors_loud() {
        let args = vec![
            Arg::LongFlag("unknown".to_string()),
            Arg::Positional(Expr::Literal(Value::String("value".to_string()))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let err = build_tool_args(&args, &ctx, Some(&schema))
            .await
            .expect_err("an undeclared flag immediately before a positional must be ambiguous, not silently bool");
        assert!(
            err.contains("--unknown is not a declared flag"),
            "got: {err}"
        );
    }

    /// The unambiguous half of the same guard: an undeclared flag with
    /// nothing after it can't be silently swallowing a positional, so it
    /// still defaults to a bare bool flag — unchanged by GH #188.
    #[tokio::test]
    async fn test_unknown_bool_flag_with_no_following_positional_is_fine() {
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("value".to_string()))),
            Arg::LongFlag("unknown".to_string()),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.flags.contains("unknown"));
        assert!(tool_args.positional.is_empty(), "value consumed as query param");
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("value".to_string()))
        );
    }

    /// GH #189 item 4: the SAME ambiguity guard as
    /// `test_unknown_flag_ambiguous_space_value_now_errors_loud` above, but
    /// for an undeclared SHORT flag. Before the fix, an undeclared short
    /// flag under a `map_positionals` schema always defaulted to a bare bool
    /// (`is_bool = lookup.map(...).unwrap_or(true)`), silently divorcing the
    /// following positional's value (`-t explorer` → flag "t" set, "explorer"
    /// mapped onto the first unfilled param instead of "t"'s value) — the
    /// long-flag half of this was closed by GH #188; this closes the
    /// short-flag half.
    #[tokio::test]
    async fn test_unknown_short_flag_ambiguous_space_value_now_errors_loud() {
        let args = vec![
            Arg::ShortFlag("t".to_string()),
            Arg::Positional(Expr::Literal(Value::String("value".to_string()))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let err = build_tool_args(&args, &ctx, Some(&schema))
            .await
            .expect_err("an undeclared short flag immediately before a positional must be ambiguous, not silently bool");
        assert!(
            err.contains("-t is not a declared flag"),
            "got: {err}"
        );
    }

    /// The unambiguous half: an undeclared short flag with nothing after it
    /// can't be silently swallowing a positional, so it still defaults to a
    /// bare bool flag.
    #[tokio::test]
    async fn test_unknown_short_bool_flag_with_no_following_positional_is_fine() {
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("value".to_string()))),
            Arg::ShortFlag("t".to_string()),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.flags.contains("t"));
        assert!(tool_args.positional.is_empty(), "value consumed as query param");
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("value".to_string()))
        );
    }

    /// The guard is specific to `map_positionals` (backend/MCP) schemas — a
    /// builtin (no `map_positionals`) keeps the pre-existing behavior of
    /// treating an undeclared short flag as bare bool, since a builtin
    /// handles its own positionals rather than relying on this ambiguity
    /// class at all.
    #[tokio::test]
    async fn test_unknown_short_flag_not_ambiguous_without_map_positionals() {
        let args = vec![
            Arg::ShortFlag("t".to_string()),
            Arg::Positional(Expr::Literal(Value::String("value".to_string()))),
        ];
        // A builtin-shaped schema: same params as make_test_schema but no
        // positional mapping.
        let schema = ToolSchema::new("test-tool", "A test tool")
            .param(ParamSchema::required("query", "string", "Search query"));
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");
        assert!(tool_args.flags.contains("t"));
        assert_eq!(tool_args.positional, vec![Value::String("value".to_string())]);
    }

    #[tokio::test]
    async fn test_named_args_unchanged() {
        // key=value syntax should work regardless of schema
        let args = vec![
            Arg::Named {
                key: "query".to_string(),
                value: Expr::Literal(Value::String("test".to_string())),
            },
            Arg::LongFlag("verbose".to_string()),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("test".to_string()))
        );
        assert!(tool_args.flags.contains("verbose"));
    }

    #[tokio::test]
    async fn test_short_flags_unchanged() {
        // Short flags -la should expand regardless of schema; file.txt maps to query
        let args = vec![
            Arg::ShortFlag("la".to_string()),
            Arg::Positional(Expr::Literal(Value::String("file.txt".to_string()))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.flags.contains("l"));
        assert!(tool_args.flags.contains("a"));
        assert!(tool_args.positional.is_empty(), "file.txt consumed as query param");
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("file.txt".to_string()))
        );
    }

    #[tokio::test]
    async fn test_flag_at_end_no_value() {
        // --output at end with no value available - treat as flag (lenient)
        // file.txt maps to query (first unfilled non-bool param)
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("file.txt".to_string()))),
            Arg::LongFlag("output".to_string()),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        // output expects a value but none available after it, so it becomes a flag
        assert!(tool_args.flags.contains("output"));
        assert!(tool_args.positional.is_empty(), "file.txt consumed as query param");
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("file.txt".to_string()))
        );
    }

    #[tokio::test]
    async fn test_positional_skips_bool_params() {
        // Schema: [query: string, verbose: bool, output: string]
        // Args: "val1" "val2"
        // Expected: query="val1", verbose unset, output="val2"
        let schema = ToolSchema::new("test", "")
            .param(ParamSchema::required("query", "string", ""))
            .param(ParamSchema::optional(
                "verbose",
                "bool",
                Value::Bool(false),
                "",
            ))
            .param(ParamSchema::optional(
                "output",
                "string",
                Value::Null,
                "",
            ))
            .with_positional_mapping();
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("val1".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("val2".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("val1".to_string()))
        );
        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("val2".to_string()))
        );
        assert!(!tool_args.flags.contains("verbose"));
        assert!(tool_args.positional.is_empty());
    }

    #[tokio::test]
    async fn test_positionals_fill_available_slots() {
        // Schema has query (string), limit (int), verbose (bool), output (string).
        // Three positionals fill the 3 non-bool slots.
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("val1".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("val2".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("val3".to_string()))),
        ];
        let schema = make_test_schema(); // query, limit(int), verbose(bool), output
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        // val1 → query, val2 → limit (int param but receives string — tool decides),
        // val3 → output
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("val1".to_string()))
        );
        assert_eq!(
            tool_args.named.get("limit"),
            Some(&Value::String("val2".to_string()))
        );
        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("val3".to_string()))
        );
        assert!(tool_args.positional.is_empty());
    }

    #[tokio::test]
    async fn test_truly_excess_positionals() {
        // More positionals than non-bool schema params — leftovers stay positional
        let schema = ToolSchema::new("test", "")
            .param(ParamSchema::required("name", "string", ""))
            .with_positional_mapping();
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("first".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("second".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("third".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("name"),
            Some(&Value::String("first".to_string()))
        );
        assert_eq!(
            tool_args.positional,
            vec![
                Value::String("second".to_string()),
                Value::String("third".to_string()),
            ]
        );
    }

    #[tokio::test]
    async fn test_double_dash_positional_not_mapped() {
        // `tool val1 -- val2` — val1 maps to query, val2 stays positional (post-dash)
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("val1".to_string()))),
            Arg::DoubleDash,
            Arg::Positional(Expr::Literal(Value::String("val2".to_string()))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("val1".to_string()))
        );
        // val2 is after --, should NOT be mapped even though schema has unfilled params
        assert_eq!(
            tool_args.positional,
            vec![Value::String("val2".to_string())]
        );
    }

    #[tokio::test]
    async fn test_all_params_filled_by_flags() {
        // All schema params satisfied by explicit flags — no positional mapping needed
        let args = vec![
            Arg::LongFlag("query".to_string()),
            Arg::Positional(Expr::Literal(Value::String("search".to_string()))),
            Arg::LongFlag("output".to_string()),
            Arg::Positional(Expr::Literal(Value::String("out.txt".to_string()))),
            Arg::LongFlag("verbose".to_string()),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("search".to_string()))
        );
        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("out.txt".to_string()))
        );
        assert!(tool_args.flags.contains("verbose"));
        assert!(tool_args.positional.is_empty());
    }

    #[tokio::test]
    async fn test_mixed_flags_and_positional_fill() {
        // --output foo val1 — output is explicit, val1 maps to query
        let args = vec![
            Arg::LongFlag("output".to_string()),
            Arg::Positional(Expr::Literal(Value::String("foo".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("val1".to_string()))),
        ];
        let schema = make_test_schema();
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("foo".to_string()))
        );
        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("val1".to_string()))
        );
        assert!(tool_args.positional.is_empty());
    }

    #[tokio::test]
    async fn test_alias_flag_prevents_mapping_overwrite() {
        // -q "search" "out.txt" — -q is alias for query, so out.txt should map to output
        let schema = ToolSchema::new("test", "")
            .param(ParamSchema::required("query", "string", "").with_aliases(["-q"]))
            .param(ParamSchema::required("output", "string", ""))
            .with_positional_mapping();
        let args = vec![
            Arg::ShortFlag("q".to_string()),
            Arg::Positional(Expr::Literal(Value::String("search".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("out.txt".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("query"),
            Some(&Value::String("search".to_string()))
        );
        assert_eq!(
            tool_args.named.get("output"),
            Some(&Value::String("out.txt".to_string()))
        );
        assert!(tool_args.positional.is_empty());
    }

    #[tokio::test]
    async fn test_builtin_schema_no_positional_mapping() {
        // Builtins have map_positionals=false — positionals stay positional
        let schema = ToolSchema::new("echo", "")
            .param(ParamSchema::optional("args", "any", Value::Null, ""))
            .param(ParamSchema::optional("no_newline", "bool", Value::Bool(false), ""));
        // Note: no .with_positional_mapping() — this is a builtin
        let args = vec![
            Arg::Positional(Expr::Literal(Value::String("hello".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("world".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        // Positionals should NOT be consumed as named params
        assert_eq!(
            tool_args.positional,
            vec![
                Value::String("hello".to_string()),
                Value::String("world".to_string()),
            ]
        );
        assert!(!tool_args.named.contains_key("args"));
    }

    #[tokio::test]
    async fn test_short_flag_with_alias_consumes_value() {
        // `-n 5` where `-n` is aliased to `lines` (type: int)
        // Should produce named: {"lines": 5}, not flags: {"n"} + positional: [5]
        let schema = ToolSchema::new("head", "Output first part of files")
            .param(ParamSchema::optional("lines", "int", Value::Int(10), "Number of lines")
                .with_aliases(["-n"]));
        let args = vec![
            Arg::ShortFlag("n".to_string()),
            Arg::Positional(Expr::Literal(Value::Int(5))),
            Arg::Positional(Expr::Literal(Value::String("/tmp/file.txt".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.flags.is_empty(), "no boolean flags: {:?}", tool_args.flags);
        assert_eq!(tool_args.named.get("lines"), Some(&Value::Int(5)), "should resolve alias to canonical name");
        assert_eq!(tool_args.positional, vec![Value::String("/tmp/file.txt".to_string())]);
    }

    // === GH #188: divergences the pre-unification sync twin couldn't handle ===
    //
    // The old `scheduler::pipeline::build_tool_args` hand-rolled its own
    // flag/positional binder that never supported glued short-flag values or
    // `consumes`/`repeatable` accumulation (see the removed comment that used
    // to sit on the `LongFlag` arm). Scatter/gather's own schemas never
    // exercised these (scalar flags only), so the gap was real but
    // un-triggerable in production — these tests pin the now-shared
    // `kernel::bind_tool_args` behavior through the reduced sync entry point
    // so the two binders can't quietly drift apart on it again.

    #[tokio::test]
    async fn test_glued_short_flag_value_now_binds() {
        // `-f1` (`cut -f1`-shaped): before #188 this fell to the "combined
        // short flags" arm and produced two bogus bool flags ("f", "1")
        // instead of resolving the declared value-flag's glued value.
        let schema = ToolSchema::new("cut", "")
            .param(ParamSchema::optional("fields", "string", Value::Null, "").with_aliases(["-f"]));
        let args = vec![Arg::ShortFlag("f1".to_string())];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert!(tool_args.flags.is_empty(), "no bogus bool flags: {:?}", tool_args.flags);
        assert_eq!(tool_args.named.get("fields"), Some(&Value::String("1".to_string())));
    }

    #[tokio::test]
    async fn test_repeatable_flag_now_accumulates() {
        // `-e A -e B`: before #188 the sync twin's value-flag path always
        // overwrote `named[canonical]`, silently keeping only the last
        // occurrence ("B"). The shared core accumulates both, matching
        // `Kernel::build_args_async`.
        let schema = ToolSchema::new("sed", "")
            .param(ParamSchema::optional("expression", "string", Value::Null, "")
                .with_aliases(["-e"])
                .with_repeatable(true));
        let args = vec![
            Arg::ShortFlag("e".to_string()),
            Arg::Positional(Expr::Literal(Value::String("A".to_string()))),
            Arg::ShortFlag("e".to_string()),
            Arg::Positional(Expr::Literal(Value::String("B".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("expression"),
            Some(&Value::Json(serde_json::json!(["A", "B"]))),
            "both occurrences must survive, not just the last: {:?}",
            tool_args.named
        );
    }

    #[tokio::test]
    async fn test_multi_consume_flag_now_accumulates() {
        // `--arg NAME VAL` (jq-shaped, `consumes == 2`): before #188 the sync
        // twin only ever consumed a single positional per flag occurrence,
        // so a `consumes: 2` param was unsupported. The shared core
        // recognizes it and accumulates array-of-arrays occurrences.
        let schema = ToolSchema::new("jq", "")
            .param(ParamSchema::optional("arg", "any", Value::Null, "").consumes(2));
        let args = vec![
            Arg::LongFlag("arg".to_string()),
            Arg::Positional(Expr::Literal(Value::String("name".to_string()))),
            Arg::Positional(Expr::Literal(Value::String("val".to_string()))),
        ];
        let ctx = make_minimal_ctx();

        let tool_args = build_tool_args(&args, &ctx, Some(&schema)).await.expect("build_tool_args");

        assert_eq!(
            tool_args.named.get("arg"),
            Some(&Value::Json(serde_json::json!([["name", "val"]]))),
            "got: {:?}",
            tool_args.named
        );
        assert!(tool_args.positional.is_empty());
    }

    // === Redirect Execution Tests ===

    #[tokio::test]
    async fn test_merge_stderr_redirect() {
        // Test that 2>&1 merges stderr into stdout
        let result = ExecResult::from_output(0, "stdout content", "stderr content");

        let redirects = vec![Redirect {
            kind: RedirectKind::MergeStderr,
            target: Expr::Literal(Value::Null),
        }];

        let mut ctx = make_minimal_ctx();
        let result = open_and_apply(result, &redirects, &mut ctx).await;

        assert_eq!(&*result.text_out(), "stdout contentstderr content");
        assert!(result.err.is_empty());
    }

    #[tokio::test]
    async fn test_merge_stderr_with_empty_stderr() {
        // Test that 2>&1 handles empty stderr gracefully
        let result = ExecResult::from_output(0, "stdout only", "");

        let redirects = vec![Redirect {
            kind: RedirectKind::MergeStderr,
            target: Expr::Literal(Value::Null),
        }];

        let mut ctx = make_minimal_ctx();
        let result = open_and_apply(result, &redirects, &mut ctx).await;

        assert_eq!(&*result.text_out(), "stdout only");
        assert!(result.err.is_empty());
    }

    #[tokio::test]
    async fn test_merge_stderr_order_matters() {
        // Test redirect ordering: 2>&1 > file means:
        // 1. First merge stderr into stdout
        // 2. Then write stdout to file (leaving both empty for piping)
        // This verifies left-to-right processing
        let result = ExecResult::from_output(0, "stdout\n", "stderr\n");

        // Just 2>&1 - should merge
        let redirects = vec![Redirect {
            kind: RedirectKind::MergeStderr,
            target: Expr::Literal(Value::Null),
        }];

        let mut ctx = make_minimal_ctx();
        let result = open_and_apply(result, &redirects, &mut ctx).await;

        assert_eq!(&*result.text_out(), "stdout\nstderr\n");
        assert!(result.err.is_empty());
    }

    #[tokio::test]
    async fn test_redirect_with_command_execution() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // echo "hello" with 2>&1 redirect
        let cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("hello".to_string())))],
            redirects: vec![Redirect {
                kind: RedirectKind::MergeStderr,
                target: Expr::Literal(Value::Null),
            }],
        };

        let result = runner.run(&stages([cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok());
        // echo produces no stderr, so this just validates the redirect doesn't break anything
        assert!(result.text_out().contains("hello"));
    }

    #[tokio::test]
    async fn test_merge_stderr_in_pipeline() {
        let (runner, mut ctx, dispatcher) = make_runner_and_ctx().await;

        // echo "output" 2>&1 | grep "output"
        // The 2>&1 should be applied to echo's result, then piped to grep
        let echo_cmd = Command {
            name: "echo".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("output".to_string())))],
            redirects: vec![Redirect {
                kind: RedirectKind::MergeStderr,
                target: Expr::Literal(Value::Null),
            }],
        };
        let grep_cmd = Command {
            name: "grep".to_string(),
            args: vec![Arg::Positional(Expr::Literal(Value::String("output".to_string())))],
            redirects: vec![],
        };

        let result = runner.run(&stages([echo_cmd, grep_cmd]), &mut ctx, &dispatcher).await;
        assert!(result.ok(), "result failed: code={}, err={}", result.code, result.err);
        assert!(result.text_out().contains("output"));
    }

    // === Item 6: `&>` (RedirectKind::Both) streams structured output ===
    //
    // `>`/`>>` already stream a command's structured `OutputData` straight to
    // a byte buffer via `take_output_for_stream`/`write_canonical` instead of
    // building the whole `to_canonical_string()` `String` first. `&>` used to
    // skip that path entirely (`result.text_out().into_owned().into_bytes()`,
    // which forces the full-string materialization). These tests lock in that
    // `&>` now takes the same streaming path and — since the file bytes are
    // the only thing observable from outside — that it produces byte-for-byte
    // the same content the old materialize-first code did.

    fn big_table_output(rows: usize) -> crate::interpreter::OutputData {
        use crate::interpreter::OutputNode;
        let headers = vec!["id".to_string(), "name".to_string()];
        let nodes: Vec<OutputNode> = (0..rows)
            .map(|i| OutputNode::new(i.to_string()).with_cells(vec![format!("row-{i}")]))
            .collect();
        crate::interpreter::OutputData::table(headers, nodes)
    }

    #[tokio::test]
    async fn test_both_redirect_streams_structured_output_to_file() {
        // A result with structured `.output` and empty `.out` — exactly the
        // shape `take_output_for_stream` requires, and the shape a real
        // builtin (e.g. `ls`, `find`) hands back before `--json`/materialize
        // ever runs.
        let output = big_table_output(50);
        let expected_stdout = output.to_canonical_string();
        let mut result = ExecResult::with_output(output);
        result.err = "warning: heads up\n".to_string();

        let redirects = vec![Redirect {
            kind: RedirectKind::Both,
            target: Expr::Literal(Value::String("/out.txt".to_string())),
        }];
        let mut ctx = make_minimal_ctx();
        let result = open_and_apply(result, &redirects, &mut ctx).await;

        // Both streams went to the file: stdout (incl. the sideband) and
        // stderr are both dropped from the in-memory result.
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "");
        assert!(result.err.is_empty());
        assert!(!result.has_output());

        let written = ctx.backend.read(Path::new("/out.txt"), None).await.expect("file written");
        let written = String::from_utf8(written).expect("valid utf8");
        // Byte-for-byte the same as the pre-refactor path would have produced:
        // the table's canonical string, followed by stderr, with nothing lost
        // or reordered by streaming it through `write_canonical` instead.
        assert_eq!(written, format!("{expected_stdout}warning: heads up\n"));
    }

    #[tokio::test]
    async fn test_both_redirect_streams_large_structured_output_intact() {
        // A much bigger table than any single test needs to *pass*, but large
        // enough that a regression re-introducing a size-limited or
        // truncating path (rather than genuinely streaming) would be caught:
        // every row must survive the round-trip through `&>`.
        let rows = 5_000;
        let output = big_table_output(rows);
        let expected_stdout = output.to_canonical_string();
        let result = ExecResult::with_output(output);

        let redirects = vec![Redirect {
            kind: RedirectKind::Both,
            target: Expr::Literal(Value::String("/big.txt".to_string())),
        }];
        let mut ctx = make_minimal_ctx();
        let result = open_and_apply(result, &redirects, &mut ctx).await;
        assert!(result.ok());

        let written = ctx.backend.read(Path::new("/big.txt"), None).await.expect("file written");
        let written = String::from_utf8(written).expect("valid utf8");
        assert_eq!(written, expected_stdout);
        assert!(written.contains("row-0"));
        assert!(written.contains(&format!("row-{}", rows - 1)));
    }

    #[tokio::test]
    async fn test_both_redirect_still_writes_binary_stdout_raw() {
        // Unchanged branch (`out_bytes()`), covered here so the refactor
        // can't accidentally regress the binary path while touching the
        // structured-output branch next to it.
        let result = ExecResult::success_text_or_bytes(vec![0xff, 0x00, 0xfe, b'x']);
        let redirects = vec![Redirect {
            kind: RedirectKind::Both,
            target: Expr::Literal(Value::String("/bin.out".to_string())),
        }];
        let mut ctx = make_minimal_ctx();
        let result = open_and_apply(result, &redirects, &mut ctx).await;
        assert!(result.ok());

        let written = ctx.backend.read(Path::new("/bin.out"), None).await.expect("file written");
        assert_eq!(written, vec![0xff, 0x00, 0xfe, b'x']);
    }
}
