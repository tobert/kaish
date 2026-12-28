//! kaish CLI entry point.
//!
//! Usage:
//!   kaish                      # Interactive REPL
//!   kaish -c `<command>`       # Execute command and exit
//!   kaish --plan `<command>`   # Print what it would run, as JSON
//!   kaish --plan-file `<path>` # Same, reading the source from a file
//!   kaish --validate `<path>`  # Validate a script file (or `-` for stdin)
//!   kaish --validate -e `<cmd>`# Validate inline code
//!   kaish script.kai           # Run a script

use std::env;
use std::io::{IsTerminal, Read, Write};
use std::process::ExitCode;

use anyhow::{Context, Result};
use kaish_kernel::{pipe_stream_default, PipeReader};
use tokio_util::sync::CancellationToken;
use tracing_subscriber::{fmt, prelude::*, EnvFilter};

/// Bridge an open process stdin into the kernel as a **lazy** pipe so a
/// top-level command that reads stdin (`sort`, `cut`, `wc`) consumes it —
/// `printf '…' | kaish -c sort` — without forcing input to be read before
/// execution.
///
/// Returns `None` when stdin is a TTY: we don't seed a pipe whose background
/// read would block on the terminal (and could raise `SIGTTIN`); a TTY isn't a
/// piped-input source in `-c`/script mode. Otherwise spawns a **detached** OS
/// thread that copies process stdin → the pipe writer. The kernel drains the
/// reader only if a command actually reads stdin, so a command that doesn't
/// (`echo`) returns immediately even when stdin is an open pipe that never
/// sends EOF (`sleep 10 | kaish -c 'echo hi'`). The thread is abandoned at
/// process exit, so a read parked on such a pipe never delays shutdown — and
/// because the copy is byte-clean, binary stdin survives losslessly.
fn spawn_stdin_bridge(handle: tokio::runtime::Handle) -> Option<PipeReader> {
    let stdin = std::io::stdin();
    if stdin.is_terminal() {
        return None;
    }
    let (mut writer, reader) = pipe_stream_default();
    let spawned = std::thread::Builder::new()
        .name("kaish-stdin-bridge".to_string())
        .spawn(move || {
            use tokio::io::AsyncWriteExt;
            let mut buf = [0u8; 64 * 1024];
            let mut lock = stdin.lock();
            loop {
                match lock.read(&mut buf) {
                    Ok(0) => break, // EOF: dropping `writer` signals EOF to the reader.
                    Ok(n) => {
                        // `write_all`, NOT `write_bytes`: the latter is a single
                        // `poll_write` that writes at most the pipe's free space
                        // (≤64 KiB) and returns a short count, so ignoring it
                        // silently truncates any input larger than one buffer.
                        // `write_all` loops until every byte lands (or the reader
                        // is dropped → BrokenPipe, meaning the command never read
                        // stdin, so we stop — nothing more to deliver).
                        if handle.block_on(writer.write_all(&buf[..n])).is_err() {
                            return;
                        }
                    }
                    Err(e) if e.kind() == std::io::ErrorKind::Interrupted => continue,
                    Err(_) => return, // read error: stop; reader sees EOF on drop.
                }
            }
        });
    match spawned {
        Ok(_) => Some(reader),
        Err(e) => {
            // Couldn't spawn the bridge: drop the pipe and run without stdin
            // rather than hang. Loud, not silent.
            eprintln!("kaish: could not spawn stdin reader: {e}; running without stdin");
            None
        }
    }
}

/// Exit code when the reader of stdout or stderr went away: 128 + SIGPIPE,
/// what a shell killed by the closed pipe reports.
const BROKEN_PIPE: i64 = 141;

/// Print one statement's streams, flushing so an error surfaces here and not
/// at process exit. The `Err` names the stream.
fn write_result(
    result: &kaish_kernel::interpreter::ExecResult,
) -> std::result::Result<(), (&'static str, std::io::Error)> {
    // Binary stdout goes out byte-for-byte; `text_out` would lossy-decode it.
    let text;
    let stdout_bytes = match result.out_bytes() {
        Some(bytes) => bytes,
        None => {
            text = result.text_out();
            text.as_bytes()
        }
    };
    if !stdout_bytes.is_empty() {
        let mut stdout = std::io::stdout().lock();
        stdout
            .write_all(stdout_bytes)
            .and_then(|()| stdout.flush())
            .map_err(|e| ("stdout", e))?;
    }
    if !result.err.is_empty() {
        std::io::stderr().write_all(result.err.as_bytes()).map_err(|e| ("stderr", e))?;
    }
    Ok(())
}

/// Execute `source` non-interactively, printing each statement's output as it
/// completes, with a lazily-bridged process stdin (see [`spawn_stdin_bridge`]).
///
/// A failed write cancels the rest of the run. A closed reader gives
/// [`BROKEN_PIPE`]; any other write error is returned.
fn execute_noninteractive(
    rt: &tokio::runtime::Runtime,
    client: &kaish_client::EmbeddedClient,
    source: &str,
    opts: kaish_kernel::ExecuteOptions,
) -> Result<kaish_kernel::interpreter::ExecResult> {
    let cancel = CancellationToken::new();
    let opts = opts.with_cancel_token(cancel.clone());
    let mut write_error = None;
    let mut on_output = |r: &kaish_kernel::interpreter::ExecResult| {
        if write_error.is_some() {
            return;
        }
        if let Err(error) = write_result(r) {
            write_error = Some(error);
            cancel.cancel();
        }
    };
    let result = match spawn_stdin_bridge(rt.handle().clone()) {
        Some(reader) => rt.block_on(client.execute_with_pipe_stdin_streaming(
            source,
            opts,
            reader,
            &mut on_output,
        )),
        None => rt.block_on(client.execute_with_options_streaming(source, opts, &mut on_output)),
    };
    match write_error {
        None => {}
        Some((_, error)) if error.kind() == std::io::ErrorKind::BrokenPipe => {
            return Ok(kaish_kernel::interpreter::ExecResult::success("").with_code(BROKEN_PIPE));
        }
        Some((stream, error)) => anyhow::bail!("kaish: cannot write {stream}: {error}"),
    }
    // No generic context here. `execution failed` named the phase and
    // nothing else, and as the outermost context it became the headline —
    // displacing the one line that says what to fix. The kernel's own
    // diagnostic leads instead; callers print it directly, the way a
    // parse diagnostic is printed above.
    result.map_err(anyhow::Error::from)
}

fn main() -> ExitCode {
    // Initialize tracing (respects RUST_LOG env var) on the process's original
    // thread, before we hand off to the sized driver thread below.
    tracing_subscriber::registry()
        .with(fmt::layer())
        .with(EnvFilter::from_default_env())
        .init();

    // Drive the whole REPL on a thread sized to `RECOMMENDED_STACK_SIZE`. The
    // interpreter recurses on the native stack (command substitution, shell
    // functions, `.kai` scripts) and its foreground work runs on the
    // `block_on` thread — the OS-default main-thread stack (~8 MB) overflows a
    // deep recursion in debug *before* the depth guard's cap trips, defeating
    // it. Worker threads are sized via `build_runtime`; this covers the driver
    // (GH #46/#47).
    let spawned = std::thread::Builder::new()
        .name("kaish".to_string())
        .stack_size(kaish_kernel::RECOMMENDED_STACK_SIZE)
        .spawn(run);
    let joined = match spawned {
        Ok(handle) => handle.join(),
        Err(e) => {
            eprintln!("Error: could not spawn kaish driver thread: {e}");
            return ExitCode::FAILURE;
        }
    };
    match joined {
        Ok(Ok(code)) => code,
        Ok(Err(e)) => {
            eprintln!("Error: {e:?}");
            ExitCode::FAILURE
        }
        Err(_) => {
            eprintln!("Error: kaish driver thread panicked");
            ExitCode::FAILURE
        }
    }
}

fn run() -> Result<ExitCode> {
    let args: Vec<String> = env::args().collect();

    // Handle `--validate` before the global `--overlay` filter so an `-e`
    // expression or filename literally equal to `--overlay` is never stripped.
    // Validation runs no commands and touches only the host file passed to it,
    // so `--overlay` is irrelevant here.
    if args.get(1).map(String::as_str) == Some("--validate") {
        let validate_args: Vec<&str> = args.iter().skip(2).map(String::as_str).collect();
        return Ok(run_validate(&validate_args));
    }

    // Skip argv[0]: every arm below matches on the first real argument.
    // Extract --overlay (can appear anywhere before positionals).
    let overlay = args.iter().skip(1).any(|a| a == "--overlay");
    let rest: Vec<&str> = args
        .iter()
        .skip(1)
        .filter(|a| *a != "--overlay")
        .map(|a| a.as_str())
        .collect();

    // Parse arguments
    match rest.first().copied() {
        None => {
            // No args: interactive REPL
            let config = kaish_repl::interactive_config().with_overlay(overlay);
            kaish_repl::run_interactive(config, overlay)?;
            Ok(ExitCode::SUCCESS)
        }

        Some("--help" | "-h") => {
            print_help();
            Ok(ExitCode::SUCCESS)
        }

        Some("--version" | "-V") => {
            println!("kaish {} ({} {})",
                     env!("CARGO_PKG_VERSION"),
                     env!("KAISH_GIT_HASH"),
                     env!("KAISH_BUILD_DATE"));
            Ok(ExitCode::SUCCESS)
        }

        Some("-c") => {
            let cmd = rest.get(1).copied()
                .context("-c requires a command argument")?;
            run_command(cmd, overlay)
        }

        Some("--plan") => {
            // A missing source is reported the same way a broken one is. The
            // contract is that stdout is always a JSON object, and "except
            // when you called it wrong" is exactly the case a caller would
            // not have written a branch for.
            Ok(print_plan(rest.get(1).copied().map(str::to_string)))
        }

        Some("--plan-file") => {
            // Reading the source from a file keeps it out of argv, which
            // matters when the thing being analyzed is a whole script rather
            // than a line: argv is capped, and a caller measuring real traffic
            // should not have to shell-quote it to ask a question about it.
            Ok(match rest.get(1).copied() {
                Some(path) => match read_plan_source(path) {
                    Ok(source) => print_plan(Some(source)),
                    Err(e) => print_plan_error(&format!("cannot read {path}: {e}")),
                },
                None => print_plan_error(
                    "--plan-file requires a path: kaish --plan-file <path>, or - for stdin",
                ),
            })
        }

        Some("--validate") => Ok(run_validate(&rest[1..])),

        Some(path) if !path.starts_with('-') => {
            // Treat as script file
            run_script(path, overlay)
        }

        Some(unknown) => {
            eprintln!("Unknown option: {unknown}");
            eprintln!("Run 'kaish --help' for usage.");
            Ok(ExitCode::FAILURE)
        }
    }
}

/// Print `source`'s statement plans as JSON and exit — command analysis for
/// a consumer that is not written in Rust.
///
/// Nothing executes and no kernel is built. `plan_program` is a pure function
/// of the source text, and the validation pass builds only a registry of the
/// compiled-in builtins to read their schemas, so this still touches no
/// filesystem and needs no capability. `--overlay` is therefore irrelevant
/// here and is ignored.
///
/// The output is always a JSON object, so a caller parses one shape whatever
/// happened: `{"statements": [...]}` and exit 0, or `{"errors": [...]}` and
/// exit 2 — the same usage-error code a builtin returns for bad argv.
///
/// "Always" includes being called with no source at all: a caller that got
/// prose on stderr and an empty stdout for that one case would need a branch
/// it had no reason to write. An error carries `start`/`end` only when it
/// refers to a position in the source.
fn print_plan(source: Option<String>) -> ExitCode {
    let Some(source) = source else {
        return print_plan_error(
            "--plan requires a command argument: kaish --plan '<command>'",
        );
    };
    match kaish_kernel::plan_program(&source) {
        Ok(statements) => {
            // A plan that parses can still be a program the kernel refuses.
            // Reporting it as a clean plan makes the dry run worse than
            // useless — the caller commits to a command that cannot run.
            let (refusals, warnings) = plan_validation_issues(&source);
            if !refusals.is_empty() {
                return print_plan_errors(refusals);
            }
            // A plan the kernel will run can still hold a statement the
            // runtime refuses — `[[ "abc" -eq 1 ]]` faults with exit 2. That
            // is not a refusal of the program, so it cannot join `errors`
            // without calling a runnable plan unrunnable; it rides its own
            // field, present only when there is something to say.
            let mut doc = serde_json::json!({
                "statements": statements,
                "kaish_version": kaish_kernel::KAISH_VERSION,
                "kaish_git_hash": kaish_kernel::KAISH_GIT_HASH,
                "kaish_build_date": kaish_kernel::KAISH_BUILD_DATE,
            });
            if !warnings.is_empty()
                && let Some(object) = doc.as_object_mut()
            {
                object.insert("warnings".into(), serde_json::Value::Array(warnings));
            }
            println!("{doc}");
            ExitCode::SUCCESS
        }
        Err(errors) => print_plan_errors(
            errors
                .iter()
                .map(|e| {
                    serde_json::json!({
                        "message": e.message,
                        "start": e.span.start,
                        "end": e.span.end,
                    })
                })
                .collect(),
        ),
    }
}

/// The validator's errors and plan-worthy warnings for `source`, as plan
/// JSON objects.
///
/// Errors and warnings come back together because they come from one
/// validation pass — asking twice re-parsed the source and rebuilt the
/// builtin registry for the second answer.
///
/// Errors are what the kernel refuses, so they and only they become
/// `errors`; anything else there would report a plan as unrunnable that the
/// kernel would have run. Warnings are filtered by
/// `IssueCode::surfaces_in_plan` rather than by severity: the bar is "this
/// statement will run and will fail", not "the validator had a thought".
/// `UndefinedCommand` fires on every external command and must not reach a
/// plan.
///
/// A source that does not parse returns nothing — the caller is already
/// reporting the parse failure.
fn plan_validation_issues(source: &str) -> (Vec<serde_json::Value>, Vec<serde_json::Value>) {
    use kaish_kernel::validator::Severity;

    let Ok(issues) = kaish_kernel::validator::validate_program(source) else {
        return (Vec::new(), Vec::new());
    };
    let mut errors = Vec::new();
    let mut warnings = Vec::new();
    for issue in &issues {
        match issue.severity {
            Severity::Error => errors.push(plan_issue_json(issue)),
            _ if issue.code.surfaces_in_plan() => warnings.push(plan_issue_json(issue)),
            _ => {}
        }
    }
    (errors, warnings)
}

/// One validation issue as a plan JSON object.
///
/// `code` is always present. `IssueCode`'s docs tell an embedder to route on
/// the code rather than on message text, and with warnings and errors in one
/// document it is the only field that separates "this will fault" from
/// anything else.
fn plan_issue_json(issue: &kaish_kernel::validator::ValidationIssue) -> serde_json::Value {
    let mut object = serde_json::Map::new();
    object.insert("code".into(), issue.code.code().into());
    object.insert("message".into(), issue.message.clone().into());
    if let Some(span) = &issue.span {
        object.insert("start".into(), span.start.into());
        object.insert("end".into(), span.end.into());
    }
    // The suggestion is the fix the caller acts on; dropping it here would
    // hand back a refusal with no way forward.
    if let Some(suggestion) = &issue.suggestion {
        object.insert("suggestion".into(), suggestion.clone().into());
    }
    serde_json::Value::Object(object)
}

/// Emit the `{"errors": [...]}` document and the rejection exit code.
fn print_plan_errors(errors: Vec<serde_json::Value>) -> ExitCode {
    let doc = serde_json::json!({
        "errors": errors,
        "kaish_version": kaish_kernel::KAISH_VERSION,
        "kaish_git_hash": kaish_kernel::KAISH_GIT_HASH,
        "kaish_build_date": kaish_kernel::KAISH_BUILD_DATE,
    });
    println!("{doc}");
    // 2 is the usage/parse code, matching a builtin's argv rejection.
    ExitCode::from(REJECTED)
}

/// Report a plan failure that has no position in a source — a missing
/// argument, or a file that could not be read. Same shape and same exit code
/// as a parse failure, because a caller branches on the shape, not on which
/// of our internal paths produced it.
fn print_plan_error(message: &str) -> ExitCode {
    let doc = serde_json::json!({
        "errors": [{ "message": message }],
        "kaish_version": kaish_kernel::KAISH_VERSION,
        "kaish_git_hash": kaish_kernel::KAISH_GIT_HASH,
        "kaish_build_date": kaish_kernel::KAISH_BUILD_DATE,
    });
    println!("{doc}");
    ExitCode::from(REJECTED)
}

/// Read plan source from `path`, or from stdin when `path` is `-`.
fn read_plan_source(path: &str) -> std::io::Result<String> {
    if path == "-" {
        let mut source = String::new();
        std::io::stdin().read_to_string(&mut source)?;
        return Ok(source);
    }
    std::fs::read_to_string(path)
}

/// Blank out a leading `#!` shebang line while preserving 1-based line numbers.
fn strip_shebang(source: String) -> String {
    if source.starts_with("#!") {
        match source.find('\n') {
            Some(idx) => format!("\n{}", &source[idx + 1..]),
            None => String::new(),
        }
    } else {
        source
    }
}

/// Validate a host script file, stdin (`-`), or `-e <expr>` without executing.
///
/// Exits `0` when valid, `1` on validation errors, and `2` on parse, usage,
/// or file-read errors (matching `--plan-file` for CLI rejections).
fn run_validate(args: &[&str]) -> ExitCode {
    use kaish_kernel::validator::Severity;

    let mut quiet = false;
    let mut show_warnings = false;
    let mut expr: Option<&str> = None;
    let mut path: Option<&str> = None;
    let mut past_options = false;

    let mut idx = 0;
    while idx < args.len() {
        let arg = args[idx];
        if !past_options {
            match arg {
                "--" => {
                    past_options = true;
                    idx += 1;
                    continue;
                }
                "-q" | "--quiet" => {
                    quiet = true;
                    idx += 1;
                    continue;
                }
                "-w" | "--warnings" => {
                    show_warnings = true;
                    idx += 1;
                    continue;
                }
                "-e" | "--expr" => {
                    if expr.is_some() {
                        if !quiet {
                            eprintln!("kaish --validate: -e may only be passed once");
                        }
                        return ExitCode::from(REJECTED);
                    }
                    idx += 1;
                    match args.get(idx).copied() {
                        Some(value) => expr = Some(value),
                        None => {
                            if !quiet {
                                eprintln!("kaish --validate: -e requires an expression");
                            }
                            return ExitCode::from(REJECTED);
                        }
                    }
                    idx += 1;
                    continue;
                }
                other if other.starts_with('-') && other != "-" => {
                    if !quiet {
                        eprintln!("kaish --validate: unknown option: {other}");
                    }
                    return ExitCode::from(REJECTED);
                }
                _ => {}
            }
        }
        if path.is_some() {
            if !quiet {
                eprintln!("kaish --validate: expected one path, got extra operand: {arg}");
            }
            return ExitCode::from(REJECTED);
        }
        path = Some(arg);
        idx += 1;
    }

    let (source, label) = match (expr, path) {
        (Some(code), None) => (code.to_string(), "<expr>".to_string()),
        (None, Some(file_path)) => match read_plan_source(file_path) {
            Ok(raw) => (
                strip_shebang(raw),
                if file_path == "-" {
                    "<stdin>".to_string()
                } else {
                    file_path.to_string()
                },
            ),
            Err(e) => {
                if !quiet {
                    eprintln!("kaish --validate: {file_path}: {e}");
                }
                return ExitCode::from(REJECTED);
            }
        },
        (Some(_), Some(_)) => {
            if !quiet {
                eprintln!("kaish --validate: pass either a path or -e <expr>, not both");
            }
            return ExitCode::from(REJECTED);
        }
        (None, None) => {
            if !quiet {
                eprintln!("kaish --validate: missing input (pass <path>, -, or -e '<command>')");
            }
            return ExitCode::from(REJECTED);
        }
    };

    let issues = match kaish_kernel::validator::validate_program(&source) {
        Ok(issues) => issues,
        Err(errors) => {
            if !quiet {
                for error in &errors {
                    eprintln!("{label}: {}", error.format(&source));
                }
            }
            return ExitCode::from(REJECTED);
        }
    };

    let (errors, warnings): (Vec<_>, Vec<_>) = issues
        .into_iter()
        .partition(|issue| issue.severity == Severity::Error);

    if quiet {
        return if errors.is_empty() {
            ExitCode::SUCCESS
        } else {
            ExitCode::FAILURE
        };
    }

    for error in &errors {
        eprintln!("{label}: {}", error.format(&source));
    }
    if show_warnings {
        for warning in &warnings {
            println!("{label}: {}", warning.format(&source));
        }
    }

    if errors.is_empty() {
        if warnings.is_empty() || !show_warnings {
            println!("{label}: valid");
        }
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    }
}

fn print_help() {
    println!(r#"会sh — kaish v{}

Usage:
  kaish                        Interactive REPL
  kaish -c <command>           Execute command and exit
  kaish --plan <command>       Print what it would run, as JSON, and exit
  kaish --plan-file <path>     Same, reading the source from a file or -
  kaish --validate <path>      Validate a script file (or - for stdin)
  kaish --validate -e <cmd>    Validate inline code without running it
  kaish <script.kai>           Run a script file

Options:
  --overlay                    Enable copy-on-write overlay mode (writes are
                               virtual; use kaish-vfs commit to apply them)
  -c <command>                 Execute command string and exit
  --plan <command>             Analyze without running: every command, its
                               redirects, the variables it reads and writes,
                               and each heredoc body with its byte offset.
                               A fully literal argument prints as
                               {{"literal": {{"text", "value"}}}}, where value
                               is the word the command receives; any other
                               argument prints as {{"plain": text}}.
                               Executes nothing and touches no filesystem.
                               Prints {{"statements": [...]}} and exits 0, or
                               {{"errors": [...]}} and exits 2 for a program
                               kaish would refuse to run, whether it failed to
                               parse or failed validation. A plan that will
                               run also carries {{"warnings": [...]}} when a
                               statement in it will fail anyway. Every issue
                               object carries a code. Both documents carry
                               kaish_version, kaish_git_hash, and
                               kaish_build_date at the top level, so a
                               caller can window results by build without
                               a separate kaish --version call.
  --plan-file <path>           Plan the source in <path>, or stdin for -. Keeps
                               a whole script out of argv, which is capped.
  --validate [-q] [-w] <path>  Validate a script without executing it. Pass -
                               for stdin or -e <command> for inline code.
                               Exits 0 when valid, 1 on validation errors,
                               2 on parse, usage, or file-read errors.
  -h, --help                   Show this help
  -V, --version                Show version

Examples:
  kaish                        # Start interactive REPL
  kaish --overlay              # REPL with virtual writes (overlay mode)
  kaish -c 'echo hello'       # Run a command
  kaish --overlay -c 'echo test > file.txt; kaish-vfs diff'
  kaish deploy.kai             # Run a deployment script
  kaish --plan 'rm -r build'   # See what it would run, without running it
  kaish --plan-file deploy.kai # Plan a script without running it
  kaish --validate deploy.kai  # Validate a script without running it
  kaish --validate -e 'break'  # Validate inline code
"#, env!("CARGO_PKG_VERSION"));
}

/// Run a script file.
fn run_script(path: &str, overlay: bool) -> Result<ExitCode> {
    use kaish_client::EmbeddedClient;
    use kaish_kernel::Kernel;

    // Read the script
    let source = std::fs::read_to_string(path)
        .with_context(|| format!("Failed to read script: {path}"))?;

    let source = strip_shebang(source);

    // A parse/lexer failure means nothing in the script would have run —
    // print its diagnostic directly and stop, before a kernel even exists,
    // rather than let `execute_noninteractive`'s `Err` reach `main` as an
    // execution-error wrapper.
    if let Some(diagnostic) = kaish_repl::format_parse_error(&source) {
        eprintln!("{diagnostic}");
        return Ok(ExitCode::from(REJECTED));
    }

    // Non-interactive: pipe stdout so command substitution captures output.
    // The streaming callback below still prints output for the user.
    let config = kaish_repl::noninteractive_config(overlay);
    let kernel = Kernel::new(config)
        .context("Failed to create kernel")?;

    let client = EmbeddedClient::new(kernel);

    let rt = kaish_repl::build_runtime()?;
    // Set $0 to the script path
    rt.block_on(client.kernel().set_positional(path, vec![]));
    // Forward any upstream W3C trace context (TRACEPARENT/TRACESTATE/BAGGAGE)
    // so e.g. `otel-cli exec -- kaish script.kai` traces across the boundary.
    let opts = kaish_repl::trace_options_from_env();
    let result = match execute_noninteractive(&rt, &client, &source, opts) {
        Ok(r) => r,
        Err(e) => {
            // Print the diagnostic itself, not an anyhow rendering of it:
            // `main` would prefix `Error:` and split the chain under
            // `Caused by:`, which is the noise this path exists to avoid.
            eprintln!("{e:#}");
            return Ok(if is_rejection(&e) {
                ExitCode::from(REJECTED)
            } else {
                ExitCode::FAILURE
            });
        }
    };

    if result.ok() {
        Ok(ExitCode::SUCCESS)
    } else {
        Ok(ExitCode::from(result.code as u8))
    }
}

/// The exit code for a program kaish refused to run.
///
/// A lex, parse, or validation failure means no statement executed. That is
/// the same class of mistake a builtin reports with 2 for bad argv, and
/// `kaish --plan` already exits 2 for it, so `-c` and a script file use 2 as
/// well. The alternative, 1, is a *result* in `grep`, `test`, `cmp`, and
/// `diff` — a caller branching on it cannot tell "found nothing" from "never
/// ran".
const REJECTED: u8 = 2;

/// True when the kernel refused the program outright rather than failing
/// partway through running it.
fn is_rejection(error: &anyhow::Error) -> bool {
    use kaish_client::ClientError;
    match error.downcast_ref::<ClientError>() {
        Some(ClientError::Kernel(kernel_error)) => kernel_error.is_rejected(),
        // Any other client error reached us after dispatch began, or never
        // reached the kernel at all; neither is a rejection.
        _ => false,
    }
}

/// Execute a command string and exit.
fn run_command(cmd: &str, overlay: bool) -> Result<ExitCode> {
    use kaish_client::EmbeddedClient;
    use kaish_kernel::Kernel;

    // A parse/lexer failure means nothing would have run — print its
    // diagnostic directly and stop, before a kernel even exists, rather
    // than let `execute_noninteractive`'s `Err` reach `main` as an
    // execution-error wrapper.
    if let Some(diagnostic) = kaish_repl::format_parse_error(cmd) {
        eprintln!("{diagnostic}");
        return Ok(ExitCode::from(REJECTED));
    }

    // Non-interactive: pipe stdout so command substitution captures output.
    // The streaming callback below still prints output for the user.
    let config = kaish_repl::noninteractive_config(overlay);
    let kernel = Kernel::new(config)
        .context("Failed to create kernel")?;

    let client = EmbeddedClient::new(kernel);

    let rt = kaish_repl::build_runtime()?;
    // Forward any upstream W3C trace context (TRACEPARENT/TRACESTATE/BAGGAGE)
    // so e.g. `otel-cli exec -- kaish -c '…'` traces across the boundary.
    let opts = kaish_repl::trace_options_from_env();
    let result = match execute_noninteractive(&rt, &client, cmd, opts) {
        Ok(r) => r,
        Err(e) => {
            // See `run_script`: the diagnostic is the message, printed as-is.
            eprintln!("{e:#}");
            return Ok(if is_rejection(&e) {
                ExitCode::from(REJECTED)
            } else {
                ExitCode::FAILURE
            });
        }
    };

    if result.ok() {
        Ok(ExitCode::SUCCESS)
    } else {
        Ok(ExitCode::from(result.code as u8))
    }
}
