//! tail — Output the last part of files.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};
use std::path::Path;

use crate::ast::Value;
use crate::interpreter::{ExecResult, OutputData, OutputNode};
use crate::tools::{exec_context, schema_from_clap, ExecContext, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};

/// Tail tool: output the last part of files or stdin.
pub struct Tail;

/// clap-derived argv layer for tail.
#[derive(Parser, Debug)]
#[command(name = "tail", about = "Output the last part of files")]
struct TailArgs {
    /// Number of lines to output (-n). Defaults to 10.
    /// `-n +3` prints from line 3 to the end. `-3` is short for `-n 3`.
    #[arg(short = 'n', long = "lines")]
    lines: Option<i64>,

    /// Number of bytes to output (-c), overrides lines
    #[arg(short = 'c', long = "bytes")]
    bytes: Option<i64>,

    /// Print each line as LINE:HASH:TEXT, numbered by its line in the file.
    /// `edit` takes LINE:HASH as an anchor. Needs exactly one FILE; not with -c.
    #[arg(long)]
    hashline: bool,

    #[command(flatten)]
    global: GlobalFlags,

    /// Files to read; reads stdin when none are given.
    paths: Vec<String>,
}

#[async_trait]
impl Tool for Tail {
    fn name(&self) -> &str {
        "tail"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &TailArgs::command(),
            "tail",
            "Output the last part of files",
            [
                ("Last 10 lines (default)", "tail file.txt"),
                ("Last 20 lines", "tail -n 20 log.txt"),
                ("From line 2 to the end", "tail -n +2 log.txt"),
                ("Last 1000 bytes", "tail -c 1000 file.txt"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    async fn execute(&self, mut args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        // Handle POSIX shorthand: tail -3 file → tail -n 3 file, only when
        // `-3` appeared before `--` (`tail -- -3` names a file `-3`).
        let before_double_dash = args.post_double_dash_start.is_none_or(|start| start > 0);
        if before_double_dash
            && let Some(Value::Int(n)) = args.positional.first()
            && *n < 0
        {
            let count = n.unsigned_abs() as i64;
            args.named.insert("lines".to_string(), Value::Int(count));
            args.named_raw.remove("lines");
            args.positional.remove(0);
            if let Some(start) = args.post_double_dash_start.as_mut() {
                *start = start.saturating_sub(1);
            }
            let old_raw = std::mem::take(&mut args.positional_raw);
            for (idx, raw) in old_raw {
                if let Some(shifted) = idx.checked_sub(1) {
                    args.positional_raw.insert(shifted, raw);
                }
            }
        }

        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("tail: {e}")),
        };
        let parsed = match TailArgs::try_parse_from(
            std::iter::once("tail".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("tail: {e}")),
        };
        parsed.global.apply(ctx);
        let wants_anchors = parsed.global.apply_hashline(parsed.hashline, ctx);

        // Collect all file paths, expanding globs
        let paths = match ctx.positional_paths(&args) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(1, format!("tail: {}", e)),
        };

        // Checks apply whenever --hashline is asked for; --json only wins the render.
        let hashline = parsed.hashline;
        if hashline {
            if parse_byte_spec(&args).is_some() {
                return super::hashline::flag("tail", "-c", "it counts bytes, not lines");
            }
            if paths.len() > 1 {
                return super::hashline::several_files("tail", paths.len());
            }
            if paths.is_empty() {
                return super::hashline::stdin("tail", "tail --hashline FILE");
            }
        }
        // Rows from one named file are file lines; stdin rows are not.
        let hasher = (wants_anchors && paths.len() == 1)
            .then(|| ctx.line_hasher.clone());

        // Multiple files: show each with header
        if paths.len() > 1 {
            return self.tail_files(ctx, &args, &paths).await;
        }

        // Byte mode (-c) resolved up front: it reads raw bytes so binary tails
        // to a Bytes result instead of being rejected or lossy-decoded.
        // `-c N` / `-c -N` (no sign or explicit negative) = last N bytes.
        // `-c +N` (leading `+` preserved as a String by the lexer) = from byte N
        // (1-based) to EOF — matching GNU tail semantics and mirroring how `-n +N`
        // works for lines. A bare `as usize` on a negative `Int` would wrap to
        // ~`usize::MAX` and silently emit the whole input, so we use
        // `i.unsigned_abs()` for the Int case.
        let byte_spec = parse_byte_spec(&args);

        if let Some((byte_count, from_start)) = byte_spec {
            let data: Vec<u8> = match paths.first() {
                Some(path) => {
                    let resolved = ctx.resolve_path(path);
                    match ctx
                        .backend
                        .read_with_purpose(
                            Path::new(&resolved),
                            None,
                            crate::backend::ReadPurpose::Content,
                        )
                        .await
                    {
                        Ok(d) => d,
                        Err(e) => return ExecResult::failure(1, format!("tail: {}: {}", path, e)),
                    }
                }
                None => match ctx.read_stdin_to_bytes().await {
                    Ok(d) => d.unwrap_or_default(),
                    Err(e) => return ExecResult::failure(1, format!("tail: {e}")),
                },
            };
            let start = if from_start {
                // `+N` is 1-based: byte 1 = index 0, byte N = index N-1.
                byte_count.saturating_sub(1).min(data.len())
            } else {
                // Last N bytes.
                data.len().saturating_sub(byte_count)
            };
            return ExecResult::success_text_or_bytes(data[start..].to_vec());
        }

        // Line mode: text input (a binary file/stream is a loud error).
        let input = match paths.first() {
            Some(path) => {
                let resolved = ctx.resolve_path(path);
                match ctx
                    .backend
                    .read_with_purpose(Path::new(&resolved), None, crate::backend::ReadPurpose::Content)
                    .await
                {
                    Ok(data) => match String::from_utf8(data) {
                        Ok(s) => s,
                        Err(_) => {
                            return ExecResult::failure(
                                1,
                                format!("tail: {}: invalid UTF-8", path),
                            )
                        }
                    },
                    Err(e) => return ExecResult::failure(1, format!("tail: {}: {}", path, e)),
                }
            }
            None => match ctx.read_stdin_to_text().await {
                Ok(s) => s.unwrap_or_default(),
                Err(e) => return ExecResult::failure(2, format!("tail: {e}")),
            },
        };

        // Line mode: `-n N` = last N lines; `-n +N` = from line N (1-based).
        let (count, from_start) = parse_line_spec(&args);

        // Only the last `count` lines end up in the output, but every line
        // must still be seen to find that tail — so a large file makes this
        // collection itself the expensive O(n) pass. Collect via a
        // checkpointed loop rather than `.lines().collect()` so a script
        // timeout can stop it.
        let mut all_lines: Vec<&str> = Vec::new();
        for line in kaish_types::hashline::lines(&input) {
            if ctx.checkpoint().await.is_err() {
                return kaish_tool_api::Interrupted.result("tail");
            }
            all_lines.push(line);
        }
        let total = all_lines.len();
        let skip_count = if from_start {
            // From line N: skip the first N-1 lines (`+1` = whole input).
            count.saturating_sub(1).min(total)
        } else {
            total.saturating_sub(count)
        };
        let output_lines: Vec<&str> = all_lines.into_iter().skip(skip_count).collect();

        if output_lines.is_empty() {
            ExecResult::with_output(OutputData::new())
        } else {
            // The anchor is the line's position in the FILE, not among the
            // rows `tail` emitted — `skip_count` is what makes the difference.
            let nodes: Vec<OutputNode> =
                super::file_line_rows(&output_lines, skip_count as u64 + 1, hasher.as_ref());

            let output_data = OutputData::table(vec!["TEXT".to_string()], nodes);
            ExecResult::with_output_and_text(output_data, format!("{}\n", output_lines.join("\n")))
        }
    }
}

/// Resolve the `-n` line spec into `(count, from_start)`. `-n +N` (lexed as a
/// String with a leading `+`) means "from line N" (1-based); plain `-n N` and
/// the explicit `-n -N` both mean "last N". A bare `parse()` would silently drop
/// the `+` and conflate the first two; a bare `as usize` on a negative `Int`
/// wraps to ~`usize::MAX` and silently emits the whole input.
fn parse_line_spec(args: &ToolArgs) -> (usize, bool) {
    match args.get("lines", usize::MAX) {
        Some(Value::String(s)) if s.starts_with('+') => {
            (s[1..].parse().unwrap_or(1), true)
        }
        Some(Value::Int(i)) => (i.unsigned_abs() as usize, false),
        // A leading `-` is the explicit "from the end" sign (same as no sign).
        Some(Value::String(s)) => (s.trim_start_matches('-').parse().unwrap_or(10), false),
        _ => (10, false),
    }
}

/// Resolve the `-c` byte spec into `Some((count, from_start))`, or `None` if
/// `-c` was not supplied. `-c +N` (lexed as String `"+N"`) means "from byte N"
/// (1-based, GNU tail semantics); plain `-c N` and `-c -N` both mean "last N
/// bytes". Returns `None` when `-c` is absent so the caller can fall through to
/// line mode.
fn parse_byte_spec(args: &ToolArgs) -> Option<(usize, bool)> {
    match args.get("bytes", usize::MAX) {
        Some(Value::String(s)) if s.starts_with('+') => {
            Some((s[1..].parse().unwrap_or(1), true))
        }
        Some(Value::Int(i)) => Some((i.unsigned_abs() as usize, false)),
        // A leading `-` is the explicit "from the end" sign (same as no sign).
        Some(Value::String(s)) => Some((s.trim_start_matches('-').parse().unwrap_or(0), false)),
        _ => None,
    }
}

impl Tail {
    /// Tail for multiple files: show each with `==> filename <==` header.
    async fn tail_files(&self, ctx: &mut ExecContext, args: &ToolArgs, paths: &[String]) -> ExecResult {
        let (count, from_start) = parse_line_spec(args);

        let mut output = String::new();
        let multi = paths.len() > 1;
        let mut errors = String::new();
        let mut printed_header = false;

        for path in paths.iter() {
            let resolved = ctx.resolve_path(path);

            match ctx
                .backend
                .read_with_purpose(
                    std::path::Path::new(&resolved),
                    None,
                    crate::backend::ReadPurpose::Content,
                )
                .await
            {
                Ok(data) => match String::from_utf8(data) {
                    Ok(content) => {
                        if multi {
                            if printed_header { output.push('\n'); }
                            printed_header = true;
                            output.push_str(&format!("==> {} <==\n", path));
                        }
                        let mut all_lines: Vec<&str> = Vec::new();
                        for line in content.lines() {
                            if ctx.checkpoint().await.is_err() {
                                return kaish_tool_api::Interrupted.result("tail");
                            }
                            all_lines.push(line);
                        }
                        let skip = if from_start {
                            count.saturating_sub(1).min(all_lines.len())
                        } else {
                            all_lines.len().saturating_sub(count)
                        };
                        let tail: Vec<&str> = all_lines.into_iter().skip(skip).collect();
                        for line in tail {
                            output.push_str(line);
                            output.push('\n');
                        }
                    }
                    Err(_) => errors.push_str(&format!("tail: {}: invalid UTF-8\n", path)),
                },
                Err(e) => errors.push_str(&format!("tail: {}: {}\n", path, e)),
            }
        }

        super::with_operand_errors(ExecResult::with_output(OutputData::text(output)), errors)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
    use std::sync::Arc;

    async fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(
            Path::new("lines.txt"),
            b"line 1\nline 2\nline 3\nline 4\nline 5\nline 6\nline 7\nline 8\nline 9\nline 10\nline 11\nline 12",
        )
        .await
        .unwrap();
        mem.write(Path::new("short.txt"), b"one\ntwo\nthree")
            .await
            .unwrap();
        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_tail_default_10_lines() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/lines.txt".into()));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 10);
        assert_eq!(lines[0], "line 3");
        assert_eq!(lines[9], "line 12");
    }

    #[tokio::test]
    async fn test_tail_custom_lines() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/lines.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(3));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 3);
        assert_eq!(lines[0], "line 10");
        assert_eq!(lines[2], "line 12");
    }

    #[tokio::test]
    async fn test_tail_bytes() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/short.txt".into()));
        args.named.insert("bytes".to_string(), Value::Int(5));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "three");
    }

    #[tokio::test]
    async fn test_tail_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("alpha\nbeta\ngamma\ndelta\n".to_string());

        let mut args = ToolArgs::new();
        args.named.insert("lines".to_string(), Value::Int(2));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(!result.text_out().contains("alpha"));
        assert!(!result.text_out().contains("beta"));
        assert!(result.text_out().contains("gamma"));
        assert!(result.text_out().contains("delta"));
    }

    #[tokio::test]
    async fn test_tail_fewer_lines_than_requested() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/short.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(100));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 3);
    }

    #[tokio::test]
    async fn test_tail_file_not_found() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/nonexistent".into()));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(!result.ok());
    }

    // --- Additional tests for common patterns ---

    #[tokio::test]
    async fn test_tail_zero_lines() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/lines.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(0));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().is_empty());
    }

    #[tokio::test]
    async fn test_tail_one_line() {
        // tail -n 1 (very common pattern)
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/lines.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(1));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "line 12");
    }

    #[tokio::test]
    async fn test_tail_unicode() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("日本語\n中国語\n英語\n".to_string());

        let mut args = ToolArgs::new();
        args.named.insert("lines".to_string(), Value::Int(2));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["中国語", "英語"]);
    }

    #[tokio::test]
    async fn test_tail_bytes_unicode() {
        // Byte mode with multibyte chars — POSIX tail -c counts bytes
        let mut ctx = make_ctx().await;
        ctx.set_stdin("abc日本語".to_string()); // 3 ASCII + 9 UTF-8 bytes = 12 total

        let mut args = ToolArgs::new();
        args.named.insert("bytes".to_string(), Value::Int(3));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Last 3 bytes = last UTF-8 char "語" (e8 aa 9e)
        assert_eq!(result.text_out().as_ref(), "語");
    }

    #[tokio::test]
    async fn test_tail_empty_input() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("".to_string());

        let args = ToolArgs::new();
        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().is_empty());
    }

    #[tokio::test]
    async fn test_tail_single_line_no_newline() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("single line".to_string());

        let args = ToolArgs::new();
        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "single line");
    }

    #[tokio::test]
    async fn test_tail_more_lines_than_available() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/short.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(1000));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 3);
    }

    #[tokio::test]
    async fn test_tail_exact_match() {
        // Request exactly the number of lines available
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/short.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(3));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["one", "two", "three"]);
    }

    #[tokio::test]
    async fn test_tail_posix_dash_number() {
        // Bug 5: tail -3 should be shorthand for tail -n 3
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(-3)); // lexer produces Int(-3) for "-3"
        args.positional.push(Value::String("/lines.txt".into()));
        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().lines().count(), 3);
        assert!(result.text_out().contains("line 12")); // should be last 3 lines
    }

    #[tokio::test]
    async fn test_tail_posix_dash_number_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("a\nb\nc\nd\ne\nf\ng\n".to_string());
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(-3));
        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().lines().count(), 3);
        assert!(result.text_out().contains("e"));
        assert!(result.text_out().contains("f"));
        assert!(result.text_out().contains("g"));
    }

    #[tokio::test]
    async fn test_tail_does_not_reglob_literal_operand() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("*.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(2));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(!result.ok());
    }

    #[tokio::test]
    async fn test_tail_multiple_files() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/lines.txt".into()));
        args.positional.push(Value::String("/short.txt".into()));
        args.named.insert("lines".to_string(), Value::Int(2));

        let result = Tail.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Should show both files with headers
        assert!(result.text_out().contains("==> /lines.txt <=="));
        assert!(result.text_out().contains("==> /short.txt <=="));
        assert!(result.text_out().contains("line 12"));
        assert!(result.text_out().contains("three"));
    }
}
