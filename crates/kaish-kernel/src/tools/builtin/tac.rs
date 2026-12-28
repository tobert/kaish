//! tac — Reverse lines of files or stdin.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};

use crate::interpreter::{ExecResult, OutputData};
use crate::tools::{exec_context, schema_from_clap, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};

/// Tac tool: output lines in reverse order.
pub struct Tac;

/// clap-derived argv layer for tac.
#[derive(Parser, Debug)]
#[command(name = "tac", about = "Reverse lines of files or stdin")]
struct TacArgs {
    #[command(flatten)]
    global: GlobalFlags,

    /// Files to read in reverse; reads stdin when none are given.
    paths: Vec<String>,
}

#[async_trait]
impl Tool for Tac {
    fn name(&self) -> &str {
        "tac"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &TacArgs::command(),
            "tac",
            "Reverse lines of files or stdin",
            [
                ("Reverse a file", "tac log.txt"),
                ("Reverse stdin", "seq 1 5 | tac"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("tac: {e}")),
        };
        let parsed = match TacArgs::try_parse_from(
            std::iter::once("tac".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("tac: {e}")),
        };
        parsed.global.apply(ctx);

        // Collect file paths, expanding globs
        let paths = match ctx.positional_paths(&args) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(1, format!("tac: {}", e)),
        };

        // Multiple files: reverse each in order (like GNU tac)
        if paths.len() > 1 {
            let mut output = String::new();
            let mut errors = String::new();
            for path in &paths {
                match ctx.read_file_text(path).await {
                    Ok(s) => {
                        // `reverse`/`join` below are each one long call
                        // with no yield point; collecting via a
                        // checkpointed loop rather than `.lines().collect()`
                        // means a large file is already caught here.
                        let mut lines: Vec<&str> = Vec::new();
                        for line in s.lines() {
                            if ctx.checkpoint().await.is_err() {
                                return kaish_tool_api::Interrupted.result("tac");
                            }
                            lines.push(line);
                        }
                        lines.reverse();
                        if !output.is_empty() {
                            output.push('\n');
                        }
                        output.push_str(&lines.join("\n"));
                    }
                    Err(e) => errors.push_str(&format!("tac: {e}\n")),
                }
            }
            // Trailing-newline policy (builtin-sweep P4.1).
            if !output.is_empty() {
                output.push('\n');
            }
            return super::with_operand_errors(
                ExecResult::with_output(OutputData::text(output)),
                errors,
            );
        }

        // Single file or stdin
        let input = match ctx.read_operand_text(paths.first().map(String::as_str)).await {
            Ok(text) => text,
            Err(e) => return ExecResult::failure(1, format!("tac: {e}")),
        };

        // See the multi-file branch above for why this collects via a loop.
        let mut lines: Vec<&str> = Vec::new();
        for line in input.lines() {
            if ctx.checkpoint().await.is_err() {
                return kaish_tool_api::Interrupted.result("tac");
            }
            lines.push(line);
        }
        lines.reverse();

        // Trailing-newline policy (builtin-sweep P4.1); empty input stays empty.
        let text = if lines.is_empty() {
            String::new()
        } else {
            format!("{}\n", lines.join("\n"))
        };
        ExecResult::with_output(OutputData::text(text))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::Path;
    use crate::tools::ExecContext;
    use crate::ast::Value;
    use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
    use std::sync::Arc;

    async fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(Path::new("lines.txt"), b"one\ntwo\nthree\nfour\nfive")
            .await
            .expect("write failed");
        mem.write(Path::new("single.txt"), b"only")
            .await
            .expect("write failed");
        mem.write(Path::new("a.txt"), b"a1\na2")
            .await
            .expect("write failed");
        mem.write(Path::new("b.txt"), b"b1\nb2")
            .await
            .expect("write failed");
        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_tac_file() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/lines.txt".into()));

        let result = Tac.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "five\nfour\nthree\ntwo\none\n");
    }

    #[tokio::test]
    async fn test_tac_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("alpha\nbeta\ngamma".to_string());

        let args = ToolArgs::new();
        let result = Tac.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "gamma\nbeta\nalpha\n");
    }

    #[tokio::test]
    async fn test_tac_single_line() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/single.txt".into()));

        let result = Tac.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "only\n");
    }

    #[tokio::test]
    async fn test_tac_empty_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("".to_string());

        let args = ToolArgs::new();
        let result = Tac.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "");
    }

    #[tokio::test]
    async fn test_tac_multiple_files() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/a.txt".into()));
        args.positional.push(Value::String("/b.txt".into()));

        let result = Tac.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "a2\na1\nb2\nb1\n");
    }

    #[tokio::test]
    async fn test_tac_file_not_found() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/nope.txt".into()));

        let result = Tac.execute(args, &mut ctx).await;
        assert!(!result.ok());
    }
}
