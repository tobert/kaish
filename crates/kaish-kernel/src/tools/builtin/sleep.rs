//! sleep — Delay for a specified time.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};

use crate::duration::parse_duration;
use crate::interpreter::ExecResult;
use crate::tools::{exec_context, schema_from_clap, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};

/// Sleep tool: pause execution for a specified duration.
pub struct Sleep;

/// clap-derived argv layer for sleep.
#[derive(Parser, Debug)]
#[command(name = "sleep", about = "Delay for a specified time")]
struct SleepArgs {
    #[command(flatten)]
    global: GlobalFlags,

    /// Duration to sleep in seconds, or with a unit: `500ms`, `5s`, `2m`, `1h`, `1d`.
    duration: Vec<String>,
}

#[async_trait]
impl Tool for Sleep {
    fn name(&self) -> &str {
        "sleep"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &SleepArgs::command(),
            "sleep",
            "Delay for a specified time",
            [
                ("Sleep for 1 second", "sleep 1"),
                ("Sleep for half a second", "sleep 0.5"),
                ("Sleep for two minutes", "sleep 2m"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("sleep: {e}")),
        };
        let parsed = match SleepArgs::try_parse_from(
            std::iter::once("sleep".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("sleep: {e}")),
        };
        parsed.global.apply(ctx);

        let Some(text) = args.positional_text(0) else {
            return ExecResult::failure(2, "sleep: missing duration (try: 5, 500ms, 5s, 2m, 1h, 1d)");
        };
        if args.positional.len() > 1 {
            return ExecResult::failure(
                2,
                format!("sleep: takes one duration, got {}", args.positional.len()),
            );
        }
        let Some(duration) = parse_duration(&text) else {
            return ExecResult::failure(
                2,
                format!(
                    "sleep: invalid duration '{text}': use a non-negative number of seconds, \
                     or a unit (try: 5, 500ms, 5s, 2m, 1h, 1d)"
                ),
            );
        };

        // Honor ctx.cancel so request_timeout / Kernel::cancel() interrupt
        // a long sleep at sub-statement granularity. Returning 130 matches
        // the convention used by the kernel's own cancellation checkpoints.
        tokio::select! {
            _ = tokio::time::sleep(duration) => ExecResult::success(""),
            _ = ctx.cancel.cancelled() => ExecResult::failure(130, "sleep: interrupted"),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::Value;
    use crate::tools::ExecContext;
    use crate::vfs::{MemoryFs, VfsRouter};
    use std::sync::Arc;
    use std::time::Duration;
    use kaish_types::clock::Instant;

    fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        vfs.mount("/", MemoryFs::new());
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_sleep_integer() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(0)); // 0 seconds for fast test

        let result = Sleep.execute(args, &mut ctx).await;
        assert!(result.ok());
    }

    #[tokio::test]
    async fn test_sleep_float() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Float(0.05)); // 50ms

        let start = Instant::now();
        let result = Sleep.execute(args, &mut ctx).await;
        let elapsed = start.elapsed();

        assert!(result.ok());
        assert!(elapsed >= Duration::from_millis(40)); // Allow some tolerance
    }

    #[tokio::test]
    async fn test_sleep_string_seconds() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("0.01s".into()));

        let result = Sleep.execute(args, &mut ctx).await;
        assert!(result.ok());
    }

    #[tokio::test]
    async fn test_sleep_honors_cancellation() {
        // A long sleep must be interrupted by ctx.cancel (request_timeout /
        // Kernel::cancel()) rather than blocking the worker for the full
        // duration. Returns 130 (interrupted), not 0.
        let mut ctx = make_ctx();
        ctx.cancel.cancel(); // already-cancelled token: select! resolves at once
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(3600)); // 1h — must NOT actually wait

        let start = Instant::now();
        let result = Sleep.execute(args, &mut ctx).await;
        let elapsed = start.elapsed();

        assert_eq!(result.code, 130, "cancelled sleep should exit 130");
        assert!(
            elapsed < Duration::from_secs(1),
            "cancelled sleep returned in {elapsed:?}, should be near-instant"
        );
    }

    #[tokio::test]
    async fn test_sleep_negative() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Float(-1.0));

        let result = Sleep.execute(args, &mut ctx).await;
        assert!(!result.ok());
    }

    #[tokio::test]
    async fn test_sleep_missing_arg() {
        let mut ctx = make_ctx();
        let result = Sleep.execute(ToolArgs::new(), &mut ctx).await;
        assert!(!result.ok());
    }
}
