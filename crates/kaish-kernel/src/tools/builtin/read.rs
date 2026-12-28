//! read — Read a line from standard input into variables.
//!
//! Implements the shell `read` builtin for reading input.
//!
//! Usage:
//!   read VAR                    # Read line into VAR
//!   read -r VAR                 # Raw mode (no backslash processing)
//!   read -p "prompt: " VAR      # Show prompt before reading
//!   read VAR1 VAR2 VAR3         # Split line into multiple variables

use async_trait::async_trait;
use clap::{CommandFactory, Parser};

use crate::ast::Value;
use crate::interpreter::ExecResult;
use crate::tools::{exec_context, schema_from_clap, validate_against_schema, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};
use crate::validator::ValidationIssue;

/// Read tool: reads a line from stdin into variable(s).
pub struct Read;

/// clap-derived argv layer for read.
#[derive(Parser, Debug)]
#[command(name = "read", about = "Read a line from standard input into variables. Exits 1 at end of input")]
struct ReadArgs {
    /// Raw mode — do not process backslash escapes.
    #[arg(id = "raw", short = 'r', long = "raw")]
    _raw: bool,

    /// Prompt to write to stderr before reading.
    #[arg(id = "prompt", short = 'p', long = "prompt")]
    _prompt: Option<String>,

    #[command(flatten)]
    global: GlobalFlags,

    /// Variable names. Each takes one word, and the last takes the rest of the line.
    names: Vec<String>,
}

#[async_trait]
impl Tool for Read {
    fn name(&self) -> &str {
        "read"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &ReadArgs::command(),
            "read",
            "Read a line from standard input into variables. Exits 1 at end of input.",
            [
                ("Read into a variable", "read NAME"),
                ("Read every line of a file", "while read -r LINE; do echo \"$LINE\"; done < notes.txt"),
                ("Read with a prompt", "read -p 'Enter value: ' VAR"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::Session)
    }

    fn validate(&self, args: &ToolArgs) -> Vec<ValidationIssue> {
        let mut issues = validate_against_schema(args, &self.schema());
        // Every positional is a variable `read` will bind.
        issues.extend(
            args.positional
                .iter()
                .filter_map(|v| match v {
                    Value::String(s) => Some(s.as_str()),
                    _ => None,
                })
                .filter_map(super::mixed_script_issue),
        );
        issues
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("read: {e}")),
        };
        let parsed = match ReadArgs::try_parse_from(
            std::iter::once("read".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("read: {e}")),
        };
        parsed.global.apply(ctx);

        let raw_mode = args.has_flag("r") || args.has_flag("raw");

        // Get prompt if provided (-p "prompt")
        let prompt = args
            .get_string("prompt", usize::MAX)
            .or_else(|| args.get_string("p", usize::MAX));

        // Get variable names from positional arguments
        let var_names: Vec<String> = args
            .positional
            .iter()
            .filter_map(|v| match v {
                Value::String(s) => Some(s.clone()),
                _ => None,
            })
            .collect();

        if var_names.is_empty() {
            return ExecResult::failure(2, "read: missing variable name");
        }

        // Refuse before binding anything: a name `$x` cannot read back is a
        // silent write, and `read` takes its names as runtime words that the
        // parser's own name scan never sees.
        for name in &var_names {
            if let Err(bad) = crate::name::validate(name) {
                return ExecResult::failure(2, format!("read: `{name}': {bad}"));
            }
        }

        // If prompt is provided, output it to stderr
        // (In a real interactive shell this would display before reading)
        let prompt_output = prompt.as_deref().unwrap_or("");

        // Take one line and leave the rest of the stream for the next reader:
        // `read x; read y` binds two lines, and a later `cat` still sees
        // everything after them.
        let line = match ctx.read_stdin_line().await {
            Ok(Some(s)) => s,
            Ok(None) => {
                // Nothing left to read — no stdin at all, or already exhausted.
                // Include the prompt in the error so it's visible.
                let mut result = ExecResult::failure(1, "read: no input available");
                if !prompt_output.is_empty() {
                    result.err = format!("{}{}", prompt_output, result.err);
                }
                return result;
            }
            Err(e) => return ExecResult::failure(2, format!("read: {e}")),
        };
        let line = line.as_str();

        // Process backslash escapes unless raw mode
        let processed = if raw_mode {
            line.to_string()
        } else {
            process_escapes(line)
        };

        if var_names.len() == 1 {
            // Single variable: assign entire line
            ctx.scope.set(&var_names[0], Value::String(processed));
        } else {
            // Multiple variables: split on whitespace
            let words: Vec<&str> = processed.split_whitespace().collect();

            for (i, var) in var_names.iter().enumerate() {
                if i < var_names.len() - 1 {
                    // Assign individual words to all but last variable
                    let word = words.get(i).copied().unwrap_or("");
                    ctx.scope.set(var, Value::String(word.to_string()));
                } else {
                    // Last variable gets the rest of the line
                    let rest = if i < words.len() {
                        words[i..].join(" ")
                    } else {
                        String::new()
                    };
                    ctx.scope.set(var, Value::String(rest));
                }
            }
        }

        // Include prompt in stderr output (for visibility to caller)
        let mut result = ExecResult::success("");
        if !prompt_output.is_empty() {
            result.err = prompt_output.to_string();
        }
        result
    }
}

/// Process backslash escape sequences.
fn process_escapes(s: &str) -> String {
    let mut result = String::with_capacity(s.len());
    let mut chars = s.chars().peekable();

    while let Some(c) = chars.next() {
        if c == '\\' {
            match chars.next() {
                Some('n') => result.push('\n'),
                Some('t') => result.push('\t'),
                Some('r') => result.push('\r'),
                Some('\\') => result.push('\\'),
                Some(other) => {
                    // Unknown escape - keep both characters
                    result.push('\\');
                    result.push(other);
                }
                None => result.push('\\'),
            }
        } else {
            result.push(c);
        }
    }

    result
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tools::ExecContext;
    use crate::vfs::{MemoryFs, VfsRouter};
    use std::sync::Arc;

    fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        vfs.mount("/", MemoryFs::new());
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_read_single_var() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello world".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("NAME".to_string()));

        let result = Read.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(ctx.scope.get("NAME"), Some(&Value::String("hello world".into())));
    }

    #[tokio::test]
    async fn test_read_multiple_vars() {
        let mut ctx = make_ctx();
        ctx.set_stdin("one two three four".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("A".to_string()));
        args.positional.push(Value::String("B".to_string()));
        args.positional.push(Value::String("C".to_string()));

        let result = Read.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(ctx.scope.get("A"), Some(&Value::String("one".into())));
        assert_eq!(ctx.scope.get("B"), Some(&Value::String("two".into())));
        // C gets "three four" (the rest)
        assert_eq!(ctx.scope.get("C"), Some(&Value::String("three four".into())));
    }

    #[tokio::test]
    async fn test_read_escape_processing() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello\\nworld".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("NAME".to_string()));

        let result = Read.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Without -r, \n becomes newline
        assert_eq!(ctx.scope.get("NAME"), Some(&Value::String("hello\nworld".into())));
    }

    #[tokio::test]
    async fn test_read_raw_mode() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello\\nworld".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("NAME".to_string()));
        args.flags.insert("r".to_string());

        let result = Read.execute(args, &mut ctx).await;
        assert!(result.ok());
        // With -r, \n stays as literal
        assert_eq!(ctx.scope.get("NAME"), Some(&Value::String("hello\\nworld".into())));
    }

    #[tokio::test]
    async fn test_read_no_input() {
        let mut ctx = make_ctx();
        // No stdin set

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("NAME".to_string()));

        let result = Read.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("no input"));
    }

    #[tokio::test]
    async fn test_read_no_var_name() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello".to_string());

        let args = ToolArgs::new();

        let result = Read.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("missing variable name"));
    }

    /// Empty stdin is end of input, not an empty line — `read` fails, matching
    /// bash (`printf '' | read x` exits 1). It used to succeed and bind `""`,
    /// which made "there was nothing to read" indistinguishable from "the line
    /// was blank".
    #[tokio::test]
    async fn test_read_empty_input_is_end_of_input() {
        let mut ctx = make_ctx();
        ctx.set_stdin("".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("NAME".to_string()));

        let result = Read.execute(args, &mut ctx).await;
        assert!(!result.ok(), "empty stdin is EOF: {result:?}");
        assert_eq!(result.code, 1);
        assert_eq!(ctx.scope.get("NAME"), None, "nothing to bind");
    }

    /// A lone newline *is* a line, and an empty one — `read` succeeds and binds
    /// `""`. The counterpart to the test above; together they pin the
    /// distinction bash draws.
    #[tokio::test]
    async fn test_read_a_single_blank_line_binds_empty_and_succeeds() {
        let mut ctx = make_ctx();
        ctx.set_stdin("\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("NAME".to_string()));

        let result = Read.execute(args, &mut ctx).await;
        assert!(result.ok(), "a blank line is still a line: {result:?}");
        assert_eq!(ctx.scope.get("NAME"), Some(&Value::String("".into())));
    }

    /// A second `read` picks up where the first stopped.
    #[tokio::test]
    async fn test_two_reads_take_successive_lines() {
        let mut ctx = make_ctx();
        ctx.set_stdin("first\nsecond\n".to_string());

        let mut first = ToolArgs::new();
        first.positional.push(Value::String("A".to_string()));
        assert!(Read.execute(first, &mut ctx).await.ok());

        let mut second = ToolArgs::new();
        second.positional.push(Value::String("B".to_string()));
        assert!(Read.execute(second, &mut ctx).await.ok());

        assert_eq!(ctx.scope.get("A"), Some(&Value::String("first".into())));
        assert_eq!(ctx.scope.get("B"), Some(&Value::String("second".into())));
    }

    #[tokio::test]
    async fn test_read_multiline_takes_first() {
        let mut ctx = make_ctx();
        ctx.set_stdin("first line\nsecond line".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("NAME".to_string()));

        let result = Read.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Only first line is read
        assert_eq!(ctx.scope.get("NAME"), Some(&Value::String("first line".into())));
    }

    #[test]
    fn test_process_escapes() {
        assert_eq!(process_escapes("hello"), "hello");
        assert_eq!(process_escapes("hello\\nworld"), "hello\nworld");
        assert_eq!(process_escapes("tab\\there"), "tab\there");
        assert_eq!(process_escapes("back\\\\slash"), "back\\slash");
        assert_eq!(process_escapes("end\\"), "end\\");
        assert_eq!(process_escapes("unknown\\x"), "unknown\\x");
    }
}
