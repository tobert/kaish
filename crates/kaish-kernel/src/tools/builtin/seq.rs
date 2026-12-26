//! seq — Print sequences of numbers.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};

use crate::ast::Value;
use crate::interpreter::value_to_string;
use crate::interpreter::{ExecResult, OutputData, OutputNode};
use crate::tools::{exec_context, schema_from_clap, validate_against_schema, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};
use crate::validator::{IssueCode, ValidationIssue};

/// Seq tool: print a sequence of numbers.
pub struct Seq;

/// clap-derived argv layer for seq.
#[derive(Parser, Debug)]
#[command(name = "seq", about = "Print sequences of numbers")]
struct SeqArgs {
    /// Separator between numbers (-s)
    #[arg(short = 's', long = "separator")]
    separator: Option<String>,

    /// Equalize width by padding with zeros (-w)
    #[arg(short = 'w', long = "width")]
    width: bool,

    #[command(flatten)]
    global: GlobalFlags,

    /// Sequence bounds: `LAST`, `FIRST LAST`, or `FIRST INCREMENT LAST`.
    range: Vec<String>,
}

#[async_trait]
impl Tool for Seq {
    fn name(&self) -> &str {
        "seq"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &SeqArgs::command(),
            "seq",
            "Print sequences of numbers",
            [
                ("Count to 5", "seq 5"),
                ("Range with step", "seq 1 2 10"),
                ("Zero-padded", "seq -w 1 100"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    fn validate(&self, args: &ToolArgs) -> Vec<ValidationIssue> {
        let mut issues = validate_against_schema(args, &self.schema());

        // Check for zero increment (infinite loop)
        // seq FIRST INCREMENT LAST has increment at position 1 when 3 args provided
        if args.positional.len() == 3 {
            if let Some(Value::Int(0)) = args.positional.get(1) {
                issues.push(ValidationIssue::error(
                    IssueCode::SeqZeroIncrement,
                    "seq: increment cannot be zero (would cause infinite loop)",
                ).with_command(self.name()));
            } else if let Some(Value::Float(f)) = args.positional.get(1) {
                if *f == 0.0 {
                    issues.push(ValidationIssue::error(
                        IssueCode::SeqZeroIncrement,
                        "seq: increment cannot be zero (would cause infinite loop)",
                    ).with_command(self.name()));
                }
            } else if let Some(Value::String(s)) = args.positional.get(1)
                && let Ok(n) = s.parse::<f64>()
                    && n == 0.0 {
                        issues.push(ValidationIssue::error(
                            IssueCode::SeqZeroIncrement,
                            "seq: increment cannot be zero (would cause infinite loop)",
                        ).with_command(self.name()));
                    }
        }

        issues
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("seq: {e}")),
        };
        let parsed = match SeqArgs::try_parse_from(
            std::iter::once("seq".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("seq: {e}")),
        };
        parsed.global.apply(ctx);

        // Parse the arguments - seq has unusual positional arg handling:
        // seq LAST           -> 1 to LAST
        // seq FIRST LAST     -> FIRST to LAST
        // seq FIRST INC LAST -> FIRST to LAST by INC

        if let Some(extra) = args.get_positional(3) {
            return Ok(ExecResult::failure(
                2,
                format!("seq: extra operand '{}'", value_to_string(extra)),
            ));
        }
        let bounds: Result<Vec<f64>, String> = (0..3)
            .filter_map(|i| args.get_positional(i))
            .map(value_to_f64)
            .collect();
        let bounds = match bounds {
            Ok(bounds) => bounds,
            Err(message) => return Ok(ExecResult::failure(2, message)),
        };
        let (first, increment, last) = match bounds.as_slice() {
            [last] => (1.0, 1.0, *last),
            [first, last] => (*first, 1.0, *last),
            [first, increment, last] => (*first, *increment, *last),
            _ => return Ok(ExecResult::failure(2, "seq: missing argument")),
        };

        if increment == 0.0 {
            return ExecResult::failure(2, "seq: increment cannot be zero");
        }

        // `separator` is a named/flag value only (`-s`/`--separator`), never
        // positional, so `ToolArgs::to_argv()` now rejects a `Value::Bytes`
        // separator loudly before `SeqArgs::try_parse_from` ever runs (GH
        // #164, closing the root cause behind this GH #120 fix) —
        // `parsed.separator` can no longer silently observe the old
        // `[binary: N bytes]` placeholder, so reading it directly is safe.
        let separator = parsed.separator.clone()
            .or_else(|| args.get_string("separator", usize::MAX))
            .or_else(|| args.get_string("s", usize::MAX))
            .unwrap_or_else(|| "\n".to_string());

        let pad_width = parsed.width;

        // Generate sequence
        let mut numbers = Vec::new();
        let mut current = first;
        let tolerance = increment.abs() * 1e-10;

        let in_range = |current: f64| {
            if increment > 0.0 {
                current <= last + tolerance
            } else {
                current >= last - tolerance
            }
        };
        while in_range(current) {
            if let Err(i) = ctx.checkpoint().await {
                return i.result("seq");
            }
            numbers.push(current);
            current += increment;
        }

        if numbers.is_empty() {
            // Return empty OutputData
            return ExecResult::with_output(OutputData::new());
        }

        // Format output
        let is_integer = numbers.iter().all(|n| n.fract().abs() < f64::EPSILON);

        // Compute the total display width (including sign character) of the
        // widest element so that every formatted number gets the same width.
        // GNU seq -w counts the minus sign as part of the width:
        //   seq -w -3 3  → width 2 ("-3"), positives padded as "00".."03"
        //   seq -w -10 2 → width 3 ("-10"), positives padded as "000".."002"
        let max_width = if is_integer && pad_width {
            numbers
                .iter()
                .map(|n| (*n as i64).to_string().len()) // includes the '-' for negatives
                .max()
                .unwrap_or(1)
        } else {
            0
        };

        let mut formatted: Vec<String> = Vec::with_capacity(numbers.len());
        let mut json_array: Vec<serde_json::Value> = Vec::with_capacity(numbers.len());
        for n in &numbers {
            if let Err(i) = ctx.checkpoint().await {
                return i.result("seq");
            }
            if is_integer {
                let i = *n as i64;
                formatted.push(if pad_width && i < 0 {
                    // Pad the absolute value to (max_width - 1) digits, then
                    // prepend the minus sign. This keeps the total width equal
                    // to max_width for every element.
                    let abs_width = max_width - 1; // subtract one for the '-'
                    format!("-{:0>width$}", i.unsigned_abs(), width = abs_width)
                } else if pad_width {
                    format!("{:0>width$}", i, width = max_width)
                } else {
                    i.to_string()
                });
                json_array.push(serde_json::Value::Number(i.into()));
            } else {
                formatted.push(format!("{}", n));
                json_array.push(
                    serde_json::Number::from_f64(*n)
                        .map(serde_json::Value::Number)
                        .unwrap_or(serde_json::Value::Null),
                );
            }
        }
        let nodes: Vec<OutputNode> = formatted.iter().map(|s| OutputNode::new(s.as_str())).collect();

        // Create OutputData and preserve the custom separator in text output
        let output_data = OutputData::nodes(nodes);
        let mut result = ExecResult::with_output_and_text(output_data, formatted.join(&separator) + "\n");
        result.data = Some(Value::Json(serde_json::Value::Array(json_array)));
        result
    }
}

fn value_to_f64(v: &Value) -> Result<f64, String> {
    let number = match v {
        Value::Int(i) => *i as f64,
        Value::Float(f) => *f,
        Value::String(s) => s.parse::<f64>().map_err(|_| {
            format!("seq: invalid number '{}'", value_to_string(v))
        })?,
        _ => {
            return Err(format!(
                "seq: invalid number '{}'",
                value_to_string(v)
            ))
        }
    };
    if number.is_nan() {
        return Err(format!("seq: invalid number '{}'", value_to_string(v)));
    }
    Ok(number)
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
    async fn test_seq_single_arg() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(5));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["1", "2", "3", "4", "5"]);
    }

    #[tokio::test]
    async fn test_seq_first_last() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(3));
        args.positional.push(Value::Int(7));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["3", "4", "5", "6", "7"]);
    }

    #[tokio::test]
    async fn test_seq_with_increment() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(1));
        args.positional.push(Value::Int(2));
        args.positional.push(Value::Int(10));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["1", "3", "5", "7", "9"]);
    }

    #[tokio::test]
    async fn test_seq_negative_increment() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(5));
        args.positional.push(Value::Int(-1));
        args.positional.push(Value::Int(1));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["5", "4", "3", "2", "1"]);
    }

    #[tokio::test]
    async fn test_seq_custom_separator() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(3));
        args.named
            .insert("separator".to_string(), Value::String(", ".into()));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "1, 2, 3");
    }

    #[tokio::test]
    async fn test_seq_zero_pad() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(10));
        args.flags.insert("w".to_string());

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines[0], "01");
        assert_eq!(lines[9], "10");
    }

    #[tokio::test]
    async fn test_seq_float() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Float(1.0));
        args.positional.push(Value::Float(0.5));
        args.positional.push(Value::Float(2.0));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 3); // 1.0, 1.5, 2.0
    }

    #[tokio::test]
    async fn test_seq_float_boundary() {
        // Bug C: seq 0.1 0.1 1.0 must produce exactly 10 values
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Float(0.1));
        args.positional.push(Value::Float(0.1));
        args.positional.push(Value::Float(1.0));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 10, "expected 10 values, got {}: {:?}", lines.len(), lines);
    }

    #[tokio::test]
    async fn test_seq_zero_increment() {
        let mut ctx = make_ctx();
        let mut args = ToolArgs::new();
        args.positional.push(Value::Int(1));
        args.positional.push(Value::Int(0));
        args.positional.push(Value::Int(5));

        let result = Seq.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("zero"));
    }

    #[test]
    fn value_to_f64_refuses_non_numeric_and_nan() {
        assert!(value_to_f64(&Value::String("abc".to_string())).is_err());
        assert!(value_to_f64(&Value::String("nan".to_string())).is_err());
        assert!(value_to_f64(&Value::Float(f64::NAN)).is_err());
    }

    #[test]
    fn value_to_f64_allows_infinity() {
        assert_eq!(
            value_to_f64(&Value::String("inf".to_string())).unwrap(),
            f64::INFINITY
        );
    }
}
