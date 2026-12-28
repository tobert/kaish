//! base64 — Encode or decode base64 data.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};
use std::path::Path;

use base64::engine::general_purpose::STANDARD;
use base64::Engine;

use super::CHECKPOINT_BYTES;
use crate::interpreter::{ExecResult, OutputData};
use crate::tools::{exec_context, schema_from_clap, ExecContext, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};

/// Base64 tool: encode or decode base64 data.
pub struct Base64Tool;

/// clap-derived argv layer for base64.
#[derive(Parser, Debug)]
#[command(name = "base64", about = "Encode or decode base64 data")]
struct Base64Args {
    /// Decode base64 input (-d)
    #[arg(short = 'd', long = "decode")]
    decode: bool,

    /// Wrap encoded output at column N (0 = no wrap) (-w)
    #[arg(short = 'w', long = "wrap")]
    wrap: Option<i64>,

    #[command(flatten)]
    global: GlobalFlags,

    /// One input file; reads stdin when omitted. Use a redirect for output.
    paths: Vec<String>,
}

#[async_trait]
impl Tool for Base64Tool {
    fn name(&self) -> &str {
        "base64"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &Base64Args::command(),
            "base64",
            "Encode or decode base64 data",
            [
                ("Encode stdin", "echo hello | base64"),
                ("Decode", "echo aGVsbG8K | base64 -d"),
                ("Encode without wrapping", "base64 -w 0 file.bin"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    async fn execute(&self, mut args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        // Tests poke `args.named.insert("decode", Value::Bool(true))` directly;
        // to_argv would render that as `--decode=true` which clap won't accept
        // for a bool field. Promote any Bool-typed named entries to flags so
        // they hit the clap struct via the natural short/long form.
        args.flagify_bool_named(&self.schema());

        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("base64: {e}")),
        };
        let parsed = match Base64Args::try_parse_from(
            std::iter::once("base64".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("base64: {e}")),
        };
        parsed.global.apply(ctx);

        let decode = parsed.decode;
        let wrap_col = match parsed.wrap {
            Some(n) => match super::non_negative_count(
                "base64",
                "-w",
                n,
                "wrap width must be 0 or more; write `-w 0` for no wrapping",
            ) {
                Ok(n) => n,
                Err(message) => return ExecResult::failure(2, message),
            },
            None => 76,
        };

        // Get input from file(s) or stdin, expanding globs
        let paths = match ctx.positional_paths(&args) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(1, format!("base64: {}", e)),
        };

        if let Some(refusal) = super::extra_operand_error("base64", &paths) {
            return refusal;
        }

        // Read input as raw bytes — base64 is fundamentally a binary codec, so
        // never decode the input as UTF-8 (that would reject/mangle binary files).
        let data: Vec<u8> = match paths.first() {
            Some(path) => {
                let resolved = ctx.resolve_path(path);
                match ctx
                    .backend
                    .read_with_purpose(Path::new(&resolved), None, crate::backend::ReadPurpose::Content)
                    .await
                {
                    Ok(d) => d,
                    Err(e) => return ExecResult::failure(1, format!("base64: {}: {}", path, e)),
                }
            }
            None => match ctx.read_stdin_to_bytes().await {
                Ok(d) => d.unwrap_or_default(),
                Err(e) => return ExecResult::failure(1, format!("base64: {e}")),
            },
        };

        if decode {
            // Strip whitespace before decoding (base64 input often has
            // newlines). `STANDARD.decode` has no yield point, so this pass is
            // the only place to stop a large decode.
            let mut cleaned: Vec<u8> = Vec::with_capacity(data.len());
            for chunk in data.chunks(CHECKPOINT_BYTES) {
                if ctx.checkpoint().await.is_err() {
                    return kaish_tool_api::Interrupted.result("base64");
                }
                cleaned.extend(chunk.iter().filter(|b| !b.is_ascii_whitespace()));
            }
            match STANDARD.decode(&cleaned) {
                // Decoded bytes: text if valid UTF-8, otherwise a binary result.
                Ok(bytes) => ExecResult::success_text_or_bytes(bytes),
                // The bytes came from a file or stdin, never a positional
                // literal — always data from the world, so this is a result
                // (1), not a usage error.
                Err(e) => ExecResult::failure(1, format!("base64: invalid input: {}", e)),
            }
        } else {
            // Whole 3-byte groups encode without padding, so the pieces join
            // into the encoding of the whole input.
            let mut encoded = String::with_capacity(data.len().div_ceil(3) * 4);
            for chunk in data.chunks(CHECKPOINT_BYTES / 3 * 3) {
                if ctx.checkpoint().await.is_err() {
                    return kaish_tool_api::Interrupted.result("base64");
                }
                STANDARD.encode_string(chunk, &mut encoded);
            }
            let mut output = if wrap_col > 0 {
                match wrap_lines(&encoded, wrap_col, ctx).await {
                    Ok(s) => s,
                    Err(i) => return i.result("base64"),
                }
            } else {
                encoded
            };
            // Trailing-newline policy (builtin-sweep P4.1): encoded output is
            // newline-terminated, like GNU base64. (Decode stays raw — above.)
            if !output.is_empty() {
                output.push('\n');
            }
            ExecResult::with_output(OutputData::text(output))
        }
    }
}

/// Wrap base64 text at the given column width.
async fn wrap_lines(
    s: &str,
    width: usize,
    ctx: &mut ExecContext,
) -> Result<String, kaish_tool_api::Interrupted> {
    let mut result = String::with_capacity(s.len() + s.len() / width);
    let rows_per_checkpoint = (CHECKPOINT_BYTES / width).max(1);
    let mut rest = s;
    let mut row = 0usize;
    while !rest.is_empty() {
        if row % rows_per_checkpoint == 0 {
            ctx.checkpoint().await?;
        }
        if row > 0 {
            result.push('\n');
        }
        // Base64 text is ASCII, so every byte offset is a character boundary.
        let (line, tail) = rest.split_at(width.min(rest.len()));
        result.push_str(line);
        rest = tail;
        row += 1;
    }
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::Value;
    use crate::tools::ExecContext;
    use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
    use std::sync::Arc;

    async fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(Path::new("hello.txt"), b"hello")
            .await
            .expect("write failed");
        mem.write(Path::new("encoded.txt"), b"aGVsbG8=")
            .await
            .expect("write failed");
        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_encode_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("hello".to_string());

        let args = ToolArgs::new();
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "aGVsbG8=\n");
    }

    #[tokio::test]
    async fn test_decode_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("aGVsbG8=".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("decode".to_string(), Value::Bool(true));
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "hello");
    }

    #[tokio::test]
    async fn test_encode_file() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional
            .push(Value::String("/hello.txt".into()));

        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "aGVsbG8=\n");
    }

    #[tokio::test]
    async fn test_decode_file() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional
            .push(Value::String("/encoded.txt".into()));
        args.named
            .insert("decode".to_string(), Value::Bool(true));

        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "hello");
    }

    #[tokio::test]
    async fn test_encode_wrap() {
        let mut ctx = make_ctx().await;
        // Long input to trigger wrapping
        ctx.set_stdin("The quick brown fox jumps over the lazy dog".to_string());

        let mut args = ToolArgs::new();
        args.named.insert("wrap".to_string(), Value::Int(20));
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Each line should be at most 20 chars
        for line in result.text_out().as_ref().lines() {
            assert!(line.len() <= 20, "line too long: {}", line);
        }
    }

    #[tokio::test]
    async fn test_encode_no_wrap() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("The quick brown fox jumps over the lazy dog".to_string());

        let mut args = ToolArgs::new();
        args.named.insert("wrap".to_string(), Value::Int(0));
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(!result.text_out().trim_end_matches('\n').contains('\n'));
    }

    #[tokio::test]
    async fn test_decode_invalid() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("not-valid-base64!!!".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("decode".to_string(), Value::Bool(true));
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(!result.ok());
    }

    #[tokio::test]
    async fn test_roundtrip() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("roundtrip test 日本語".to_string());

        let args = ToolArgs::new();
        let encoded = Base64Tool.execute(args, &mut ctx).await;
        assert!(encoded.ok());

        ctx.set_stdin(encoded.text_out().into_owned());
        let mut args2 = ToolArgs::new();
        args2
            .named
            .insert("decode".to_string(), Value::Bool(true));
        let decoded = Base64Tool.execute(args2, &mut ctx).await;
        assert!(decoded.ok());
        assert_eq!(decoded.text_out().as_ref(), "roundtrip test 日本語");
    }

    #[tokio::test]
    async fn test_decode_with_whitespace() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("aGVs\nbG8=\n".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("decode".to_string(), Value::Bool(true));
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "hello");
    }

    #[tokio::test]
    async fn test_decode_to_binary_yields_bytes() {
        // "/wA=" decodes to [0xFF, 0x00] — not valid UTF-8. The result must be
        // a Bytes payload, not a lossy-mangled string.
        let mut ctx = make_ctx().await;
        ctx.set_stdin("/wA=".to_string());
        let mut args = ToolArgs::new();
        args.named.insert("decode".to_string(), Value::Bool(true));
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.is_bytes(), "binary decode must yield a Bytes result");
        assert_eq!(result.out_bytes(), Some(&[0xffu8, 0x00][..]));
    }

    #[tokio::test]
    async fn test_encode_binary_file() {
        // Encoding must read the file as raw bytes, not reject non-UTF-8.
        let mut ctx = make_ctx().await;
        ctx.backend
            .write(Path::new("/blob.bin"), &[0u8, 0xff, 0x10], crate::backend::WriteMode::Overwrite)
            .await
            .unwrap();
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/blob.bin".into()));
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok(), "stderr: {}", result.err);
        assert_eq!(result.text_out().as_ref(), format!("{}\n", STANDARD.encode([0u8, 0xff, 0x10])));
    }

    #[tokio::test]
    async fn test_empty_input() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("".to_string());

        let args = ToolArgs::new();
        let result = Base64Tool.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().as_ref(), "");
    }

    #[rstest::rstest]
    #[case::negative(-1, Err("-w -1"))]
    #[case::zero(0, Ok("aGVsbG8gd29ybGQ=\n"))]
    #[case::valid(8, Ok("aGVsbG8g\nd29ybGQ=\n"))]
    #[tokio::test]
    async fn test_wrap_width(#[case] width: i64, #[case] expected: Result<&str, &str>) {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("hello world".to_string());
        let mut args = ToolArgs::new();
        args.named.insert("wrap".to_string(), Value::Int(width));
        let result = Base64Tool.execute(args, &mut ctx).await;
        match expected {
            Ok(out) => {
                assert!(result.ok(), "{}", result.err);
                assert_eq!(result.text_out().as_ref(), out);
            }
            Err(named) => {
                assert_eq!(result.code, 2, "{}", result.text_out());
                assert!(result.err.contains(named), "{}", result.err);
            }
        }
    }
}
