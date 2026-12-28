//! cut — Remove sections from each line of files.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};
use std::path::Path;

use crate::ast::Value;
use crate::interpreter::ExecResult;
use crate::tools::{exec_context, schema_from_clap, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};

/// Cut tool: select portions of each line.
pub struct Cut;

/// clap-derived argv layer for cut.
#[derive(Parser, Debug)]
#[command(name = "cut", about = "Remove sections from each line")]
struct CutArgs {
    /// Field delimiter (-d)
    #[arg(short = 'd', long = "delimiter")]
    delimiter: Option<String>,

    /// Select fields by number, e.g. '1,3' or '1-3' (-f)
    #[arg(short = 'f', long = "fields")]
    fields: Option<String>,

    /// Select characters by position (-c)
    #[arg(short = 'c', long = "characters")]
    characters: Option<String>,

    /// Suppress lines with no delimiter character (-s)
    #[arg(short = 's', long = "only-delimited")]
    only_delimited: bool,

    #[command(flatten)]
    global: GlobalFlags,

    /// Files to read; reads stdin when none are given.
    paths: Vec<String>,
}

#[async_trait]
impl Tool for Cut {
    fn name(&self) -> &str {
        "cut"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &CutArgs::command(),
            "cut",
            "Remove sections from each line",
            [
                ("Extract first field (CSV)", "cut -d ',' -f 1 data.csv"),
                // Comma is significant only inside a `[...]`/`{...}` literal
                // or pattern; a field list needs no quoting.
                ("Extract fields 1 and 3", "cut -d: -f 1,3 /etc/passwd"),
                ("Extract characters 1-10", "cut -c 1-10 file.txt"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("cut: {e}")),
        };
        let parsed = match CutArgs::try_parse_from(
            std::iter::once("cut".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("cut: {e}")),
        };
        parsed.global.apply(ctx);

        // POSIX: cut accepts multiple files and concatenates their content.
        // When no file is given, read stdin.
        let mut errors = String::new();
        let input = if args.positional.is_empty() {
            match ctx.read_stdin_to_text().await {
                Ok(s) => s.unwrap_or_default(),
                Err(e) => return ExecResult::failure(2, format!("cut: {e}")),
            }
        } else {
            let paths = match ctx.positional_paths(&args) {
                Ok(p) => p,
                Err(e) => return ExecResult::failure(1, format!("cut: {e}")),
            };
            let mut acc = String::new();
            for path in paths {
                let resolved = ctx.resolve_path(&path);
                match ctx
                    .backend
                    .read_with_purpose(Path::new(&resolved), None, crate::backend::ReadPurpose::Content)
                    .await
                {
                    Ok(data) => match String::from_utf8(data) {
                        Ok(s) => {
                            if !acc.is_empty() && !acc.ends_with('\n') && !s.is_empty() {
                                acc.push('\n');
                            }
                            acc.push_str(&s);
                        }
                        Err(_) => errors.push_str(&format!("cut: {}: invalid UTF-8\n", path)),
                    },
                    Err(e) => errors.push_str(&format!("cut: {}: {}\n", path, e)),
                }
            }
            acc
        };

        let delimiter = parsed.delimiter.clone()
            .or_else(|| args.get_string("delimiter", usize::MAX))
            .or_else(|| args.get_string("d", usize::MAX))
            .unwrap_or_else(|| "\t".to_string());

        // `fields`/`characters` are named/flag values only (`-f`/`-c`), never
        // positional, so `ToolArgs::to_argv()` now rejects a `Value::Bytes`
        // spec loudly before `CutArgs::try_parse_from` ever runs (GH #164,
        // closing the root cause behind this GH #120 fix) —
        // `parsed.fields`/`parsed.characters` can no longer silently observe
        // the old `[binary: N bytes]` placeholder. Reading them directly is safe.
        let fields = parsed.fields.clone()
            .or_else(|| args.get_string("fields", usize::MAX))
            .or_else(|| args.get_string("f", usize::MAX));

        let characters = parsed.characters.clone()
            .or_else(|| args.get_string("characters", usize::MAX))
            .or_else(|| args.get_string("c", usize::MAX));

        if delimiter.chars().count() != 1 {
            return ExecResult::failure(2, "cut: delimiter must be a single character");
        }

        if fields.is_none() && characters.is_none() {
            return ExecResult::failure(2, "cut: must specify either -f or -c");
        }

        let parse_selection = |spec: &Option<String>| {
            spec.as_deref().map(Selection::parse).transpose()
        };
        let (characters, fields) = match (parse_selection(&characters), parse_selection(&fields)) {
            (Ok(characters), Ok(fields)) => (characters, fields),
            (Err(e), _) | (_, Err(e)) => {
                return ExecResult::failure(2, format!("cut: invalid list: {e}"))
            }
        };
        let delim_char = delimiter.chars().next().unwrap_or('\t');

        let mut output = Vec::new();

        for line in input.lines() {
            if ctx.checkpoint().await.is_err() {
                return kaish_tool_api::Interrupted.result("cut");
            }
            if let Some(selection) = &characters {
                // Character mode
                let chars: Vec<char> = line.chars().collect();
                output.push(selection.pick(&chars).collect());
            } else if let Some(selection) = &fields {
                // Field mode
                // A line without the delimiter has no fields to cut. GNU passes
                // it through unchanged unless `-s` (only-delimited) is set, which
                // suppresses it. Emitting an empty line (the old behavior) was
                // silent data loss.
                if !line.contains(delim_char) {
                    if !parsed.only_delimited {
                        output.push(line.to_string());
                    }
                    continue;
                }
                let parts: Vec<&str> = line.split(delim_char).collect();
                let selected: Vec<&str> = selection.pick(&parts).collect();
                output.push(selected.join(&delimiter));
            }
        }

        let result = if output.is_empty() {
            ExecResult::success("")
        } else {
            // Populate .data so `for v in $(cut …)` iterates per output line.
            // cut reads input via `.lines()` so each line is newline-clean —
            // safe to treat as a true N-item list without word-splitting risk.
            let text = format!("{}\n", output.join("\n"));
            let data = Value::Json(serde_json::Value::Array(
                output.into_iter().map(serde_json::Value::String).collect(),
            ));
            ExecResult::success_with_data(text, data)
        };
        super::with_operand_errors(result, errors)
    }
}

/// The positions a `-f` or `-c` list selects, as 0-based inclusive ranges in
/// increasing order without overlap.
///
/// GNU cut behaviour: the selected set is the UNION of all ranges/positions,
/// each position emitted at most once, in increasing order — regardless of
/// the order the ranges were specified (`cut -f 3,1` outputs field 1 then 3).
#[derive(Debug, PartialEq)]
struct Selection(Vec<(usize, usize)>);

impl Selection {
    /// Parse a list like `1,3,5`, `1-3`, `2-`, or `-4`.
    fn parse(spec: &str) -> Result<Self, String> {
        let mut ranges = Vec::new();
        for part in spec.split(',') {
            let part = part.trim();
            let refuse = |rule: &str| format!("{part:?} in {spec:?} {rule} (try: 1,3 or 2-4 or 3-)");
            let position = |text: &str| match text.parse::<usize>() {
                // `parse` accepts a sign.
                _ if !text.bytes().all(|b| b.is_ascii_digit()) => {
                    Err(refuse("is not a position or a range"))
                }
                Ok(0) => Err(refuse("is not a position: positions start at 1")),
                Ok(n) => Ok(n - 1),
                Err(_) => Err(refuse("is not a position or a range")),
            };
            let (first, last) = match part.split_once('-') {
                None => {
                    let only = position(part)?;
                    (only, only)
                }
                Some(("", "")) => return Err(refuse("has no start and no end")),
                Some(("", end)) => (0, position(end)?),
                Some((start, "")) => (position(start)?, usize::MAX),
                Some((start, end)) => (position(start)?, position(end)?),
            };
            if first > last {
                return Err(refuse("ends before it starts"));
            }
            ranges.push((first, last));
        }
        ranges.sort_unstable();
        let mut merged: Vec<(usize, usize)> = Vec::with_capacity(ranges.len());
        for (first, last) in ranges {
            match merged.last_mut() {
                Some(previous) if first <= previous.1 => previous.1 = previous.1.max(last),
                _ => merged.push((first, last)),
            }
        }
        Ok(Self(merged))
    }

    /// The selected items of `items`, in order.
    fn pick<'a, T: Copy>(&'a self, items: &'a [T]) -> impl Iterator<Item = T> + 'a {
        self.0.iter().flat_map(move |&(first, last)| {
            let end = last.saturating_add(1).min(items.len());
            items[first.min(end)..end].iter().copied()
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tools::ExecContext;
    use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
    use std::sync::Arc;

    async fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(Path::new("csv.txt"), b"alice,25,engineer\nbob,30,manager")
            .await
            .unwrap();
        mem.write(Path::new("tsv.txt"), b"one\ttwo\tthree\nfour\tfive\tsix")
            .await
            .unwrap();
        mem.write(Path::new("text.txt"), b"hello world\nfoo bar")
            .await
            .unwrap();
        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_cut_single_field() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/csv.txt".into()));
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("1".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["alice", "bob"]);
    }

    #[tokio::test]
    async fn test_cut_multiple_fields() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/csv.txt".into()));
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("1,3".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["alice,engineer", "bob,manager"]);
    }

    #[tokio::test]
    async fn test_cut_field_range() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/csv.txt".into()));
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("2-3".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["25,engineer", "30,manager"]);
    }

    #[tokio::test]
    async fn test_cut_tab_delimiter() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/tsv.txt".into()));
        args.named
            .insert("fields".to_string(), Value::String("2".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["two", "five"]);
    }

    #[tokio::test]
    async fn test_cut_characters() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/text.txt".into()));
        args.named
            .insert("characters".to_string(), Value::String("1-5".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["hello", "foo b"]);
    }

    #[tokio::test]
    async fn test_cut_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("a:b:c\n1:2:3\n".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("delimiter".to_string(), Value::String(":".into()));
        args.named
            .insert("fields".to_string(), Value::String("2".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["b", "2"]);
    }

    #[tokio::test]
    async fn test_cut_missing_field_spec() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/csv.txt".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("-f or -c"));
    }

    #[test]
    fn test_selection() {
        let pick = |spec: &str| -> Vec<usize> {
            Selection::parse(spec).unwrap().pick(&[0, 1, 2, 3, 4]).collect()
        };
        assert_eq!(pick("1"), vec![0]);
        assert_eq!(pick("1,3"), vec![0, 2]);
        assert_eq!(pick("1-3"), vec![0, 1, 2]);
        assert_eq!(pick("2-"), vec![1, 2, 3, 4]);
        assert_eq!(pick("-2"), vec![0, 1]);
        assert_eq!(pick("1,3-5"), vec![0, 2, 3, 4]);
        assert_eq!(pick("3,1,1-2"), vec![0, 1, 2]);
        assert_eq!(pick("4-9,7"), vec![3, 4]);
        assert_eq!(pick("9"), Vec::<usize>::new());
    }

    // --- Additional tests for edge cases and common patterns ---

    #[tokio::test]
    async fn test_cut_open_range_from_start() {
        // cut -f -3 (fields 1-3)
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/csv.txt".into()));
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("-2".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["alice,25", "bob,30"]);
    }

    #[tokio::test]
    async fn test_cut_out_of_range_field() {
        // Requesting field beyond available columns should return empty for that field
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/csv.txt".into()));
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("5".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Fields beyond range are silently ignored
        assert!(result.text_out().trim().is_empty() || result.text_out().lines().all(|l| l.is_empty()));
    }

    #[tokio::test]
    async fn test_cut_unicode_characters() {
        // Unicode character cutting
        let mut ctx = make_ctx().await;
        ctx.set_stdin("日本語テスト\n".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("characters".to_string(), Value::String("1-3".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "日本語");
    }

    #[tokio::test]
    async fn test_cut_empty_input() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("fields".to_string(), Value::String("1".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().is_empty());
    }

    #[tokio::test]
    async fn test_cut_single_column_csv() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("value1\nvalue2\nvalue3\n".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("1".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["value1", "value2", "value3"]);
    }

    #[tokio::test]
    async fn test_cut_mixed_ranges_and_single() {
        // Common pattern: cut -f 1,3-5,7
        let mut ctx = make_ctx().await;
        ctx.set_stdin("a,b,c,d,e,f,g,h\n".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("1,3-5,7".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "a,c,d,e,g");
    }

    #[tokio::test]
    async fn test_cut_multi_char_delimiter_error() {
        // Bug L: multi-character delimiter should error, not silently truncate
        let mut ctx = make_ctx().await;
        ctx.set_stdin("a::b::c\n".to_string());

        let mut args = ToolArgs::new();
        args.named
            .insert("delimiter".to_string(), Value::String("::".into()));
        args.named
            .insert("fields".to_string(), Value::String("1".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("single character"));
    }

    /// POSIX: `cut FILE1 FILE2` reads from both files in order and applies
    /// the same field/character selection to the concatenated input.
    #[tokio::test]
    async fn test_cut_multiple_files_concatenate() {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(Path::new("a.csv"), b"alice,25\nbob,30\n").await.unwrap();
        mem.write(Path::new("b.csv"), b"carol,40\n").await.unwrap();
        vfs.mount("/", mem);
        let mut ctx = ExecContext::new(Arc::new(vfs));

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("/a.csv".into()));
        args.positional.push(Value::String("/b.csv".into()));
        args.named
            .insert("delimiter".to_string(), Value::String(",".into()));
        args.named
            .insert("fields".to_string(), Value::String("1".into()));

        let result = Cut.execute(args, &mut ctx).await;
        assert!(result.ok(), "cut multi-file should succeed: {}", result.err);
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines, vec!["alice", "bob", "carol"], "expected concat of both files");
    }
}
