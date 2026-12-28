//! tr — Translate or delete characters.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};
use std::collections::HashMap;

use super::checkpoint_chunks;
use crate::interpreter::{ExecResult, OutputData};
use crate::tools::{exec_context, schema_from_clap, ExecContext, ToolCtx, GlobalFlags, Tool, ToolArgs, ToolSchema};

/// Tr tool: translate, squeeze, or delete characters.
pub struct Tr;

/// clap-derived argv layer for tr.
#[derive(Parser, Debug)]
#[command(name = "tr", about = "Translate or delete characters")]
struct TrArgs {
    /// Delete characters in SET1 (-d)
    #[arg(short = 'd', long = "delete")]
    delete: bool,

    /// Squeeze repeated characters (-s)
    #[arg(short = 's', long = "squeeze")]
    squeeze: bool,

    /// Use the complement of SET1 (operate on chars NOT in SET1) (-c/-C)
    #[arg(short = 'c', short_alias = 'C', long = "complement")]
    complement: bool,

    #[command(flatten)]
    global: GlobalFlags,

    /// SET1 and SET2 — characters in SET1 are translated to SET2.
    sets: Vec<String>,
}

#[async_trait]
impl Tool for Tr {
    fn name(&self) -> &str {
        "tr"
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &TrArgs::command(),
            "tr",
            "Translate or delete characters",
            [
                ("Lowercase to uppercase", "echo hello | tr a-z A-Z"),
                ("Delete characters", "echo 'a1b2c3' | tr -d '0-9'"),
                ("Keep only digits (complement)", "echo 'a1b2c3' | tr -cd '[:digit:]'"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        let ctx = exec_context(ctx);
        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("tr: {e}")),
        };
        let parsed = match TrArgs::try_parse_from(
            std::iter::once("tr".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("tr: {e}")),
        };
        parsed.global.apply(ctx);

        let set1 = match args.get_string("set1", 0) {
            Some(s) => s,
            None => return ExecResult::failure(2, "tr: missing SET1 argument"),
        };

        let set2 = args.get_string("set2", 1);
        let delete = parsed.delete;
        let squeeze = parsed.squeeze;
        let complement = parsed.complement;

        let input = match ctx.read_stdin_to_text().await {
            Ok(s) => s.unwrap_or_default(),
            Err(e) => return ExecResult::failure(2, format!("tr: {e}")),
        };

        // Expand character classes and ranges
        let chars1 = expand_char_set(&set1);
        let chars2 = set2.as_ref().map(|s| expand_char_set(s));

        // `-c` complements SET1: every membership test against chars1 is
        // inverted, so the operation applies to characters NOT in SET1.
        let set1_members = CharMap::set(&chars1);
        let in_set1 = |c: char| set1_members.contains(c) != complement;

        let output = if delete {
            // Delete mode: remove all characters in (the possibly-complemented)
            // set1 — `tr -cd '[:digit:]'` keeps only digits.
            let mut result = String::with_capacity(input.len());
            for chunk in checkpoint_chunks(&input) {
                if ctx.checkpoint().await.is_err() {
                    return kaish_tool_api::Interrupted.result("tr");
                }
                result.extend(chunk.chars().filter(|&c| !in_set1(c)));
            }
            result
        } else if let Some(ref c2) = chars2 {
            // Translate mode. Plain: a char in set1 maps positionally to set2.
            // Complement: every char in the complement (i.e. NOT in the original
            // set1) maps to set2's *last* char — a simplification of GNU's
            // positional mapping that's right whenever set2 is a single char
            // (the overwhelmingly common `tr -c SET ' '` idiom).
            let translation = CharMap::translation(&chars1, c2);
            let mut translated = String::with_capacity(input.len());
            for chunk in checkpoint_chunks(&input) {
                if ctx.checkpoint().await.is_err() {
                    return kaish_tool_api::Interrupted.result("tr");
                }
                translated.extend(chunk.chars().map(|c| {
                    if !complement {
                        translation.get(c).unwrap_or(c)
                    } else if in_set1(c) {
                        *c2.last().unwrap_or(&c)
                    } else {
                        c
                    }
                }));
            }

            if squeeze {
                // Squeeze only the characters translation can actually emit. In
                // complement mode that's just set2's last char; otherwise all of
                // set2. (Squeezing all of set2 in complement mode would wrongly
                // collapse pass-through set1 chars that happen to be in set2.)
                let squeezed = if complement {
                    let last: Vec<char> = c2.last().copied().into_iter().collect();
                    squeeze_chars(&translated, &last, ctx).await
                } else {
                    squeeze_chars(&translated, c2, ctx).await
                };
                match squeezed {
                    Ok(s) => s,
                    Err(i) => return i.result("tr"),
                }
            } else {
                translated
            }
        } else if squeeze {
            // Squeeze-only mode: squeeze runs of chars in the (complemented) set1.
            match squeeze_set(&input, in_set1, ctx).await {
                Ok(s) => s,
                Err(i) => return i.result("tr"),
            }
        } else {
            return ExecResult::failure(2, "tr: SET2 required for translation");
        };

        ExecResult::with_output(OutputData::text(output))
    }
}

/// Interpret C-style backslash escapes in a tr SET string, producing a new
/// string with escape sequences replaced by their actual characters.
///
/// Supported escapes (matching GNU tr):
/// - `\a` → BEL (0x07)
/// - `\b` → BS  (0x08)
/// - `\f` → FF  (0x0C)
/// - `\n` → LF  (0x0A)
/// - `\r` → CR  (0x0D)
/// - `\t` → HT  (0x09)
/// - `\v` → VT  (0x0B)
/// - `\\` → `\`
/// - `\NNN` → octal codepoint (1–3 octal digits)
/// - Any other `\X` is kept as-is (GNU tr passes unknown escapes through).
fn parse_escapes(spec: &str) -> String {
    let mut result = String::with_capacity(spec.len());
    let mut chars = spec.chars().peekable();

    while let Some(c) = chars.next() {
        if c != '\\' {
            result.push(c);
            continue;
        }

        match chars.next() {
            None => {
                // Trailing backslash — keep literally (GNU tr behavior).
                result.push('\\');
            }
            Some('a') => result.push('\x07'),
            Some('b') => result.push('\x08'),
            Some('f') => result.push('\x0C'),
            Some('n') => result.push('\n'),
            Some('r') => result.push('\r'),
            Some('t') => result.push('\t'),
            Some('v') => result.push('\x0B'),
            Some('\\') => result.push('\\'),
            Some(d) if d.is_ascii_digit() && d != '8' && d != '9' => {
                // Octal: consume up to 2 more octal digits (total 1–3).
                let mut octal = String::with_capacity(3);
                octal.push(d);
                for _ in 0..2 {
                    match chars.peek() {
                        Some(&next)
                            if next.is_ascii_digit() && next != '8' && next != '9' =>
                        {
                            octal.push(next);
                            chars.next();
                        }
                        _ => break,
                    }
                }
                // `octal` contains 1–3 digits from '0'–'7'; u32 parse cannot
                // fail — but we propagate gracefully rather than panicking.
                let Ok(codepoint) = u32::from_str_radix(&octal, 8) else {
                    result.push('\\');
                    result.push_str(&octal);
                    continue;
                };
                // Values above 0x7F are byte values; map them directly.
                if let Some(ch) = char::from_u32(codepoint) {
                    result.push(ch);
                } else {
                    // Non-scalar codepoint — keep original escape literally.
                    result.push('\\');
                    result.push_str(&octal);
                }
            }
            Some(other) => {
                // Unknown escape — pass through as-is (GNU tr behavior).
                result.push('\\');
                result.push(other);
            }
        }
    }

    result
}

/// Expand a character set specification.
/// Supports: C-style escapes (\n, \t, \ooo, etc.), literal characters,
/// ranges (a-z), and classes ([:alpha:], [:digit:], etc.)
fn expand_char_set(spec: &str) -> Vec<char> {
    // First pass: interpret C-style backslash escapes.
    let unescaped = parse_escapes(spec);

    let mut chars = Vec::new();
    let mut iter = unescaped.chars().peekable();

    while let Some(c) = iter.next() {
        if c == '[' && iter.peek() == Some(&':') {
            // Character class like [:alpha:]
            iter.next(); // consume ':'
            let mut class_name = String::new();
            while let Some(&ch) = iter.peek() {
                if ch == ':' {
                    iter.next(); // consume ':'
                    if iter.peek() == Some(&']') {
                        iter.next(); // consume ']'
                    }
                    break;
                }
                class_name.push(ch);
                iter.next();
            }

            match class_name.as_str() {
                "alpha" => {
                    chars.extend('a'..='z');
                    chars.extend('A'..='Z');
                }
                "upper" => chars.extend('A'..='Z'),
                "lower" => chars.extend('a'..='z'),
                "digit" => chars.extend('0'..='9'),
                "alnum" => {
                    chars.extend('a'..='z');
                    chars.extend('A'..='Z');
                    chars.extend('0'..='9');
                }
                "space" => chars.extend([' ', '\t', '\n', '\r', '\x0b', '\x0c']),
                "blank" => chars.extend([' ', '\t']),
                _ => {} // Unknown class, ignore
            }
        } else if iter.peek() == Some(&'-') {
            // Range like a-z
            iter.next(); // consume '-'
            if let Some(&end) = iter.peek() {
                iter.next(); // consume end char
                let start = c as u32;
                let end = end as u32;
                if start <= end {
                    for code in start..=end {
                        if let Some(ch) = char::from_u32(code) {
                            chars.push(ch);
                        }
                    }
                }
            } else {
                chars.push(c);
                chars.push('-');
            }
        } else {
            chars.push(c);
        }
    }

    chars
}

/// A character-to-character table: an array for ASCII, a map for the rest.
struct CharMap {
    ascii: [Option<char>; 128],
    other: HashMap<char, char>,
}

impl CharMap {
    /// Map each character to itself, for membership tests.
    fn set(members: &[char]) -> Self {
        Self::translation(members, members)
    }

    /// Map SET1 to SET2 by position. The last character of a shorter SET2
    /// repeats, an empty SET2 changes nothing, and the first of a repeated
    /// SET1 character wins.
    fn translation(from: &[char], to: &[char]) -> Self {
        let mut map = Self { ascii: [None; 128], other: HashMap::new() };
        for (position, &c) in from.iter().enumerate() {
            let target = *to.get(position).or(to.last()).unwrap_or(&c);
            match map.ascii.get_mut(c as usize) {
                Some(slot) => *slot = slot.or(Some(target)),
                None => {
                    map.other.entry(c).or_insert(target);
                }
            }
        }
        map
    }

    fn get(&self, c: char) -> Option<char> {
        match self.ascii.get(c as usize) {
            Some(slot) => *slot,
            None => self.other.get(&c).copied(),
        }
    }

    fn contains(&self, c: char) -> bool {
        self.get(c).is_some()
    }
}

/// Squeeze repeated characters from a set.
async fn squeeze_chars(
    input: &str,
    squeeze_set: &[char],
    ctx: &mut ExecContext,
) -> Result<String, kaish_tool_api::Interrupted> {
    let members = CharMap::set(squeeze_set);
    self::squeeze_set(input, |c| members.contains(c), ctx).await
}

/// Squeeze runs of characters matching `in_set` (predicate form, so `-c`
/// complement squeezing can invert membership).
async fn squeeze_set(
    input: &str,
    in_set: impl Fn(char) -> bool,
    ctx: &mut ExecContext,
) -> Result<String, kaish_tool_api::Interrupted> {
    let mut result = String::new();
    let mut prev: Option<char> = None;

    for chunk in checkpoint_chunks(input) {
        ctx.checkpoint().await?;
        for c in chunk.chars() {
            let should_squeeze = prev == Some(c) && in_set(c);
            if !should_squeeze {
                result.push(c);
            }
            prev = Some(c);
        }
    }

    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tools::ExecContext;
    use crate::ast::Value;
    use crate::vfs::{MemoryFs, VfsRouter};
    use std::sync::Arc;

    fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        vfs.mount("/", MemoryFs::new());
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_tr_basic_translate() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("aeiou".into()));
        args.positional.push(Value::String("12345".into()));

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "h2ll4");
    }

    #[tokio::test]
    async fn test_tr_lowercase_to_uppercase() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello world".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("a-z".into()));
        args.positional.push(Value::String("A-Z".into()));

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "HELLO WORLD");
    }

    #[tokio::test]
    async fn test_tr_delete() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello world".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("aeiou".into()));
        args.flags.insert("d".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "hll wrld");
    }

    #[tokio::test]
    async fn test_tr_squeeze() {
        let mut ctx = make_ctx();
        ctx.set_stdin("heeello   woooorld".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("eo ".into()));
        args.positional.push(Value::String("eo ".into()));
        args.flags.insert("s".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        // After translate (eo -> eo, identity), squeeze removes consecutive chars in set2
        assert_eq!(&*result.text_out(), "hello world");
    }

    #[tokio::test]
    async fn test_tr_char_class_digit() {
        let mut ctx = make_ctx();
        ctx.set_stdin("abc123def456".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("[:digit:]".into()));
        args.flags.insert("d".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "abcdef");
    }

    #[tokio::test]
    async fn test_tr_missing_set1() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello".to_string());

        let args = ToolArgs::new();
        let result = Tr.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("SET1"));
    }

    #[tokio::test]
    async fn test_tr_missing_set2_without_delete() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("abc".into()));

        let result = Tr.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("SET2"));
    }

    #[test]
    fn test_expand_char_set() {
        assert_eq!(expand_char_set("abc"), vec!['a', 'b', 'c']);
        assert_eq!(expand_char_set("a-c"), vec!['a', 'b', 'c']);
        assert_eq!(expand_char_set("0-2"), vec!['0', '1', '2']);
        assert!(expand_char_set("[:digit:]").len() == 10);
        assert!(expand_char_set("[:alpha:]").contains(&'m'));
        assert!(expand_char_set("[:alpha:]").contains(&'M'));
        assert_eq!(expand_char_set("[:alpha:]").len(), 52);
    }

    #[tokio::test]
    async fn test_tr_delete_alpha_class() {
        let mut ctx = make_ctx();
        ctx.set_stdin("ABC123def456".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("[:alpha:]".into()));
        args.flags.insert("d".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "123456");
    }

    // --- Additional tests for common patterns ---

    #[tokio::test]
    async fn test_tr_delete_and_squeeze() {
        // tr -ds (delete + squeeze - common for cleanup)
        let mut ctx = make_ctx();
        ctx.set_stdin("hello   world!!!".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("!".into()));
        args.flags.insert("d".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "hello   world");
    }

    #[tokio::test]
    async fn test_tr_newline_to_space() {
        // Common pattern: tr '\n' ' '
        let mut ctx = make_ctx();
        ctx.set_stdin("line1\nline2\nline3".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("\n".into()));
        args.positional.push(Value::String(" ".into()));

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "line1 line2 line3");
    }

    #[tokio::test]
    async fn test_tr_delete_non_printable() {
        // Delete control characters except newline
        let mut ctx = make_ctx();
        ctx.set_stdin("hello\x00\x01world\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("\x00\x01".into()));
        args.flags.insert("d".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "helloworld\n");
    }

    #[tokio::test]
    async fn test_tr_squeeze_spaces() {
        // tr -s ' ' (squeeze multiple spaces)
        let mut ctx = make_ctx();
        ctx.set_stdin("hello     world".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String(" ".into()));
        args.positional.push(Value::String(" ".into()));
        args.flags.insert("s".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "hello world");
    }

    #[tokio::test]
    async fn test_tr_rot13() {
        // ROT13 encoding
        let mut ctx = make_ctx();
        ctx.set_stdin("hello".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("a-zA-Z".into()));
        args.positional.push(Value::String("n-za-mN-ZA-M".into()));

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "uryyb");
    }

    #[tokio::test]
    async fn test_tr_delete_digits() {
        let mut ctx = make_ctx();
        ctx.set_stdin("abc123def456".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("0-9".into()));
        args.flags.insert("d".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "abcdef");
    }

    #[tokio::test]
    async fn test_tr_empty_input() {
        let mut ctx = make_ctx();
        ctx.set_stdin("".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("a-z".into()));
        args.positional.push(Value::String("A-Z".into()));

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().is_empty());
    }

    #[tokio::test]
    async fn test_tr_no_matches() {
        let mut ctx = make_ctx();
        ctx.set_stdin("hello world".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("xyz".into()));
        args.positional.push(Value::String("XYZ".into()));

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "hello world");
    }

    #[tokio::test]
    async fn test_tr_char_class_space() {
        // Delete whitespace
        let mut ctx = make_ctx();
        ctx.set_stdin("hello\t world\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("[:space:]".into()));
        args.flags.insert("d".to_string());

        let result = Tr.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "helloworld");
    }
}
