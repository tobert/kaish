//! grep — Search for patterns in files or stdin.
//!
//! Uses ripgrep's `grep-searcher` + `grep-regex` libraries as the
//! underlying engine: binary detection, encoding sniffing, multiline
//! support, and correct context-break handling all come from there. The
//! kaish builtin keeps its existing schema and exit-code semantics.

use async_trait::async_trait;
use clap::{CommandFactory, Parser};
use grep_regex::{RegexMatcher, RegexMatcherBuilder};
use grep_searcher::{BinaryDetection, Encoding, Searcher, SearcherBuilder};
use regex::RegexBuilder;
use std::ops::ControlFlow;
use std::path::{Path, PathBuf};
use std::sync::{Arc, Mutex};

use crate::backend_walker_fs::BackendWalkerFs;
use crate::interpreter::{ExecResult, OutputData, OutputNode};
use crate::tools::builtin::grep_engine::{AccumulatorSink, ContextKind, SearchEvent};
use crate::tools::builtin::read_repeatable_strings;
use crate::tools::builtin::regex_dialect::{gnu_bre_to_regex, regex_fix_hint, translate_strict_ere};
use crate::tools::{exec_context, note_skipped_mounts, schema_from_clap, ExecContext, ToolCtx, GlobalFlags, RefusedFlag, Tool, ToolArgs, ToolSchema, validate_against_schema};
use crate::validator::{IssueCode, ValidationIssue};
use crate::walker::{
    build_file_types, list_file_types, ErrorCallback, FileWalker, GlobPath, IncludeExclude,
    WalkOptions, WalkerError,
};

/// Grep tool: search for patterns in text.
pub struct Grep;

/// clap-derived argv layer for grep.
#[derive(Parser, Debug)]
#[command(name = "grep", about = "Search for patterns in files or stdin")]
struct GrepArgs {
    /// Case-insensitive matching.
    #[arg(short = 'i', long = "ignore-case", visible_alias = "ignore_case")]
    ignore_case: bool,

    /// Prefix output with line numbers.
    #[arg(short = 'n', long = "line-number", visible_alias = "line_number")]
    line_number: bool,

    /// Select non-matching lines.
    #[arg(short = 'v', long = "invert")]
    invert: bool,

    /// Only print count of matching lines.
    #[arg(short = 'c', long = "count")]
    count: bool,

    /// Print only the matched parts.
    #[arg(short = 'o', long = "only-matching", visible_alias = "only_matching")]
    only_matching: bool,

    /// Quiet mode, only return exit code.
    #[arg(short = 'q', long = "quiet")]
    quiet: bool,

    /// Print only filenames with matches.
    #[arg(short = 'l', long = "files-with-matches", visible_alias = "files_with_matches")]
    files_with_matches: bool,

    /// Match whole words only.
    #[arg(short = 'w', long = "word-regexp", visible_alias = "word_regexp")]
    word_regexp: bool,

    /// Match whole lines only. Overrides -w.
    #[arg(short = 'x', long = "line-regexp", visible_alias = "line_regexp")]
    line_regexp: bool,

    /// Search directories recursively. Symlinks, devices, FIFOs, and sockets
    /// found inside are skipped; a path named on the command line is read.
    #[arg(short = 'r', long = "recursive")]
    recursive: bool,

    /// Like -r, but also read symlinks to files found inside. A symlinked
    /// directory is not entered.
    #[arg(id = "R", short = 'R')]
    recursive_upper: bool,

    /// Let a match span lines: `grep -U -E '(?s)start.*?end' file`. `.` matches
    /// a newline only after `(?s)`; `\s`, `\W`, and `[^a]` always can. Each input
    /// is read whole before the search. `-c` counts every line a match covers.
    #[arg(short = 'U', long = "multiline")]
    multiline: bool,

    /// Extended regex (POSIX -E): `grep -E 'foo|bar'`. Bare `( ) { } | + ?`
    /// are operators and a backslashed one is literal (`\|` is a `|`). Without
    /// -E, grep reads GNU BRE, as GNU grep does: `grep 'foo\|bar'`, and a bare
    /// `(` is literal.
    #[arg(id = "extended_regexp", short = 'E', long = "extended-regexp", visible_alias = "extended_regexp")]
    _extended: bool,

    /// Fixed strings (POSIX -F): every character of the pattern is literal,
    /// as in `grep -F 'a|b'`.
    ///
    /// Implemented by escaping every metachar via `regex::escape`.
    #[arg(id = "fixed_strings", short = 'F', long = "fixed-strings", visible_alias = "fixed_strings")]
    _fixed: bool,

    /// Print NUM lines after match.
    #[arg(short = 'A', long = "after-context", visible_alias = "after_context")]
    after_context: Option<String>,

    /// Print NUM lines before match.
    #[arg(short = 'B', long = "before-context", visible_alias = "before_context")]
    before_context: Option<String>,

    /// Print NUM lines before and after match.
    #[arg(short = 'C', long = "context")]
    context: Option<String>,

    /// Include only files matching pattern (repeatable).
    #[arg(long = "include")]
    include: Vec<String>,

    /// Exclude files matching pattern (repeatable).
    #[arg(long = "exclude")]
    exclude: Vec<String>,

    /// Force a specific text encoding.
    #[arg(long = "encoding")]
    encoding: Option<String>,

    /// Binary handling: quit (default), text, without-match.
    #[arg(long = "binary")]
    binary: Option<String>,

    /// Filter the recursive walk to files of the given type(s), e.g.
    /// `--ftype rust`. Repeatable. `--ftype` is the kaish-wide file-type
    /// filter (see `--ftype-list`).
    #[arg(long = "ftype")]
    ftype: Vec<String>,

    /// Exclude files of the given type(s) from the recursive walk. Repeatable.
    #[arg(long = "ftype-not")]
    ftype_not: Vec<String>,

    /// List known file types (TYPE → globs) and exit. No pattern needed.
    #[arg(long = "ftype-list")]
    ftype_list: bool,

    /// Include hidden files and directories (dotfiles) in the recursive walk.
    /// Off by default; applies to `-r` and `-R` only.
    #[arg(long = "hidden")]
    hidden: bool,

    /// Stop after NUM matching lines per file (GNU `--max-count`/`-m`).
    #[arg(short = 'm', long = "max-count")]
    max_count: Option<String>,

    /// Descend into other mounts during `-r`. By default the walk stays in
    /// the mount region where it starts (see `set -o crossmounts`).
    #[arg(long = "cross-mounts")]
    cross_mounts: bool,

    /// Print each matching line as LINE:HASH:TEXT (FILE:LINE:HASH:TEXT across
    /// several files), context lines too. `edit` takes LINE:HASH as an
    /// anchor. Needs FILE operands; -o anchors the whole line.
    #[arg(long)]
    hashline: bool,

    #[command(flatten)]
    global: GlobalFlags,

    /// Pattern to search for, followed by optional file paths. GNU BRE by
    /// default: `grep 'fn consult('` matches the text `fn consult(`.
    pattern: Vec<String>,
}

/// Appended to every default-mode refusal: the reader may have meant ERE.
const BRE_REFUSAL_TAIL: &str = "grep without -E reads GNU BRE; pass -E for ERE, as in `grep -E '(a|b)'`";

/// The pattern the regex engine compiles for grep's three modes, and the GNU
/// warnings to print for it. `-F` escapes every character; `-E` is strict
/// ERE, translated in full (classes and escapes both); the default is GNU
/// BRE, also translated in full. The error is the whole refusal text.
fn engine_pattern(
    pattern: &str,
    fixed: bool,
    extended: bool,
) -> Result<(String, Vec<String>), String> {
    if fixed {
        return Ok((regex::escape(pattern), Vec::new()));
    }
    if extended {
        // GNU grep reads a `{`/`*`/`+`/`?` with nothing before it to repeat
        // as a literal character (confirmed against `/usr/bin/grep -E`) —
        // `sed -E` does not share this leniency, see `translate_strict_ere`.
        return translate_strict_ere(pattern, "", true)
            .map(|translation| (translation.pattern, translation.warnings))
            .map_err(|message| format!("grep: {message}"));
    }
    gnu_bre_to_regex(pattern, BRE_REFUSAL_TAIL)
        .map(|translation| (translation.pattern, translation.warnings))
        .map_err(|message| format!("grep: {message}"))
}

/// The refusal for a pattern the regex engine rejected. In the default mode
/// the engine saw the translated pattern, so say so.
fn engine_error(error: &dyn std::fmt::Display, extended: bool) -> String {
    if extended {
        format!("grep: invalid regex pattern: {error}")
    } else {
        format!(
            "grep: invalid regex pattern: {error} (the pattern above is the GNU BRE \
             translated for the regex engine; pass -E to write ERE directly)"
        )
    }
}

/// Flags grep rejects on purpose; see [`Tool::refused_flags`].
pub(crate) const REFUSED_FLAGS: &[RefusedFlag] = &[
    RefusedFlag::new(
        &["-P", "--perl-regexp"],
        "kaish grep reads GNU BRE, or ERE with -E, without look-around or back-references. Run `grep -E '[0-9]+' FILE`: write `[0-9]` for `\\d` and `[[:space:]]` for `\\s`.",
    ),
];

#[async_trait]
impl Tool for Grep {
    fn name(&self) -> &str {
        "grep"
    }

    fn refused_flags(&self) -> &[RefusedFlag] {
        REFUSED_FLAGS
    }

    fn schema(&self) -> ToolSchema {
        schema_from_clap(
            &GrepArgs::command(),
            "grep",
            "Search for patterns in files or stdin",
            [
                ("Search for a pattern in a file", "grep pattern file.txt"),
                ("Match case-insensitively", "grep -i ERROR log.txt"),
                ("Show line numbers", "grep -n TODO *.rs"),
                ("Extract matched text only", "grep -o 'https://[^\"]*' file.html"),
                ("Show 2 lines of context around matches", "grep -C 2 error log.txt"),
                ("Search a directory tree", "grep -r TODO src/"),
                ("Match a literal paren", "grep -n 'fn consult(' src/lib.rs"),
                ("Match either alternative", r"grep 'foo\|bar' file.txt"),
                ("Use ERE operators", "grep -E '(GET|POST) /api' access.log"),
                ("Limit a recursive search by filename", "grep -rn TODO . --include='*.rs'"),
            ],
        )
            .with_effect(crate::tools::ToolEffect::ReadOnly)
    }

    fn validate(&self, args: &ToolArgs) -> Vec<ValidationIssue> {
        let mut issues = validate_against_schema(args, &self.schema());

        // Skip regex syntax check when -F is set: pattern will be escaped at runtime.
        let fixed = args.has_flag("F") || args.has_flag("fixed-strings");
        // Don't validate if pattern looks dynamic (contains shell expansion markers)
        if !fixed
            && let Some(pattern) = args.get_string("pattern", 0)
            && !pattern.contains("<dynamic>")
        {
            // Validate the pattern that actually runs, translated the same way
            // execute() translates it.
            let extended = args.has_flag("E") || args.has_flag("extended-regexp");
            match engine_pattern(&pattern, false, extended) {
                Err(message) => issues.push(
                    ValidationIssue::error(IssueCode::InvalidRegex, message).with_command(self.name()),
                ),
                Ok((engine, _)) => {
                    if let Err(e) = regex::Regex::new(&engine) {
                        let issue = ValidationIssue::error(
                            IssueCode::InvalidRegex,
                            engine_error(&e, extended),
                        );
                        let issue = if extended {
                            issue.with_suggestion(
                                regex_fix_hint(&engine)
                                    .unwrap_or("escape the literal character the engine could not place"),
                            )
                        } else {
                            issue
                        };
                        issues.push(issue.with_command(self.name()));
                    }
                }
            }
        }
        issues
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        // GNU grep prints pattern warnings (`stray \ before d`) on stderr and
        // still runs the search.
        let mut warnings = Vec::new();
        let mut result = self.search(args, ctx, &mut warnings).await;
        if !warnings.is_empty() {
            let mut err: String = warnings
                .iter()
                .map(|warning| format!("grep: warning: {warning}\n"))
                .collect();
            err.push_str(&result.err);
            result.err = err;
        }
        result
    }
}

impl Grep {
    /// The search itself; pattern warnings collect in `warnings`.
    async fn search(
        &self,
        mut args: ToolArgs,
        ctx: &mut dyn ToolCtx,
        warnings: &mut Vec<String>,
    ) -> ExecResult {
        let ctx = exec_context(ctx);
        args.flagify_bool_named(&self.schema());

        let argv = match args.to_argv() {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
        };
        let parsed = match GrepArgs::try_parse_from(
            std::iter::once("grep".to_string()).chain(argv),
        ) {
            Ok(p) => p,
            Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
        };
        parsed.global.apply(ctx);
        let wants_anchors = parsed.global.apply_hashline(parsed.hashline, ctx);

        // `--ftype-list` is a pure info query: emit the TYPE→globs table and
        // exit, no pattern required.
        if parsed.ftype_list {
            let rows: Vec<OutputNode> = list_file_types()
                .into_iter()
                .map(|(name, globs)| OutputNode::new(&name).with_cells(vec![globs.join(", ")]))
                .collect();
            let table = OutputData::table(vec!["TYPE".to_string(), "GLOBS".to_string()], rows);
            return ExecResult::with_output(table);
        }

        // Build the file-type filter from `--ftype`/`--ftype-not`. Repeatable
        // value flags arrive as `Json(Array)` (or a bare `String` for one) —
        // read them off the raw args like sed's `-e`, so a non-string
        // occurrence is an error rather than its JSON text. An
        // unknown type name is loud (exit 2), never a silent empty match. The
        // filter only takes effect on the `-r` walk below, but we validate the
        // names here regardless so a typo is caught on any invocation.
        let ftype_select = match read_repeatable_strings(&args, "ftype") {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
        };
        let ftype_negate = match read_repeatable_strings(&args, "ftype-not") {
            Ok(v) => v,
            Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
        };
        let file_types = match build_file_types(&ftype_select, &ftype_negate) {
            Ok(t) => t,
            Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
        };
        let include_hidden = parsed.hidden;

        let pattern = match args.get_string("pattern", 0) {
            Some(p) => p,
            None => return ExecResult::failure(2, "grep: missing pattern argument"),
        };

        let ignore_case = args.has_flag("ignore-case") || args.has_flag("i");
        let line_number = args.has_flag("line-number") || args.has_flag("n");
        let invert = args.has_flag("invert") || args.has_flag("v");
        let count_only = args.has_flag("count") || args.has_flag("c");
        let only_matching = args.has_flag("only-matching") || args.has_flag("o");
        let quiet = args.has_flag("quiet") || args.has_flag("q");
        let files_only = args.has_flag("files-with-matches") || args.has_flag("l");
        let word_regexp = args.has_flag("word-regexp") || args.has_flag("w");
        let line_regexp = args.has_flag("line-regexp") || args.has_flag("x");
        let recursive = args.has_flag("recursive") || args.has_flag("r") || args.has_flag("R");
        let fixed_strings = args.has_flag("F") || args.has_flag("fixed-strings");

        // Context values come from the clap layer: the kernel binds `-A 5` /
        // `--after-context=5` under the kebab long-flag name, so re-reading
        // the raw named map by snake_case id silently dropped them (bug the
        // kernel-routed realworld port exposed 2026-06-11). A non-numeric
        // value is a loud error, not a silently ignored flag.
        fn parse_context(name: &str, value: &Option<String>) -> Result<Option<usize>, String> {
            match value {
                None => Ok(None),
                Some(s) => s.parse::<usize>().map(Some).map_err(|_| {
                    format!("grep: invalid {name} value {s:?} (expected a non-negative number)")
                }),
            }
        }
        let context = match parse_context("--context", &parsed.context) {
            Ok(c) => c,
            Err(e) => return ExecResult::failure(2, e),
        };
        let after_context = match parse_context("--after-context", &parsed.after_context) {
            Ok(c) => c.or(context),
            Err(e) => return ExecResult::failure(2, e),
        };
        let before_context = match parse_context("--before-context", &parsed.before_context) {
            Ok(c) => c.or(context),
            Err(e) => return ExecResult::failure(2, e),
        };

        let multiline = args.has_flag("multiline") || args.has_flag("U");
        let encoding = args.get_string("encoding", usize::MAX);
        let binary_mode = args
            .get_string("binary", usize::MAX)
            .unwrap_or_else(|| "quit".into());
        let binary_detection = match binary_mode.as_str() {
            "none" | "text" => BinaryDetection::none(),
            "without-match" => BinaryDetection::convert(b'\x00'),
            // Default: quit on first null byte (skips most binary content
            // gracefully; matches the legacy "skip non-UTF-8" intent).
            _ => BinaryDetection::quit(b'\x00'),
        };

        // One translation feeds every search path below: streaming stdin, the
        // chunked single-file scanner, and the whole-buffer searcher.
        let extended = args.has_flag("E") || args.has_flag("extended-regexp");
        let (escaped, pattern_warnings) = match engine_pattern(&pattern, fixed_strings, extended) {
            Ok(translated) => translated,
            Err(message) => return ExecResult::failure(2, message),
        };
        warnings.extend(pattern_warnings);
        // -w follows GNU: the match is not preceded or followed by a word
        // character. The group keeps an alternation inside the boundaries, and
        // the half boundaries let a pattern start or end on punctuation
        // (`grep -w 'KjCaller {'`).
        // -x wins over -w, as in GNU grep: the whole line is the match.
        let final_pattern = if line_regexp {
            format!("^(?:{escaped})$")
        } else if word_regexp {
            format!(r"\b{{start-half}}(?:{escaped})\b{{end-half}}")
        } else {
            escaped
        };

        // `regex::Regex` is still used by the streaming-stdin fast path
        // (line-by-line writes through pipe_stdout) where the full Searcher
        // machinery is overkill.
        let regex = match RegexBuilder::new(&final_pattern)
            .case_insensitive(ignore_case)
            .multi_line(multiline)
            .build()
        {
            Ok(r) => r,
            Err(e) => {
                return ExecResult::failure(2, engine_error(&e, extended))
            }
        };

        // RegexMatcher drives the Searcher; same pattern, same flags.
        let matcher = match RegexMatcherBuilder::new()
            .case_insensitive(ignore_case)
            .multi_line(multiline)
            .build(&final_pattern)
        {
            Ok(m) => m,
            Err(e) => {
                return ExecResult::failure(2, engine_error(&e, extended))
            }
        };

        // `--max-count N`: stop after N matching lines per file (GNU semantics).
        // `--max-count 0` matches nothing. A non-numeric value is a loud usage
        // error, reusing the same parser as the context flags.
        let max_count = match parse_context("--max-count", &parsed.max_count) {
            Ok(c) => c,
            Err(e) => return ExecResult::failure(2, e),
        };

        let grep_opts = GrepOptions {
            show_line_numbers: line_number,
            invert,
            only_matching,
            before_context,
            after_context,
            show_filename: false, // Will be set for multi-file
            multiline,
            encoding: encoding.clone(),
            binary_detection,
            // `-q` and `-l` need to know only whether anything matches.
            max_count: if quiet || files_only {
                Some(max_count.map_or(1, |max| max.min(1)))
            } else {
                max_count
            },
            counts_only: quiet || files_only || count_only,
            anchors: wants_anchors.then(|| ctx.line_hasher.clone()),
        };
        // Checks apply whenever --hashline is asked for; --json only wins the render.
        let hashline = parsed.hashline;
        if hashline {
            if multiline {
                return super::hashline::flag(
                    "grep",
                    "-U",
                    "a match can span lines, and an anchor names one line",
                );
            }
            if encoding.is_some() {
                return super::hashline::flag(
                    "grep",
                    "--encoding",
                    "the decoded text is not the file's bytes, which an anchor hashes",
                );
            }
            if !recursive && args.positional.len() < 2 {
                return super::hashline::stdin("grep", "grep --hashline PATTERN FILE");
            }
        }

        // Validate search options even when -m 0 needs no input.
        if max_count == Some(0) {
            return match build_searcher(&grep_opts) {
                Ok(_) => ExecResult::from_output(1, "", ""),
                Err(error) => ExecResult::failure(2, format!("grep: {error}")),
            };
        }

        // Handle recursive search
        if recursive {
            // Partition the operands by kind. A *directory* is walked; a *file*
            // is searched directly (#105 — a file has nothing "under" it, so
            // treating it as a walk root collected zero entries and reported no
            // matches *silently*, the worst failure mode for a model reading the
            // empty result as "not found"). `-r` governs how *directories*
            // expand, which is the only thing anyone means by it. A missing or
            // otherwise-unstattable operand falls to the walker, preserving the
            // pre-#105 behavior for a bad root.
            let operands: Vec<String> =
                match crate::interpreter::values_to_text_sink_named(&args.positional[1..], "a path") {
                    Ok(p) => p,
                    Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
                };
            // GNU distinguishes a WRITTEN `.` from a defaulted one:
            // `grep -r p .` reports `./d/a.txt` while a bare `grep -r p`
            // reports `d/a.txt`. Remember which happened.
            let operand_defaulted = operands.is_empty();
            let operands = if operand_defaulted {
                vec![".".to_string()]
            } else {
                operands
            };

            let mut dir_roots: Vec<PathBuf> = Vec::new();
            let mut file_operands: Vec<PathBuf> = Vec::new();
            // Kept alongside `dir_roots`: the display rule below depends on how
            // the caller SPELLED the operand, which the resolved path no longer
            // shows.
            let mut dir_operand_text: Vec<String> = Vec::new();
            for operand in &operands {
                let resolved = ctx.resolve_path(operand);
                // Any non-directory operand is read, a device or FIFO
                // included, as GNU grep reads one named on the command line.
                match ctx.backend.stat(&resolved).await {
                    Ok(entry) if !entry.is_dir() => file_operands.push(resolved),
                    _ => {
                        dir_roots.push(resolved);
                        dir_operand_text.push(operand.clone());
                    }
                }
            }
            // `-R` reads symlinks found while recursing; `-r` skips them.
            let dereference = args.has_flag("R");

            // No directory to recurse into: every operand is a plain file. Fall
            // through to the ordinary file-operand handling below (a lone file
            // → no prefix like `grep -c`; several → prefixed) — exactly what
            // grep *without* `-r` does with these files. This is the #105 fix.
            if !dir_roots.is_empty() {
                let fs = BackendWalkerFs(ctx.backend.as_ref());
                let mut files: Vec<PathBuf> = Vec::new();
                // Directories the walk could not list, reported once the
                // display names are known.
                let walk_errors: Arc<Mutex<Vec<(PathBuf, String)>>> = Arc::default();
                let on_error: ErrorCallback = {
                    let walk_errors = Arc::clone(&walk_errors);
                    Arc::new(move |path: &Path, error: &WalkerError| {
                        let mut errors = walk_errors.lock()
                            .unwrap_or_else(|_| panic!("grep walk error collector poisoned"));
                        errors.push((path.to_path_buf(), error.to_string()));
                    })
                };
                let mut skipped_mounts: Vec<PathBuf> = Vec::new();
                for root in &dir_roots {
                    // include/exclude are walk-only (see the validation note
                    // above); rebuilt per root since `with_options` moves.
                    // Repeatable value flags arrive as `Json(Array)` — read
                    // them off the raw args like `--ftype`; the filter itself
                    // enforces include semantics (a file must match one).
                    let mut filter = IncludeExclude::new();
                    let includes = match read_repeatable_strings(&args, "include") {
                        Ok(v) => v,
                        Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
                    };
                    let excludes = match read_repeatable_strings(&args, "exclude") {
                        Ok(v) => v,
                        Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
                    };
                    for pattern in includes {
                        filter.include(&pattern);
                    }
                    for pattern in excludes {
                        filter.exclude(&pattern);
                    }
                    let glob = GlobPath::new("**/*").ok();

                    let options = WalkOptions {
                        max_depth: None,
                        entry_types: crate::walker::EntryTypes::files_only(),
                        respect_gitignore: ctx.ignore_config.auto_gitignore(),
                        include_hidden,
                        filter,
                        types: file_types.clone(),
                        yield_symlinks: dereference,
                        yield_special: false,
                        on_error: Some(Arc::clone(&on_error)),
                        cross_mounts: ctx.walk_crosses_mounts(parsed.cross_mounts),
                        ..WalkOptions::default()
                    };

                    let mut walker = if let Some(g) = glob {
                        FileWalker::new(&fs, root)
                            .with_pattern(g)
                            .with_options(options)
                    } else {
                        FileWalker::new(&fs, root).with_options(options)
                    };

                    if let Some(ignore_filter) = ctx.build_ignore_filter(root).await {
                        walker = walker.with_ignore(ignore_filter);
                    }

                    match walker.walk().await {
                        Ok(walk) => {
                            files.extend(walk.paths);
                            skipped_mounts.extend(walk.skipped_mounts);
                        }
                        Err(e) => return ExecResult::failure(2, format!("grep: {}", e)),
                    }
                }

                // Directly-named file operands (the mixed `grep -r p file dir`
                // case) join the walked set.
                let has_file_operands = !file_operands.is_empty();
                let mut sources: Vec<Source> = files
                    .into_iter()
                    .map(|path| Source { path, walked: true })
                    .collect();
                sources.extend(file_operands.into_iter().map(|path| Source { path, walked: false }));
                let walk_errors = match walk_errors.lock() {
                    Ok(mut errors) => std::mem::take(&mut *errors),
                    Err(_) => panic!("grep walk error collector poisoned"),
                };

                // Display prefix: GNU prefixes every result with the operand
                // exactly as written — `grep -r p dir` → `dir/a.txt`,
                // `grep -r p ./dir` → `./dir/a.txt`, and `grep -r p .` →
                // `./d/a.txt`. The `.` is NOT a special case: GNU joins it
                // like any other operand. Only a DEFAULTED operand (no path
                // written at all) reports bare names, which is why the two
                // are tracked apart above. `display_root` still
                // strips the resolved walk root from each match; `display_prefix`
                // is then joined back on for a sole relative directory operand.
                // Several directories or a mixed file+dir operand list instead
                // strip cwd so each source shows under its own subpath
                // (`dir/top.txt`, `dir2/inner.txt`), which already matches GNU.
                //
                // An operand written absolute keeps absolute results, as GNU
                // does: `grep -r p /srv/log` reports `/srv/log/a.txt`, not
                // `a.txt`, so a path that came back can be used as a path.
                // An empty root strips nothing (`strip_prefix("")` returns the
                // path unchanged), which is the same guard the `/` cwd needs —
                // stripping `/` as a prefix removes the leading separator
                // instead of relativizing, and `/` is the default cwd for an
                // isolated kernel.
                let sole_dir = dir_roots.len() == 1 && !has_file_operands;
                let sole_dir_absolute = sole_dir && dir_operand_text[0].starts_with('/');
                let (display_root, display_prefix) = if sole_dir_absolute {
                    (PathBuf::new(), None)
                } else if sole_dir && !operand_defaulted {
                    (dir_roots[0].clone(), Some(dir_operand_text[0].clone()))
                } else if sole_dir {
                    (dir_roots[0].clone(), None)
                } else {
                    let cwd = ctx.resolve_path(".");
                    let root = if cwd == Path::new("/") { PathBuf::new() } else { cwd };
                    (root, None)
                };

                let names = DisplayNames { root: &display_root, prefix: display_prefix.as_deref() };
                let mut early_errors = String::new();
                for (path, error) in &walk_errors {
                    early_errors.push_str(&format!("grep: {}: {}\n", names.of(path), error));
                }
                let mut result = self
                    .grep_multiple_files(
                        ctx, &sources, &names, &matcher, &grep_opts, quiet, files_only,
                        count_only, dereference,
                    )
                    .await;
                if !early_errors.is_empty() {
                    early_errors.push_str(&result.err);
                    result.err = early_errors;
                    if !(quiet && result.code == 0) {
                        result.code = 2;
                    }
                }
                note_skipped_mounts(&mut result, "grep", skipped_mounts);
                return result;
            }
        }

        // Explicit multiple file operands: positional[1..]. The kernel
        // pre-expands a bare glob into one positional per match, so
        // `grep p *.rs` and `grep p a b c` both arrive as several file args.
        // Search ALL of them (the old single `get_string("path", 1)` searched
        // only the first and silently ignored the rest), reusing the
        // filename-prefixing multi-file renderer.
        let file_operands: Vec<String> =
            match crate::interpreter::values_to_text_sink_named(&args.positional[1..], "a path") {
                Ok(p) => p,
                Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
            };
        if hashline && file_operands.is_empty() {
            return super::hashline::stdin("grep", "grep --hashline PATTERN FILE");
        }
        if file_operands.len() > 1 {
            let root = ctx.resolve_path(".");
            let sources: Vec<Source> = file_operands
                .iter()
                .map(|f| Source { path: ctx.resolve_path(f), walked: false })
                .collect();
            let names = DisplayNames { root: &root, prefix: None };
            return self
                .grep_multiple_files(
                    ctx, &sources, &names, &matcher, &grep_opts, quiet, files_only, count_only,
                    false,
                )
                .await;
        }

        // Streaming path: pipe_stdin → pipe_stdout, process line by line.
        // Only for simple grep (no context, no count, no quiet, no files-only,
        // no only-matching). `-U` is never simple: a line-by-line scan cannot
        // see a match that spans lines.
        // `ctx.stdin.is_none()` matters as much as the pipe checks: `stream_grep`
        // below reads only `pipe_stdin`, so a buffered leftover (e.g. after
        // `read x`) would never be searched or written out — silently skipped
        // rather than matched or passed through.
        let is_simple = !count_only && !quiet && !files_only && !only_matching
            && !multiline
            && before_context.is_none() && after_context.is_none();
        let can_stream = args.get_string("path", 1).is_none()
            && is_simple
            && ctx.stdin.is_none()
            && ctx.pipe_stdin.is_some() && ctx.pipe_stdout.is_some();
        if can_stream {
            // Both checked with is_some() above — take() cannot return None.
            if let (Some(pipe_stdin), Some(pipe_stdout)) =
                (ctx.pipe_stdin.take(), ctx.pipe_stdout.take())
            {
                return self.stream_grep(ctx, pipe_stdin, pipe_stdout, &regex, invert, line_number, max_count).await;
            }
        }

        // Single file: stream the file in bounded chunks rather than reading it whole.
        // The conditions mirror `can_stream` above — simple invocations only.
        // Complex flags (-A/-B/-C context, -c, -q, -l, -o, -U) keep the whole-buffer
        // path below because context lines and multiline matches need the whole input.
        if let Some(path) = args.get_string("path", 1).filter(|_| is_simple) {
            let resolved = ctx.resolve_path(&path);
            // Mirror BinaryDetection::quit(b'\x00') for the default binary_mode.
            // The grep-searcher's quit mode stops at the first NUL byte; our
            // streaming path must do the same so single-file and buffered paths
            // produce identical results.
            let quit_byte = match binary_mode.as_str() {
                "none" | "text" | "without-match" => None,
                _ => Some(b'\x00'),
            };
            let mut scanner = GrepLineScanner::new(
                &regex,
                invert,
                line_number,
                quit_byte,
                Some(path.clone()),
                max_count,
            )
            .with_hasher(grep_opts.anchors.clone());
            let scan_result = ctx
                .read_file_chunked(
                    Path::new(&resolved),
                    ExecContext::STREAM_CHUNK_SIZE,
                    |chunk| {
                        scanner.push(chunk);
                        // Once the scanner has decided the file is binary (bad
                        // UTF-8), hit the quit byte, or reached --max-count, the
                        // rest of the file is irrelevant — stop reading it.
                        if scanner.saw_invalid_utf8 || scanner.stopped_early || scanner.hit_limit {
                            std::ops::ControlFlow::Break(())
                        } else {
                            std::ops::ControlFlow::Continue(())
                        }
                    },
                )
                .await;

            // I/O error reading the file.
            let scan_result = match scan_result {
                Ok(outcome) => outcome,
                Err(e) => return ExecResult::failure(2, format!("grep: {}: {}", path, e)),
            };
            if scan_result == crate::tools::ScanOutcome::Interrupted {
                return kaish_tool_api::Interrupted.result("grep");
            }

            // Flush the remaining carry.  `saw_invalid_utf8` is set if any
            // chunk (including the final carry) contained a genuinely bad byte.
            // `stopped_early` means a quit_byte (NUL) was seen.
            scanner.finish();
            if scanner.saw_invalid_utf8 {
                return ExecResult::failure(
                    2,
                    format!("grep: {path}: binary data — pipe through base64/xxd or use cmp"),
                );
            }

            // A NUL byte (valid UTF-8, so not the loud error above) triggers
            // grep-searcher's `BinaryDetection::quit`, whose exact emit/suppress
            // semantics are subtle and engine-specific. Rather than reproduce
            // them in the line scanner, fall through to the whole-buffer path
            // below — it runs the real searcher and is the parity reference.
            // NUL-bearing files are the rare binary case, so the extra read is
            // acceptable.
            if !scanner.stopped_early {
                let render = scanner.into_render_result();
                return if render.match_count == 0 {
                    ExecResult::from_output(1, render.text, "")
                } else {
                    let headers = vec!["MATCH".to_string()];
                    let output = OutputData::table(headers, render.nodes)
                        .with_rich_json(serde_json::Value::Array(render.rich));
                    ExecResult::with_output_and_text(output, render.text)
                };
            }
            // else: NUL seen — fall through to the whole-buffer path below.
        }

        // Fallback: whole-buffer path for stdin OR complex flags (-c/-q/-l/-o/-A/-B/-C/-U).
        let (bytes, filename) = match args.get_string("path", 1) {
            Some(path) => {
                let resolved = ctx.resolve_path(&path);
                match ctx
                    .backend
                    .read_with_purpose(Path::new(&resolved), None, crate::backend::ReadPurpose::Content)
                    .await
                {
                    Ok(data) => (data, Some(path)),
                    Err(e) => return ExecResult::failure(2, format!("grep: {}: {}", path, e)),
                }
            }
            None => {
                let text = match ctx.read_stdin_to_text().await {
                    Ok(s) => s.unwrap_or_default(),
                    Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
                };
                (text.into_bytes(), None)
            }
        };

        // grep is a text tool: a binary file is a loud error, not a lossy match.
        if std::str::from_utf8(&bytes).is_err() {
            let where_ = filename.as_deref().unwrap_or("(standard input)");
            return ExecResult::failure(
                2,
                format!("grep: {where_}: binary data — pipe through base64/xxd or use cmp"),
            );
        }

        let render = match grep_lines_structured_checkpointed(
            ctx,
            &bytes,
            &matcher,
            &grep_opts,
            filename.as_deref(),
        )
        .await
        {
            Ok(t) => t,
            Err(GrepScanError::Interrupted) => return kaish_tool_api::Interrupted.result("grep"),
            Err(GrepScanError::Msg(e)) => return ExecResult::failure(2, format!("grep: {e}")),
        };

        // Quiet mode: just return exit code
        if quiet {
            return if render.match_count > 0 {
                ExecResult::success("")
            } else {
                ExecResult::from_output(1, "", "")
            };
        }

        // Files with matches mode
        if files_only {
            return if render.match_count > 0 {
                if let Some(name) = filename {
                    ExecResult::with_output(OutputData::text(format!("{}\n", name)))
                } else {
                    ExecResult::with_output(OutputData::text("-\n".to_string()))
                }
            } else {
                ExecResult::from_output(1, "", "")
            };
        }

        if count_only {
            // GNU `grep -c`: the count is printed *and* the exit status still
            // reflects whether anything matched (1 = no match).
            let mut result =
                ExecResult::with_output(OutputData::text(format!("{}\n", render.matched_lines)));
            if render.match_count == 0 {
                result.code = 1;
            }
            result
        } else if render.match_count == 0 {
            ExecResult::from_output(1, render.text, "")
        } else {
            let headers = vec!["MATCH".to_string()];
            let output = OutputData::table(headers, render.nodes)
                .with_rich_json(serde_json::Value::Array(render.rich));
            ExecResult::with_output_and_text(output, render.text)
        }
    }
}

impl Grep {
    /// Stream grep: read lines from pipe_stdin, write matching lines to pipe_stdout.
    #[allow(clippy::too_many_arguments)]
    async fn stream_grep(
        &self,
        ctx: &mut ExecContext,
        pipe_in: crate::scheduler::PipeReader,
        mut pipe_out: crate::scheduler::PipeWriter,
        regex: &regex::Regex,
        invert: bool,
        show_line_numbers: bool,
        max_count: Option<usize>,
    ) -> ExecResult {
        use tokio::io::{AsyncBufReadExt, AsyncWriteExt, BufReader};

        let mut reader = BufReader::new(pipe_in);
        let mut match_count = 0usize;
        let mut line_num = 0usize;
        // A read failure is grep's own trouble and exits 2. A *write* failure
        // is the downstream stage closing the pipe (`grep x | head -1`), which
        // is ordinary and keeps the match-based code.
        let mut read_error: Option<std::io::Error> = None;
        let mut interrupted = false;

        let mut line_buf = String::new();
        loop {
            // `read_line` genuinely awaits, but it does not itself check for a
            // cancel: an upstream stage that keeps producing lines faster than
            // this one is interrupted would otherwise keep this loop running
            // past the script timeout.
            if ctx.checkpoint().await.is_err() {
                interrupted = true;
                break;
            }
            line_buf.clear();
            match reader.read_line(&mut line_buf).await {
                Ok(0) => break,
                Ok(_) => {
                    line_num += 1;
                    let matches = regex.is_match(line_buf.trim_end_matches('\n'));
                    let should_output = if invert { !matches } else { matches };
                    if should_output {
                        // --max-count: stop before emitting the (N+1)th line.
                        // `Some(0)` breaks before the first, matching nothing.
                        if let Some(max) = max_count
                            && match_count >= max
                        {
                            break;
                        }
                        match_count += 1;
                        let output = if show_line_numbers {
                            format!("{}:{}", line_num, line_buf)
                        } else {
                            line_buf.clone()
                        };
                        if pipe_out.write_all(output.as_bytes()).await.is_err() {
                            break;
                        }
                        if !output.ends_with('\n') && pipe_out.write_all(b"\n").await.is_err() {
                            break;
                        }
                    }
                }
                Err(e) => {
                    read_error = Some(e);
                    break;
                }
            }
        }

        drop(reader);
        let _ = pipe_out.shutdown().await;

        if interrupted {
            return kaish_tool_api::Interrupted.result("grep");
        }
        if let Some(e) = read_error {
            return ExecResult::failure(2, format!("grep: {e}"));
        }
        if match_count > 0 {
            ExecResult::success("")
        } else {
            ExecResult::from_output(1, String::new(), String::new())
        }
    }

    /// Search several files, prefixing each match with its filename.
    ///
    /// Each file streams in bounded chunks (see `ChunkedFileSearch`). An
    /// error on one file is reported on stderr and the search goes on; any
    /// error makes the exit 2, as in GNU grep. `dereference` (`-R`) checks a
    /// walked path before reading it, since a followed symlink can name a
    /// directory, a device, or a FIFO.
    #[allow(clippy::too_many_arguments)]
    async fn grep_multiple_files(
        &self,
        ctx: &mut ExecContext,
        sources: &[Source],
        names: &DisplayNames<'_>,
        matcher: &RegexMatcher,
        base_opts: &GrepOptions,
        quiet: bool,
        files_only: bool,
        count_only: bool,
        dereference: bool,
    ) -> ExecResult {
        let mut total_output = String::new();
        let mut total_nodes: Vec<OutputNode> = Vec::new();
        let mut total_rich: Vec<serde_json::Value> = Vec::new();
        let mut total_matches: usize = 0;
        let mut files_with_matches = Vec::new();
        let mut count_lines = Vec::new();
        let mut error_text = String::new();

        let opts = GrepOptions {
            show_filename: true,
            // These modes emit no context, so it must not force whole-file buffering.
            before_context: if quiet || files_only || count_only { None } else { base_opts.before_context },
            after_context: if quiet || files_only || count_only { None } else { base_opts.after_context },
            ..base_opts.clone()
        };

        // One searcher for the whole walk: it owns a 64 KiB line buffer that
        // `search_slice` resets per call, so building it per file was pure waste
        // (GH #48 — 68% of the grep-over-a-tree profile's bytes).
        let mut searcher = match build_searcher(&opts) {
            Ok(s) => s,
            Err(e) => return ExecResult::failure(2, format!("grep: {e}")),
        };

        for source in sources {
            if ctx.checkpoint().await.is_err() {
                return kaish_tool_api::Interrupted.result("grep");
            }
            let file_path = &source.path;
            let display_name = names.of(file_path);

            if dereference && source.walked {
                match ctx.backend.stat(file_path).await {
                    // A symlinked directory is not entered; a followed link
                    // to a device or FIFO is skipped like the device itself.
                    Ok(entry) if entry.is_dir() || entry.is_special() => continue,
                    Ok(_) => {}
                    Err(e) => {
                        error_text.push_str(&format!("grep: {display_name}: {e}\n"));
                        continue;
                    }
                }
            }

            let mut search = ChunkedFileSearch::new(
                &mut searcher,
                matcher,
                &opts,
                &display_name,
                quiet || files_only,
            );
            let scan = ctx
                .read_file_chunked(file_path, ExecContext::STREAM_CHUNK_SIZE, |chunk| {
                    search.push(chunk)
                })
                .await;
            match scan {
                Ok(crate::tools::ScanOutcome::Complete) => {}
                Ok(crate::tools::ScanOutcome::Interrupted) => {
                    return kaish_tool_api::Interrupted.result("grep");
                }
                Err(e) => {
                    error_text.push_str(&format!("grep: {display_name}: {e}\n"));
                    continue;
                }
            }
            let render = match search.finish() {
                Ok(render) => render,
                Err(e) => {
                    error_text.push_str(&format!("grep: {display_name}: {e}\n"));
                    continue;
                }
            };

            // GNU `-q` exits 0 at the first match, errors or not.
            if quiet && render.match_count > 0 {
                let mut result = ExecResult::success("");
                result.err = error_text;
                return result;
            }

            if count_only {
                // GNU parity: one `name:count` line per searched file, zero
                // counts included.
                count_lines.push(format!("{}:{}", display_name, render.matched_lines));
            }

            if render.match_count > 0 {
                total_matches += render.match_count;
                files_with_matches.push(display_name.clone());

                if !quiet && !files_only && !count_only {
                    total_output.push_str(&render.text);
                    total_nodes.extend(render.nodes);
                    total_rich.extend(render.rich);
                }
            }
        }

        let mut result = if quiet {
            if total_matches > 0 {
                ExecResult::success("")
            } else {
                ExecResult::from_output(1, "", "")
            }
        } else if files_only {
            if files_with_matches.is_empty() {
                ExecResult::from_output(1, "", "")
            } else {
                ExecResult::with_output(OutputData::text(files_with_matches.join("\n") + "\n"))
            }
        } else if count_only {
            // GNU `grep -c` over multiple files prints a `name:count` line per
            // file but still exits 1 when nothing matched in any file.
            let text = if count_lines.is_empty() {
                String::new()
            } else {
                count_lines.join("\n") + "\n"
            };
            let mut r = ExecResult::with_output(OutputData::text(text));
            if total_matches == 0 {
                r.code = 1;
            }
            r
        } else if total_matches == 0 {
            ExecResult::from_output(1, total_output, "")
        } else {
            // Return structured output
            let headers = vec!["MATCH".to_string(), "FILE".to_string()];
            let output = OutputData::table(headers, total_nodes)
                .with_rich_json(serde_json::Value::Array(total_rich));
            ExecResult::with_output_and_text(output, total_output)
        };

        // A read error exits 2 and prints to stderr, even when other files
        // matched. `quiet` keeps exit 0 on a match, as POSIX requires.
        if !error_text.is_empty() {
            result.err.push_str(&error_text);
            if !(quiet && total_matches > 0) {
                result.code = 2;
            }
        }
        result
    }
}

/// A path to search. `walked` is false for a path named on the command line,
/// which is read whatever it is.
struct Source {
    path: PathBuf,
    walked: bool,
}

/// How a searched path is shown: `root` is stripped, then `prefix` (the
/// operand as the caller wrote it) is joined back on.
struct DisplayNames<'a> {
    root: &'a Path,
    prefix: Option<&'a str>,
}

impl DisplayNames<'_> {
    fn of(&self, path: &Path) -> String {
        let stripped = path.strip_prefix(self.root).unwrap_or(path);
        let stripped_is_empty = stripped.as_os_str().is_empty();
        match self.prefix {
            Some(prefix) if stripped_is_empty => prefix.to_string(),
            // Trim a trailing slash the operand carried (`dir/` → `dir/a.txt`,
            // not `dir//a.txt`) so the name is the path GNU prints.
            Some(prefix) => {
                format!("{}/{}", prefix.trim_end_matches('/'), stripped.to_string_lossy())
            }
            None if stripped_is_empty => ".".to_string(),
            None => stripped.to_string_lossy().into_owned(),
        }
    }
}

/// The bytes `grep-searcher` checks for binary data before it searches a
/// slice (its `DEFAULT_BUFFER_CAPACITY`).
const BINARY_SNIFF_LEN: usize = 64 * 1024;

/// The byte-order marks `grep-searcher` transcodes: UTF-8, UTF-16LE, UTF-16BE.
fn has_byte_order_mark(head: &[u8]) -> bool {
    head.starts_with(&[0xEF, 0xBB, 0xBF])
        || head.starts_with(&[0xFF, 0xFE])
        || head.starts_with(&[0xFE, 0xFF])
}

/// One file's search, fed in chunks, so memory follows the longest line
/// rather than the file.
///
/// The result is the result of one `search_slice` over the whole file. That
/// checks the first `BINARY_SNIFF_LEN` bytes for the quit byte and reports
/// nothing if it is there; past that, a matched line holding the quit byte
/// ends the search. The windows here do the same: `sniff` checks the head,
/// and each window drops the first match that holds the quit byte and
/// everything after it.
///
/// Context lines (`-A`/`-B`/`-C`), `-U`, and a transcoded file (`--encoding`,
/// or a byte-order mark) need the whole file, so they buffer it and search
/// once.
struct ChunkedFileSearch<'a> {
    searcher: &'a mut Searcher,
    matcher: &'a RegexMatcher,
    opts: &'a GrepOptions,
    filename: &'a str,
    /// `-l` and `-q` need one match per file.
    first_match_only: bool,
    whole_file: bool,
    sniffed: bool,
    /// Bytes read but not searched yet.
    pending: Vec<u8>,
    lines_searched: u64,
    bytes_searched: u64,
    result: RenderResult,
    /// Nothing more to search: binary data, a limit reached, or an error.
    finished: bool,
    error: Option<String>,
}

impl<'a> ChunkedFileSearch<'a> {
    fn new(
        searcher: &'a mut Searcher,
        matcher: &'a RegexMatcher,
        opts: &'a GrepOptions,
        filename: &'a str,
        first_match_only: bool,
    ) -> Self {
        let whole_file = opts.before_context.unwrap_or(0) > 0
            || opts.after_context.unwrap_or(0) > 0
            || opts.multiline
            || opts.encoding.is_some();
        Self {
            searcher,
            matcher,
            opts,
            filename,
            first_match_only,
            whole_file,
            sniffed: false,
            pending: Vec::new(),
            lines_searched: 0,
            bytes_searched: 0,
            result: RenderResult {
                text: String::new(),
                nodes: Vec::new(),
                rich: Vec::new(),
                match_count: 0,
                matched_lines: 0,
            },
            finished: false,
            error: None,
        }
    }

    /// Take the next chunk. `Break` means the rest of the file is not needed.
    fn push(&mut self, chunk: &[u8]) -> ControlFlow<()> {
        if self.finished {
            return ControlFlow::Break(());
        }
        self.pending.extend_from_slice(chunk);
        // After a window, `pending` holds no newline, so only the new chunk
        // needs a look; a long line costs one scan, not one per chunk.
        let mut unscanned = self.pending.len() - chunk.len();
        if !self.sniffed {
            if self.pending.len() < BINARY_SNIFF_LEN {
                return ControlFlow::Continue(());
            }
            self.sniff();
            unscanned = 0;
        }
        if !self.finished
            && !self.whole_file
            && let Some(last_newline) =
                self.pending[unscanned..].iter().rposition(|&b| b == b'\n')
        {
            self.search_window(unscanned + last_newline + 1);
        }
        if self.finished {
            ControlFlow::Break(())
        } else {
            ControlFlow::Continue(())
        }
    }

    /// Search what is left after end of file.
    fn finish(mut self) -> Result<RenderResult, String> {
        if !self.sniffed {
            self.sniff();
        }
        if !self.finished {
            if self.whole_file {
                self.searcher.set_binary_detection(self.opts.binary_detection.clone());
                match search_with(
                    self.searcher,
                    &self.pending,
                    self.matcher,
                    self.opts,
                    Some(self.filename),
                ) {
                    Ok(render) => self.result = render,
                    Err(e) => self.error = Some(e),
                }
            } else if !self.pending.is_empty() {
                self.search_window(self.pending.len());
            }
        }
        match self.error {
            Some(e) => Err(e),
            None => Ok(self.result),
        }
    }

    /// Check the head of the file, as `search_slice` does before it searches.
    fn sniff(&mut self) {
        self.sniffed = true;
        let head = &self.pending[..self.pending.len().min(BINARY_SNIFF_LEN)];
        if self.opts.encoding.is_some() || has_byte_order_mark(head) {
            // Transcoded: the searcher decides binary on the decoded text.
            self.whole_file = true;
            return;
        }
        if let Some(quit) = self.opts.binary_detection.quit_byte()
            && head.contains(&quit)
        {
            self.finished = true;
        }
    }

    /// Search `pending[..end]`, which ends at a line boundary or at end of file.
    fn search_window(&mut self, end: usize) {
        // The head was checked in `sniff`; from here only a matched line
        // holding the quit byte stops the search (filtered below).
        self.searcher.set_binary_detection(BinaryDetection::none());
        let window = &self.pending[..end];
        let mut events = match events_for(self.searcher, window, self.matcher) {
            Ok(events) => events,
            Err(e) => {
                self.error = Some(e);
                self.finished = true;
                return;
            }
        };
        shift_events(&mut events, self.lines_searched, self.bytes_searched);
        if let Some(quit) = self.opts.binary_detection.quit_byte()
            && let Some(binary_match) = events.iter().position(|event| {
                matches!(event, SearchEvent::Match(m) if m.line_text.as_bytes().contains(&quit))
            })
        {
            events.truncate(binary_match);
            self.finished = true;
        }

        let limit = match (self.opts.max_count, self.first_match_only) {
            (Some(max), true) => Some(max.min(1)),
            (Some(max), false) => Some(max),
            (None, true) => Some(1),
            (None, false) => None,
        };
        let mut window_opts = self.opts.clone();
        if let Some(limit) = limit {
            let remaining = limit.saturating_sub(self.result.match_count);
            if remaining == 0 {
                self.finished = true;
                return;
            }
            window_opts.max_count = Some(remaining);
        }
        let rendered = render_events(&events, &window_opts, Some(self.filename));
        self.result.text.push_str(&rendered.text);
        self.result.nodes.extend(rendered.nodes);
        self.result.rich.extend(rendered.rich);
        self.result.match_count += rendered.match_count;
        self.result.matched_lines += rendered.matched_lines;
        if let Some(limit) = limit
            && self.result.match_count >= limit
        {
            self.finished = true;
        }

        self.lines_searched += window.iter().filter(|&&b| b == b'\n').count() as u64;
        self.bytes_searched += end as u64;
        self.pending.drain(..end);
    }
}

/// Move a window's line numbers and byte offsets to file positions: each
/// window's search counts from line 1 and byte 0.
fn shift_events(events: &mut [SearchEvent], lines: u64, bytes: u64) {
    for event in events.iter_mut() {
        match event {
            SearchEvent::Match(m) => {
                if let Some(n) = m.line_number.as_mut() {
                    *n += lines;
                }
                m.absolute_byte_offset += bytes;
            }
            SearchEvent::Context(c) => {
                if let Some(n) = c.line_number.as_mut() {
                    *n += lines;
                }
            }
            SearchEvent::ContextBreak => {}
        }
    }
}

/// Incremental, line-buffered grep scanner for streaming file reads.
///
/// Fed arbitrary byte chunks via [`push`](GrepLineScanner::push), it produces
/// the same `RenderResult` as `grep_lines_structured` for simple matches
/// (no context, no `-c`/`-q`/`-l`/`-o`) — without ever holding the whole file.
///
/// Binary detection is incremental:
/// - A `\n` is never part of a multibyte UTF-8 sequence, so splitting on it
///   keeps each line's bytes complete and lets us validate them with
///   `std::str::from_utf8`.
/// - An incomplete multibyte sequence at a chunk boundary is distinguishable
///   from a genuine invalid byte via `Utf8Error::error_len()`: `None` means
///   "truncated at end of input" (not an error; wait for the next chunk),
///   `Some` means a real bad byte (binary error, exit 2).
/// - A `quit_byte` (default `\x00`) mirrors `BinaryDetection::quit(b'\x00')`:
///   scanning stops silently at the first occurrence without emitting an error.
struct GrepLineScanner<'r> {
    regex: &'r regex::Regex,
    invert: bool,
    show_line_numbers: bool,
    /// Filename for the rich-JSON `path` field, mirroring the whole-buffer
    /// path's `fallback_path` (the arg the user passed). `None` for stdin.
    path: Option<String>,
    /// If `Some(b)`, stop scanning **silently** when byte `b` is seen.
    /// Mirrors `BinaryDetection::quit(b)` from the grep-searcher library: the
    /// searcher just stops; it does not return an error.
    quit_byte: Option<u8>,
    /// Bytes since the last `\n` — the in-progress (potentially partial) line.
    carry: Vec<u8>,
    /// Absolute byte offset of `carry[0]` from the start of the file — i.e. how
    /// many bytes have already been drained. Used to give each emitted line the
    /// same `byte_offset` the grep-searcher reports (`absolute_byte_offset`).
    consumed: u64,
    line_number: u64,
    text: String,
    nodes: Vec<OutputNode>,
    rich: Vec<serde_json::Value>,
    match_count: usize,
    /// Set to `true` when a genuinely invalid UTF-8 byte is seen.  Callers
    /// check this after [`finish`](GrepLineScanner::finish) and emit exit-2.
    /// Distinguished from `stopped_early` (quit byte) which is *not* an error.
    saw_invalid_utf8: bool,
    /// Set to `true` when the `quit_byte` is encountered.  Scanning stops but
    /// the matched output collected so far is still returned (no error).
    stopped_early: bool,
    /// Hashes each matched line for its anchor; `None` leaves rows unhashed.
    hasher: Option<kaish_types::LineHasher>,
    /// `--max-count`: stop after this many emitted lines. `None` = no limit;
    /// `Some(0)` emits nothing.
    max_count: Option<usize>,
    /// Set when `max_count` is reached. Like `stopped_early` it halts the chunk
    /// reader, but — unlike a quit byte — it does *not* trigger the whole-buffer
    /// re-read fallback (the cap is already honored by the scanner).
    hit_limit: bool,
}

impl<'r> GrepLineScanner<'r> {
    fn new(
        regex: &'r regex::Regex,
        invert: bool,
        show_line_numbers: bool,
        quit_byte: Option<u8>,
        path: Option<String>,
        max_count: Option<usize>,
    ) -> Self {
        Self {
            regex,
            invert,
            show_line_numbers,
            path,
            quit_byte,
            carry: Vec::new(),
            consumed: 0,
            line_number: 0,
            text: String::new(),
            nodes: Vec::new(),
            rich: Vec::new(),
            match_count: 0,
            saw_invalid_utf8: false,
            stopped_early: false,
            max_count,
            hit_limit: false,
            hasher: None,
        }
    }

    /// Hash each matched line for its anchor.
    fn with_hasher(mut self, hasher: Option<kaish_types::LineHasher>) -> Self {
        self.hasher = hasher;
        self
    }

    /// Feed the next chunk of bytes from the file.
    /// - Sets `saw_invalid_utf8 = true` on a genuinely bad UTF-8 byte (exit 2).
    /// - Sets `stopped_early = true` on a `quit_byte` (stop silently, no error).
    fn push(&mut self, chunk: &[u8]) {
        if self.saw_invalid_utf8 || self.stopped_early || self.hit_limit {
            return;
        }
        // Honour BinaryDetection::quit(byte): stop at the first occurrence of
        // the quit byte, mirroring grep-searcher's "quit" mode (no error).
        let chunk = if let Some(qb) = self.quit_byte {
            if let Some(pos) = chunk.iter().position(|&b| b == qb) {
                // Process only the bytes before the quit byte, then stop.
                let prefix = &chunk[..pos];
                self.carry.extend_from_slice(prefix);
                self.drain_complete_lines();
                self.stopped_early = true;
                return;
            }
            chunk
        } else {
            chunk
        };
        self.carry.extend_from_slice(chunk);
        self.drain_complete_lines();
    }

    /// Process all complete (newline-terminated) lines in `carry`, leaving any
    /// trailing partial line in place for the next chunk.
    ///
    /// Three cases for `from_utf8`:
    /// - `Ok`: entire carry is valid; process up to the last `\n`.
    /// - `Err` with `error_len() == None`: the *tail* of carry is an incomplete
    ///   multibyte sequence split across a chunk boundary — not a real error.
    ///   Process only the valid prefix (up to `valid_up_to`), but only lines
    ///   that are fully terminated by `\n` within that prefix.
    /// - `Err` with `error_len() == Some(_)`: genuine invalid byte → binary.
    fn drain_complete_lines(&mut self) {
        // Determine the longest valid UTF-8 prefix we can inspect.
        let valid_text = match std::str::from_utf8(&self.carry) {
            Ok(s) => s.to_owned(),
            Err(e) if e.error_len().is_none() => {
                // Incomplete multibyte at the tail — safe to inspect the valid prefix.
                // from_utf8 validated [0..valid_up_to]; the second call cannot fail.
                let valid_up_to = e.valid_up_to();
                match std::str::from_utf8(&self.carry[..valid_up_to]) {
                    Ok(s) => s.to_owned(),
                    // This branch is unreachable: Utf8Error guarantees the prefix
                    // is valid.  Treat it as empty to avoid a panic.
                    Err(_) => String::new(),
                }
            }
            Err(_) => {
                // Genuine invalid byte — binary file.
                self.saw_invalid_utf8 = true;
                return;
            }
        };

        // Find the last newline in the valid text (whether full or truncated
        // prefix).  If there isn't one, no complete line exists yet — wait.
        let Some(last_nl) = valid_text.rfind('\n') else {
            return; // No complete line yet.
        };

        // Process every complete line up to (and excluding) `last_nl`. Track
        // each line's start as a byte offset within carry so it can be made
        // absolute via `consumed`.
        let mut local = 0usize;
        for line in valid_text[..last_nl].split('\n') {
            let line_abs = self.consumed + local as u64;
            self.line_number += 1;
            // Mirror grep-searcher's CRLF handling (`trim_line_terminator`): a
            // `\r` before the `\n` is part of the terminator, not the line. The
            // offset still advances by the original length — the `\r` is a real
            // byte consumed before the `\n`.
            let stripped = line.strip_suffix('\r').unwrap_or(line);
            self.match_line(stripped, line_abs);
            local += line.len() + 1; // + 1 for the consumed '\n'
        }
        // Discard the processed bytes (including the `\n` at last_nl).
        self.carry.drain(..last_nl + 1);
        self.consumed += (last_nl + 1) as u64;
    }

    /// Flush the remaining carry as the final (unterminated) line.
    /// Sets `saw_invalid_utf8` if the remaining bytes are genuinely invalid UTF-8.
    ///
    /// `hit_limit` short-circuits like `stopped_early`: once `--max-count` is
    /// reached the reader stops mid-file, so the leftover carry may be a UTF-8
    /// multibyte sequence we *artificially* truncated at a chunk boundary.
    /// Validating it would raise a spurious "binary data" exit-2 and clobber a
    /// correct capped result — so don't.
    fn finish(&mut self) {
        if self.saw_invalid_utf8 || self.stopped_early || self.hit_limit || self.carry.is_empty() {
            return;
        }
        match std::str::from_utf8(&self.carry) {
            Ok(line) => {
                // No `\n` follows, so a trailing `\r` is text, as in
                // `trim_line_terminator` and `str::lines`.
                let owned = line.to_owned();
                self.line_number += 1;
                // The trailing line starts exactly where the undrained carry begins.
                let line_abs = self.consumed;
                self.match_line(&owned, line_abs);
                self.consumed += self.carry.len() as u64;
                self.carry.clear();
            }
            Err(_) => {
                // Invalid bytes in the final carry — binary file.
                self.saw_invalid_utf8 = true;
            }
        }
    }

    fn match_line(&mut self, line: &str, byte_offset: u64) {
        if self.hit_limit {
            return;
        }
        let matches = self.regex.is_match(line);
        let should_output = if self.invert { !matches } else { matches };
        if !should_output {
            return;
        }

        // --max-count: don't emit beyond the cap. `Some(0)` stops before the
        // first match. Flagging `hit_limit` halts the chunk reader after this
        // chunk (without the quit-byte whole-buffer fallback).
        if let Some(max) = self.max_count
            && self.match_count >= max
        {
            self.hit_limit = true;
            return;
        }

        self.match_count += 1;

        // Build the prefix (line number, no filename — single-file simple path).
        if self.show_line_numbers {
            self.text.push_str(&format!("{}:{}\n", self.line_number, line));
        } else {
            self.text.push_str(line);
            self.text.push('\n');
        }

        // The line number is the typed anchor, set whether or not `-n` was
        // given: the searcher numbers unconditionally and `rich_json` has
        // always reported it that way. `-n` governs the text rendering above,
        // never whether a consumer can find the line.
        // Stdin has no file to anchor to, whatever the caller passed.
        let hash = match (&self.hasher, &self.path) {
            (Some(hasher), Some(_)) => Some(hasher.hash(line.as_bytes())),
            _ => None,
        };
        let mut node = OutputNode::new(line).at_line(self.line_number);
        if let Some(hash) = &hash {
            node = node.with_hash(hash.clone());
        }
        self.nodes.push(node);

        // Rich JSON: must be byte-identical to `match_record_to_json` for the
        // same line — path (the filename arg), the real line number (the
        // searcher numbers unconditionally), the line's absolute byte offset,
        // and submatches. Submatches come from `regex::Regex` here vs the
        // whole-buffer path's `grep_regex::RegexMatcher`; both compile the same
        // `final_pattern` with the same flags (same underlying engine), so spans
        // agree for the patterns we support — verified by the rich-JSON parity
        // test against `grep_lines_structured`.
        let submatches: Vec<serde_json::Value> = self
            .regex
            .find_iter(line)
            .map(|m| {
                serde_json::json!({
                    "text": m.as_str(),
                    "start": m.start(),
                    "end": m.end(),
                })
            })
            .collect();
        let path_v = match &self.path {
            Some(p) => serde_json::Value::String(p.clone()),
            None => serde_json::Value::Null,
        };
        let mut record = serde_json::json!({
            "path": path_v,
            "line": self.line_number,
            "byte_offset": byte_offset,
            "line_text": line,
            "submatches": submatches,
        });
        if let Some(hash) = hash {
            record["hash"] = serde_json::Value::String(hash);
        }
        self.rich.push(record);
    }

    fn into_render_result(self) -> RenderResult {
        RenderResult {
            text: self.text,
            nodes: self.nodes,
            rich: self.rich,
            match_count: self.match_count,
            // The line scanner never spans lines: a record is one line.
            matched_lines: self.match_count,
        }
    }
}

#[derive(Clone)]
struct GrepOptions {
    show_line_numbers: bool,
    invert: bool,
    show_filename: bool,
    only_matching: bool,
    before_context: Option<usize>,
    after_context: Option<usize>,
    multiline: bool,
    /// Encoding label (`utf-16`, `latin-1`, …). `None` lets the searcher
    /// auto-detect via BOM sniffing.
    encoding: Option<String>,
    binary_detection: BinaryDetection,
    /// Stop after this many matching lines (GNU `--max-count`). `None` = no
    /// limit; `Some(0)` matches nothing.
    max_count: Option<usize>,
    /// Count matches and render nothing, for `-q`, `-l`, and `-c`.
    counts_only: bool,
    /// Hash rows from a named file for their anchors (`--json`,
    /// `--hashline`). Also turns context lines into rows, since they are
    /// file lines `edit` can address.
    anchors: Option<kaish_types::LineHasher>,
}

/// Search bytes via grep-searcher and return the rendered output bundle.
/// Replaces the legacy line-by-line scanner.
///
/// Returns an error string when the searcher can't run (e.g. a bad
/// encoding label). Match-not-found is *not* an error — it returns an
/// empty `RenderResult` with `match_count == 0`.
///
/// [`grep_lines_structured_checkpointed`] searches in chunks, and calls this
/// for one whole-buffer search when `-A`/`-B`/`-C` asks for context lines or
/// `-U` lets a match span lines.
fn grep_lines_structured(
    input: &[u8],
    matcher: &RegexMatcher,
    opts: &GrepOptions,
    filename: Option<&str>,
) -> Result<RenderResult, String> {
    let mut searcher = build_searcher(opts)?;
    search_with(&mut searcher, input, matcher, opts, filename)
}

/// Either a real error or a cancelled scan — [`grep_lines_structured_checkpointed`]'s
/// error type. Kept separate from the plain `String` the rest of this file
/// uses so a cancel can't be mistaken for (or logged as) a usage/IO error.
enum GrepScanError {
    Msg(String),
    Interrupted,
}

/// The checkpointed counterpart to `grep_lines_structured`, for the
/// whole-buffer path (stdin, and any of `-c`/`-q`/`-l`/`-o`/`-A`/`-B`/`-C`/`-U`
/// over a single file) — the one grep path a script `request_timeout` could
/// not reach: `grep_lines_structured` handed the whole buffer to
/// `Searcher::search_slice` in one call, and a call that never awaits holds
/// the thread past the deadline the same way the unchecked `seq` loop did.
///
/// Runs the search in `ExecContext::STREAM_CHUNK_SIZE` windows, cut at the
/// nearest line boundary, checkpointing between them.
///
/// `-A`/`-B`/`-C` and `-U` search the whole buffer in one call instead, after
/// a checkpoint. `Searcher::search_slice` resets its context tracking on every
/// call, so a match within NUM lines of a chunk boundary would print fewer
/// context lines than asked for, and a `-U` match that crosses a chunk
/// boundary would be split or missed — a wrong answer, where an
/// uninterruptible search is only a slow one. That one call is not
/// interruptible: such a grep over a file larger than one chunk runs to the
/// end, and a script timeout lands after it.
async fn grep_lines_structured_checkpointed(
    ctx: &mut ExecContext,
    input: &[u8],
    matcher: &RegexMatcher,
    opts: &GrepOptions,
    filename: Option<&str>,
) -> Result<RenderResult, GrepScanError> {
    if opts.multiline
        || opts.before_context.unwrap_or(0) > 0
        || opts.after_context.unwrap_or(0) > 0
    {
        if ctx.checkpoint().await.is_err() {
            return Err(GrepScanError::Interrupted);
        }
        return grep_lines_structured(input, matcher, opts, filename).map_err(GrepScanError::Msg);
    }

    let mut searcher = build_searcher(opts).map_err(GrepScanError::Msg)?;
    let mut combined = RenderResult {
        text: String::new(),
        nodes: Vec::new(),
        rich: Vec::new(),
        match_count: 0,
        matched_lines: 0,
    };
    let chunk_size = ExecContext::STREAM_CHUNK_SIZE as usize;
    let mut line_offset: u64 = 0;
    let mut pos = 0usize;
    while pos < input.len() {
        if ctx.checkpoint().await.is_err() {
            return Err(GrepScanError::Interrupted);
        }

        // Cut this chunk at the nearest line boundary at or after the target
        // size, so a chunk never splits a line in half.
        let mut end = (pos + chunk_size).min(input.len());
        if end < input.len() {
            end = match input[pos..end].iter().rposition(|&b| b == b'\n') {
                Some(rel) => pos + rel + 1,
                None => match input[end..].iter().position(|&b| b == b'\n') {
                    Some(rel) => end + rel + 1,
                    None => input.len(),
                },
            };
        }
        let chunk = &input[pos..end];

        // `--max-count` is applied per chunk below; once earlier chunks
        // already emitted the limit, stop scanning rather than running the
        // rest of a huge file for a bound already reached.
        let mut chunk_opts = opts.clone();
        if let Some(max) = opts.max_count {
            let remaining = max.saturating_sub(combined.match_count);
            if remaining == 0 {
                break;
            }
            chunk_opts.max_count = Some(remaining);
        }

        let mut events = events_for(&mut searcher, chunk, matcher).map_err(GrepScanError::Msg)?;
        offset_events(&mut events, line_offset);
        let rendered = render_events(&events, &chunk_opts, filename);
        combined.text.push_str(&rendered.text);
        combined.nodes.extend(rendered.nodes);
        combined.rich.extend(rendered.rich);
        combined.match_count += rendered.match_count;
        combined.matched_lines += rendered.matched_lines;

        line_offset += chunk.iter().filter(|&&b| b == b'\n').count() as u64;
        pos = end;
    }
    Ok(combined)
}

/// Add `offset` to every event's line number — used to stitch chunk-local
/// numbering (each chunk's own `Searcher` counts from 1) back into the
/// whole-input line numbers `grep -n` and `--json` report.
fn offset_events(events: &mut [SearchEvent], offset: u64) {
    if offset == 0 {
        return;
    }
    for event in events.iter_mut() {
        match event {
            SearchEvent::Match(m) => {
                if let Some(n) = m.line_number.as_mut() {
                    *n += offset;
                }
            }
            SearchEvent::Context(c) => {
                if let Some(n) = c.line_number.as_mut() {
                    *n += offset;
                }
            }
            SearchEvent::ContextBreak => {}
        }
    }
}

/// Build the grep-searcher `Searcher` for these options.
///
/// Split out from `grep_lines_structured` so a multi-file search builds it
/// **once** and reuses it: a `Searcher` owns a 64 KiB zeroed line buffer plus an
/// 8 KiB decode buffer, and building one per file made those two allocations
/// 68% of all bytes allocated in the GH #48 grep-over-a-tree profile. Reuse is
/// the intended usage — `search_slice` takes `&mut self` and resets per search,
/// which is how ripgrep itself drives it.
///
/// `line_number` is always on so every node carries its typed `line` anchor;
/// `show_line_numbers` gates *display*, not the underlying numbering.
fn build_searcher(opts: &GrepOptions) -> Result<Searcher, String> {
    let mut sb = SearcherBuilder::new();
    sb.line_number(true)
        .multi_line(opts.multiline)
        .invert_match(opts.invert)
        .binary_detection(opts.binary_detection.clone());
    if let Some(before) = opts.before_context {
        sb.before_context(before);
    }
    if let Some(after) = opts.after_context {
        sb.after_context(after);
    }
    if let Some(enc_label) = opts.encoding.as_deref() {
        match Encoding::new(enc_label) {
            Ok(enc) => {
                sb.encoding(Some(enc));
            }
            Err(e) => return Err(format!("invalid encoding '{enc_label}': {e}")),
        }
    }
    Ok(sb.build())
}

/// Run the searcher over `input` and collect its raw event stream, with no
/// rendering. Shared by [`search_with`] (one call, whole buffer) and
/// [`grep_lines_structured_checkpointed`] (one call per checkpointed chunk).
fn events_for(
    searcher: &mut Searcher,
    input: &[u8],
    matcher: &RegexMatcher,
) -> Result<Vec<SearchEvent>, String> {
    let mut sink = AccumulatorSink::new(matcher, None);
    searcher
        .search_slice(matcher, input, &mut sink)
        .map_err(|e| e.to_string())?;
    Ok(sink.into_events())
}

/// Search one buffer with an already-built searcher and render the result.
fn search_with(
    searcher: &mut Searcher,
    input: &[u8],
    matcher: &RegexMatcher,
    opts: &GrepOptions,
    filename: Option<&str>,
) -> Result<RenderResult, String> {
    let events = events_for(searcher, input, matcher)?;
    Ok(render_events(&events, opts, filename))
}

/// Per-event render output: legacy text + table nodes for text mode, plus
/// a parallel array of rich JSON objects for `--json` consumers.
struct RenderResult {
    text: String,
    nodes: Vec<OutputNode>,
    rich: Vec<serde_json::Value>,
    /// Match records. `--max-count` and the exit status read this.
    match_count: usize,
    /// Lines the records cover: a `-U` record can span several. `-c` prints this.
    matched_lines: usize,
}

/// Render a stream of search events into both the legacy table form and a
/// rich JSON shape (one object per matched line, with submatches and
/// byte offset).
fn render_events(events: &[SearchEvent], opts: &GrepOptions, filename: Option<&str>) -> RenderResult {
    let prefix = |line_num: u64, sep: char| -> String {
        let mut p = String::new();
        if opts.show_filename
            && let Some(f) = filename
        {
            p.push_str(f);
            p.push(sep);
        }
        if opts.show_line_numbers {
            p.push_str(&format!("{line_num}{sep}"));
        }
        p
    };

    let mut output = String::new();
    let mut nodes: Vec<OutputNode> = Vec::new();
    let mut rich: Vec<serde_json::Value> = Vec::new();
    let mut match_count: usize = 0;
    let mut matched_lines: usize = 0;
    let mut emitted_any = false;

    for event in events {
        // Honor --max-count: once N matching lines are emitted, stop. Trailing
        // after-context of the Nth match still flows (a new match or a group
        // break ends emission), matching GNU `grep -m N -A k`.
        if let Some(max) = opts.max_count
            && match_count >= max
        {
            match event {
                SearchEvent::Context(c) if matches!(c.kind, ContextKind::After) => {}
                _ => break,
            }
        }
        match event {
            SearchEvent::Match(m) if opts.counts_only => {
                match_count += 1;
                matched_lines += m.line_text.matches('\n').count() + 1;
            }
            SearchEvent::Context(_) | SearchEvent::ContextBreak if opts.counts_only => {}
            SearchEvent::Match(m) => {
                // `0` is the text renderer's fallback for an unnumbered
                // searcher, never an anchor: a row that does not know its
                // line carries none rather than claiming line zero.
                let line_num = m.line_number.unwrap_or(0);
                let anchor = m.line_number;
                // Only a line of a named file, kept byte for byte, gets a
                // hash: stdin has no file, and decoded text is not its bytes.
                let hash = match (&opts.anchors, filename) {
                    (Some(hasher), Some(_)) if m.exact && opts.encoding.is_none() => {
                        Some(hasher.hash(m.line_text.as_bytes()))
                    }
                    _ => None,
                };
                if opts.only_matching && !opts.invert && !m.submatches.is_empty() {
                    // GNU `-o` prints non-empty matches only: `grep -o 'a*'`
                    // on `b` selects the line and prints nothing.
                    for sub in m.submatches.iter().filter(|sub| !sub.text.is_empty()) {
                        output.push_str(&prefix(line_num, ':'));
                        output.push_str(&sub.text);
                        output.push('\n');

                        let mut cells = Vec::new();
                        if opts.show_filename
                            && let Some(f) = filename
                        {
                            cells.push(f.to_string());
                        }
                        let mut node = OutputNode::new(&sub.text).with_cells(cells);
                        if let Some(n) = anchor {
                            node = node.at_line(n);
                        }
                        if let Some(hash) = &hash {
                            node = node.with_hash(hash.clone());
                        }
                        nodes.push(node);
                    }
                } else {
                    output.push_str(&prefix(line_num, ':'));
                    output.push_str(&m.line_text);
                    output.push('\n');

                    let mut cells = Vec::new();
                    if opts.show_filename
                        && let Some(f) = filename
                    {
                        cells.push(f.to_string());
                    }
                    let mut node = OutputNode::new(&m.line_text).with_cells(cells);
                    if let Some(n) = anchor {
                        node = node.at_line(n);
                    }
                    if let Some(hash) = &hash {
                        node = node.with_hash(hash.clone());
                    }
                    nodes.push(node);
                }

                let mut record = match_record_to_json(m, filename);
                if let Some(hash) = hash {
                    record["hash"] = serde_json::Value::String(hash);
                }
                rich.push(record);
                match_count += 1;
                // line_text has its last newline trimmed, so n newlines inside it span n + 1 lines.
                matched_lines += m.line_text.matches('\n').count() + 1;
                emitted_any = true;
            }
            SearchEvent::Context(c) => {
                let sep = match c.kind {
                    ContextKind::Before | ContextKind::After | ContextKind::Other => '-',
                };
                let line_num = c.line_number.unwrap_or(0);
                output.push_str(&prefix(line_num, sep));
                output.push_str(&c.line_text);
                output.push('\n');
                emitted_any = true;
                // Anchored context rows, so `--hashline` keeps them. Without
                // anchors, context stays text-only as before.
                if let (Some(hasher), Some(file), Some(n), true) =
                    (&opts.anchors, filename, c.line_number, c.exact && opts.encoding.is_none())
                {
                    let mut cells = Vec::new();
                    if opts.show_filename {
                        cells.push(file.to_string());
                    }
                    nodes.push(
                        OutputNode::new(&c.line_text)
                            .with_cells(cells)
                            .at_line(n)
                            .with_hash(hasher.hash(c.line_text.as_bytes())),
                    );
                }
            }
            SearchEvent::ContextBreak => {
                if emitted_any {
                    output.push_str("--\n");
                }
            }
        }
    }

    RenderResult {
        text: output,
        nodes,
        rich,
        match_count,
        matched_lines,
    }
}

/// Build the rich JSON object for one matched line.
///
/// Shape (stable contract; tested in `tests::test_grep_json_rich_schema`):
/// ```json
/// {
///   "path": "src/main.rs",  // null when reading stdin
///   "line": 42,              // the shared anchor; null only if unnumbered
///   "byte_offset": 1234,
///   "line_text": "...",
///   "submatches": [
///     { "text": "foo", "start": 0, "end": 3 }
///   ]
/// }
/// ```
fn match_record_to_json(
    m: &crate::tools::builtin::grep_engine::MatchRecord,
    fallback_path: Option<&str>,
) -> serde_json::Value {
    use serde_json::{Value, json};
    // Prefer the path the Sink captured; fall back to caller's filename
    // (this matters because the per-file driver currently doesn't tag
    // sinks with paths, so the renderer's filename is the source of truth).
    let path = m
        .path
        .as_ref()
        .map(|p| p.to_string_lossy().to_string())
        .or_else(|| fallback_path.map(|s| s.to_string()));
    let path_v = match path {
        Some(p) => Value::String(p),
        None => Value::Null,
    };
    let line_v = match m.line_number {
        Some(n) => Value::Number(n.into()),
        None => Value::Null,
    };
    let submatches: Vec<Value> = m
        .submatches
        .iter()
        .map(|s| {
            json!({
                "text": s.text,
                "start": s.start,
                "end": s.end,
            })
        })
        .collect();
    json!({
        "path": path_v,
        "line": line_v,
        "byte_offset": m.absolute_byte_offset,
        "line_text": m.line_text,
        "submatches": submatches,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ast::Value;
    use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
    use std::sync::Arc;

    async fn make_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        mem.write(Path::new("test.txt"), b"hello world\nHELLO WORLD\nfoo bar\nbaz")
            .await
            .unwrap();
        mem.write(Path::new("lines.txt"), b"line one\nline two\nline three\nfour")
            .await
            .unwrap();
        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_grep_file() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("hello".into()));
        args.positional.push(Value::String("/test.txt".into()));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "hello world\n");
    }

    #[tokio::test]
    async fn test_grep_case_insensitive() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("hello".into()));
        args.positional.push(Value::String("/test.txt".into()));
        args.flags.insert("i".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().contains("hello world"));
        assert!(result.text_out().contains("HELLO WORLD"));
    }

    #[tokio::test]
    async fn test_grep_line_numbers() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("line".into()));
        args.positional.push(Value::String("/lines.txt".into()));
        args.flags.insert("n".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().contains("1:line one"));
        assert!(result.text_out().contains("2:line two"));
        assert!(result.text_out().contains("3:line three"));
    }

    #[tokio::test]
    async fn test_grep_invert() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("line".into()));
        args.positional.push(Value::String("/lines.txt".into()));
        args.flags.insert("v".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "four\n");
    }

    #[tokio::test]
    async fn test_grep_count() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("line".into()));
        args.positional.push(Value::String("/lines.txt".into()));
        args.flags.insert("c".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(&*result.text_out(), "3\n");
    }

    #[tokio::test]
    async fn test_grep_no_match() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("xyz".into()));
        args.positional.push(Value::String("/test.txt".into()));

        let result = Grep.execute(args, &mut ctx).await;
        // Exit code 1 for no matches, but not an error
        assert!(!result.ok());
        assert!(result.err.is_empty());
        assert_eq!(result.code, 1);
    }

    #[tokio::test]
    async fn test_grep_stdin() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("apple\nbanana\napricot\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("ap".into()));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().contains("apple"));
        assert!(result.text_out().contains("apricot"));
        assert!(!result.text_out().contains("banana"));
    }

    #[tokio::test]
    async fn test_grep_regex() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("^line".into())); // Start of line
        args.positional.push(Value::String("/lines.txt".into()));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().contains("line one"));
        assert!(!result.text_out().contains("four")); // "four" doesn't start with "line"
    }

    #[tokio::test]
    async fn test_grep_invalid_regex() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("[invalid".into()));
        args.positional.push(Value::String("/test.txt".into()));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("invalid pattern"));
    }

    #[tokio::test]
    async fn test_grep_missing_pattern() {
        let mut ctx = make_ctx().await;
        let result = Grep.execute(ToolArgs::new(), &mut ctx).await;
        assert!(!result.ok());
        assert!(result.err.contains("pattern"));
    }

    #[tokio::test]
    async fn test_grep_file_not_found() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("pattern".into()));
        args.positional.push(Value::String("/nonexistent".into()));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(!result.ok());
    }

    #[tokio::test]
    async fn test_grep_only_matching() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("hello world hello\nfoo bar\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("hello".into()));
        args.flags.insert("o".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Should output "hello" twice (two matches on first line)
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert_eq!(lines.len(), 2);
        assert_eq!(lines[0], "hello");
        assert_eq!(lines[1], "hello");
    }

    #[tokio::test]
    async fn test_grep_quiet_match() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("hello".into()));
        args.positional.push(Value::String("/test.txt".into()));
        args.flags.insert("q".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().is_empty());
    }

    #[tokio::test]
    async fn test_grep_quiet_no_match() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("xyz".into()));
        args.positional.push(Value::String("/test.txt".into()));
        args.flags.insert("q".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(!result.ok());
        assert_eq!(result.code, 1);
    }

    /// Multiline matching with -U: an ERE (`-E`) pattern with `(?s).` can
    /// span newlines. Without -E, `(?s)` is literal text, as in GNU BRE.
    #[tokio::test]
    async fn test_grep_multiline_flag() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("foo line\nmiddle\nbar line\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("(?s)foo.*bar".into()));
        args.flags.insert("U".to_string());
        args.flags.insert("E".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(
            result.ok(),
            "multiline grep failed: code={} err={}",
            result.code,
            result.err
        );
        assert!(
            result.text_out().contains("foo line"),
            "expected match crossing lines: {:?}",
            result.text_out().to_string(),
        );
    }

    /// Without -U the same pattern must NOT cross newlines (single-line
    /// regime is the default per existing behavior).
    #[tokio::test]
    async fn test_grep_no_multiline_by_default() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("foo line\nmiddle\nbar line\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("(?s)foo.*bar".into()));
        args.flags.insert("E".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        // No matches across lines → exit 1.
        assert_eq!(result.code, 1);
    }

    /// Binary detection: a file with embedded NUL is skipped under the
    /// default `--binary=quit` mode (engine quits searching at the first
    /// null byte; subsequent `bar` doesn't match).
    #[tokio::test]
    async fn test_grep_binary_quit_default() {
        use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
        use std::sync::Arc;

        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        let mut bytes = b"foo\x00bar\n".to_vec();
        bytes.extend_from_slice(b"second line foo\n");
        mem.write(Path::new("bin.dat"), &bytes).await.unwrap();
        vfs.mount("/", mem);
        let mut ctx = ExecContext::new(Arc::new(vfs));

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("foo".into()));
        args.positional.push(Value::String("/bin.dat".into()));

        let result = Grep.execute(args, &mut ctx).await;
        // Search quits at the NUL — the second line's "foo" must NOT
        // appear in the rendered output.
        assert!(
            !result.text_out().contains("second line"),
            "binary quit should suppress post-NUL output, got: {:?}",
            result.text_out().to_string(),
        );
    }

    /// `--binary=text` keeps searching past the NUL.
    #[tokio::test]
    async fn test_grep_binary_text_searches_through() {
        use crate::vfs::{Filesystem, MemoryFs, VfsRouter};
        use std::sync::Arc;

        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        let mut bytes = b"foo\x00bar\n".to_vec();
        bytes.extend_from_slice(b"after_null foo bar\n");
        mem.write(Path::new("bin.dat"), &bytes).await.unwrap();
        vfs.mount("/", mem);
        let mut ctx = ExecContext::new(Arc::new(vfs));

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("foo".into()));
        args.positional.push(Value::String("/bin.dat".into()));
        args.named
            .insert("binary".to_string(), Value::String("text".into()));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(
            result.text_out().contains("after_null"),
            "binary=text should find post-NUL match, got: {:?}",
            result.text_out().to_string(),
        );
    }

    /// `--json` emits a richer per-match shape than the `MATCH`/`FILE`
    /// table: each row is an object with `path`, `line`, `byte_offset`,
    /// `line_text`, and a `submatches` array carrying per-submatch text +
    /// byte ranges. `line` is the same anchor `head`, `tail`, and `cat -n`
    /// emit — one name, one integer type, across every builtin.
    #[tokio::test]
    async fn test_grep_json_rich_schema() {
        use kaish_types::output::{OutputFormat, apply_output_format};

        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("hello".into()));
        args.positional.push(Value::String("/test.txt".into()));
        args.flags.insert("n".to_string());

        let raw = Grep.execute(args, &mut ctx).await;
        let result = apply_output_format(raw, OutputFormat::Json);
        let parsed: serde_json::Value =
            serde_json::from_str(&result.text_out()).expect("valid JSON");
        let arr = parsed.as_array().expect("array");
        assert!(!arr.is_empty(), "expected at least one match: {parsed:#?}");

        let first = &arr[0];
        // Required keys.
        for key in ["path", "line", "byte_offset", "line_text", "submatches"] {
            assert!(
                first.get(key).is_some(),
                "missing key {key:?} in rich JSON: {first:#?}",
            );
        }
        assert!(
            first.get("line").and_then(serde_json::Value::as_u64).is_some(),
            "`line` must be an integer, not a string: {first:#?}",
        );
        // `submatches` is an array; each entry has text/start/end.
        let subs = first
            .get("submatches")
            .and_then(|v| v.as_array())
            .expect("submatches array");
        assert!(!subs.is_empty(), "expected at least one submatch");
        let first_sub = &subs[0];
        assert!(first_sub.get("text").and_then(|v| v.as_str()).is_some());
        assert!(first_sub.get("start").and_then(|v| v.as_u64()).is_some());
        assert!(first_sub.get("end").and_then(|v| v.as_u64()).is_some());
    }

    /// Engine swap regression: `--` separator emitted between
    /// non-contiguous context groups when -C/-A/-B are used.
    #[tokio::test]
    async fn test_grep_context_break_separator() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin(
            "match1\nbetween1\nbetween2\nbetween3\nbetween4\nmatch2\n".to_string(),
        );

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("match".into()));
        args.named.insert("context".to_string(), Value::Int(1));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // The two match groups don't overlap (gap > 2*context). Expect a `--` separator
        // between them.
        let out = result.text_out().to_string();
        assert!(
            out.contains("--\n"),
            "expected context-break separator '--' in output, got:\n{out}",
        );
    }

    #[tokio::test]
    async fn test_grep_word_regexp() {
        let mut ctx = make_ctx().await;
        ctx.set_stdin("foobar\nfoo bar\nbarfoo\n".to_string());

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("foo".into()));
        args.flags.insert("w".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Only "foo bar" matches (foo as whole word)
        assert_eq!(&*result.text_out(), "foo bar\n");
    }

    #[tokio::test]
    async fn test_grep_files_with_matches() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("hello".into()));
        args.positional.push(Value::String("/test.txt".into()));
        args.flags.insert("l".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert_eq!(result.text_out().trim(), "/test.txt");
    }

    #[tokio::test]
    async fn test_grep_context() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("two".into()));
        args.positional.push(Value::String("/lines.txt".into()));
        args.named.insert("context".to_string(), Value::Int(1));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Should include lines before and after "line two"
        assert!(result.text_out().contains("line one"));
        assert!(result.text_out().contains("line two"));
        assert!(result.text_out().contains("line three"));
    }

    /// `-n` with `-B`/`-A` context must number every emitted line and keep the
    /// GNU separator convention: matched lines use `:`, context lines use `-`.
    #[tokio::test]
    async fn test_grep_line_numbers_with_context() {
        let mut ctx = make_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("two".into()));
        args.positional.push(Value::String("/lines.txt".into()));
        args.flags.insert("n".to_string());
        args.named.insert("before-context".to_string(), Value::Int(1));
        args.named.insert("after-context".to_string(), Value::Int(1));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // /lines.txt = "line one\nline two\nline three\nfour"; match is line 2.
        // Before/after context get `-`; the match gets `:`.
        assert_eq!(
            &*result.text_out(),
            "1-line one\n2:line two\n3-line three\n",
        );
    }

    async fn make_recursive_ctx() -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();

        mem.mkdir(Path::new("src")).await.unwrap();
        mem.mkdir(Path::new("src/lib")).await.unwrap();

        mem.write(Path::new("src/main.rs"), b"fn main() {\n    // TODO: implement\n}")
            .await
            .unwrap();
        mem.write(Path::new("src/lib.rs"), b"// TODO: add modules\npub mod lib;")
            .await
            .unwrap();
        mem.write(Path::new("src/lib/utils.rs"), b"pub fn util() {\n    // helper function\n}")
            .await
            .unwrap();
        mem.write(Path::new("README.md"), b"# Project\nTODO: write docs")
            .await
            .unwrap();

        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    #[tokio::test]
    async fn test_grep_recursive() {
        let mut ctx = make_recursive_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("TODO".into()));
        args.positional.push(Value::String("/".into()));
        args.flags.insert("r".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Should find TODO in multiple files
        assert!(result.text_out().contains("TODO"));
        assert!(result.text_out().contains("main.rs"));
        assert!(result.text_out().contains("lib.rs"));
        assert!(result.text_out().contains("README.md"));
    }

    #[tokio::test]
    async fn test_grep_recursive_with_line_numbers() {
        let mut ctx = make_recursive_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("TODO".into()));
        args.positional.push(Value::String("/src".into()));
        args.flags.insert("r".to_string());
        args.flags.insert("n".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Should have filename:linenum:content format
        assert!(result.text_out().contains(":"));
    }

    #[tokio::test]
    async fn test_grep_recursive_include() {
        let mut ctx = make_recursive_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("TODO".into()));
        args.positional.push(Value::String("/".into()));
        args.flags.insert("r".to_string());
        args.named
            .insert("include".to_string(), Value::String("*.rs".into()));

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Should find TODO in .rs files but not README.md
        assert!(result.text_out().contains("main.rs") || result.text_out().contains("lib.rs"));
        assert!(!result.text_out().contains("README.md"));
    }

    #[tokio::test]
    async fn test_grep_recursive_files_only() {
        let mut ctx = make_recursive_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("TODO".into()));
        args.positional.push(Value::String("/".into()));
        args.flags.insert("r".to_string());
        args.flags.insert("l".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        // Should only list filenames, not content
        let text = result.text_out();
        let lines: Vec<&str> = text.lines().collect();
        assert!(lines.len() >= 2); // At least 2 files have TODO
        // Each line should be a filename, not contain ":"
        for line in &lines {
            assert!(!line.contains("TODO"), "Output should only contain filenames");
        }
    }

    #[tokio::test]
    async fn test_grep_recursive_uppercase_r() {
        // -R should work the same as -r (the uppercase spelling is accepted)
        let mut ctx = make_recursive_ctx().await;
        let mut args = ToolArgs::new();
        args.positional.push(Value::String("TODO".into()));
        args.positional.push(Value::String("/src".into()));
        args.flags.insert("R".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok());
        assert!(result.text_out().contains("TODO"));
        assert!(result.text_out().contains("main.rs") || result.text_out().contains("lib.rs"));
    }

    async fn make_ctx_with(files: &[(&str, &[u8])]) -> ExecContext {
        let mut vfs = VfsRouter::new();
        let mem = MemoryFs::new();
        for (path, content) in files {
            mem.write(Path::new(path), content).await.unwrap();
        }
        vfs.mount("/", mem);
        ExecContext::new(Arc::new(vfs))
    }

    /// -F (fixed strings): pattern's regex metachars must be treated literally.
    /// Regression guard: previous behavior silently accepted -F and matched
    /// `1.168.1.1` against `1X168Y1Z1` because `.` was the regex any-char.
    #[tokio::test]
    async fn test_grep_fixed_strings_literal_dot() {
        let mut ctx = make_ctx_with(&[(
            "ips.txt",
            b"192.168.1.1\n1X168Y1Z1\n10.0.0.1\n",
        )])
        .await;

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("192.168.1.1".into()));
        args.positional.push(Value::String("/ips.txt".into()));
        args.flags.insert("F".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok(), "grep -F should succeed: {}", result.err);
        let out = result.text_out();
        assert!(out.contains("192.168.1.1"), "literal match missing: {}", out);
        assert!(!out.contains("1X168Y1Z1"), "regex metachar leaked through -F: {}", out);
    }

    /// -F with regex metachars in the pattern must escape them, not error.
    #[tokio::test]
    async fn test_grep_fixed_strings_with_metachars() {
        let mut ctx = make_ctx_with(&[("code.txt", b"foo[bar]\nfoobar\nbaz\n")]).await;

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("foo[bar]".into()));
        args.positional.push(Value::String("/code.txt".into()));
        args.flags.insert("fixed-strings".to_string());

        let result = Grep.execute(args, &mut ctx).await;
        assert!(result.ok(), "grep --fixed_strings should succeed: {}", result.err);
        assert!(result.text_out().contains("foo[bar]"));
        assert!(!result.text_out().contains("foobar\n"));
    }

    // ---- Streaming file path: chunk-seam parity ----

    /// Helper: run the streaming file path (via Grep.execute with a small chunk
    /// size backed by a tiny MemoryFs file) and return the text output.
    async fn stream_grep_via_exec(content: &[u8], pattern: &str, line_numbers: bool) -> (String, i32) {
        let mem = MemoryFs::new();
        mem.write(Path::new("f.txt"), content).await.unwrap();
        let mut vfs = VfsRouter::new();
        vfs.mount("/", mem);
        let mut ctx = ExecContext::new(Arc::new(vfs));

        let mut args = ToolArgs::new();
        args.positional.push(Value::String(pattern.into()));
        args.positional.push(Value::String("/f.txt".into()));
        if line_numbers {
            args.flags.insert("n".to_string());
        }
        let result = Grep.execute(args, &mut ctx).await;
        (result.text_out().to_string(), result.code as i32)
    }

    /// Whole-buffer reference: the real production formatter the streaming path
    /// must match byte-for-byte (text, table, AND rich `--json`).
    fn reference_render(content: &[u8], pattern: &str, line_numbers: bool, path: Option<&str>) -> RenderResult {
        let matcher = RegexMatcherBuilder::new().build(pattern).unwrap();
        let opts = GrepOptions {
            show_line_numbers: line_numbers,
            invert: false,
            only_matching: false,
            before_context: None,
            after_context: None,
            show_filename: false,
            multiline: false,
            encoding: None,
            binary_detection: BinaryDetection::quit(b'\x00'),
            max_count: None,
            counts_only: false,
            anchors: None,
        };
        grep_lines_structured(content, &matcher, &opts, path).unwrap()
    }

    /// Run the streaming scanner with a configurable chunk size.
    fn scanner_render(
        content: &[u8],
        pattern: &str,
        line_numbers: bool,
        path: Option<&str>,
        chunk_size: usize,
    ) -> (RenderResult, bool) {
        let regex = regex::RegexBuilder::new(pattern).build().unwrap();
        let mut scanner =
            GrepLineScanner::new(&regex, false, line_numbers, Some(b'\x00'), path.map(str::to_string), None);
        for chunk in content.chunks(chunk_size.max(1)) {
            scanner.push(chunk);
        }
        scanner.finish();
        let invalid = scanner.saw_invalid_utf8;
        (scanner.into_render_result(), invalid)
    }

    /// Convenience wrapper used by the binary/quit tests.
    fn scanner_grep(content: &[u8], pattern: &str, invert: bool, line_numbers: bool, chunk_size: usize) -> (String, usize, bool) {
        let regex = regex::RegexBuilder::new(pattern).build().unwrap();
        let mut scanner = GrepLineScanner::new(&regex, invert, line_numbers, Some(b'\x00'), None, None);
        for chunk in content.chunks(chunk_size) {
            scanner.push(chunk);
        }
        scanner.finish();
        let invalid = scanner.saw_invalid_utf8;
        let render = scanner.into_render_result();
        (render.text, render.match_count, invalid)
    }

    /// Chunk-seam parity: for each input, split at every byte boundary and both
    /// `-n` modes, and assert the streaming scanner produces output identical to
    /// the **production** whole-buffer path — including the rich `--json` array
    /// (path, line_number, byte_offset, line_text, submatches). This is the
    /// guard that catches a silent `--json` divergence; comparing text alone
    /// would not (an earlier draft hardcoded byte_offset=0 and path=null and
    /// still produced correct text).
    ///
    /// Inputs include a multibyte UTF-8 character (日本語) and lines that straddle
    /// arbitrary boundaries — the seam the scanner must handle correctly.
    #[test]
    fn grep_scanner_matches_whole_buffer_across_every_split() {
        let cases: &[(&[u8], &str)] = &[
            (b"hello world\nfoo bar\nbaz hello\n", "hello"),
            (b"line one\nline two\nline three\n", "line"),
            // Multibyte UTF-8 characters: each is 3 bytes in UTF-8.
            ("日本語テスト\nfoo\n日本語match\n".as_bytes(), "日本語"),
            // Line with no trailing newline (final partial line).
            (b"foo\nbar\nbaz", "bar"),
            // Case with no matches at all.
            (b"alpha\nbeta\ngamma\n", "zzz"),
            // Only one line, no newline.
            (b"only line here", "line"),
            // CRLF line endings — the `\r` must be stripped to match grep-searcher.
            (b"win foo\r\nwin bar\r\nno match\r\n", "win"),
            // CRLF with a final unterminated line carrying a stray `\r`.
            (b"a\r\nbcd\r", "a"),
            // Empty file.
            (b"", "pattern"),
        ];
        // NOTE: NUL-bearing inputs are intentionally absent here. The line
        // scanner does NOT replicate grep-searcher's `BinaryDetection::quit`;
        // instead the execute() path falls back to the whole-buffer searcher on
        // a NUL. That end-to-end parity is covered by
        // `grep_nul_file_matches_whole_buffer_path` below.

        for (input, pattern) in cases {
            for line_numbers in [false, true] {
                let reference = reference_render(input, pattern, line_numbers, Some("f.txt"));
                for chunk_size in 1..=input.len().max(1) {
                    let (render, invalid) =
                        scanner_render(input, pattern, line_numbers, Some("f.txt"), chunk_size);
                    let ctx = format!(
                        "pattern={pattern:?} ln={line_numbers} chunk={chunk_size} input={:?}",
                        String::from_utf8_lossy(input)
                    );
                    assert!(!invalid, "valid UTF-8 flagged binary — {ctx}");
                    assert_eq!(render.text, reference.text, "text — {ctx}");
                    assert_eq!(render.match_count, reference.match_count, "match_count — {ctx}");
                    assert_eq!(render.rich, reference.rich, "rich JSON — {ctx}");
                }
            }
        }
    }

    /// Binary file (invalid UTF-8) must produce exit-2 with the exact binary
    /// error message, and saw_invalid_utf8 must be set.
    #[test]
    fn grep_scanner_rejects_invalid_utf8_as_binary() {
        // \xff is not valid UTF-8 and will never be part of a multibyte sequence.
        let binary_content: &[u8] = b"valid line\n\xff invalid\nsecond line\n";
        let (text, _count, saw_invalid) = scanner_grep(binary_content, "line", false, false, 4);
        assert!(saw_invalid, "saw_invalid_utf8 must be set for non-UTF-8 input");
        // No matches should be emitted before/after the binary byte.
        // (In practice, "valid line\n" may have been processed if the invalid
        // byte is in a later chunk — the important thing is the flag is set.)
        let _ = text; // text may be partial; the caller checks saw_invalid_utf8
    }

    /// When a NUL byte is present and binary_mode is "quit" (the default),
    /// the scanner stops silently and saw_invalid_utf8 remains false.
    #[test]
    fn grep_scanner_quit_on_nul_is_not_an_error() {
        let content: &[u8] = b"foo line\nbar\x00baz\nsecond foo\n";
        let (text, _count, saw_invalid) =
            scanner_grep(content, "foo", false, false, 32);
        // The scanner must NOT set saw_invalid_utf8 on NUL (that's stopped_early).
        assert!(!saw_invalid, "NUL byte must not set saw_invalid_utf8");
        // "second foo" is after the NUL, so it must NOT appear.
        assert!(
            !text.contains("second foo"),
            "output after NUL must be suppressed: {text:?}",
        );
    }

    /// Streaming file path round-trip: Grep.execute via a MemoryFs file with the
    /// streaming path active (simple flags: no -c/-q/-l/-o/-A/-B/-C) must return
    /// the same text as the same invocation on a tiny file.
    #[tokio::test]
    async fn grep_streaming_file_parity_with_reference() {
        // Use a file with a multibyte character to stress the UTF-8 seam.
        let content = "one line\ntwo line\nthree\n日本語 test\n".as_bytes().to_vec();
        let (streamed, code) = stream_grep_via_exec(&content, "line", false).await;
        assert_eq!(code, 0, "streaming path must return 0 on match");
        assert!(streamed.contains("one line"), "missing 'one line': {streamed:?}");
        assert!(streamed.contains("two line"), "missing 'two line': {streamed:?}");
        assert!(!streamed.contains("three"), "non-matching line leaked: {streamed:?}");
    }

    /// Streaming file path with -n (line numbers) must number from 1.
    #[tokio::test]
    async fn grep_streaming_file_line_numbers() {
        let content = b"alpha\nbeta\ngamma\n";
        let (out, code) = stream_grep_via_exec(content, "beta", true).await;
        assert_eq!(code, 0);
        assert!(out.contains("2:beta"), "expected '2:beta' in output: {out:?}");
    }

    /// A file with invalid UTF-8 bytes must produce exit-2 with the binary error
    /// message, not a partial match or a panic.
    #[tokio::test]
    async fn grep_streaming_file_binary_data_error() {
        let content: Vec<u8> = b"good line\nbad \xff byte\nmore\n".to_vec();
        let mem = MemoryFs::new();
        mem.write(Path::new("bad.txt"), &content).await.unwrap();
        let mut vfs = VfsRouter::new();
        vfs.mount("/", mem);
        let mut ctx = ExecContext::new(Arc::new(vfs));

        let mut args = ToolArgs::new();
        args.positional.push(Value::String("line".into()));
        args.positional.push(Value::String("/bad.txt".into()));
        let result = Grep.execute(args, &mut ctx).await;

        assert_eq!(result.code, 2, "binary data must exit with code 2");
        assert!(
            result.err.contains("binary data"),
            "error must mention 'binary data': {:?}",
            result.err,
        );
        assert!(
            result.err.contains("/bad.txt"),
            "error must name the file: {:?}",
            result.err,
        );
    }

    /// A NUL byte (valid UTF-8) is not the loud binary error; it triggers
    /// grep-searcher's `BinaryDetection::quit`. The streaming line scanner would
    /// emit pre-NUL matches, but the searcher suppresses them — so execute()
    /// falls back to the whole-buffer path on a NUL. This asserts the command's
    /// output matches the whole-buffer reference exactly (it did NOT before the
    /// fallback: the scanner emitted "foo" while the searcher emitted nothing).
    #[tokio::test]
    async fn grep_nul_file_matches_whole_buffer_path() {
        let content: &[u8] = b"foo\nbar\x00baz\nfoo again\n";
        for (pattern, ln) in [("foo", false), ("bar", false), ("foo", true)] {
            let reference = reference_render(content, pattern, ln, Some("/f.txt"));
            let (text, code) = stream_grep_via_exec(content, pattern, ln).await;
            assert_eq!(text, reference.text, "pattern={pattern} ln={ln}: text");
            let expected_code = if reference.match_count == 0 { 1 } else { 0 };
            assert_eq!(code, expected_code, "pattern={pattern} ln={ln}: exit code");
        }
    }

    // ---- Streaming: bounded-memory proof ----

    /// Recorded (offset, limit) pairs from each `read_range` call.
    type RecordedRanges = Arc<std::sync::Mutex<Vec<(Option<u64>, Option<u64>)>>>;

    /// A `Filesystem` that records every `read_range` it is asked for, so a test
    /// can prove the streaming file path pulls the file in bounded chunks rather
    /// than slurping it whole.  Delegates all real I/O to an inner `MemoryFs`.
    struct RecordingFs {
        inner: MemoryFs,
        ranges: RecordedRanges,
    }

    #[async_trait::async_trait]
    impl crate::vfs::Filesystem for RecordingFs {
        async fn read(&self, path: &Path) -> std::io::Result<Vec<u8>> {
            // A whole-file read would defeat the test; record it as (None, None)
            // so the assertion can catch it.
            self.ranges.lock().unwrap().push((None, None));
            self.inner.read(path).await
        }
        async fn read_range(
            &self,
            path: &Path,
            range: Option<kaish_vfs::ReadRange>,
        ) -> std::io::Result<Vec<u8>> {
            let key = (
                range.as_ref().and_then(|r| r.offset),
                range.as_ref().and_then(|r| r.limit),
            );
            self.ranges.lock().unwrap().push(key);
            self.inner.read_range(path, range).await
        }
        async fn write(&self, path: &Path, data: &[u8]) -> std::io::Result<()> {
            self.inner.write(path, data).await
        }
        async fn list(&self, path: &Path) -> std::io::Result<Vec<crate::vfs::DirEntry>> {
            self.inner.list(path).await
        }
        async fn stat(&self, path: &Path) -> std::io::Result<crate::vfs::DirEntry> {
            self.inner.stat(path).await
        }
        async fn mkdir(&self, path: &Path) -> std::io::Result<()> {
            self.inner.mkdir(path).await
        }
        async fn remove(&self, path: &Path) -> std::io::Result<()> {
            self.inner.remove(path).await
        }
        fn read_only(&self) -> bool {
            self.inner.read_only()
        }
    }

    #[tokio::test]
    async fn grep_streams_file_in_bounded_chunks() {
        let ranges = Arc::new(std::sync::Mutex::new(Vec::new()));
        let rec = RecordingFs {
            inner: MemoryFs::new(),
            ranges: ranges.clone(),
        };
        // 1000 bytes of repeated content with newlines to exercise the line-buffer path.
        let mut payload = Vec::new();
        for i in 0..40usize {
            payload.extend_from_slice(format!("line number {i:04} content here\n").as_bytes());
        }
        rec.inner.write(Path::new("big.txt"), &payload).await.unwrap();

        let mut vfs = VfsRouter::new();
        vfs.mount("/", rec);
        let mut ctx = ExecContext::new(Arc::new(vfs));

        // Use read_file_chunked directly with a small chunk to force multiple reads.
        let regex = regex::Regex::new("line").unwrap();
        let mut scanner =
            GrepLineScanner::new(&regex, false, false, Some(b'\x00'), Some("/big.txt".to_string()), None);
        ctx.read_file_chunked(Path::new("/big.txt"), 256, |c| {
            scanner.push(c);
            std::ops::ControlFlow::Continue(())
        })
        .await
        .unwrap();
        scanner.finish();

        let recs = ranges.lock().unwrap();
        // 1000+ bytes / 256 → multiple bounded reads + a terminating empty read.
        assert!(
            recs.len() >= 4,
            "expected the file to be read in several chunks, got {} reads",
            recs.len()
        );
        // Every read must be bounded (limit = Some(256)); no unbounded whole-file read.
        assert!(
            recs.iter().all(|&(_, limit)| limit == Some(256)),
            "every read must be bounded to the chunk size; recorded {recs:?}",
        );

        drop(recs);
        let render = scanner.into_render_result();
        // All 40 lines match "line".
        assert_eq!(render.match_count, 40, "expected 40 matches");
    }

    /// Regression (DeepSeek review, 2026-06-28): when `--max-count` is hit and
    /// the reader stops mid-file at a chunk boundary that splits a UTF-8
    /// multibyte sequence, the artificially truncated carry must NOT be reported
    /// as binary data. Before the `finish()` `hit_limit` guard, the leftover
    /// `\xC3` (lead byte of `é`) was validated and raised a spurious exit-2 over
    /// a correct 2-match result.
    #[test]
    fn max_count_does_not_flag_truncated_multibyte_carry() {
        let regex = regex::Regex::new("m").unwrap();
        let mut scanner = GrepLineScanner::new(&regex, false, false, Some(b'\x00'), None, Some(2));
        // 3 matching lines (cap is 2) then a lone UTF-8 lead byte with no
        // continuation — in production the reader stops here because the cap was
        // hit, so the continuation byte is never fed.
        scanner.push(b"m\nm\nm\n\xC3");
        assert!(scanner.hit_limit, "cap of 2 must be reached");
        scanner.finish();
        assert!(
            !scanner.saw_invalid_utf8,
            "a truncated-at-cap carry must not be flagged as binary",
        );
        let render = scanner.into_render_result();
        assert_eq!(render.match_count, 2, "exactly the capped number of matches");
    }

    // ── ChunkedFileSearch parity with one whole-buffer search ───────────────

    fn file_opts() -> GrepOptions {
        GrepOptions {
            show_line_numbers: true,
            invert: false,
            only_matching: false,
            before_context: None,
            after_context: None,
            show_filename: true,
            multiline: false,
            encoding: None,
            binary_detection: BinaryDetection::quit(b'\x00'),
            max_count: None,
            counts_only: false,
            anchors: None,
        }
    }

    fn whole_render(input: &[u8], pattern: &str, opts: &GrepOptions) -> RenderResult {
        let matcher = RegexMatcherBuilder::new().build(pattern).unwrap();
        let mut searcher = build_searcher(opts).unwrap();
        search_with(&mut searcher, input, &matcher, opts, Some("f")).unwrap()
    }

    /// Feed `input` in `chunk`-byte pieces; also returns the bytes consumed
    /// before the search asked to stop.
    fn chunked_render(
        input: &[u8],
        pattern: &str,
        opts: &GrepOptions,
        chunk: usize,
        first_match_only: bool,
    ) -> (RenderResult, usize) {
        let matcher = RegexMatcherBuilder::new().build(pattern).unwrap();
        let mut searcher = build_searcher(opts).unwrap();
        let mut search =
            ChunkedFileSearch::new(&mut searcher, &matcher, opts, "f", first_match_only);
        let mut consumed = 0;
        for piece in input.chunks(chunk) {
            consumed += piece.len();
            if search.push(piece).is_break() {
                break;
            }
        }
        (search.finish().unwrap(), consumed)
    }

    fn assert_parity(input: &[u8], pattern: &str, opts: &GrepOptions) {
        let whole = whole_render(input, pattern, opts);
        for chunk in [1, 7, 4096, 65_535, 65_536, 300_000] {
            let (chunked, _) = chunked_render(input, pattern, opts, chunk, false);
            assert_eq!(chunked.text, whole.text, "text, chunk {chunk}");
            assert_eq!(chunked.match_count, whole.match_count, "count, chunk {chunk}");
            assert_eq!(chunked.rich, whole.rich, "rich JSON, chunk {chunk}");
        }
    }

    /// `n` lines of `hay NNNNNN`, with `needle` on every 1000th.
    fn haystack(n: usize) -> Vec<u8> {
        let mut out = Vec::new();
        for i in 0..n {
            if i % 1000 == 999 {
                out.extend_from_slice(format!("needle {i:06}\n").as_bytes());
            } else {
                out.extend_from_slice(format!("hay {i:06}\n").as_bytes());
            }
        }
        out
    }

    #[test]
    fn chunked_search_matches_whole_buffer_on_text() {
        let mut input = haystack(30_000);
        // One line longer than a chunk, with the match in its middle.
        input.extend_from_slice(&[b'x'; 150_000]);
        input.extend_from_slice(b" needle in a long line ");
        input.extend_from_slice(&[b'y'; 150_000]);
        input.push(b'\n');
        input.extend_from_slice(b"needle with crlf\r\nlast needle, no newline");
        assert_parity(&input, "needle", &file_opts());
        assert_parity(&input, "needle", &GrepOptions { invert: true, ..file_opts() });
        assert_parity(&input, "ne+dle", &GrepOptions { only_matching: true, ..file_opts() });
        assert_parity(&input, "needle", &GrepOptions { max_count: Some(7), ..file_opts() });
        assert_parity(&input, "needle", &GrepOptions { binary_detection: BinaryDetection::none(), ..file_opts() });
    }

    #[test]
    fn chunked_search_reports_nothing_for_a_binary_head() {
        let mut input = b"needle before the nul\n\x00".to_vec();
        input.extend_from_slice(&haystack(30_000));
        assert_eq!(whole_render(&input, "needle", &file_opts()).match_count, 0);
        assert_parity(&input, "needle", &file_opts());
        let (_, consumed) = chunked_render(&input, "needle", &file_opts(), 4096, false);
        assert_eq!(consumed, BINARY_SNIFF_LEN, "reading stops once the head is binary");
    }

    #[test]
    fn chunked_search_stops_at_a_matched_line_holding_nul_past_the_head() {
        let mut input = haystack(20_000);
        assert!(input.len() > BINARY_SNIFF_LEN);
        // A NUL on a line that does not match is ignored; one on a line that
        // does match ends the search before that line.
        input.extend_from_slice(b"hay with \x00 inside\nneedle after the quiet nul\n");
        input.extend_from_slice(b"needle with \x00 inside\nneedle never reported\n");
        let whole = whole_render(&input, "needle", &file_opts());
        assert!(whole.text.contains("needle after the quiet nul"));
        assert!(!whole.text.contains("never reported"));
        assert_parity(&input, "needle", &file_opts());
    }

    #[test]
    fn chunked_search_preserves_binary_conversion() {
        let mut input = b"needle before\0needle after\n".to_vec();
        input.extend_from_slice(&haystack(30_000));
        let opts = GrepOptions {
            binary_detection: BinaryDetection::convert(b'\0'),
            ..file_opts()
        };
        assert_parity(&input, "needle", &opts);
    }

    #[test]
    fn chunked_search_buffers_a_byte_order_mark_file_whole() {
        let mut input = vec![0xFF, 0xFE];
        for unit in "hay\nneedle\nhay\n".encode_utf16() {
            input.extend_from_slice(&unit.to_le_bytes());
        }
        assert_eq!(whole_render(&input, "needle", &file_opts()).match_count, 1);
        assert_parity(&input, "needle", &file_opts());
    }

    #[test]
    fn chunked_search_keeps_context_across_the_whole_file() {
        let input = haystack(30_000);
        let opts = GrepOptions { before_context: Some(2), after_context: Some(1), ..file_opts() };
        assert_parity(&input, "needle", &opts);
    }

    #[test]
    fn chunked_search_stops_reading_at_the_first_match_for_files_only() {
        let input = haystack(100_000);
        let (render, consumed) = chunked_render(&input, "needle", &file_opts(), 4096, true);
        assert_eq!(render.match_count, 1);
        assert!(consumed < input.len() / 10, "read {consumed} of {} bytes", input.len());
    }
}
