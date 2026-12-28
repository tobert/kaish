//! Built-in tools for kaish.
//!
//! These tools are always available and provide core functionality.

mod alias;
mod assert;
mod awk;
mod base64_tool;
mod basename;
#[cfg(feature = "subprocess")]
mod bg;
mod cat;
mod cd;
mod checksum;
mod cmp;
mod cp;
mod cut;
mod date;
mod dd;
mod command;
mod diff;
mod dirname;
mod patch;
mod echo;
mod edit;
mod env;
#[cfg(feature = "subprocess")]
mod exec;
#[cfg(feature = "subprocess")]
mod spawn;
#[cfg(feature = "subprocess")]
pub use spawn::{resolve_in_path, virtual_cwd_error};
mod export;
#[cfg(feature = "subprocess")]
mod fg;
mod file;
mod fromjson;
mod fromjsonl;
mod glob;
mod find;
mod find_expr;
pub(crate) mod format_string;
mod gather;
mod grep;
mod grep_engine;
mod regex_dialect;
mod head;
mod ignore;
mod help;
// `hostname` is pure host introspection (reads /proc) — gated behind the host
// capability. `uname` stays available and reports kaish identity instead.
#[cfg(feature = "host")]
mod hostname;
mod introspect;
mod jobs;
mod jq_native;
mod kaish_ast;
mod kaish_clear;
mod kaish_last;
mod kaish_trash;
mod kaish_status;
mod kaish_version;
mod kaish_vfs;
mod keys;
mod kill;
mod ln;
mod ls;
mod mkdir;
mod mktemp;
mod mv;
mod output_limit;
mod plan;
mod printf;
mod push;
mod pwd;
mod random;
mod read;
mod readlink;
mod realpath;
mod rm;
mod scatter;
mod sed;
mod seq;
mod split;
mod set;
mod sleep;
mod sort;
mod stat;
mod tac;
mod tail;
mod tee;
mod test;
mod timeout;
mod tojson;
mod tojsonl;
#[cfg(feature = "tokens")]
mod tokens;
mod touch;
mod tr;
mod tree;
mod true_false;
// Module named `type_of`, not `typeof` — `typeof` is a reserved (but unused)
// Rust keyword, so `mod typeof;` doesn't compile. The tool name is still the
// plain string "typeof" (see `Tool::name`).
mod type_of;
mod uname;
mod uniq;
mod unset;
mod validate;
mod values;
mod vars;
mod wait;
mod wc;
#[cfg(feature = "subprocess")]
mod which;
mod write;
mod xxd;

use super::ToolRegistry;
use crate::validator::{IssueCode, ValidationIssue};

/// Warn when a name argument is spelled in two scripts.
///
/// The validator walker sees an assignment target and nothing else, so the
/// builtins that take a name as an argument word — `export`, `read`, `unset`,
/// `push`, and `scatter --as` — report the same rule from their own
/// `Tool::validate`. `PАTH=/bin` and `export PАTH=/bin` have to agree.
///
/// `<dynamic>` is the walker's placeholder for a word it cannot read before
/// execution (`unset "$name"`). There is no spelling to judge, so it is
/// skipped rather than reported. The placeholder is single-script Latin and
/// would not warn on its own; the guard says it is not a name, and holds if
/// the sentinel ever changes.
pub(crate) fn mixed_script_issue(name: &str) -> Option<ValidationIssue> {
    if name == "<dynamic>" {
        return None;
    }
    let mixed = crate::name::mixed_script(name)?;
    Some(
        ValidationIssue::warning(IssueCode::MixedScriptName, mixed.to_string())
            .with_suggestion(mixed.suggestion()),
    )
}

/// Read a repeatable string-valued flag off the raw `ToolArgs`.
///
/// Repeatable value flags (clap `Append`) are accumulated by the kernel into a
/// `Value::Json(Array)` under the flag's long name; a single occurrence may
/// arrive as a bare `Value::String`. `to_argv()` renders one `--key=value` per
/// occurrence, but it stringifies a non-string occurrence; reading the raw args
/// here makes that an error instead. Shared by grep/glob `--ftype`/`--ftype-not`; mirrors sed's
/// `collect_expressions` (see the repeatable-flag gotcha in `arch_repeatable_flags`).
///
/// A non-string occurrence is a loud error, never a silent skip — a dropped
/// filter leaves the caller running unfiltered while believing it narrowed the
/// search. Binary never reaches here: `flag_value_to_json` stops it at the
/// binder (GH #223), which is the only layer that can tell real bytes from a
/// record that merely looks like the envelope.
pub(crate) fn read_repeatable_strings(
    args: &super::ToolArgs,
    key: &str,
) -> Result<Vec<String>, String> {
    use crate::ast::Value;
    match args.named.get(key) {
        Some(Value::Json(serde_json::Value::Array(items))) => {
            let mut out = Vec::with_capacity(items.len());
            for v in items {
                match v.as_str() {
                    Some(s) => out.push(s.to_string()),
                    None => {
                        return Err(format!(
                            "a repeatable flag value must be a string, got `{v}`"
                        ))
                    }
                }
            }
            Ok(out)
        }
        Some(Value::String(s)) => Ok(vec![s.clone()]),
        Some(other) => {
            match crate::interpreter::value_to_text_sink_named(other, "a repeatable flag value") {
                Ok(s) => Ok(vec![s]),
                Err(e) => Err(e.to_string()),
            }
        }
        None => Ok(Vec::new()),
    }
}

/// Refuse an operand after the first for a one-input tool. kaish tools write
/// to stdout, so GNU's output-file operand (`uniq IN OUT`) is a redirect.
pub(crate) fn extra_operand_error(
    tool: &str,
    operands: &[String],
) -> Option<crate::interpreter::ExecResult> {
    let extra = operands.get(1)?;
    Some(crate::interpreter::ExecResult::failure(
        1,
        format!("{tool}: extra operand '{extra}': {tool} reads one input; write output with `> {extra}`"),
    ))
}

/// Convert a numeric flag value to a count. Below zero is a usage error
/// message that names the flag, the value, and `advice`; callers exit 2.
pub(crate) fn non_negative_count(
    tool: &str,
    flag: &str,
    value: i64,
    advice: &str,
) -> Result<usize, String> {
    usize::try_from(value).map_err(|_| format!("{tool}: {flag} {value}: {advice}"))
}

/// `--hashline` refusals. An anchor names a line of one file, so a builtin
/// refuses before reading anything when its rows would not be file lines.
pub(crate) mod hashline {
    use crate::interpreter::ExecResult;

    /// Lines from stdin have no file for `edit` to open.
    pub(crate) fn stdin(tool: &str, usage: &str) -> ExecResult {
        ExecResult::failure(
            2,
            format!(
                "{tool}: --hashline needs a file; lines from stdin have no file to anchor to. \
                 Use: {usage}"
            ),
        )
    }

    /// Line numbers restart in each file, so one stream would repeat them.
    pub(crate) fn several_files(tool: &str, count: usize) -> ExecResult {
        ExecResult::failure(
            2,
            format!(
                "{tool}: --hashline takes one file at a time, got {count}; \
                 run {tool} --hashline once per file, or grep --hashline across files"
            ),
        )
    }

    /// A flag whose output is not the file's own lines.
    pub(crate) fn flag(tool: &str, flag: &str, why: &str) -> ExecResult {
        ExecResult::failure(2, format!("{tool}: --hashline cannot be used with {flag}: {why}"))
    }
}

/// Lines of one named file as rows, each with its anchor when `hash` is set.
/// `first_line` is the 1-based file line of `lines[0]`.
pub(crate) fn file_line_rows(
    lines: &[&str],
    first_line: u64,
    hasher: Option<&kaish_types::LineHasher>,
) -> Vec<crate::interpreter::OutputNode> {
    lines
        .iter()
        .enumerate()
        .map(|(i, line)| {
            let node = crate::interpreter::OutputNode::new(*line).at_line(first_line + i as u64);
            match hasher {
                Some(hasher) => node.with_hash(hasher.hash(line.as_bytes())),
                None => node,
            }
        })
        .collect()
}

/// Attach the failures of a multi-operand reader to its result: one stderr
/// line per failed operand, exit code 1. The good operands' output stays.
pub(crate) fn with_operand_errors(
    mut result: crate::interpreter::ExecResult,
    errors: String,
) -> crate::interpreter::ExecResult {
    if !errors.is_empty() {
        result.err.push_str(&errors);
        result.code = 1;
    }
    result
}

/// Read a path or command-name argument as text, spelled as it was written.
///
/// `Ok(None)` means the argument is absent. A list, record, null, or binary
/// value is an `Err`: a caller treats absent as "use stdin" or "use $HOME",
/// so reporting one of those as absent reads the wrong input.
pub(crate) fn get_path_string(
    args: &super::ToolArgs,
    name: &str,
    positional_index: usize,
) -> Result<Option<String>, String> {
    let Some(value) = args.get(name, positional_index) else {
        return Ok(None);
    };
    // `args.get` prefers the named value, so the spelling must too.
    let raw = if args.named.contains_key(name) {
        args.named_raw.get(name)
    } else {
        args.positional_raw.get(&positional_index)
    };
    path_text(value, raw).map(Some)
}

/// The path a value names, or an error for a list, a record, null, or binary
/// data. `raw` is the source spelling of a number, so `0.10` stays `0.10`.
pub(crate) fn path_text(value: &crate::ast::Value, raw: Option<&String>) -> Result<String, String> {
    use crate::ast::Value;
    match value {
        Value::String(text) => Ok(text.clone()),
        Value::Int(number) => Ok(raw.cloned().unwrap_or_else(|| number.to_string())),
        Value::Float(number) => Ok(raw.cloned().unwrap_or_else(|| number.to_string())),
        Value::Bool(flag) => Ok(flag.to_string()),
        Value::Bytes(_) => crate::interpreter::value_to_text_sink_named(value, "a path")
            .map_err(|e| e.to_string()),
        Value::Json(_) => Err(crate::interpreter::structured_boundary_error("a path", value)
            .unwrap_or_else(|| "cannot use this value as a path".to_string())),
        Value::Null => Err("cannot use null as a path".to_string()),
    }
}

/// Every positional from `first` on, as a path. One bad operand refuses the
/// whole list, before the caller touches any of them.
pub(crate) fn path_operands(args: &super::ToolArgs, first: usize) -> Result<Vec<String>, String> {
    args.positional
        .iter()
        .enumerate()
        .skip(first)
        .map(|(index, value)| path_text(value, args.positional_raw.get(&index)))
        .collect()
}

/// Refuse to let `ls`/`find`/`glob` report a name containing a newline as
/// TEXT. `for f in $(cmd)`, a pipe, and `OutputData::to_canonical_string()`
/// itself all treat one newline as one path boundary; a name that already
/// contains a newline splits into two lines that name no file that exists
/// (measured: a 2-file directory with one `we\nird.txt` name counted as 3
/// items under `for f in $(ls dir)`). This is [`value_to_text_sink_named`]'s
/// sibling at the output boundary rather than the interpolation boundary —
/// same shape (name the sink, go loud rather than corrupt silently), a
/// different one.
///
/// Walks `output`'s tree (root and children, so `ls -R`'s nested listing is
/// covered too) and returns the first offending name, with its newline
/// rendered as the two characters `\n` so the message stays on one line.
///
/// Call this only after confirming `--json` was not requested
/// (`ctx.output_format.is_none()`): `--json` serializes each name as its own
/// JSON string and never joins names by newline, so it stays the documented,
/// lossless way to read a newline-bearing name — named in the error below.
///
/// [`value_to_text_sink_named`]: crate::interpreter::value_to_text_sink_named
pub(crate) fn guard_no_newline_names(
    builtin: &str,
    output: &crate::interpreter::OutputData,
) -> Result<(), String> {
    fn first_newline_name(nodes: &[crate::interpreter::OutputNode]) -> Option<&str> {
        for node in nodes {
            let name = node.display_name();
            if name.contains('\n') {
                return Some(name);
            }
            if let Some(found) = first_newline_name(&node.children) {
                return Some(found);
            }
        }
        None
    }

    if let Some(name) = first_newline_name(&output.root) {
        let escaped = name.replace('\n', "\\n");
        return Err(format!(
            "{builtin}: '{escaped}': a newline in a filename cannot be reported as \
             text — the line split would report two files that do not exist. \
             Use `{builtin} --json` to read it losslessly, or rename the file."
        ));
    }
    Ok(())
}

/// Register all built-in tools with the registry.
pub fn register_builtins(registry: &mut ToolRegistry) {
    registry.register(alias::Alias);
    registry.register(alias::Unalias);
    registry.register(assert::Assert);
    registry.register(awk::Awk);
    registry.register(base64_tool::Base64Tool);
    registry.register(basename::Basename);
    #[cfg(feature = "subprocess")]
    registry.register(bg::Bg);
    registry.register(cat::Cat);
    registry.register(cd::Cd);
    registry.register(checksum::Checksum);
    registry.register(cmp::Cmp);
    registry.register(cp::Cp);
    registry.register(cut::Cut);
    registry.register(date::Date::new());
    registry.register(dd::Dd);
    registry.register(diff::Diff);
    registry.register(dirname::Dirname);
    registry.register(echo::Echo);
    registry.register(edit::Edit);
    registry.register(env::Env);
    #[cfg(feature = "subprocess")]
    registry.register(exec::Exec);
    #[cfg(feature = "subprocess")]
    registry.register(spawn::Spawn);
    registry.register(export::Export);
    #[cfg(feature = "subprocess")]
    registry.register(fg::Fg);
    registry.register(file::File);
    registry.register(fromjson::FromJson);
    registry.register(fromjsonl::FromJsonl);
    registry.register(glob::Glob);
    registry.register(find::Find);
    registry.register(gather::Gather);
    registry.register(grep::Grep);
    registry.register(head::Head);
    registry.register(help::Help);
    registry.register(ignore::KaishIgnore);
    #[cfg(feature = "host")]
    registry.register(hostname::Hostname);
    registry.register(introspect::Mounts);
    registry.register(introspect::Tools);
    registry.register(jobs::Jobs);
    registry.register(jq_native::JqNative);
    registry.register(kaish_ast::KaishAst);
    registry.register(kaish_clear::KaishClear);
    registry.register(kaish_last::KaishLast);
    registry.register(kaish_trash::KaishTrash);
    registry.register(kaish_status::KaishStatus);
    registry.register(kaish_version::KaishVersion);
    registry.register(kaish_vfs::KaishVfs);
    registry.register(keys::Keys);
    registry.register(kill::Kill);
    registry.register(ln::Ln);
    registry.register(ls::Ls);
    registry.register(mkdir::Mkdir);
    registry.register(mktemp::Mktemp);
    registry.register(mv::Mv);
    registry.register(output_limit::KaishOutputLimit);
    registry.register(patch::Patch);
    registry.register(plan::PlanTool);
    registry.register(printf::Printf);
    registry.register(push::Push);
    #[cfg(all(target_os = "linux", feature = "host"))]
    registry.register(kaish_tools_host::Ps);
    registry.register(pwd::Pwd);
    registry.register(random::Random);
    registry.register(read::Read);
    registry.register(readlink::Readlink);
    registry.register(realpath::Realpath);
    registry.register(rm::Rm);
    registry.register(scatter::Scatter);
    registry.register(sed::Sed);
    registry.register(seq::Seq);
    registry.register(set::Set);
    registry.register(split::Split);
    registry.register(sleep::Sleep);
    registry.register(sort::Sort);
    registry.register(stat::Stat);
    registry.register(tac::Tac);
    registry.register(tail::Tail);
    registry.register(tee::Tee);
    registry.register(test::Test);
    registry.register(timeout::Timeout);
    #[cfg(feature = "tokens")]
    registry.register(tokens::Tokens);
    registry.register(tojson::ToJson);
    registry.register(tojsonl::ToJsonl);
    registry.register(touch::Touch);
    registry.register(tr::Tr);
    registry.register(command::CommandBuiltin);
    registry.register(tree::Tree);
    registry.register(true_false::True);
    registry.register(command::Type);
    registry.register(true_false::False);
    registry.register(true_false::Colon);
    registry.register(type_of::TypeOf);
    registry.register(uname::Uname);
    registry.register(uniq::Uniq);
    registry.register(unset::Unset);
    registry.register(validate::Validate);
    registry.register(values::Values);
    registry.register(vars::Vars);
    registry.register(wait::Wait);
    registry.register(wc::Wc);
    #[cfg(feature = "subprocess")]
    registry.register(which::Which);
    registry.register(write::Write);
    registry.register(xxd::Xxd);
}
