//! The prose a builtin publishes to the model must not name kernel internals.
//!
//! `params_from_clap` copies a clap **argument**'s `///` doc into
//! `ParamSchema.description`, and the kernel ships that to the model through
//! `Kernel::tool_schemas()` — so those lines are published prose, governed at
//! full weight by the writing style guide (`AGENTS.md`, "Writing style"). The
//! leak is easy to reintroduce because the
//! doc comment sits in a Rust file next to code that legitimately discusses
//! clap, and nothing about writing it looks like writing documentation.
//!
//! This walks the real registry rather than grepping the source, so a leak is
//! caught wherever the text comes from: a doc comment, a hand-written
//! `ToolSchema::param` call, or a builtin that composes its schema at runtime.
//!
//! `AGENTS.md`, "Published builtin text" is the rule — behavior in the `///`,
//! mechanism in `//` comments; the sweep that motivated this test is recorded
//! in the git history.
//!
//! Coverage depends on features: the registry only holds what the build
//! enabled, so a default run does not walk `which`, `tokens`, or `ps`. Run
//! `cargo test -p kaish-kernel --features full --test published_prose_tests`
//! to cover every capability-gated builtin. Both were green when this landed.
//! (`--all-features` does not build — a `schemars` bound in `kaish-types`
//! fails independently of this test.)

// Test-fixture code: unwrap/expect on known-good setup is the idiom here.
#![allow(clippy::unwrap_used, clippy::expect_used)]

use kaish_kernel::tools::ToolSchema;
use kaish_kernel::validator::{validate_program, IssueCode, Severity};
use kaish_kernel::{Kernel, KernelConfig};

/// Substrings that only ever appear when Rust or clap mechanism has escaped
/// into published text. Each was a real leak found while clearing the style
/// guide's punch list, so this list is evidence, not speculation.
const MECHANISM_MARKERS: &[&str] = &[
    "to_argv",
    "consumes=",
    "args.named",
    "args.positional",
    "ArgAction",
    "ParamSchema",
    "ToolArgs",
    "clap",
    "Sink —",
    "Sink -",
    "module docs",
];

/// Every published schema with its full command name. Walks subcommand trees
/// too — a leaf's params are published exactly like a root's.
fn published_schemas() -> Vec<(String, ToolSchema)> {
    fn walk(prefix: &str, schema: ToolSchema, out: &mut Vec<(String, ToolSchema)>) {
        let name = if prefix.is_empty() {
            schema.name.clone()
        } else {
            format!("{prefix} {}", schema.name)
        };
        for sub in schema.subcommands.clone() {
            walk(&name, sub, out);
        }
        out.push((name, schema));
    }

    let kernel = Kernel::new(KernelConfig::isolated()).expect("isolated kernel");
    let mut out = Vec::new();
    for schema in kernel.tool_schemas() {
        walk("", schema, &mut out);
    }
    out
}

/// Every published param description, as `(tool, param, text)`.
fn published_descriptions() -> Vec<(String, String, String)> {
    published_schemas()
        .into_iter()
        .flat_map(|(tool, schema)| {
            schema
                .params
                .into_iter()
                .map(move |param| (tool.clone(), param.name, param.description))
        })
        .collect()
}

#[test]
fn published_param_descriptions_name_no_kernel_internals() {
    let mut leaks: Vec<String> = Vec::new();

    for (tool, param, description) in published_descriptions() {
        for marker in MECHANISM_MARKERS {
            if description.contains(marker) {
                leaks.push(format!(
                    "{tool} --{param}: contains {marker:?} — {description}"
                ));
            }
        }
    }

    assert!(
        leaks.is_empty(),
        "these param descriptions ship kernel mechanism to the model. Move the \
         mechanism to a `//` comment and leave the `///` describing what the \
         reader must predict (AGENTS.md, \"Published builtin text\"):\n  {}",
        leaks.join("\n  ")
    );
}

/// A published description that is empty tells the model nothing about a flag
/// it can still pass. Catching this is cheap and it is the same class of
/// omission as a leak: the reader cannot predict behavior from what shipped.
#[test]
fn every_published_param_carries_a_description() {
    let missing: Vec<String> = published_descriptions()
        .into_iter()
        .filter(|(_, _, description)| description.trim().is_empty())
        .map(|(tool, param, _)| format!("{tool} --{param}"))
        .collect();

    assert!(
        missing.is_empty(),
        "these params publish an empty description — give the clap field a `///` \
         line describing what it does:\n  {}",
        missing.join("\n  ")
    );
}

/// Why kaish would not run `source` as written, if it would not.
///
/// An undefined variable or an unknown command is fine: an example names the
/// reader's own data and programs. An unknown flag or a missing operand is not.
fn refusal(source: &str) -> Option<String> {
    let issues = match validate_program(source) {
        Ok(issues) => issues,
        Err(errors) => return Some(format!("does not parse: {errors:?}")),
    };
    issues
        .into_iter()
        .find(|issue| {
            issue.severity == Severity::Error
                || matches!(issue.code, IssueCode::UnknownFlag | IssueCode::MissingRequiredArg)
        })
        .map(|issue| format!("{}: {}", issue.code.code(), issue.message))
}

/// A model copies an example before it reads a flag list, so an example that
/// does not run teaches a command that does not run.
#[test]
fn every_published_example_validates() {
    let mut checked = 0;
    let mut broken = Vec::new();
    for (tool, schema) in published_schemas() {
        for example in &schema.examples {
            checked += 1;
            if example.code.contains("...") {
                broken.push(format!("{tool}: `...` is an ordinary word: {}", example.code));
            }
            // `…` stands for an upstream pipeline; any command name parses there.
            if let Some(reason) = refusal(&example.code.replace('…', "upstream")) {
                broken.push(format!("{tool}: {reason}: {}", example.code));
            }
        }
    }
    assert!(checked > 200, "walked only {checked} examples");
    assert!(broken.is_empty(), "these examples are refused:\n  {}", broken.join("\n  "));
}

/// The sweep above proves nothing unless a bad example fails it.
#[test]
fn the_example_check_catches_a_broken_example() {
    assert!(refusal("tojsonl [$record]").is_some(), "parse error");
    assert!(refusal("seq 3 | scatter").is_some(), "validation error");
    assert!(refusal("sed 's/(a)/\\2/' f.txt").is_some(), "sed script error");
    assert!(refusal("sort --bogus f.txt").is_some(), "unknown flag");
    assert_eq!(refusal("sort -n \"$f\" | my-program"), None);
}

/// `also: i, ignore_case, ignore_case` spends tokens to say nothing.
#[test]
fn no_param_repeats_its_name_or_an_alias() {
    let mut repeats = Vec::new();
    for (tool, schema) in published_schemas() {
        for param in &schema.params {
            let mut names = vec![&param.name];
            names.extend(&param.aliases);
            names.sort();
            let total = names.len();
            names.dedup();
            if names.len() < total {
                repeats.push(format!("{tool} --{}: {:?}", param.name, param.aliases));
            }
        }
    }
    assert!(repeats.is_empty(), "repeated aliases:\n  {}", repeats.join("\n  "));
}

/// Commands that run must validate without a complaint about the flag or the
/// operand they use.
#[test]
fn ordinary_commands_validate_cleanly() {
    for source in [
        "set -e",
        "set -o trash",
        "sort -V tags.txt",
        "echo '{}' | jq '.x'",
        "jq -r '.x' data.json",
    ] {
        let issues = validate_program(source).expect("parses");
        assert!(issues.is_empty(), "{source}: {issues:?}");
    }
    let missing = validate_program("echo '{}' | jq").expect("parses");
    assert!(
        missing.iter().any(|issue| issue.code == IssueCode::MissingRequiredArg),
        "a missing filter is still reported: {missing:?}"
    );
}

#[test]
fn sort_publishes_version_sort() {
    let (_, sort) = published_schemas().into_iter().find(|(name, _)| name == "sort").expect("sort");
    assert!(sort.params.iter().any(|param| param.name == "version-sort"));
}
