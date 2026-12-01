# kaish

**kaish** (会sh) is a predictable shell for AI agents: an embeddable Rust library with a
reference REPL. Pre-1.0 changes are limited to ergonomics and correctness.

- **Language:** POSIX `sh` / bash subset with JSON types. `[[ ]]` and `<<<` work; `<(cmd)`,
  backticks, `eval`, and word splitting are dropped on purpose.
- **Builtins:** in-process Unix text and file tools. A hermetic build has only builtins and
  never execs an OS program.
- **No MCP server here.** [kaibo](https://github.com/tobert/kaibo) is the MCP showcase.

## Crate structure

Read `crates/kaish-types/` in full before changing code.

```
crates/
├── kaish-types/      # Pure-data leaf crate: OutputData, ExecResult, Value, DirEntry
├── kaish-tool-api/   # Tool author API: Tool, ToolCtx, KernelBackend traits
├── kaish-glob/       # Glob matching and async file walking with gitignore support
├── kaish-vfs/        # Filesystem trait + LocalFs/MemoryFs/OverlayFs backends
├── kaish-help/       # Help content (fragments + recipes); content/en/*.md
├── kaish-kernel/     # Core: lexer, parser, interpreter, tools, VFS router, validator
├── kaish-tools-host/ # Host introspection tools (ps; behind the `host` feature)
├── kaish-client/     # Client implementations (embedded)
├── kaish-repl/       # Interactive REPL with rustyline
└── kaish-wasi/       # WASI target (wasm32-wasip1)
```

## Gates

CI runs all five on every PR. Run them before pushing.

```bash
cargo test --all
cargo clippy --all --all-targets -- -D warnings
RUSTDOCFLAGS="-D warnings" cargo doc --workspace --no-deps
KAISH_ALLOW_REDUCED_TESTS=1 cargo test -p kaish-kernel --no-default-features
cargo build -p kaish-wasi --target wasm32-wasip1
```

- `cargo clippy` without `-- -D warnings` exits 0 with warnings. Read the output.
- Rustdoc fails on broken intra-doc links to private items; use a plain code span.
- Feature-gated tests need their features (`cargo test -p kaish-kernel --features
  subprocess,localfs`). A filtered run reporting 0 tests is not a pass.
- Snapshots: `cargo insta test --check` fails on pending snapshots.
- Give each git worktree its own `CARGO_TARGET_DIR`; a shared target dir can run another
  worktree's compiled code.

## Development rules

### Error handling

- Never discard errors. Panic if an error is impossible in practice; if you deliberately
  ignore an error, add a comment saying why.
- No silent fallback. Never default a failed parse (`parse().unwrap_or(0)`, `as i64` on a
  float). Return an error naming the bad value, the rule, and the fix.
- `unwrap_used` is denied and `expect_used` warned. `clippy.toml` exempts `#[test]` bodies,
  not integration-test crates, test helpers, or `#[cfg(all(test, …))]` modules — add a
  file-scoped `#![allow(clippy::unwrap_used, clippy::expect_used)]` there.

### Numbers

See `docs/LANGUAGE.md`, "Arithmetic" for the full contract. In brief: checked 64-bit
integers in `$(( ))`; bash base spellings (`0xff`, `base#digits`); leading zeros (`007`,
`0644`) are text and fail loud anywhere a number is required; overflow, division by zero,
unset variables, and assignments inside `$(( ))` are errors.

### Code style

- Keep comments short and direct; put rationale in the commit message.
- New modules use `src/module_name.rs`, not `mod.rs`.
- Use full words for names; avoid abbreviations.
- Tokio for all async; wrap blocking work in `tokio::task::block_in_place(|| …)`.
- Tests use **rstest** for parameterized cases and **insta** for snapshots. Kernel tests
  live in `crates/kaish-kernel/tests/`.

### The embedder is in control

Prefer designs where the **embedder owns state and control flow**, and the kernel supplies
the mechanism. When the kernel cannot answer immediately, return data and let the embedder
decide what to do next. No callbacks or awaits on embedder code.

## Documentation and help

- **Writing style:** Read `docs/WRITING_STYLE.md` before editing runtime help, builtin
  `///` docs, or user-facing error messages.
- **Builtins:** Always set `#[command(about = "…")]` on clap structs, put behavior in each
  argument's first `///` paragraph, and run `cargo test -p kaish-kernel --test
  published_prose_tests` after changes.
- **Generated syntax help:** Never edit `crates/kaish-help/content/en/syntax.md` by hand.
  Edit `crates/kaish-help/src/fragments.rs`, run
  `cargo run -p kaish-help --example regen_syntax`, and run `cargo test -p kaish-help`.
- **Keep in sync:** `help builtins` comes from tool schemas; `limits.md` and
  `docs/LANGUAGE.md` are updated by hand. See also `docs/EMBEDDING.md` and
  `docs/composable-help.md`.

## Version control

- **`main` is protected; every change lands via PR.** Review before pushing (e.g. kaibo
  `consult` with another model family or tier).
- **Ask before merging.** Open a PR, address review, report it ready, and stop.
- **PRs land as merge commits** (`gh pr merge --merge`), so the PR title and body become
  git history. Write one long line per paragraph (GitHub wraps at 72), fence all examples,
  and avoid `##` headings or tables.
- **Commit and PR bodies** should state the problem, evidence, decision, and rule now in
  force, drawn from the conversation. Do not reference agent memories in code or commits.
- **Stage files by name:** `git add <file>`. Never `git add -A` or `git add .`.

## Changelog

`CHANGELOG.md` follows [Keep a Changelog 1.1.0](https://keepachangelog.com/en/1.1.0/) and
[Semantic Versioning](https://semver.org). Mark pre-1.0 breaking changes **BREAKING**.
Keep each bullet to 25–40 words.
