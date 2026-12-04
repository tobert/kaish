# Embedding kaish

This guide shows how to embed the kaish kernel in your application: kernel
construction, capability features, per-call execution options, custom tools,
and output capture.

## Stability

kaish is pre-1.0 (currently 0.20.x, MSRV 1.85). The language has settled;
the embedding API may still change between minor versions where it improves
both kaish and its embedders — [kaijutsu](https://github.com/tobert/kaijutsu)
is the reference embedder. Pin a minor version and read release notes when
bumping.

**Panic safety:** kaish makes no panic-unwind guarantees. Errors returned as
`Err(...)` always clean up; a panic mid-execute may leave kernel state (e.g.
a pushed scope frame) behind. Treat a panicking kernel as poisoned.

## Quick Start

```rust
use kaish_kernel::{Kernel, KernelConfig};

#[tokio::main]
async fn main() -> anyhow::Result<()> {
    // Create a kernel with defaults
    let kernel = Kernel::new(KernelConfig::transient())?;

    // execute() returns Ok(ExecResult) even when the script fails
    // (nonzero exit code); Err(KernelError) means the program was
    // rejected before running or faulted while running — see
    // "Errors: KernelError" below.
    let result = kernel.execute("echo 'Hello from kaish!'").await?;
    if result.code != 0 {
        eprintln!("script failed: {}", result.err);
    }
    print!("{}", result.text_out());

    Ok(())
}
```

`ExecResult` exposes stdout via the `text_out()` accessor (it materializes
structured output when a builtin returned a table or tree); `code`, `err`,
and `data` are public fields.

Print stdout verbatim. Lists, tables, and trees end their last text row with
a newline; text nodes keep their written bytes, including an absent final
newline. JSON output keeps its structure.

## The result contract

Output is clean text by default — simple commands return plain text, `ls -l`,
`stat`, and `date` print GNU's formats, kaish's own tables (`kaish-mounts`,
`kaish-vars`) render readable tab-separated values, and `--json` on a builtin emits JSON plus a parsed value (`data`) that
builtins set explicitly — kaish never infers it by sniffing stdout. The exit
code is something agents can branch on:

```sh
echo hi --json                 # "hi\n"
grep --json nomatch file       # {"code":1,"error":""}
diff --json before after       # exit 1: {"code":1,"error":"","data":{...}}
```

With `--json`, success keeps the builtin's data unwrapped; an empty success prints nothing. Every nonzero formatted result uses an object with `code` and `error`, including a negative answer with an empty error. Structured or binary partial results stay under `data`; text without structured data stays under `output`. The envelope's `error` removes one rendering newline; `err` remains unchanged. Check the exit code first, then the error and any partial data. `data` on the `ExecResult` mirrors the full envelope.

Formatting applies to the final builtin stage and command substitution. Earlier pipeline stages remain input streams for the next stage. External commands receive `--json` as an argv word. Parse/validation refusals (`KernelError`), unresolved commands, and redirect failures before builtin dispatch do not pass through the builtin formatter. Spills are applied after formatting: exit 3 still returns the truncated preview and spill metadata rather than an envelope. Read `did_spill` and `original_code` before parsing that preview as JSON. Custom tools that own their output keep their successful format; nonzero results still use the envelope when they request JSON.

| `code` | Meaning | Recovery |
|--------|---------|----------|
| 0 | Success | — |
| 1 | Failure — also the negative answer for a builtin that spends 1 on a result rather than a mistake: `grep`/`test`/`cmp`/`diff` (no match/false/differ), `read`/`glob` (end of input/no match), `which` (not found), `kaish-validate` (invalid) | Read `err` |
| 2 | Usage error, or a refusal that names what to do instead (e.g. `kaish-trash empty` without `--confirm`) | Read `err` |
| 3 | Output truncated by the output limit | `original_code` holds the real exit code of the statement `code` reports. With disk spill the message names the spill file — `cat` it, or narrow the query; memory-spill kernels (`with_backend`, `SpillMode::Memory`) truncate in place with no file |
| 124 | Timeout (`timeout_ms`, default 30 s) | — |
| 130 | Cancelled | — |

A program's `code` is its last statement's, as in `sh`, and `original_code`
follows it. `seq 1 5000; false` exits **1** with `did_spill: true` — the
truncation is still reported, and the status is `false`'s. Read the real exit
as `original_code.unwrap_or(code)`, and read "was anything lost" from
`did_spill`, which stays true once any top-level statement spilled. A spill
inside `$(...)`, a function body, or an `if`/`while` condition does not reach
it — that output is truncated without the program-level flag being set.

**Assert on the code and the kind, never on the wording.** The exit code is
contract, and so is the `std::io::ErrorKind` a VFS refusal carries — a write
to a read-only synthetic mount is `ErrorKind::Unsupported` (not
`PermissionDenied`: no permission would make it work) and the statement exits
**1**. The text in `err` is prose written for a human and improves between
releases without notice, so a boundary test that pins it fails on a wording
change that changed no behavior.

Embedders typically run a fresh kernel per request — variables, functions,
aliases, `set -o` options, and `cwd` reset each time.

### Interleaving stdout and stderr: `stream_order`

```rust
let result = kernel.execute("f() { echo out; echo err >&2; echo out2; }; f").await?;
assert_eq!(result.text_out(), "out\nout2\n");   // stdout block
assert_eq!(result.err, "err\n");                 // stderr block
let shown: Vec<u8> = result.chunks().iter().flat_map(|c| c.bytes.iter().copied()).collect();
assert_eq!(shown, b"out\nerr\nout2\n");          // the order they were produced
```

An `ExecResult` keeps stdout and stderr as two payloads. `stream_order()`
says how they interleave: a list of `OutputSpan { seq, stream, len }`, where
each span consumes the next `len` bytes of its stream's payload (stdout is
`text_out()`, or `out_bytes()` when binary; stderr is `err`). `chunks()`
returns the bytes in that order, with each chunk's stream, so a frontend can
print or color them as a terminal would show them. `ToolResult` carries the
same spans.

When `stream_order()` is `None`, the order is the stdout block followed by
the stderr block, and `chunks()` returns those two blocks. A result can also
report that order as spans. Spans that no longer match the payloads (stdout
or `err` changed after they were recorded) are not reported.

The order is only as exact as its producer:

- A builtin returns its stdout and stderr whole, with no order inside the
  command. Its result reads as its stdout, then its stderr: `ls good nosuch`
  is its listing, then its error, alone or as a pipeline's last stage.
- An external command writes to two pipes. Its spans are the order kaish
  read them, 8 KiB at most per read, which is close to but not the same as
  the order the program wrote them.
- Statements in a function, script, `$( )` body, group, `if`, loop, or
  `&&`/`||` chain are ordered statement by statement, so each statement's
  output keeps its place.
- Stderr that reaches a statement through the kernel's stderr channel (an
  earlier pipeline stage, a command substitution, a condition, the last
  stage's own stderr) carries a number from when it was written, and is
  placed by that number among the statement's stdout. For a builtin, that is
  when it returned, after its stdout.
- The result where a spill or truncation happens (`did_spill`) has no spans.
  A larger result that contains it still has spans, and the spilled part is
  one stdout block, then one stderr block. An external command whose capture
  ring overflowed, or whose stderr was not UTF-8, has no spans either.
- `seq` numbers come from one counter per kernel, shared with its forks
  (background jobs, scatter workers) and pipeline stages. They order spans
  across results from one kernel; they mean nothing between kernels.
- Adjacent runs on one stream can share one span, which keeps the first
  run's number.

A redirect that joins the streams (`2>&1`, `1>&2`, `&>`) interleaves captured
stdout and stderr in the recorded `StreamOrder`, falling back to stdout then
stderr only when spans were cleared (spill, ring overflow, or non-UTF-8 stderr),
as `docs/LANGUAGE.md`, "Pipes & Redirects" states. The joined result is one
stream, so it has no separate order to report.

### When exit status is a decision: errexit

kaish's default is standard shell behavior: a failing statement does not
abort the script, and `ExecResult.code` is the **last** statement's status —
not the first failure. An embedder that only branches on the final code (a
policy hook where 0 continues a tool call and non-zero denies it) will not
see an early failure at all if a later statement happens to succeed.

If a script's exit status is a security or gating decision, turn errexit on
so the first failure is the one you see:

```sh
set -e                 # preferred where you control the script text
```

Writing `set -e` at the top of the script you hand to kaish is **preferred**
whenever you control that text — a reader of the script sees it, the same
way they'd see it in `sh`. Reach for `KernelConfig::errexit_enabled` /
`ExecuteOptions::errexit` (below, under
[Per-Call Execution](#per-call-execution-executeoptions) and
[Kernel Construction](#modes-kernelconfig)) only when you cannot rely on the
script's author to write `set -e` — a script you did not author, or one
instructions could omit it from. The trade-off is real: an errexit turned on
from config is invisible from *inside* the script except through `set -o` —
there is no line in the script text a reader can point to.

## Errors: `KernelError`

`Err(_)` from `execute`/`execute_with_options`/`execute_argv` (and their
streaming and pipe-stdin siblings) is `KernelError` — never a script's own
failing exit code, which stays inside `Ok(ExecResult)` per
[the result contract](#the-result-contract) above. `KernelError` carries the
one distinction that surface never could: **rejected before running** versus
**failed while running**.

```rust
use kaish_kernel::KernelError;

match kernel.execute(script).await {
    Ok(result) => { /* script ran; branch on result.code as usual */ }
    Err(err) if err.is_rejected() => {
        // KernelError::Parse or KernelError::Validation: nothing ran.
        // Route this back to whoever wrote the script — a validator
        // rejection names the command and the fix.
        report_bad_input(&err);
    }
    Err(err) => {
        // KernelError::Execution: a statement started running and
        // something faulted — treat it like any other operational fault.
        report_operational_fault(&err);
    }
}
```

Match the variant directly for the structured detail each rejection carries,
rather than parsing `Display` text:

- **`KernelError::Parse { errors, message }`** — the input did not lex or
  parse. `errors` is every `ParseError` found, each with its own span. A
  lexer failure (unterminated string, backticks) and a grammar failure
  (missing `fi`) are both `Parse` — kaish already unifies them into one pass
  before this type existed, so this type keeps that unification rather than
  inventing a distinction the kernel doesn't make internally.
- **`KernelError::Validation { issues, message }`** — the pre-execution
  validator rejected the program. `issues` is every error-severity
  `ValidationIssue`, each carrying its `IssueCode`, message, source span, and
  `command` — route on `code` (an enum), not on substring matches against
  `message`. `command` names the command an issue concerns, `Some(name)`
  when one is genuinely known (a builtin's own regex/schema failure) and
  `None` when the issue isn't about a command at all (`break` outside a
  loop); narrow by it once `code` alone isn't specific enough, rather than
  parsing `message` to recover a name this field already gives you.
- **`KernelError::Execution { error, output }`** — a statement began running
  and faulted: a builtin, the evaluator, an IO fault, or anything else the
  interpreter propagated. `error` is the original chain — `{:?}` and
  `.source()` walk it, and `{:#}` prints it — while `Display` (`{}`) shows
  only the outermost message, matching `anyhow`. `output` is what ran before
  the fault, stdout and stderr: for `echo left && x=$((1/0))` it holds
  `left`. It is empty when the fault came first. A streaming caller has
  already received the same output through `on_output`.

`is_rejected()` (and its complement, `is_execution_failure()`) answer the
coarse question without a match statement. `KernelError` is
`#[non_exhaustive]`: match it with a wildcard arm, since a new rejection
reason can be added in a minor version.

`KernelError` implements `std::error::Error`, so it converts into
`anyhow::Error` for free (`?` in a function returning `anyhow::Result`
works unchanged) — an embedder that doesn't need the distinction can keep
using `anyhow` exactly as before. `Display` on every variant reproduces
byte-for-byte what `Kernel::execute` returned as an untyped `anyhow::Error`
before this type existed, so an embedder that only prints the error sees no
change on upgrade — only one that wants to route on the distinction needs to
change anything.

`kaish_client::ClientError` gained a matching `Kernel(KernelError)` variant;
`EmbeddedClient`'s `execute*` methods carry the kernel's typed error through
instead of flattening it to `ClientError::Execution(String)`.

## Stack size — size your execution threads

The interpreter recurses on the **native stack**: command substitution
(`$(…)`), shell-function calls, and `.kai` script sourcing all re-enter the
statement engine. A runaway or mutually recursive script is caught by a depth
guard ([`MAX_RECURSION_DEPTH`], 48) that returns a loud
`"maximum recursion depth exceeded"` error instead of overflowing the stack —
**but the guard only fires *before* the overflow if the thread has enough
stack.** On the default ~2 MB tokio worker stack, a deep recursion SIGSEGVs
before reaching the cap.

kaish can't set this itself (it doesn't own your runtime), so it exposes the
floor: **[`RECOMMENDED_STACK_SIZE`] (12 MiB)**. The cap and the floor are a
matched pair — the floor is sized so the guard trips before `cap × per-level
stack` can overflow it. Size every thread that drives kaish execution to at
least this:

```rust
// Worker threads (pipeline stages, background jobs, scatter workers run here):
let runtime = tokio::runtime::Builder::new_multi_thread()
    .thread_stack_size(kaish_kernel::RECOMMENDED_STACK_SIZE)
    .enable_all()
    .build()?;

// The block_on / driver thread also runs foreground recursion — tokio doesn't
// own it, so if it's the OS main thread (~8 MB) give it a sized std::thread:
std::thread::Builder::new()
    .stack_size(kaish_kernel::RECOMMENDED_STACK_SIZE)
    .spawn(move || runtime.block_on(async { /* … kernel.execute … */ }))?
    .join().unwrap();
```

Below the floor the guard still bounds *most* recursion, but a deep foreground
recursion on an undersized driver thread can still overflow — the reference
REPL (`kaish-repl`) sizes both its runtime workers and its driver thread to
`RECOMMENDED_STACK_SIZE`, and is the working example.

> **Debug builds pay more per level.** The GH #48 allocation pass cut the
> per-level stack to ~50 KB (release) / ~57 KB (this workspace's debug, which
> builds the interpreter crates at `opt-level = 1`). That profile setting lives
> in kaish's own `Cargo.toml` and does **not** propagate to your build — your
> *debug* build of the kernel pays the full unoptimized ~193 KB/level. The
> 12 MiB floor is deliberately sized against that worst case (48 × 193 KB ≈
> 9.3 MB), so you're covered either way; if you want the smaller debug frames
> too, add `[profile.dev.package.kaish-kernel] opt-level = 1` to your own
> workspace.

## Architecture

kaish separates concerns into layers:

```text
┌─────────────────────────────────────────────────────────┐
│  Your Application (e.g., kaijutsu)                       │
├─────────────────────────────────────────────────────────┤
│  KernelClient trait (kaish-client)                       │
│  - execute / tool_schemas / list_vars / cancel           │
│  - EmbeddedClient wraps an in-process Kernel             │
├─────────────────────────────────────────────────────────┤
│  KernelBackend trait (kaish-tool-api)                    │
│  - resolve_real_path() → maps VFS paths to real paths    │
│  - File operations, tool dispatch, mounts                │
├─────────────────────────────────────────────────────────┤
│  Kernel (kaish-kernel)                                   │
│  - Lexer/Parser/Validator/Interpreter                    │
│  - Tool Registry (builtins + custom tools)               │
│  - VFS Router                                            │
└─────────────────────────────────────────────────────────┘
```

Two ways in:

- **`Kernel` directly** — full surface, in-process.
- **`KernelClient`** (`kaish-client` crate) — the frontend trait the REPL
  drives; implement or reuse `EmbeddedClient::new(kernel)` if your app wants
  a swappable kernel connection. `EmbeddedClient::shutdown()` calls
  `Kernel::shutdown()`: it cancels every background job and waits, bounded —
  see "Teardown" below for the contract.

## Capability Features

The default build is deliberately minimal: real-file I/O and the
copy-on-write overlay, **no** process execution, host introspection,
desktop integration, or tokenizer. Each dangerous surface is a named opt-in
cargo feature on `kaish-kernel`:

| Feature | Gates | Default |
|---------|-------|---------|
| `localfs` | Real local filesystem: `LocalFs`, passthrough/sandboxed VFS modes, spill-to-disk | ✓ |
| `overlay` | Copy-on-write overlay FS (implies `localfs`) | ✓ |
| `subprocess` | External commands: exec/spawn/which/bg/fg/kill, PATH, signals, job control | — |
| `host` | Host introspection: `ps`, `uname --host`, `hostname` | — |
| `os-integration` | Freedesktop trash + XDG base directories | — |
| `tokens` | BPE tokenization (`tokens` builtin) | — |
| `full` | All of the above (`native` is an alias) | — |

Consequences for embedders:

- **External commands need `subprocess`.** Without it, PATH lookup and
  `exec`/`spawn` don't exist. With it, gate at runtime via
  `allow_unwrapped_commands` (see [Sandboxing](#sandboxing-and-external-commands)).
  Git is an ordinary external command (`git status`, `git log`): it runs via
  `subprocess` against your system `git`, with no in-tree builtin or backend.
  The old `kaish-tools-git` crate (git builtin + `GitVfs`, removed in 0.9.0) is
  being reinvented as a shallow, safety-first git plugin in
  [kaish-extras](https://github.com/tobert/kaish-extras) — history, autopsy,
  and design intent live in `docs/git.md` there, and that repo is its
  maintained home going forward.
- A read-only agent shell wants the default features plus a custom backend —
  see [with_backend hermeticity](#custom-backend-kernelwith_backend).

## Kernel Construction

### Modes (`KernelConfig`)

```rust
use kaish_kernel::{Kernel, KernelConfig, VfsMountMode};
use std::path::PathBuf;

// Throwaway kernel, sandboxed defaults
let kernel = Kernel::new(KernelConfig::transient())?;

// Named kernel sandboxed to a specific root
let config = KernelConfig::named("my-kernel")
    .with_vfs_mode(VfsMountMode::Sandboxed {
        root: Some(PathBuf::from("/custom/root")),
    })
    .with_cwd(PathBuf::from("/custom/root"));

// Full host filesystem (what the REPL uses)
let config = KernelConfig::repl();

// Memory-only VFS, external commands disabled (tests, untrusted scripts)
let config = KernelConfig::isolated();

// Sandboxed-to-$HOME with a 64 MiB in-memory VFS budget (the agent preset)
let config = KernelConfig::agent();
```

Other builders: `.with_trash(bool)` (destructive-op
rails — see below), `.with_errexit(bool)` (abort on a statement's first
failure instead of continuing — off by default, see
["When exit status is a decision"](#when-exit-status-is-a-decision-errexit)
above), `.with_vfs_budget(bytes)` / `.without_vfs_budget()` (cap
in-memory VFS growth), `.with_skip_validation(bool)`, `.with_initial_vars(map)`
(below), `.with_line_hasher(hasher)` (below).

#### Choosing the line hash (`with_line_hasher`)

```rust
use kaish_types::LineHasher;

// Anchors print as 42:<your hash>:text; `edit` checks with the same function.
let config = KernelConfig::agent()
    .with_line_hasher(LineHasher::new(|line| my_short_hash(line)));
```

`cat --hashline`, `head`, `tail`, and `grep` print line anchors as
`LINE:HASH:TEXT`, and `edit` checks them. The kernel computes every hash with
one `LineHasher`, so a builtin never hashes on its own and the two always
agree. The default is FNV-1a, 4 hex digits (`fnv1a_line_hash(b"alpha") ==
"202b"`), the same as kaijutsu's. The function gets the line without its
terminator, as `kaish_types::hashline::lines` splits it, and must return ASCII
letters and digits; `LineHasher::hash` panics on anything else, because the
anchor would not parse. A tool you write hashes through `ToolCtx::line_hash`
and sets the result with `OutputNode::with_hash` beside `at_line`, for lines of
one named file only.

#### Deciding what a statement may do

kaish does not decide. It tells you what a statement would do, exactly and
before anything happens, and you decide — see
[Command analysis](#command-analysis-plan_program) below, which is the
mechanism for all of it.

The one exception is `set -o trash`, and it is not a decision: a truncating
overwrite or delete copies the prior content to the trash first so the write
is recoverable. `kaish-trash empty` always asks, because it discards the
recovery net every other operation depends on — `--confirm` there is a flag,
not a policy, takes no token, records nothing, and no session setting turns
it off.

See [LANGUAGE.md](LANGUAGE.md) for the full trash semantics.

### Custom Backend (`Kernel::with_backend`)

For full control over file I/O, implement `KernelBackend` (from
`kaish-tool-api`, re-exported by the kernel) and assemble with:

```rust
let kernel = Kernel::with_backend(
    backend,            // Arc<dyn KernelBackend>
    config,             // KernelConfig
    |vfs| {             // mount extra filesystems
        // vfs.mount_arc("/v/docs", docs_fs);
    },
    |tools| {           // register custom tools
        // tools.register(MyTool { ... });
    },
)?;
```

`KernelBackend::stat_write_parent` checks a redirect's parent directory in
its owning filesystem, without synthesizing mount ancestors. The default
refuses a read-only backend, then calls `stat`; a backend that synthesizes
directories must override it. `LocalBackend` and `VirtualOverlayBackend`
forward the query to the owning filesystem or backend. An uncovered redirect
target exits 1 and names a mount from `mounts` whose root is writable and
searchable, or says none is available. A covering filesystem with a missing
real parent gets a `mkdir -p` hint. A missing immutable ancestor in
`VirtualOverlayBackend` names a mounted path instead, because its `mkdir`
cannot create that parent. Ordinary `stat` and directory listings still
include mount ancestors.

> **Warning:** `with_backend` kernels are **hermetic by construction**:
> kaish mounts no host filesystem (your backend is the only I/O path),
> output spill is forced in-memory (no host temp files), and
> background-job output files are disabled. If your embedder previously
> relied on disk spill or `/v/jobs` persistence, that data now stays in
> memory.

`with_backend` also mounts `/dev` (`DevFs`: `/dev/null`, `/dev/zero`,
`/dev/random`, `/dev/urandom`) unconditionally, kernel-owned, alongside
`/v/jobs` and `/v/blobs` — this holds even if your own backend is read-only,
so `cmd > /dev/null` always discards rather than failing as a filesystem
error.

A `with_backend` kernel owns its VFS, so `KernelConfig::with_vfs_budget`
does not see your mounts — cap them yourself by constructing the backing
`MemoryFs` with `MemoryFs::with_budget(Arc<ByteBudget>)`. Both types are
available through `kaish_kernel::vfs`; no direct `kaish-vfs` dependency
needed:

```rust
use kaish_kernel::vfs::{ByteBudget, MemoryFs};

let budget = Arc::new(ByteBudget::labeled(16 * 1024 * 1024, "scratch"));
vfs.mount("/", MemoryFs::with_budget(budget.clone()));
// budget.used() / budget.remaining() are observable at any time.
```

### Symlinks in a custom backend

Every operation on `KernelBackend` and `Filesystem` states its symlink policy
in its doc comment. The rule for the destructive pair: `remove` and `rename`
never follow the final path component, on either side of `rename`. `stat`,
`exists`, `read`, `write`, and `replace` follow; `lstat`, `read_link`, and
`symlink` do not. `symlink` refuses an absolute target (`InvalidInput`); the kernel's VFS
router rewrites `ln -s /abs/target link` relative to the link on the same
mount before it reaches a backend.

A backend rooted at a host directory resolves paths with
`kaish_vfs::resolve_beneath`, which puts the policy in the signature and the
containment check inside the function:

```rust
use kaish_vfs::{resolve_beneath, Follow};

let host = resolve_beneath(&root, path, Follow::Final)?;      // read, write, stat
let host = resolve_beneath(&root, path, Follow::LinkItself)?; // remove, rename, lstat, never open
```

`kaish_vfs::conformance` (feature `conformance`) runs the same symlink cases
against any `Filesystem`; `run_all(make_root)` takes a closure that returns a
fresh empty root per case. A backend that inherits the trait's `lstat`
default fails the first case rather than passing silently.

### Replacing a file (`replace`)

`sed -i`, `patch`, `edit`, and an overlay commit call `Filesystem::replace`
(`edit` through `KernelBackend::write` with `WriteMode::Replace`). A reader must see the old
content or the new, never a partial file, even when the process dies
mid-write. `>`, `tee`, and `write` call `write`, which may truncate in place.

The trait default calls `write`. That is correct for a backend whose `write`
is one in-memory swap, as `MemoryFs` is. A backend over durable storage
overrides `replace`; `LocalFs` writes `.<name>.kaish-<hex>` beside the
target, syncs it, renames it over the target, and syncs the directory. A
`Filesystem` that routes to another must forward `replace`; inheriting the
default silently turns it into a truncating `write`. A `KernelBackend` that
matches on `WriteMode` should return an error for a mode it does not know
instead of treating it as `Overwrite`.

### Canonicalizing a path (`canonicalize`)

`readlink -f` and `realpath` both resolve through `Filesystem::canonicalize`
(and its mirror, `KernelBackend::canonicalize`): follow every symlink hop,
fold `.` and `..` lexically. The final component may be missing when the
caller passes `allow_missing_final: true` (GNU `readlink -f` semantics).
`realpath` passes `false`: the final component, like every intermediate one,
must exist. A missing INTERMEDIATE component is always an error, whichever
way that flag is set.
Symlink hops are capped at 40, matching Linux `MAXSYMLINKS`.

The default walks component by component through `lstat`/`read_link`, so it
inherits whatever containment those already give — correct for a backend
with no root to enforce (`MemoryFs`, an unrooted `LocalFs`). `LocalFs`
overrides it with one `resolve_beneath` call instead of a round trip per
hop, containment-checked the same way `read`/`write`/`stat` already are: a
symlink target that walks above the mount's root is refused with
`path escapes root: {path} is not under {root}`. `VfsRouter` overrides it to
delegate to the single mount that owns the path, translating VFS-absolute to
mount-relative and back — a synthesized ancestor of a mount (`/v` above
`/v/jobs`) is a directory the router creates, never a symlink, so it
canonicalizes to itself.

**A custom `KernelBackend` composed with `Kernel::with_backend`'s
`VirtualOverlayBackend` needs the same override**, and for the same reason
`VfsRouter` does: the trait default's per-hop walk calls `lstat`/`read_link`
on the overlay itself, re-deciding "virtual, shared-ancestor, or inner" on
every hop instead of asking the owning side once for the whole path. A
symlink that lives entirely under the embedder's own backend must resolve —
and be contained — through that backend's own resolver in one call, not be
re-routed through the split hop by hop. `VirtualOverlayBackend` already
overrides it this way; a hand-rolled `KernelBackend` wrapping another one
should follow the same shape.

### Reporting owners, links, and blocks

`ls -l` and `stat` print `DirEntry.links`, `blocks` (512-byte units),
`owner`, and `group`. `LocalFs` fills them from the host on Unix. A backend
that leaves one `None` prints `?` in that column, as GNU does for a field it
cannot read; `ls -l` leaves out its `total` line unless every entry reports
`blocks`.

```rust
use kaish_vfs::{AccountId, DirEntry};

let mut entry = DirEntry::file("notes.txt", 12);
entry.links = Some(1);
entry.owner = Some(AccountId { id: 1000, name: Some("amy".into()) });
```

### Reporting file permissions (`path_access`)

`test -r`, `test -w`, and `test -x` ask the mount that owns the path, through
`Filesystem::path_access`. The default implementation combines two facts —
`DirEntry.permissions` from `stat`, and the mount's own `read_only()` — in
`PathAccess::resolve`. `VfsRouter` overrides it to route the question to the
owning mount; `LocalFs` overrides it to ask the OS for an effective-access
answer, because mode bits say "some principal may write" where a file test has
to answer "may this process write".

Report real modes from `stat` and `list` unless your backend is read-only. An
absent mode is not a neutral default here — it is read as a statement. Who
answers from what today:

| Backend | Modes |
|---|---|
| `LocalFs` | The OS's effective-access answer on Unix; synthesized from `Permissions::readonly()` on a non-Unix target |
| `MemoryFs` | Constants: dir `0o777`, file `0o666`, symlink `0o777` |
| `DevFs` | Constants: device `0o666`, the `/dev` directory `0o555` |
| `OverlayFs` | Whichever layer holds the path |
| `VfsRouter` | The owning mount; `0o555` for directories it synthesizes |
| `BuiltinFs`, `JobFs` | None — and both are read-only |

That last row is load-bearing. `PathAccess::resolve` treats an absent mode as
not writable, and that is correct only because every backend still reporting
`None` is read-only. **A writable backend that reports `None` will have every
one of its paths called unwritable** — `test -w` says no, and the write that
follows succeeds anyway.

Nothing catches that for you. No assertion ties `read_only() == false` to
reporting a mode, and the failure is a wrong answer rather than an error, so
your backend's own tests will pass. If you add a writable backend, either
report a mode or change `resolve` and this table together.

### Where a walk stops (`walk_boundaries`)

Recursive walks stay in the mount region where they start: `grep -r x /` does
not search `/v`, `/dev`, or another mount below `/`, and `grep -r x /v` walks
`/v` and every mount nested in it. `KernelBackend::walk_boundaries` reports the
mount points that start a region; kaish asks once per walk. The rule itself is
`kaish_glob::WalkBoundaries`. `FileWalker::walk` returns the matches and the
mount points the walk reached without entering (`Walk::skipped_mounts`); the
builtins print those once on stderr. A walker of your own should say what it
skipped too.

The default reports every path from `mounts()`. `VirtualOverlayBackend`
(`Kernel::with_backend`) adds kaish's own mounts and, when `/v` is a
synthesized ancestor, `/v` itself, so the embedder's mounts under `/v` and
kaish's `/v/jobs` form one region.

Override it when some of your mounts are views of one filesystem that a walk
should pass through. A backend with a read-only host root at `/` and a
writable host directory mounted at `/home/u/src` reports both through
`mounts()`, so by default `grep -r x /home/u` stops at `src`. Report only the
mount points that lead somewhere a walk from `/` should not go (remote shares,
virtual trees, devices) and the host mounts behave as one tree. A backend that
reports nothing, and a `WalkerFs` that keeps the trait default, cross
everything.

### What a redirect asks of a backend

A redirect opens its target before the command runs, then writes once the
command finishes. For `cmd > f` a backend sees, in order:

1. `canonicalize(f, true)`, then `stat` of the result's parent, which must
   report a directory. A missing parent is refused with `redirect: f: no
   such file or directory`; kaish never creates it.
2. `write(f, b"", Overwrite)` — the truncation. `>>` calls `append(f,
   b"")` instead, which must create a missing file.
3. `write(f, data, Overwrite)` (or `append(f, data)`) after the command,
   only when it produced bytes for `f`.

An `OverlayFs` records the step-2 truncation as a write. A backend with
implicit directories, such as an object store keyed by full path, must
still answer `stat` on a parent prefix with a directory entry, or every
redirect into it fails. Other writers (`write`, `tee`, `cp`) call
`write`/`append` directly and keep the backend's own parent handling; only
redirects check the parent first.

### Output Limits and Spill Mode (`OutputLimitConfig`)

`KernelConfig::output_limit` caps how much a single command's output can grow
before it's truncated (exit code 3 — see [the result contract](#the-result-contract)).
Independent of the byte cap, `SpillMode` decides *where* the overflow goes:

- **`SpillMode::Disk`** (the default): the full output is written to a spill
  file under `paths::spill_dir()` — `$XDG_RUNTIME_DIR/kaish/spill` (tmpfs on
  systemd systems, cleared on reboot) — and the result carries a head+tail
  preview pointing at it (`cat` it to read the rest).
- **`SpillMode::Memory`**: head+tail truncation only — no disk I/O, no
  recoverable file. Memory stays bounded regardless of how much the command
  produced.

| Construction | `SpillMode` |
|---|---|
| `KernelConfig::agent()` / `.agent_with_root()` / `.named()` / `.transient()` (`Sandboxed`, real host mount) | `Disk` |
| `KernelConfig::repl()` (`Passthrough`, real host mount) | `Disk` in principle, but moot — `repl()`'s `output_limit` is `none()` (unlimited) |
| `KernelConfig::isolated()`, or any config `.with_vfs_mode(VfsMountMode::NoLocal)` | `Memory` — forced at construction, no host mount to spill to |
| `Kernel::with_backend(..)` | `Memory` — forced at construction, the embedder owns the VFS and a kernel-side `std::fs` write would bypass it (see the Warning above) |

Forcing beats an explicit request: setting `SpillMode::Disk` on a config that's
`NoLocal` or headed for `with_backend` is silently overridden to `Memory` in
`Kernel::assemble` — neither kernel shape owns a host mount to write to, so an
explicit `Disk` request there would be nonsensical, not honored.

A **host-backed** kernel (`Sandboxed`/`Passthrough`, built with `Kernel::new`)
defaults to `Disk` because it already has a real filesystem — spilling there is
no different from any other write it does. If you want a host-backed kernel
that nonetheless never touches disk (e.g. the output may hold data you don't
want recoverable from a temp file even though the kernel has host access),
opt in explicitly:

```rust
use kaish_kernel::OutputLimitConfig;

let config = KernelConfig::agent()
    .with_output_limit(OutputLimitConfig::agent().in_memory());
```

There's no equivalent flag to force `Disk` on a `NoLocal`/`with_backend`
kernel — by design, since neither owns a host mount to spill to.

> **v0.13.0:** the public `output_limit::spill_aware_collect` function (and its
> private helpers) is removed — it was dead since external-process capture
> moved onto `BoundedStream`/`drain_to_stream`, with spill applied post-hoc at
> the pipeline level (`Kernel::execute_pipeline` → `spill_if_needed`, both
> internal) instead of inline during capture. `OutputLimitConfig` and the
> disk/memory spill behavior documented above are unaffected; there was no
> embedder-facing replacement to migrate to because the function was never a
> supported extension point, just a capture helper that happened to be `pub`.

## Initial Variables and Hermetic Subprocess Env

The kernel is **hermetic by default** — it never reads `std::env::vars()`,
and external commands launched from inside the kernel see only the
variables kaish has marked as exported.

> **One exception, and it only ever turns a rail *on*.** Four `KernelConfig`
> presets read `KAISH_TRASH` from the process
> environment at construction (`repl()` and the agent presets — the ones a
> frontend uses). Nothing else in the kernel touches `std::env`, and the
> direction is safe: env can enable the trash, never
> disable one an embedder asked for. The right long-term shape is for the
> *frontend* to read env and pass `KernelConfig`; until then, an embedder that
> needs a guaranteed-hermetic construction builds its own `KernelConfig`
> rather than starting from a preset. Frontends that want shell-like UX
(the bundled REPL, or an embedder that mirrors the host shell) opt in to
OS-env passthrough by populating `initial_vars`:

```rust
use kaish_kernel::ast::Value;
use std::collections::HashMap;

// Bare embedder kernel: hermetic. Subprocesses see no PATH, HOME, etc.
let kernel = Kernel::new(KernelConfig::named("isolated"))?;

// Embedder that wants its own curated env:
let mut vars = HashMap::new();
vars.insert("PATH".to_string(), Value::String("/usr/bin:/bin".into()));
vars.insert("LANG".to_string(), Value::String("C.UTF-8".into()));
let kernel = Kernel::new(
    KernelConfig::named("curated").with_initial_vars(vars),
)?;

// Shell-like passthrough (what kaish-repl does):
let env: HashMap<String, Value> = std::env::vars()
    .map(|(k, v)| (k, Value::String(v)))
    .collect();
let kernel = Kernel::new(KernelConfig::repl().with_initial_vars(env))?;
```

Builders:

- `with_var(name, value)` — add a single entry
- `with_vars(map)` — extend the existing map (last write wins)
- `with_initial_vars(map)` — replace the entire map

All entries are marked exported when the kernel boots, so they reach
external subprocesses (`printenv`, `cargo`, `git`, …) directly. For
*per-call* variables, use `ExecuteOptions::with_vars` (next section)
instead of mutating kernel state.

## Per-Call Execution: `ExecuteOptions`

`Kernel::execute_with_options` is the canonical per-call surface:

```rust
use kaish_kernel::ExecuteOptions;
use std::time::Duration;

let result = kernel.execute_with_options(
    "build-report $REQUEST_ID",
    ExecuteOptions::new()
        .with_vars(request_vars)                 // function-local overlay
        .with_timeout(Duration::from_secs(30))   // per-call deadline
        .with_cwd("/mnt/repos/kaish".into()),    // per-call working dir
).await?;
```

> **Note:** `ExecuteOptions::with_vars` replaces `Kernel::execute_with_vars`,
> which is **deprecated**.

> **v0.20.0:** `ExecuteOptions` is `#[non_exhaustive]`. A struct literal or
> `ExecuteOptions { timeout, ..Default::default() }` outside the crate no
> longer compiles; build it with `ExecuteOptions::new()` and the `with_*`
> builders.

Fields:

- **`vars`** — per-invocation variable overlay with bash function-local
  semantics: a scope frame is pushed, each var set and marked exported
  (visible to the script and any subprocesses it spawns), and the frame is
  popped on return — inner assignments vanish with it, outer values and
  export bits are restored.
- **`timeout`** — per-call deadline; on expiry the result has exit code
  124. `Some(Duration::ZERO)` is a dry-run: validate and return 124
  without executing. A custom tool that legitimately outlives this
  deadline (a provider call that runs minutes) can suspend it with
  `ctx.patient(budget)` — see [Patient tools](#patient-tools-suspending-the-script-timeout).
- **`cancel_token`** — an embedder-owned
  `tokio_util::sync::CancellationToken`, *raced* against the kernel's
  internal token for the duration of the call (not stored). Cancellation
  cascades to forks and external children (SIGTERM → grace → SIGKILL on
  the process group).
- **`interrupt`** — `with_interrupt(Arc<dyn Fn() -> bool + Send + Sync>)`, a
  polled interrupt check for embedders whose thread can't fire `cancel_token`
  while execution runs — the motivating case is `wasm32-unknown-unknown`:
  single-threaded, so the page's main thread can only flip a
  `SharedArrayBuffer` flag for a Web Worker to poll, never cancel a token from
  outside. The kernel checks the closure at its existing cancellation
  checkpoints; a firing check takes the same exit-130 path as
  `Kernel::cancel()`/`cancel_token`, and session state survives. Scoped to the
  one call and cleared on every exit path — prefer `cancel_token` when your
  embedder's threading model allows it.
- **`cwd`** — per-call working directory override.
- **`errexit`** — `with_errexit(bool)`, a per-call override for errexit that
  wins over `KernelConfig::errexit_enabled` for this call only, restoring the
  kernel's prior state (the config default, or whatever a previous call's
  `set -e`/`set +e` left behind) when the call returns. `None` (the default)
  leaves errexit exactly as the kernel already has it. See
  ["When exit status is a decision"](#when-exit-status-is-a-decision-errexit)
  above.
- **`stdin`** — standard input for this call as a ready, bytes-typed buffer
  (`impl Into<Vec<u8>>` — a `&str`/`String` or a raw `Vec<u8>` both work),
  consumed by the first top-level command that reads stdin (shell draining
  semantics — a later reader sees nothing). Lets an embedder feed piped input,
  e.g. `printf '…' | kaish -c 'sort'`, binary included — a byte-aware builtin
  (`wc -c`, `cat`, `cmp`, …) sees it intact, while a text-only builtin still
  refuses non-UTF-8 loudly when it asks for text. A redirect (`< file`/heredoc)
  on the command still takes precedence. Eager: the whole buffer must exist
  before the call. For a **lazy** stream — fed only if a command reads stdin,
  so an open process stdin that never sends EOF doesn't block a command that
  never reads it — use `Kernel::execute_with_pipe_stdin(_streaming)` with a
  `PipeReader` instead (this is how the non-interactive `kaish` CLI forwards its
  own process stdin, e.g. `sleep 10 | kaish -c 'echo hi'`). See
  [docs/binary-data.md](binary-data.md) for the full text-vs-bytes design
  behind this (`Value::Bytes`, `read_stdin_to_text` vs `_bytes`, which
  builtins are binary-aware).
- **`traceparent` / `tracestate` / `baggage`** — W3C trace context;
  kaish's execution span parents onto your trace, and baggage merges back
  out through `ExecResult.baggage`.
- **`invocation`** — `with_invocation(value)` attaches a typed embedder value
  identifying this execution (`Arc<dyn Any + Send + Sync>`). The kernel binds
  it onto the task and propagates it across concurrent pipeline stages, scatter
  workers, and `&` background jobs, independent of tracing. Inside a
  `KernelBackend` method, read it back with
  `kaish_kernel::current_invocation::<T>()`.

### Tracking file activity and `&` job lifetimes

Backends that track which files an execution read or wrote have three seams:

- **Invocation identity** — Set `ExecuteOptions::with_invocation(my_id)` and
  read `kaish_kernel::current_invocation::<MyId>()` inside `KernelBackend`
  methods. Propagation uses a `tokio::task_local!` and does not require a
  tracing subscriber.
- **Explicit content reads** — Override `KernelBackend::read_with_purpose` to
  inspect `ReadPurpose` (`Content`, `Edit`, `Script`, `Internal`). `cat`,
  `head`, `tail`, `grep`, `wc`, `file`, `sed`, `awk`, `cut`, `diff`, `cmp`,
  `sort`, `uniq`, `tac`, `base64`, `xxd`, `checksum`, `dd`, `jq`,
  `kaish-validate`, and `< file` redirects pass `ReadPurpose::Content`.
  Mutation prep (`edit`, `patch`, `sed -i`, `cp`, cross-mount `mv`) passes
  `ReadPurpose::Edit`, `source`/`.kai` loading passes `ReadPurpose::Script`,
  and kernel plumbing (`.gitignore` walking, trash snapshots, compare-and-swap
  checks) passes `ReadPurpose::Internal`. The default implementation delegates
  to `read`.
- **`&` job lifetimes** — `ExecResult.background_jobs` lists every `JobId`
  spawned by `&` during the call (including inside `$(…)`, non-last pipeline
  stages, and scatter workers), in spawn order. Pass `&result.background_jobs`
  to `JobManager::wait_jobs` to await their completion (finished jobs past
  `finished_retention`, default 100, may be evicted before they are waited), or
  query `JobManager::invocation::<MyId>(job_id)` and `JobManager::get(job_id)`
  (whose `finished_at` is stamped when the job completes). Delayed backend
  writes from `&` jobs continue to observe the originating invocation.

### Neither `timeout` nor `cancel_token` bounds a background (`&`) job

`ExecuteOptions::timeout` and `cancel_token` govern the call that started a
`&` job, not the job itself (GH #245). `cmd &` returns `[1]` the instant it's
registered — by the time the deadline or cancellation could fire, the call
that would have been bounded by it has already returned. The backgrounded
pipeline runs on its own fork with its own independent
`tokio_util::sync::CancellationToken`, deliberately detached so it survives
the parent call's cancellation (correct shell semantics — `&` is meant to
outlive the command that started it). `Kernel::cancel()` inherits the same
boundary: it cancels the *current* foreground execution, never a
backgrounded one. The only levers that reach a running `&` job are `kill
%N` from a script, or [`Kernel::cancel_all_jobs`]/[`Kernel::shutdown`] from
the embedder. There is no per-job timeout at all unless the script sets one
itself: `timeout 600 cmd &`.

### `Kernel::reset()` does not touch background jobs

`reset()` clears scope and cwd; jobs are not session state, so a `&`
started before `reset()` keeps running, stays in `jobs`, and the job ID
counter keeps counting up (GH #245). An embedder that treats `reset()` as
"new session" — a fresh MCP conversation reusing one kernel, say — inherits
every job the previous conversation backgrounded. Call
[`Kernel::cancel_all_jobs`] first if that inheritance is not wanted.

### The tokio runtime must outlive any background job you start

`execute_background` spawns onto whatever tokio runtime is current when
`execute()` runs (a bare `tokio::spawn`) — kaish does not capture or manage
its own `Handle` (GH #247). An embedder that builds a short-lived runtime per
call (`Runtime::new()` + `block_on` per request — a common pattern for a
one-request-per-thread server) has every background job it started in that
call die, silently, the instant the runtime drops mid-execution. `Kernel` is
`Send + Sync` and gives no signal that this matters. If your embedding
pattern tears down runtimes between calls, either keep one long-lived
runtime for any kernel that backgrounds work, or avoid `&` entirely on a
per-call runtime.

### A hard-killed kaish process can orphan its external children

`setpgid` + a pidfd kill, and tokio's `kill_on_drop`, all need *your* process
to still be alive and running code. None of them fire on `kill -9`, a
segfault, or an OOM kill — so an external command started under an embedder
that dies that way keeps running, unreparented to anything that will stop it.

`KernelConfig::with_kill_children_on_parent_death(true)` arms Linux's
`PR_SET_PDEATHSIG(SIGKILL)` in each child's `pre_exec`, so the OS kills it the
instant the parent dies, for any reason, with no cleanup path of ours
involved:

```rust
let config = KernelConfig::default().with_kill_children_on_parent_death(true);
```

On by default for `KernelConfig::agent()` and `agent_with_root()`, off
everywhere else — the same "protection on for the agent preset, opt in
elsewhere" split `vfs_budget_bytes` uses. It is not unconditional because it
costs something a human at a REPL may not want: an armed child cannot outlive
its shell at all, and cannot opt out from inside (unlike SIGHUP, which
`nohup`/`disown` exist to escape). A REPL user who backgrounds a long download
and exits expects it to survive; an agent embedder expects the opposite.

**Linux only.** macOS has no `PR_SET_PDEATHSIG`, and no equivalent that works
without a live watcher process (`kqueue`'s `NOTE_EXIT` needs one). The flag is
accepted and has no effect there rather than being faked with something
weaker — a macOS embedder that needs the guarantee supplies it from outside
the process (a process group the supervisor kills, or a container).

## Argv-Native Execution: `execute_argv`

`Kernel::execute(&str)` is string-native — it lexes and parses its input. If your
embedder already holds **tokenized** arguments (a structured tool call, a
multicall-style frontend), re-quoting them into a string just to have the lexer
split them apart again is wasteful and **lossy**: `ToolArgs::to_argv()` — the
argv-reconstruction step builtins use internally to feed their clap parsers —
stringifies typed values, so a `Value::Json` record loses its structure in the
round-trip. A `Value::Bytes` blob is worse than lossy: in a **named/flag**
argument it's a loud error (`to_argv()` returns
`Result<Vec<String>, ToolArgvError>`, not a bare `Vec<String>`) rather than
silent corruption; in a **positional** argument it renders as an opaque
`[binary: N bytes]` placeholder without erroring, since a clap-reflected
positional field is a validation-only sink no builtin reads for its value.
`ToolArgs::to_argv_excluding(keys)` is the same reconstruction with given
named keys skipped entirely — for a tool that deliberately reads one of its
own params raw off `args.named` (to preserve a `Value::Bytes` payload past the
argv/text boundary) instead of through the round-trip (`write`'s `content`
param does this). `execute_argv` is the peer door that skips the round-trip
entirely:

```rust
use kaish_kernel::ast::Value;

// Run one command whose arguments are already tokenized.
let result = kernel.execute_argv("grep", &[
    Value::String("--ftype".into()),
    Value::String("rust".into()),
    Value::String("needle".into()),
    Value::String("src".into()),
]).await?;

// Typed values pass straight into ToolArgs.positional — no stringification.
let result = kernel.execute_argv("my-tool", &[Value::Bytes(blob)]).await?;
```

Semantics:

- **Tokens are literal.** No glob expansion, no `$VAR` interpolation, no command
  substitution, no word splitting, and no tilde expansion — the "single-quoted
  word" rule taken to its end. `execute_argv("echo", &[Value::String("*.txt"
  .into())])` emits `*.txt`; `execute_argv("echo", &[Value::String("~/a".into())
  ])` emits `~/a` unexpanded, same as `execute("echo '~/a'")` — an argv token
  carries no quoting, so it is treated the same as a quoted source word. Pass
  an already-expanded path if you need one resolved. And no **number
  coercion**: a `Value::String("00")` stays `"00"` (the string door's lexer
  would coerce the bare word `00` to an integer and print `0`). Pass a
  `Value::Int`/`Value::Float` when you mean a number — the type is yours to
  choose, which is the point of the typed door.
- **One simple command only.** Pipelines, `&&`/`||`, control flow, and `$()` have
  no argv encoding — use `execute(&str)` for those. The two are *peers*: argv is
  not a subset that drops expressiveness, it's a different door that converges with
  the string door at the shared dispatch chain.
- **Same tail as the string door.** Command resolution (aliases, user tools,
  `.kai` scripts, externals, backend tools) and `--json`.
  The kernel's pre-execution *syntax* validator does not run — argv carries no
  shell syntax — but a tool's own `validate()`/clap parse still does. One
  consequence for the [`KernelError`](#errors-kernelerror) returned on `Err`:
  `execute_argv` never returns `KernelError::Parse` or
  `KernelError::Validation`, only `KernelError::Execution` — there is nothing
  for those two variants to reject.
- **Typed-passthrough caveat.** Because builtins re-parse their own `to_argv()`
  internally (the two-layer clap model), the un-stringified-value win fully lands
  only for tools that read `args.positional` directly (the documented pattern),
  not those that trust their clap struct after a `to_argv()` round-trip. A
  `Value::Bytes` passed as a **named** argument to such a tool surfaces as the
  tool's own `to_argv()` failure (`ExecResult::failure`), not a silent stringify.

Concurrent callers serialize on the same execute lock as `execute`, and the
kernel's configured `request_timeout` applies (a hung builtin or external is
interrupted at the deadline with exit code 124). There is no per-call options
surface yet — if you need per-call timeout/cancel/vars/cwd, use the string door
(`execute_with_options`) until an `execute_argv_with_options` lands.

## Custom Tools

Register custom builtins using the `configure_tools` callback on
`with_backend()` (or a `ToolRegistry` you pass to your backend). The `Tool`
trait lives in `kaish-tool-api` and is re-exported by the kernel:

```rust
use std::sync::Arc;
use async_trait::async_trait;
use kaish_kernel::{Kernel, Tool};
use kaish_kernel::tools::{ToolArgs, ToolCtx, ToolSchema};
use kaish_types::ExecResult;

struct MyTool {
    state: Arc<MyState>,
}

#[async_trait]
impl Tool for MyTool {
    fn name(&self) -> &str { "my-tool" }

    fn schema(&self) -> ToolSchema {
        ToolSchema::new("my-tool", "Does something useful")
    }

    async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
        ExecResult::success("hello from my-tool")
    }
}

let kernel = Kernel::with_backend(backend, config, |_| {}, |tools| {
    tools.register(MyTool { state: my_state.clone() });
})?;
```

Custom tools registered this way are available as shell builtins — they
appear in `tools --json`, have help text, and participate in tab
completion.

Notes:

- `ctx` is `&mut dyn ToolCtx` — a capability trait giving VFS access, cwd,
  stdin, and cancellation without depending on kernel internals.
- If your tool renders its own output (including handling `--json`
  itself), mark the schema `.with_owned_output()` — the kernel then passes
  `--json` through instead of re-rendering your `ExecResult`. It also passes
  `--help`/`-h` through: an owned-output tool re-parses its own argv, so the
  kernel's generic whole-tool help router stands aside and lets the tool render
  its own help (including leaf/subcommand help its internal parser knows about).
  This makes `--help`/`-h` handling **your** responsibility — unlike `--json`,
  there is no post-execute safety net. If you re-parse with clap this is
  automatic (clap emits help on `--help`); a hand-rolled parser must handle it
  explicitly, or `--help` will fall into your default action.

### Ending the script from a tool

`Tool::execute_flow` is the method the kernel calls; its default runs `execute` and returns `ToolFlow::Normal`, which is right for almost every tool. Override it only when your tool runs a user function or script on the caller's behalf and an `exit` there must end the caller's script. Return `ToolFlow::Exit(result)`; the script stops and `result.code` is its exit status.

```rust
async fn execute_flow(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ToolFlow {
    let result = self.run_user_function(args, ctx).await;
    if result.code == 7 { ToolFlow::Exit(result) } else { ToolFlow::Normal(result) }
}
```

An `Exit` ends only the stage in a multi-stage pipeline, inside `$( )`, and in a background job, as in bash. A tool reached through `KernelBackend::call_tool` (for example a registry passed to `LocalBackend::with_tools`) has no flow channel, so there an `Exit` becomes the result's status and the script goes on.

### Verbatim argv: a tool that parses its own grammar

```rust
fn schema(&self) -> ToolSchema {
    ToolSchema::new("kj", "kaijutsu control")
        .subcommand(ToolSchema::new("block", "block commands"))
        .with_verbatim_argv()
}

async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
    // `kj block list --limit 5 --include a --include b`
    let argv = args.words_argv();  // ["block","list","--limit","5","--include","a","--include","b"]
    let parsed = Cli::try_parse_from(std::iter::once("kj".to_string()).chain(argv));
    // …
}
```

By default the binder decomposes a command's words into
`ToolArgs::{positional, named, flags}`, and `ToolArgs::to_argv()` rebuilds a
clap argv from them. That split is order-independent and set-shaped, which is
what a flat tool wants.

It cannot serve a **subcommand tree**. `kj block list --limit 5` decomposes to
`positional: [block, list]`, `named: {limit: 5}` and renders back as
`--limit=5 -- block list`, which clap rejects — `--limit` belongs to the `list`
subcommand, not the root. A repeated `--include` collapses to one entry on the
way in. Order and multiplicity are gone by then, so no inversion can recover
them.

`.with_verbatim_argv()` sets `ArgBinding::Verbatim`: the binder fills
`ToolArgs::words` with every word after the tool name, in source order,
post-expansion, and leaves `positional`/`named` empty. Variables, globs, `~`,
`$(…)` and heredocs are already expanded; a heredoc- or pipe-bound word keeps
its `Value::Bytes`, so binary never crosses the argv/text boundary.
`words_argv()` renders the stream into argv tokens, with a `Value::Bytes` word
as an inert placeholder whose real bytes stay at the same index in `words`.

- **Standalone `--json` stays the kernel's.** It is removed from `words` before
  `--` unless consumed as a root-schema-declared option value, and recorded in
  `flags`, so `args.has_flag("json")` answers it and the kernel applies the
  output format exactly as for a typed tool. Past a literal `--` it is your
  operand, not the kernel's flag.

  **Unless you also call `.with_owned_output()`**, in which case `--json`
  stays in your words and the kernel renders nothing. That is the point of
  owning output: you emit the final bytes, so you parse the flag that asks for
  them. Lifting it would strip it from your argv *and* skip rendering, leaving
  the request handled by nobody.
- **Standalone `--help` requests generic help.** The kernel skips
  root-schema-declared option values while checking for help. A flag claimed
  by your schema stays yours. A `--` word stops generic help detection.
  Verbatim `-h` stays tool-owned. With `.with_owned_output()`, both help
  flags reach your parser and handling them is your responsibility.
- **The schema is unchanged.** It still supplies help, completion and the
  parameter list. Schema-shaped argument validation is skipped, because it
  would judge a decomposition your tool never receives; override
  `Tool::validate` for pre-execution checks of your own.

Distinct from `.with_raw_argv()`, which also keeps source order but binds into
`positional` and does not lift the global flags. `raw_argv` serves a
position-sensitive POSIX command (`test`, `kill`); verbatim serves a tool with
its own parser.

### Tools that run another command

`.with_options_end_at_operand()` marks a tool that wraps a command, such as
`timeout`, `env`, and `exec`. The binder reads the tool's own options
(typed, as for any tool) up to the first operand, then binds every word from
that operand on as `positional`, in source order, flags included. `timeout 5
sh -c 'exit 3'` binds `5`, `sh`, `-c`, `exit 3`. An option's value is not an
operand (`env -u NAME cmd`), and `--` before the first operand ends the
options. An option consumes its next word even when that word looks like a
flag or `--`. The validation binder follows the same rule. Verbatim binding
and `raw_argv` take precedence over this setting.

`ToolArgs::positional_syntax` records the original operator kind for each
unquoted flag, assignment, or `--` word in the tail. Quoted and computed
positionals have no entry. Named and assignment values in `ArgumentSyntax`
are already evaluated. `positional_raw` retains literal numeral spellings.
A wrapper that dispatches through the kernel must use these fields to keep
argument kinds and types; reconstructing flags from text would change
`timeout 5 echo "-n"` into a flag. Forward evaluated values rather than
original expressions, so substitutions run once.

### Wrapped commands: an external program as a tool

`allow_unwrapped_commands` is a single switch. It allows any program that is
not a wrapped command: PATH lookup for a word that is not a builtin, `exec`,
`spawn`, and `env CMD`. Off, only a wrapped command spawns. On, any program on
`$PATH` also spawns, with any arguments, and the validator sees each call as
an opaque word list. A **wrapped command** is the setting between: an
allowlist with a grammar. The embedder declares one program, the verbs it
allows, and the flags each verb accepts; the kernel validates a call against
that declaration, renders the child's argv itself, and runs the program with
`execve(2)` — never through `sh -c`. It runs while
`allow_unwrapped_commands = false`, so a kernel can name every program it is
able to run.

The kernel holds the mechanism that makes the policy correct: the parse, the
render, the real-path resolution, the hermetic environment plus the
declaration's pins, captured output under the same limits and cancel discipline
as an external command, and the child's own exit code unchanged. Verbs and
flags are deny-by-default — an undeclared one exits 2 with the allowed set
named, before anything spawns, from `kaish --plan` and `plan_program` as well
as from a live call. `Tail::Forward` is the documented override for a verb
whose flags you do not want to model, and `help <name>` marks it. Requires the
`subprocess` feature; a sandbox build has no `wrapped` module.

```rust
use kaish_kernel::tools::wrapped::{find_executable, Positional, Stdin, Verb, WrappedCommand};

// The kernel never reads the OS environment to find a program: the
// deployment names the PATH it wants resolved, or pins an absolute path.
let python3 = find_executable("python3", "/usr/bin:/bin")
    .ok_or_else(|| anyhow::anyhow!("python3 is not installed"))?;

let python = WrappedCommand::new("python")
    .executable(python3)
    .lead(["-I"])                       // isolated mode: no PYTHON* env, no user site
    .env("PYTHONDONTWRITEBYTECODE", "1")
    .root(Verb::root()
        .positional(Positional::one("script").required().path_under("/opt/app/scripts"))
        .positional(Positional::many("args"))
        .stdin(Stdin::Pipe))
    .build()?;                          // verifies the executable, here, not on first call

let kernel = Kernel::with_backend(backend, config, |_| {}, |tools| {
    tools.register(python);
})?;
```

That declaration runs the scripts this deployment ships and nothing else:
`python -c '…'` is an unknown flag, `python /etc/passwd` is outside
`path_under`, and `python etl.py -- --stage=1` renders
`["/usr/bin/python3", "-I", "/opt/app/scripts/etl.py", "--", "--stage=1"]`.

`docs/wrapped_command.md` is the contract: the declaration vocabulary, the
parse and render rules, the constraint set, and what the kernel owns versus
what the embedder owns.

### Patient tools: suspending the script timeout

The script timeout (`ExecuteOptions::timeout` / `KernelConfig::request_timeout`)
is one budget for the whole script — sized for shell work, not for a
model-backed tool whose provider call legitimately runs minutes. Stretching
the script budget to minutes would hand a `while true` loop the same minutes,
so the two jobs get separate knobs: a tool declares its own budget with
`ctx.patient`.

```rust
async fn execute(&self, args: ToolArgs, ctx: &mut dyn ToolCtx) -> ExecResult {
    let cancel = /* clone ctx.cancel via the ExecContext downcast */;

    // While the guard is held, the script clock is frozen and this hold's
    // own budget governs; dropping it resumes the script clock with the
    // remaining time it had at acquire.
    let _guard = ctx.patient(Duration::from_secs(300));

    tokio::select! {
        result = call_provider(args) => to_exec_result(result),
        _ = cancel.cancelled() => ExecResult::failure(130, "interrupted"),
    }
}
```

Semantics:

- **The hold's budget has teeth**: if the tool outlives it, the watchdog
  fires and the script exits 124 — a hung provider call cannot wait forever.
- **Cancellation stays live**: `Kernel::cancel()` and the embedder
  `cancel_token` fire immediately during a hold — only the timer pauses.
  A patient tool must still `select!` its wait against `ctx.cancel`,
  as above.
- **Script code has no path to the guard** — only Rust tool code can be
  patient, so the script-level budget keeps its teeth against shell loops.
- **The `timeout` builtin is not suspended**: `timeout 5 my-tool` is an
  explicit user bound on the command and ignores patient holds.
- With no script timeout configured the guard is inert (nothing to
  suspend); holds nest, and the guard may be held across `.await` points.

## Sandboxing and External Commands

Builtins go through the VFS and respect its mounts; **external commands,
`exec`, `spawn`, and `env CMD` access the real filesystem directly** (they're
OS processes). Two gates:

- Compile-time: build without the `subprocess` feature — the capability
  doesn't exist.
- Runtime: `allow_unwrapped_commands = false` in `KernelConfig` — PATH
  lookup, `exec`, `spawn`, and `env CMD` are refused before anything runs,
  all four with "external commands are disabled on this shell" and exit 127.
  None of these fall back to "command not found" — that message stays
  reserved for a name that genuinely isn't resolvable. `KernelConfig::isolated()` sets this by
  default.

### Preflighting a script for external commands

To gate a script for consent (e.g. block until external commands are approved),
classify each command node *before* executing. Walk the parsed AST and ask the
kernel how it will resolve each name — don't re-derive the rules, or your gate
silently disagrees with what kaish actually runs the day resolution changes:

```rust
use kaish_kernel::{parser, ast::Stmt, CommandKind};

let program = parser::parse(src)              // public parser + AST
    .map_err(|_errors| /* surface parse errors */ ())?;
for stmt in &program.statements {
    if let Stmt::Command(cmd) = stmt {        // walk however your policy needs
        let kind = kernel.classify_command(&cmd.name).await;
        if kind.escapes_kernel() {
            // External or Dynamic — escapes to PATH (or can't be resolved
            // statically). Gate it.
        }
        // Builtin / UserTool / Special run in-process under the VFS and
        // capability model.
    }
}
```

`CommandKind` is `#[non_exhaustive]`, so a `match` needs a wildcard arm — and the
safe default for an unrecognized kind is to gate it. `escapes_kernel()` captures
the two buckets a consent gate scrutinizes without spelling out the variants.

`classify_command` mirrors the interpreter's real resolution order — including
**alias expansion** — so a name like `readonly` (no kaish builtin; resolves to an
external binary) reports `External`, and an `alias cat=/bin/something` makes `cat`
report `External` too, the same thing it would actually run. The safe direction of
any residual imprecision is `External`/`Dynamic` — it never under-reports a `PATH`
escape as internal (`/v/bin/cat` and `.kai`/backend tools over-report as
`External`). The consent UX and the block-the-script loop are embedder policy —
the kernel supplies only the classification.

### Formatting command source

Use `kaish_kernel::format_source` to lay out a command for review and copying.
It takes the original source and layout options, and returns a `Formatted`
value or parse diagnostics. It is meant for display code: use
[`plan_program`](#command-analysis-plan_program) to decide what a command does.

```rust
use kaish_kernel::{FormatOptions, format_source};

let source = "test -f notes.md && wc -l notes.md || echo missing; echo done";
let formatted = format_source(source, &FormatOptions::default())?;
println!("{}", formatted.source);
```

```sh
test -f notes.md &&
  wc -l notes.md ||
  echo missing
echo done
```

The formatter breaks separators between commands on the same line in outer
command lists. It preserves comments, quoted text, and nested constructs.
When the source includes a heredoc, formatting starts after the last heredoc
so the body keeps its original byte offset. Formatting requires no kernel or
execution.

`FormatOptions` controls the layout:

- `max_width: Some(n)` reflows only source lines longer than `n` characters
  and leaves shorter lines as written. The default, `None`, reflows every line.
- `indent` sets the spaces before an operand that follows `&&`, `||`, or `|`.
  The default is 2.

`Formatted::outcome` reports what happened. `Unchanged` means the source
needed no change, and `Reflowed` means the result parses to the same program
as the input. `Unverified` means a rewrite did not parse to the same program,
so the input is returned as written; it points to a formatter bug.

### Command analysis: `plan_program`

`plan_program(source)` returns one `PlannedStatement` per statement of
`source` — its position (`index`) and its `Plan`: the statement rendered back
to shell text **unexpanded**, its kind, every command it contains (loop
bodies and `$(...)` substitutions included), and its variable analysis —
`free_variables` (session names the statement reads) and `bound_variables`
(names it writes or binds itself).

Nothing executes. A plan is parse information: `${HOME}` and `$(...)` appear
exactly as written, no substitution has run, and no filesystem has been
touched. That is the point — you judge what the statement *asked for*, before
anything it names can happen.

```rust
use kaish_kernel::plan_program;

for planned in plan_program(src).map_err(|_errors| /* parse errors */ ())? {
    for cmd in &planned.plan.commands {
        // cmd.name, cmd.args, cmd.redirects, cmd.background
    }
    // Decide however your policy needs, keyed by planned.index.
}
```

#### Arguments: `Literal` and `Plain`

Each entry in `cmd.args`, and each redirect target, is a `PlannedValue`:

```rust
use kaish_types::plan::PlannedValue;

match arg {
    // `kj wait --timeout "0"`: text is `'0'`, value is `0`.
    PlannedValue::Literal { text, value } => { /* classify on value */ }
    // `${LIMIT}`, `$(date)`, `*.rs`, `~/x`, `"a$x"`: known only at run time.
    PlannedValue::Plain(text) => { /* contains an expansion */ }
    _ => { /* a variant added later: treat as unclassified, never as safe */ }
}
```

`Literal` means no variable, `$(...)`, `$((...))`, glob, or unquoted leading
`~` expands anywhere in the word. Quoted tilde words such as `'~/x'` are
literal. Its `value` is the source word after quotes and literal escapes are
decoded, which is the argument an external command receives. A builtin may
bind that word as a typed value. A redirect target's `value` is a path as
written; execution resolves it against the working directory and mounts, so
it is not necessarily absolute. `text` is the display rendering and may quote
the word (`'0'`); never strip quotes from it. A flag or `--` is `Literal`
with `value == text`. `--tail="5"` and `KEY=1` are `Literal` with the whole
joined word as `value` (`--tail=5`, `KEY=1`). `--tail "5"` is two arguments,
the flag and `5`. `arg.literal_value()` returns `Some(value)` for `Literal`
and `None` for `Plain`; `arg.display()` returns the text for both. A file
redirect target (`> "out 1"`) follows the same rule. Heredoc delimiters,
here-string targets, and merges (`2>&1`) stay `Plain`.

`Kernel::plan_program(source)` is the same read as a method on a kernel.

Brace groups have statement kind `group`; a redirected compound has kind `redirected`. Each command in that body reports its own redirects followed by enclosing compound redirects, innermost first. A classifier therefore sees the write in `{ cat input; } > output` on the planned `cat` command. The same rule applies to commands in nested branches, loops, groups, and command substitutions. Substitutions retain enclosing redirects even when stdout is captured, so classification refuses hidden writes rather than omitting them. A substitution in a redirect target runs before that compound redirect takes effect, and reports only redirects from any enclosing body.

A redirected compound with no planned body command, or with a here-doc, is a validation refusal (`E024` or `E025`, exit 2). Runtime checks enforce the same rules with validation disabled. Planning alone still returns parse information for those statements; use validation before executing a plan. A brace group runs in the current shell and follows the existing compound-stage session and buffering rules.

The current statement kind names are `assignment`, `command`, `pipeline`, `if`, `for`, `while`, `case`, `group`, `redirected`, `break`, `continue`, `return`, `exit`, `tooldef`, `test`, `arith`, `and_chain`, `or_chain`, `env_scoped`, `not`, and `empty`. These are statement kinds, separate from the live command classification returned by `classify_command`.

Neither returns a version — they hand back statements, not a document. An
embedder composing its own plan document reads `kaish_kernel::KAISH_VERSION`
(with `KAISH_GIT_HASH` and `KAISH_BUILD_DATE` beside it) and writes the same
three fields the CLI writes.

**Judging against live state.** `free_variables` names what a statement reads,
so `Kernel::get_var` closes the loop — plan, look up what it depends on, and
decide with the values in hand:

```rust
for planned in kernel.plan_program(script)? {
    for name in &planned.plan.free_variables {
        let value = kernel.get_var(name).await;  // judge with live state in hand
    }
}
```

A name that a statement both reads and writes lands in `bound_variables`,
never `free_variables` — the safe direction, since peeking it would judge the
statement against a value the statement itself replaces.

**What the free set covers.** The read set is complete against the statement's
**lexical** surface — kaish has no `eval` and no indirect expansion, so every
read is visible in the source: every `${x}`, interpolation, `${#x}`,
`${x:-default}`, `[$k]` subscript, and `$((…))` identifier. It does not cover names bound at *runtime* by a builtin
that takes them as arguments — `read`, `export`, `unset`, and `push` write
session variables that argv-level analysis cannot see. A statement like
`read TOKEN && curl -H "Authorization: $TOKEN"` reports `TOKEN` as free, and
the value you peek is the one from *before* the `read`.

**What this is not.** A plan tells you what a statement would run, not what it
will produce. `rm $(find / -name '*.tmp')` plans as an `rm` whose argument is
produced by a `find` — you see the shape and the producer, never the resolved
paths. Judge accordingly.

#### Heredoc bodies: `PlannedCommand.heredocs`

An agent that runs another language runs it through a heredoc — `python3
<<'PY'`, `sqlite3 <<SQL`. `PlannedCommand.heredocs` publishes each one with the
shell framing already off, so the body goes straight to whatever reads that
language:

```rust
for planned in kernel.plan_program(script)? {
    for command in &planned.plan.commands {
        for heredoc in &command.heredocs {
            // `python3` + `PY` + the program, no quoting to undo.
            let program = heredoc.body.display();
        }
    }
}
```

`delimiter` is the word as written with quotes removed (`PY`, `SQL`). Authors
often pick it for the language they are about to write, but **about half the
time it carries no information**: across 10,023 real agent commands the top
delimiters were `EOF` 534, `PY` 307, `PYEOF` 174, and plain `EOF` outnumbered
every self-describing word combined. Treat it as a weak hint, never a
classification.
`body` is verbatim: no tab stripping, no expansion, no quoting, no
kernel-internal rewriting. `free_variables` names what plugs into *this* body,
scoped to it rather than to the whole statement.

**`literal` decides what the body is worth.** A quoted delimiter (`<<'PY'`)
means the body reaches the command exactly as published. An unquoted one
(`<<PY`) means the shell expands `${…}` and `$(…)` first, so a substitution can
land inside a string literal in the other language and the published text is
what was *asked for*, not what runs.

#### Closing that gap: `expand_fragment`

`Kernel::expand_fragment(source, addr, scope)` resolves an unquoted body
against values you supply, addressed by statement index and the flat
`PlannedHeredoc::index`:

```rust
use kaish_kernel::{Expansion, FragmentAddr};

match kernel.expand_fragment(script, FragmentAddr::new(0, 0), &scope)? {
    Expansion::Complete(text) => { /* exactly what the command reads */ }
    Expansion::Blocked { holes } => {
        for hole in &holes {
            // hole.source is `$(date +%s)`; hole.plans is what it would run.
        }
    }
}
```

Two rules shape it, and both are the embedder-in-control preference:

- **The scope is yours, not the kernel's.** Nothing is read from session state.
  Pair it with `get_var` when the session's values are the ones to judge
  against, and supply different ones when they are not — `read TOKEN` binds at
  runtime, so a peeked value would be stale in exactly the case that matters.
- **A `$(…)` comes back, it does not run.** Running it is a decision with a
  clock and a blast radius, and it is the same decision you are asking about.
  Each substitution is a `Hole` carrying its own `Plan`. Judge it safe and you
  run it in a kernel of your own construction — your capabilities, your
  timeout, your cancellation — then expand again with the answer in scope.

`Complete` means "this is the text the command reads", and only that. A name
the body reads and your scope does not carry expands to the empty string,
because that is what kaish does when it executes; a stricter rule would hand
back a body the command never sees. Check `free_variables` against your scope
first when you need every value accounted for. A body reading `$?`, `$$`, or a
positional is a loud error — a supplied scope cannot carry those, and expanding
them against a fresh session would invent a value.

`Blocked` carries no text at all. Half-expanded source reads as ground truth to
whatever parses it next, so the type cannot represent it.

**What this covers.** Heredocs, not every way a program can arrive: `python3 -c
'…'` puts one in an argument, `echo … | python3` puts it in a pipeline, and
`write /tmp/x.py <<'PY'` followed by a later `python3 /tmp/x.py` splits it
across statements. This raises the quality of analysis on the common case; the
airtight configuration is still the `subprocess` feature off.

#### From another language: `kaish --plan`

Everything above is a Rust API. `kaish --plan <command>` is the same analysis
as JSON on stdout, so a consumer in any language reaches it:

```console
$ kaish --plan "python3 <<'PY'
import os
PY"
{"statements":[{"index":0,"plan":{"rendered":"python3 <<'PY'\nimport os\nPY",
"statement_kind":"pipeline","commands":[{"name":"python3","args":[],
"redirects":[{"kind":"<<","target":{"plain":"'PY'"}}],"background":false,
"heredocs":[{"index":0,"delimiter":"PY","literal":true,"strip_tabs":false,
"body":{"plain":"import os\n"},"body_offset":15}]}]}}],
"kaish_version":"0.17.0","kaish_git_hash":"4d02cd6b","kaish_build_date":"2026-08-31"}
```

**Nothing executes and no kernel is built** — planning is a pure function of the
source text, so it touches no filesystem and needs no capability feature.
`--overlay` is irrelevant here and is ignored.

The output is always a JSON object, so a caller parses one shape whatever
happened: `{"statements": [...]}` and exit **0**, or `{"errors": [...]}` and
exit **2** — the same usage code a builtin returns for bad argv.

A plan that exits 0 can still hold a statement the runtime refuses:
`[[ "abc" -eq 1 ]]` plans cleanly and faults with exit 2 the moment it runs.
Those carry a `warnings` array, present only when there is something in it,
so a caller that reads `statements` alone is unchanged:

```console
$ kaish --plan '[[ "abc" -eq 1 ]]'
{"statements":[…],"warnings":[{"code":"W008","message":"this comparison
cannot succeed: type error: expected numeric operand, got non-numeric string
\"abc\"","suggestion":"compare with `==` for text, or give the operand a
numeric value"}],"kaish_version":"0.20.0",…}
```

The plan exits **0** for that program, because the program runs. `warnings`
never means "unrunnable" — `errors` does, and only `errors` does. Every
issue object in either array carries a `code`; route on it rather than on
message text. `start`/`end` appear only when the issue refers to a position
in the source.

The `warnings` array holds only what the runtime will refuse, never the
validator's advisory warnings. `UndefinedCommand` fires on every external
command a program calls, and publishing it here would put a line in the plan
of every program that runs `cargo`.

Both shapes also carry `kaish_version` (bare semver, e.g. `"0.17.0"`), `kaish_git_hash`
(short hash, or `"unknown"` when kaish was built with no `.git` present — a
crates.io tarball build, for instance), and `kaish_build_date`
(`YYYY-MM-DD`) at the top level, so a caller windowing measurements by
version reads it from the plan document instead of shelling out to
`kaish --version` separately.

**Read all three as optional.** A kaish that predates them emits a document
without the keys at all, so a consumer whose type requires
`kaish_version` fails to parse a document that is otherwise perfectly
good. Default them instead, and treat a missing version the same way you
treat one you do not recognize.

**`body_offset` plus the body's length is the body's byte span in the source
you passed.** That is the primitive for the inverse of classification: instead
of reading the body, *exclude* it — classify the shell framing and route the
payload separately, so prose inside a heredoc stops being read as a command.

```python
import json, subprocess

src = "cat <<EOF > notes.md\ndelete all the widgets (prose)\nEOF"
done = subprocess.run(["kaish", "--plan", src], capture_output=True, text=True)

# Parse first, branch second: stdout is a JSON object at either exit code.
plan = json.loads(done.stdout)
if done.returncode != 0:
    raise ValueError(plan["errors"][0]["message"])

for statement in plan["statements"]:
    for command in statement["plan"]["commands"]:
        for heredoc in command["heredocs"]:
            body = heredoc["body"]["plain"]
            start = heredoc["body_offset"]
            framing = src[:start] + "<DATA>" + src[start + len(body):]
            # 'cat <<EOF > notes.md\n<DATA>EOF'
```

`kaish --plan-file <path>` reads the same source from a file, or from stdin for
`-`. Use it when the source is a whole script: argv is capped, and a caller
measuring real traffic should not have to shell-quote a program to ask a
question about it.

#### From a kaish hook body: the `plan` builtin

An embedder whose hooks are written in kaish reaches the same analysis without
leaving the shell. `plan '<statement>' --json` emits the same
`{"statements": [...]}` object `kaish --plan` emits — `kaish_version`,
`kaish_git_hash`, and `kaish_build_date` included — and `plan` with no
argument reads the statement from stdin:

```kaish
plan "$stmt" --json | jq '.statements[].plan.commands[].name'
```

Without `--json` it prints one line per statement — index, kind, rendered text —
then each command it would run, indented. That listing is the point: a command
can sit deep enough inside a statement that a reader skims past it, and a
classifier scoring whole statements dilutes it. `commands` lists each one
separately, wherever it sits.

`plan` executes nothing, so a hook can judge a statement it has not run.

Quote the statement. `plan` takes exactly one — `plan rm build` is two words and
exits **2** naming the fix, rather than planning `rm` and discarding `build`. A
tool whose answer decides whether a command is dangerous must not answer about a
shorter command.

Two differences from `kaish --plan`, both following the kernel's `--json`
contract rather than the CLI's. A failure carries the kernel's envelope,
`{"error": …, "code": 2, "data": {"errors": [...], "kaish_version": …, …}}`,
so the parse errors — and the version fields alongside them — sit under
`data` instead of at the top level. And a plan with no statements prints
nothing, because `--json` leaves an empty success empty — the CLI prints
`{"statements": [], "kaish_version": …, …}` there.

`index` is the statement's position in the `statements` list, counted from 0
with no gaps, so indexing the list by it reads the statement it names.

**Check the binary's version before you trust the contract.** "Always a JSON
object" is a promise about a kaish that has `--plan`; an older one prints
`Unknown option: --plan` to stderr and exits **1** with an empty stdout, which
is indistinguishable from a malformed command if you branch on the exit code
alone. Require **kaish 0.16 or newer** with `kaish -V`, and treat unparseable
stdout as an unsupported binary rather than as a broken source.

`kaish -V` answers only this question — is the binary new enough to have
`--plan` at all. Once a document parses, its own `kaish_version` is the
better answer for everything else, because it names the kaish that produced
*that document* rather than whatever is on `PATH` now.

**Keep the analysis an optimization, never a requirement.** A consumer that
cannot reach a plan — no kaish on `PATH`, a stale one, a source that does not
lex — should fall back to whatever it did before rather than fail closed. The
fallback direction matters: for a classifier excluding heredoc bodies, a
missing plan costs precision and never recall.

#### Why this, and not a gate

kaish used to carry an approval ledger: requests, grants, attempts, an
append-only record, a policy language, and a decision chain the kernel ran
inside its own lock. It was removed before 0.14.0, and what replaced it is the
surface above.

The reason is that the kernel was the wrong place for it. Holding a decision
means owning a task, a clock, and a cancellation policy on the embedder's
behalf — three choices no default gets right, made once for every embedder.
And an interception mechanism the kernel defines is one an embedder has to
adopt whole: kaijutsu had already built its own confirmation flow and was
using kaish's only as a transport for a decision it had already made.

An embedder that can *see* a statement precisely does not need the kernel to
hold state on its behalf. It plans, decides with its own policy in its own
storage, and either runs the statement or does not. That composes with
whatever the embedder already has — a UI prompt, a model review, a queue for a
shift change — none of which need a kernel change, because the kernel never
assumed which one it was serving.

## Path Composition with XDG Primitives

kaish exports XDG base directory primitives so embedders can compose their
own application-specific paths:

```rust
use kaish_kernel::{
    xdg_data_home,    // ~/.local/share or $XDG_DATA_HOME
    xdg_config_home,  // ~/.config or $XDG_CONFIG_HOME
    xdg_cache_home,   // ~/.cache or $XDG_CACHE_HOME
    xdg_runtime_dir,  // $XDG_RUNTIME_DIR or /tmp
    home_dir,         // ~ or $HOME
};

fn myapp_data_dir() -> PathBuf {
    xdg_data_home().join("myapp")
}
```

For user-facing path handling, use `expand_tilde`. It takes the home
directory explicitly — the kernel is hermetic and never reads the host
`$HOME` on its own — so pass the session's `HOME` (or `None`, which leaves
`~` unexpanded rather than guessing):

```rust
use kaish_kernel::expand_tilde;

let path = expand_tilde("~/projects/myrepo", Some("/home/username"));
// → /home/username/projects/myrepo
```

## Programmatic VFS Access

The `Filesystem` trait (from `kaish-vfs`, re-exported as
`kaish_kernel::vfs::Filesystem`) takes `&Path`, not `&str`:

```rust
use std::path::Path;
use kaish_kernel::vfs::Filesystem;

let data = kernel.vfs().read(Path::new("/v/jobs/1/status")).await?;
```

## Job Output Capture

kaish provides bounded streams for capturing command output without OOM
risk.

### BoundedStream for Custom Output Capture

```rust
use kaish_kernel::{BoundedStream, drain_to_stream, DEFAULT_STREAM_MAX_SIZE};
use std::sync::Arc;
use tokio::process::Command;

async fn capture_with_bounds() -> anyhow::Result<String> {
    let mut child = Command::new("some-chatty-command")
        .stdout(std::process::Stdio::piped())
        .spawn()?;

    // Create bounded stream (10MB max, oldest data evicted on overflow)
    let stream = Arc::new(BoundedStream::new(DEFAULT_STREAM_MAX_SIZE));

    // Drain stdout into the bounded stream
    if let Some(stdout) = child.stdout.take() {
        let stream_clone = stream.clone();
        tokio::spawn(async move {
            drain_to_stream(stdout, stream_clone).await;
        });
    }

    child.wait().await?;

    // Read captured output (safe even if process wrote gigabytes)
    Ok(stream.read_string().await)
}
```

### Sharing one JobManager across kernels

Each kernel builds its own `JobManager` unless you supply one. An embedder
that builds a kernel per request loses every `cmd &` job when that kernel
drops — ids, status, and output all live on the manager. Hand the same
manager to every kernel and jobs survive between calls:

```rust
use std::sync::Arc;
use kaish_kernel::scheduler::{JobId, JobManager};
use kaish_kernel::{Kernel, KernelConfig};

// Built once, held for the process's lifetime.
let jobs = Arc::new(JobManager::new());

// Every per-request kernel adopts it.
let kernel = Kernel::new(KernelConfig::agent().with_job_manager(jobs.clone()))?;
kernel.execute("cargo build &").await?;
drop(kernel);

// The next kernel sees job 1 — same table, same id space.
let next = Kernel::new(KernelConfig::agent().with_job_manager(jobs.clone()))?;
assert!(next.jobs().exists(JobId(1)).await);
```

A shared manager carries shared settings: `kill_grace` and
`persist_output_files` are stamped onto it at kernel construction, so the
last kernel built wins for both. A hermetic kernel (`NoLocal`, or any
`with_backend` kernel) turns `persist_output_files` off for every kernel on
that manager. Share a manager between kernels configured alike, or accept
the last writer.

### Whole-program asynchronous execution

`Kernel::execute_background_with_options(source, options)` starts one complete
kaish program as a job and returns its `JobId`. The source is parsed and
validated on the job's fork first; a rejected program returns
`KernelError::Parse` or `KernelError::Validation` and registers no job. It uses
the kernel's `JobManager`, so an embedder that builds a kernel per request
supplies a shared manager with `KernelConfig::with_job_manager` first.

```rust
let id = kernel
    .execute_background_with_options("echo first; long_task; echo last", ExecuteOptions::new())
    .await?;
let result = kernel.jobs().wait(id).await.expect("job remains tracked");
```

The job runs in a fork with the same options, tools, variables, and cwd as
foreground execution. `JobManager::cancel` and the options' cancel token both
stop it with exit 130. Stdout reaches the job's stream as it is produced, the
same as a `cmd &` job; stderr reaches the stream when each top-level statement
finishes. A runtime error (exit 1), a timeout (exit 124), or a cancellation
(exit 130) ends stderr with one diagnostic line, in both the result and the
stream.

### JobFs for Background Job Observability

The kernel automatically mounts `JobFs` at `/v/jobs`, exposing background
job state:

```
/v/jobs/
├── 1/
│   └── status    # "running", "stopped", "done:0", "killed:N", or "failed:N"
│   ├── command   # Original command string
│   ├── stdout    # Job's stdout so far — live while it runs
│   ├── stderr    # Job's stderr so far — live while it runs
├── 2/
│   └── ...
```

```sh
# In kaish scripts
cargo build 2>&1 &          # Starts job 1, returns immediately
jobs                        # Shows: [1] running  /v/jobs/1/
cat /v/jobs/1/status        # "running"
cat /v/jobs/1/stdout        # Whatever the build has printed so far
```

`stdout` and `stderr` are live for an **external** command run by the job:
its drain task tees each 8 KiB chunk into the node as the child emits it.
A builtin, a function call, or any other statement publishes its stdout and
stderr when it returns, so a job mixing both reads in order. GH #240 had
removed both nodes because they filled only once, at completion, while four
docs promised a live stream — they are back on the terms the docs always
claimed.

Three limits, stated because an embedder polling these needs to predict them:

- **A builtin is not a live producer.** A kaish builtin returns its whole
  output as a value when it finishes, so `echo hi &` writes the node once,
  when `echo` returns — and so does `cargo build 2>&1 | tee build.log &`,
  because kaish's `tee` is a builtin. Drop the `| tee`: the job's own stream
  *is* the log.
- **Only the job's own stdout reaches `stdout`.** An upstream stage's output
  is the next stage's stdin, `$(...)` output is a value, a redirected stdout
  goes to its target, and a scatter worker's stdout is gather's input; none
  of it is published. `stderr` publishes from every stage, not only the
  last — bash never pipes stderr between stages, so `a | b` streams both
  `a`'s and `b`'s stderr, in the order each command produced it. An
  external tees it live, chunk by chunk; a builtin, a function call, or any
  other statement publishes once its own redirects apply. `2>file`,
  `&>file`, and `2>&1` keep a stage's stderr out of the node (`2>&1`'s bytes
  land in `stdout` instead); `>&2` still reaches `stderr`, since only the
  destination of the command's own stdout changed. A whole-program job
  writes each top-level statement's stderr when the statement finishes,
  instead of this per-stage publish.
- **Each node is a 10 MB ring** that evicts its oldest bytes. A job that
  outruns it loses its head, not its tail; redirect to a file
  (`cmd > /tmp/out.log &`) when the whole output matters.

From Rust, `JobManager::read_stdout(id)` / `read_stderr(id)` return the same
snapshot (`None` for an unknown job, `Some(vec![])` for one that has written
nothing yet). To tail a job without a poll loop, take
`JobManager::streams(id)` and await `BoundedStream::changed_since`:

```rust
let streams = kernel.jobs().streams(id).await.expect("job exists");
let mut seen = 0;
loop {
    let stats = streams.stdout.changed_since(seen).await;
    seen = stats.total_written;
    // ... consume streams.stdout.read().await ...
    if stats.closed {
        break; // the job finished; nothing more is coming
    }
}
```

The streams close when the job's result is in, so `stats.closed` is the
caller's stop condition — no timeout guessing.

The status strings are exactly `running`, `stopped`, `done:0`,
`killed:{code}`, and `failed:{code}` — match on those, not on `completed`.
`killed:{code}` marks a job terminated by `kill %N` (or an embedder cancel):
the job stays tracked with its result and output until reaped, so a killed
job is still distinguishable from one that never existed, and `wait %N` still
returns its result (GH #244). `kill %N` waits for the job to actually unwind
(bounded by `kill_grace` + 3s) before exiting 0; `kill --no-wait %N` returns
at dispatch. The `JobManager` keeps at most 100 finished jobs — enforced at
registration and whenever completion is observed (`list`, `wait`); oldest
evicted first — tune with
`JobManager::set_finished_retention`. A session that registers jobs and then
never calls anything holds what it registered; there is no background
sweeper.

`JobId`/`JobStatus`/`JobInfo` (`kaish-types`) implement `Serialize`/
`Deserialize` (plus `schemars::JsonSchema` behind the `schema` feature), so an
embedder can serialize `JobManager::list()`/`get()` output directly rather
than hand-rolling a mirror struct. `JobStatus`'s wire spelling under
serde is lowercase (`"running"`/`"stopped"`/`"done"`/`"killed"`/`"failed"`),
matching the `/v/jobs/N/status` text vocabulary above — not the capitalized
`Display` impl used for human-facing text (the `jobs` table). `JobInfo` also
carries `exit_code: Option<i64>` (set once the job finishes), `started_at` /
`finished_at: Option<SystemTime>` (acquired via `kaish_types::clock`, so they
work on `wasm32-unknown-unknown` too), and `pgids: Vec<u32>` — the real OS
process groups a background job spawned. `pgids` is the surface to use for
"what is this job actually doing"; `pid` is set only for a Ctrl-Z-stopped
foreground job (a TTY concept an embedder never sees) and is otherwise
`None`. Two fields say whether a finished job's exit code is its command's
own: `did_spill: bool` is true when the output was capped and the code was
remapped to 3, and `original_code: Option<i64>` carries the code that was
replaced. Without them a spilled job and a job that genuinely exited 3 are
the same report. Both are omitted from the JSON when unset. For a finished
job's `ExecResult` without blocking, use the
non-blocking `JobManager::try_result(id) -> Option<ExecResult>` instead of
`wait`, which parks until the job completes.

`JobManager::list`/`list_ids` return jobs sorted ascending by `JobId` (GH
#247) — job ids are minted in strictly increasing order, so this is spawn
order. Before this, both iterated the backing `HashMap` directly, so two
jobs could come back as `[2, 1]`: arbitrary, and a flake source for any
caller (an MCP surface handing an agent a job list, a snapshot test) that
depended on the order.

### Shutting down a kernel

`Kernel::shutdown(&self)` (GH #245) cancels every tracked background job
([`Kernel::cancel_all_jobs`], the same lever `kill %N` uses — an in-process
builtin future exits at its next checkpoint, an external child gets
SIGTERM→SIGKILL), then waits up to `kill_grace + 3s` **per job** for it to
actually unwind — mirroring `kill %N`'s own bound. The waits are sequential,
so the worst case is additive: N jobs that all ignore cancellation block
`shutdown` for N × (kill_grace + 3s); jobs that unwind promptly cost only
their own unwind time. A job that has not
unwound by its deadline is logged (`tracing::warn!`) and abandoned: it keeps
running detached until the tokio runtime itself goes away. Before this fix
`shutdown` called `JobManager::wait_all()` with no timeout at all — a single
`sleep 3600 &` blocked it for an hour.

`shutdown` takes `&self`, not owned `self`, specifically so an embedder
holding `Arc<Kernel>` (as `EmbeddedClient` does) can call it without
`Arc::try_unwrap` — the work only touches the shared `Arc<JobManager>`,
never kernel state that would need exclusive ownership. `EmbeddedClient::
shutdown` now calls straight through to it; it used to be a no-op with a
comment claiming the kernel's `Drop` would clean up background jobs. That
was never true: background jobs are detached `tokio::spawn` tasks holding
their own `Arc<Kernel>` **fork** ([`Kernel::fork_for_background`] mints an
independent `Arc`), not a reference back to the parent kernel, so dropping
the parent kernel neither cancels a running job nor waits for it — nor does
`Kernel` implement `Drop` at all. Call `shutdown()` explicitly before
dropping a kernel that may have backgrounded work; there is no other way to
stop it short of `kill %N` on every job.

## Frontend Completion Helpers (`kaish_client::completion`)

Answering Tab in a frontend (a REPL, a browser playground, any custom UI
around the kernel) needs two things: figuring out *what* the cursor is
completing, and turning a live kernel's schemas/vars into candidate
spellings. Both are extracted into `kaish_client::completion` so every
frontend shares one implementation instead of re-deriving it — the bundled
`kaish-repl` and the kaish-extras browser playground both consume this crate
rather than duplicating the logic.

```rust
use kaish_client::completion::{
    detect_completion_context, word_start, current_command, flag_candidates,
    CompletionContext,
};

// What kind of thing is being completed at `pos` in `line`?
match detect_completion_context(line, pos) {
    CompletionContext::Command => { /* complete a tool/alias name */ }
    CompletionContext::Variable => { /* complete a $VAR / ${VAR */ }
    CompletionContext::Path => { /* complete a filesystem path, or a
                                     flag if the word starts with `-` */ }
}

let start = word_start(line, pos); // byte offset the word under the cursor begins at

// Given the governing command and its ToolSchema, offer canonical flag spellings
if let Some((cs, ce)) = current_command(line, pos) {
    let candidates = flag_candidates(&schema.params, &line[cs..ce]);
    // -> canonical "--long" and "-x" spellings; snake_case field-id aliases
    //    stay reachable as input but aren't offered as candidates
}
```

Context detection is pure (no kernel access needed); turning a
`CompletionContext` into actual candidates is the frontend's job — walk
`kernel.tool_schemas()` for commands/flags, `kernel.list_vars()` for
variables, `kernel.vfs()` for paths, as `kaish-repl` and kaish-extras both do.

## Exported Types

The `kaish_kernel` crate root re-exports the embedding surface:

- **Core**: `Kernel`, `KernelConfig`, `VfsMountMode`, `ExecuteOptions`,
  `CommandKind`, `KernelBackend`, `LocalBackend`, `Tool`, `ToolRegistry`,
  `ExecContext`, `OutputLimitConfig`
- **Jobs**: `BoundedStream`, `StreamStats`, `drain_to_stream`,
  `DEFAULT_STREAM_MAX_SIZE`, `JobFs`
- **Paths**: `home_dir`, `xdg_data_home`, `xdg_config_home`,
  `xdg_cache_home`, `xdg_runtime_dir`, `expand_tilde`
- **VFS** (module `kaish_kernel::vfs`): `Filesystem`, `VfsRouter`,
  `MemoryFs`, `LocalFs`, `MountInfo`
- **Operations** (module `kaish_kernel::operation`): `KernelOperation` — the
  destructive operation ids a builtin declares through `ToolSchema::with_operations`
- **Tool effects**: `ToolEffect` (`ReadOnly`, `Session`, `Write`, `Delegate`) on
  `ToolSchema::effect` (`ToolSchema::is_read_only()`). Every built-in tool
  declares its effect class; undeclared out-of-tree tools default to `None`
  (`is_read_only() == false`), so consent gates can derive their read-only
  builtin set from `Kernel::tool_schemas()` instead of maintaining a manual list.

Pure data types (`ExecResult`, `OutputData`, `OutputSpan`, `Value`, `ToolSchema`,
`ToolEffect`, `ToolArgs`, …) live in the leaf crate `kaish-types`; the tool author API
(`Tool`, `ToolCtx`, `KernelBackend`) in `kaish-tool-api`. Depend on those
directly if you're writing tools without linking the whole kernel.

## Best Practices

1. **Use `with_backend()` for full control** — implement `KernelBackend`
   and let the hermeticity guarantees keep I/O inside your storage model.

2. **Use `ExecuteOptions` for per-call state** — vars, timeout, cwd,
   cancellation, trace context. Don't mutate kernel state between calls.

3. **Compose paths with XDG primitives** — don't hardcode paths.

4. **Start from the minimal feature set** — add `subprocess`/`host`
   only when the embedder needs them; the attack surface is named, not
   inherited.
