# Changelog

All notable changes to **kaish** (会sh) are documented here.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

While kaish is pre-1.0, minor (`0.X.0`) releases may carry breaking changes;
breaking entries are marked **BREAKING**.

## [Unreleased]

### Added

- **`kaish_kernel::format_source` produces copyable command text.** It breaks outer command lists at `;`, `&&`, `||`, and `|`, preserves quoted text and comments, and checks that the formatted source parses to the same program.
- **`ExecContext` gains `read_file_text`, `read_file_bytes`, `read_operand_text`, and `read_operand_bytes`.** A custom tool can read a file operand or stdin with the UTF-8 check and messages the builtins use.

### Changed

- **BREAKING:** **`validator::build_tool_args_for_validation` returns a `Result`.** It binds with the same code as execution. When execution would refuse the words, such as a computed subcommand name, the validator reports a warning with that message.

### Fixed

- **`kaish-clear` no longer panics inside a loop or under a per-call variable overlay.** It replaced the scope with a one-frame scope, and the frame's owner then popped the root.
- **Newlines after `&&`, `||`, and `|` continue the command.** Blank lines and comments can precede the next operand. A missing operand raises a parse error, and the interactive shell waits for continued input.
- **`sleep` refuses `inf`, `NaN`, and out-of-range durations with exit 2.** They panicked. `sleep` now shares the `timeout` parser, so `sleep 500ms` works, `sleep 010` is refused, and `timeout` and `scatter --timeout` accept `1d`.
- **A list, record, or null path operand is an error.** `rm $null` removed a file named `null`, `cd $list` went to `$HOME`, and `uniq` read stdin. No operand is touched when one is refused. A numeric path such as `0.10` keeps its spelling.
- **`kaish-output-limit` and `set -o output-limit=` refuse a size that overflows.** `18446744073709551615K` wrapped to a different limit. A leading zero is refused too, and a zero limit prints as `0`, not `0M`.
- **`ps` refuses operands and invalid process IDs.** `ps pid=1` and `ps -p abc` listed every process as if the filter had matched. Use `ps -a -p 1` or `ps -a -u root`.
- **`grep --binary` refuses an unknown mode.** It fell back to `quit`. The modes are `quit`, `none`, `text`, and `without-match`.
- **`kaish -c` and script files stop quietly when the reader of their output closes.** `kaish -c 'cat big' | head -1` panicked; it now exits 141. Any other write error, such as a full disk, is reported with exit 1.
- **Binary input exits with one code whether it comes from a file or stdin.** `awk`, `cut`, `head`, `sed`, `tac`, `tail`, and `uniq` exited 1 for a file and 2 for stdin. They exit 1 for both.
- **`checksum -c` exits 2 when it cannot read the list.** Exit 1 now means only that a hash did not match.
- **`scatter` and `gather` flags use every value they are given.** `--limit 1.0` and `--limit $1` ran with the default limit. `$1`, `$#`, and `$?` now work, and an invalid limit is an error.
- **A function named like a builtin is not checked as the builtin.** After `sed() { echo mine; }`, `sed zzz` failed validation with a sed error although the function would run.

## [0.20.0] - 2026-12-01

### Added

- **`CommandDispatcher` gains defaulted `snapshot_user_tools` and `restore_user_tools` methods.** Custom dispatchers stay source-compatible while `Kernel` uses them so function definitions in the last stage of a pipeline write back to the caller.
- **BREAKING:** for struct-literal `ExecuteOptions` callers, **added `ExecuteOptions::invocation` and `with_invocation`**. Propagates a typed embedder value via `kaish_kernel::current_invocation::<T>()` across foreground commands, pipelines, scatter workers, and `&` jobs without requiring tracing.
- **`&` job lifetimes are exposed on `ExecResult` and `JobManager`.** `ExecResult::background_jobs` lists every spawned `JobId` in spawn order. `JobManager::wait_jobs` and `JobManager::invocation::<T>` let embedders await completion and attribute delayed writes.
- **`KernelBackend::read_with_purpose` tags file reads with `ReadPurpose`.** Backends can distinguish explicit content reads (`Content`) from mutation prep (`Edit`), script loading (`Script`), and kernel plumbing (`Internal`) while existing `read` implementations stay compatible.
- **Builtins declare their side-effect class via `ToolSchema::effect`.** `ToolEffect` (`read_only`, `session`, `write`, `delegate`) and `ToolSchema::is_read_only()` let embedder gates derive read-only builtins from `Kernel::tool_schemas()`. Undeclared tools default to `None`.
- **`kaish --validate` checks scripts from the CLI without executing.** Supports `<path>`, `-` for stdin, `-e`/`--expr <command>`, `-q`/`--quiet`, and `-w`/`--warnings`, exiting `0` when valid, `1` on validation errors, and `2` on parse, usage, or file-read errors.
- **`ToolArgs::post_double_dash_start` and `ExecContext::positional_paths` support `--` handling.** Tool authors can tell operands after `--` from earlier ones, and read positional paths with raw source spellings preserved.
- **`help` overview points to the `kaish-validate` builtin.** The top-level help page now shows `kaish-validate script.kai` and `kaish-validate -e '…'` so users and agents can discover script validation without running commands.

### Changed

- **BREAKING:** **`ExecuteOptions` is now `#[non_exhaustive]`.** Build it with `ExecuteOptions::new()` and the `with_*` builders. New per-call options can then land in later releases without breaking callers again.
- **BREAKING:** **bare `echo` and `echo ""` now print a newline, matching GNU and POSIX.** Earlier releases printed nothing, so scripts lost blank lines and `echo "" | wc -c` reported `0`. `echo -n` still prints no newline.
- **BREAKING:** **`sort -k` refuses the `M`, `h`, `d`, `i`, and `R` key modifiers.** Earlier releases accepted them, sorted as text, and exited 0; such scripts now exit 2. The error names the modifier and lists the supported ones: `b`, `f`, `n`, `r`, and `V`.

### Fixed

- **`cp` under `set -o trash` snapshots the target of a destination symlink.** `cp new.txt link` writes through `link`, and earlier releases skipped the snapshot, so `kaish-trash` could not restore the overwritten target file.
- **`mv` checks trash snapshots before overwriting and propagates unlink failures.** A destination changed since the snapshot now fails loud. A failed unlink no longer lets the cross-mount fallback write through a surviving destination symlink.
- **`NAME=-value` names the fix in its parse error.** `CFLAGS=-O2`, `export CFLAGS=-O2`, and `local X=-n` now report that a value starting with `-` must be quoted, and suggest `CFLAGS="-O2"`.
- **`kaish --validate` reports parse errors as `line:col` with a source snippet.** Earlier output showed a raw byte range such as `at 5..7`, unlike the format that `-c` and validation errors use.
- **`cp` and `mv` now snapshot into-directory and recursive overwrites under `set -o trash`.** `cp SRC DIR/`, `cp -r SRC/ DST/`, and `mv SRC DIR/` enumerate and snapshot every clobbered destination file (with CAS on `cp` children), while `-n` skips snapshotting untouched targets.
- **Empty shell assignments, CRLF-safe `PatchOp` line edits, and lossless relative VFS routing.** `VAR=`, `local VAR=`, and `export VAR=` now assign empty strings, `PatchOp::{InsertLine, DeleteLine, ReplaceLine}` preserve CRLF and missing trailing newlines, and `VfsRouter::mount_of` preserves non-UTF-8 relative paths below mounts.
- **Builtin fidelity improvements across `ls`, `head`, `tail`, `sort`, `sed`, and `date`.** End-of-options `--` now protects negative filenames like `-1`, `sort` supports multiple `-k` keys, `.C` char offsets, `-k2,1`, and `b`/`f`/`V` modifiers, `sed` preserves non-quiet auto-print on `p`/`s///p` and empty `//` regex reuse, and `date -d` accepts spaced `±` operators.
- **BREAKING:** **merged redirects preserve recorded write order.** This changes captured bytes that 0.18.0 described as unchanged. `2>&1`, `1>&2`, and `&>` now interleave captured stdout and stderr in `StreamOrder`, matching bash on loops, functions, and external commands while falling back after spills or overflow.
- **VFS walker, globstar matching, and `JobFs` range reads close dormant edge cases.** `FileWalker` with `follow_symlinks: true` (an embedder option; no builtin sets it) descends symlinked directories with cycle checks, `GlobPath` memoizes repeated `**` backtracking, and `JobFs::read_range` slices directly.
- **macOS builds with `os-integration` now compile cleanly.** `SystemTrash` now gates `trash::os_limited` methods on platforms where the `trash` crate provides them, keeping `trash` and `trash_bytes` working on macOS while returning a clear error for listing and restore.
- **Dropped `$(…)` futures, last-stage functions, and stage-0 panics preserve session state.** Command substitutions now restore `scope` and `user_tools` via a drop guard, last pipeline stages write back defined functions, and stage-0 panics rescue moved stdin.
- **REPL background job notices print to stderr, and `LocalFs` stops doubling directory errors.** `notify_finished_jobs` now writes `[N] Status cmd` to stderr instead of stdout, and `LocalFs::replace` no longer repeats `is a directory`.
- **`find` emits the root directory and handles future mtimes like GNU `find`.** Directory walks now evaluate the start operand at depth 0 when `-mindepth` is 0, and future timestamps match `-mtime -N` (including `-0`) instead of age 0.
- **Numeric literal fidelity holds for positional paths, `printf`, and single-value space-form flags.** `cat 0.10`, `head -3 0.10`, `ls -1 0.10`, `printf %s -0`, and `--flag 0.10` / `-v a=0.10` preserve raw source spellings without stale `named_raw` leaks.
- **Duration parsing rejects leading zeros and `timeout 0` no longer races.** `timeout` and `scatter --timeout` refuse `010` or `010ms` with exit 2, and `timeout 0` returns exit 124 immediately without spawning the inner command.
- **Ten read-only builtins no longer re-glob quoted operands.** `cat`, `head`, `tail`, `wc`, `ls`, `file`, `tac`, `xxd`, `base64`, and `checksum` now treat operands as literal paths, leaving unquoted glob expansion to the kernel.
- **`OutputNode::estimated_byte_size` now matches `write_canonical` across leaves.** Text-only leaves count and write `text`, while named leaves count and write `name` so spill estimation agrees with the brace writer.
- **Multi-file `cut` and `sort` no longer merge unterminated lines.** Both builtins now separate non-empty unterminated files with a newline boundary so the final line of file one never concatenates onto file two.
- **External commands with redirected stdout still tee stderr to job streams.** `spawn` now fetches job streams whenever either stdout or stderr streaming is active, keeping `/v/jobs/{id}/stderr` populated when stdout is redirected.
- **Execute-path stack usage drops by more than half.** Splitting and boxing hot execute-path futures cuts per-`$()`-level native stack from 63 KiB to 26 KiB in dev builds, in this workspace's `opt-level = 1` dev profile. Embedder debug builds still need `RECOMMENDED_STACK_SIZE` (12 MiB).
- **`--json` serializes typed `.data` before `OutputData`.** `seq 1 3 --json` now emits `[1,2,3]` instead of `["1","2","3"]`, and embedder tools returning both `.output` and `.data` surface `.data`; `rich_json` still wins first.
- **A spilled result drops its typed `.data` and `.output` trees.** `.out` holds only the truncation summary, so `--json` and `$(…)` cannot read the capped payload. Spills keep pre-formatted `.out` text such as `ls -lR` columns and `grep` prefixes.
- Reject unsupported parameter expansions before making a plan or running the program. Diagnostics name prefix removal, suffix removal, or pattern replacement and show a `sed` example instead of treating the expansion as a variable name.
- **`awk` reads every file operand.** It read only the first and silently ignored the rest. `FILENAME` and `FNR` now follow each file, `NR` counts across files, and a program of only `BEGIN` rules no longer waits on stdin.
- **`awk` refuses `ENVIRON`, `ARGV`, `ARGC`, `SUBSEP`, `CONVFMT`, and `OFMT` by name.** They read as empty and exited 0. Bare `print > f` and `print | cmd` now name the replacement instead of printing a token name.
- **`timeout 5 true` runs `true`.** A command word that binds as a boolean or number exited 2 with `invalid command: Bool(true)`. A list or record names its type and the fix.

## [0.19.0] - 2026-11-10

### Changed

- **BREAKING:** for embedders, **`DirEntry` gains `links`, `blocks`,
  `owner`, and `group`**, all `Option`; `owner` and `group` are the new
  `AccountId`, exported by `kaish_vfs`. A struct literal must set them; the
  constructors set `None`. See `docs/EMBEDDING.md`, "Reporting owners,
  links, and blocks".
- **`ls -l` prints GNU's long format**: `-rw-r--r-- 1 amy amy 6 Nov  9
  10:39 a.txt`, aligned, with a `total` line and the time in `TZ`. It was
  `name<TAB>type<TAB>size`, which models misread. A field the filesystem
  does not track prints `?`. `--json` is unchanged.
- **`ls -a` lists `.` and `..`**, as GNU does, in text and `--json`; the
  new `-A` lists hidden files without them. Plain `ls` prints a symlink's
  bare name: `name@` is GNU's `ls -F` marker, and models read it as part
  of the name.
- **`stat` prints GNU's block**: `File:`, `Size:`/`Blocks:` and type,
  `Links:`, `Access:` with mode, uid, and gid, and `Modify:`. It was one
  unlabeled row. An empty file is `regular empty file` in the text, the
  `--json` `TYPE`, and `-c %F`.
- **`date` prints GNU's default format**, `Tue Nov 14 22:13:20 UTC 2023`;
  it was `2023-11-14 22:13:20`, with no zone, so `-u` looked like local
  time. `%Z` prints the zone abbreviation (`JST`), not an offset, and
  `%10Z` pads it.
- **`TZ` reads as the C library reads it** in `date`, `ls -l`, and `stat`:
  `:/etc/localtime`, a zoneinfo path, and POSIX zones such as `UTC0` and
  `JST-9` work. A POSIX zone with daylight-saving rules exits 1 and names
  `America/New_York`.
- **A `]` glued to a word names its fix.** `ls foo].mp4` is still a parse
  error, because `]` closes a `[ ]` list or a `[[ ]]` test. The message was
  a list of every token the grammar expected; it now shows the word
  escaped and quoted: `foo\].mp4` and `"foo].mp4"`. `NAME=` and `--flag=`
  keep their prefix outside the quotes (`x="foo]"`). A `]` right after
  another (`xs=[a b]]`) is named as an extra bracket. A `]` that closes a
  test or a subscript keeps the grammar's message.

### Fixed

- **`stat -c` reads `%%` and leaves file names alone.** `stat -c '%n %%'`
  prints the name and `%`; it printed `%%`, and a name such as `a%sb` came
  out as `a2b` because the size replaced the `%s` inside it. `date` with an
  unknown or daylight-saving `TZ` exits 1, as `ls` and `stat` do; it was 2.
- **`ls -lh` rounds sizes up**, as GNU does: 1075 bytes is `1.1K`, 11776
  is `12K`, and 1048575 is `1.0M`. It rounded to nearest, so it printed
  `1.0K` and `1024K`, which disagreed with GNU.
- **`%` is a word character.** `printf %s x`, `git log --format=%cd`,
  `echo a%b`, and `echo 100%` failed with `lexer error: unexpected
  character`. `%` now lexes inside a word and before a letter, `_`, or `%`
  (`%s`); `%1` stays a job spec, a lone `%` is still an error, and
  `${x%y}` and `$((7 % 3))` are unchanged.
- **A builtin that prints a line ends it with a newline**, as `echo` does.
  `pwd`, `hostname`, `uname`, `cd -`, `mktemp`, `which`, `env`, `export`,
  `type`, `command -v`, `write`, `cmp`, `head` and `tail` on several files,
  and `kaish-trash`'s messages printed their last line without one, so the
  next command's output joined it:
  `pwd && ls -l` printed `/home/amyCargo.toml	-	1098`. `$(...)` strips the
  newline, so a captured value is unchanged.

## [0.18.1] - 2026-10-11

### Added

- **`edit` changes lines by anchor.** `edit FILE ANCHOR TEXT` replaces a
  line or an `A..B` range; `--delete`, `--after`, and `--before` delete
  and insert. Every anchor in one call refers to the file as read, and
  nothing is written unless every anchor still matches at the re-read
  just before the write; a stale anchor exits 1 naming the line's current text and `cat --hashline FILE`. New
  lines keep the file's line ending and final newline. Success prints the
  changed lines with their new anchors (a summary past 40 lines; `-q` for
  none). The write is an atomic replace. `patch` stays a faithful GNU
  `patch`. (#375)
- **`--hashline` prints line anchors.** `cat`, `head`, `tail`, and `grep`
  print each line of a named file as `LINE:HASH:TEXT`; `LINE:HASH` is the
  anchor the coming `edit` builtin takes. `grep` prefixes file names across
  several files, anchors the whole line under `-o`, and anchors `-A/-B/-C`
  context lines. Stdin, several files to `cat`/`head`/`tail`, `-c`,
  `cat -v/-E/-T/-A`, `grep -U`, `grep --encoding`, `grep -c/-l`, and other
  builtins (`ls --hashline`) exit 2 and name the form that works.
- **`--json` rows carry `hash` beside `line`** when the row is a line of
  one named file, kept byte for byte, including `grep --json` match
  records. A line `grep` decoded lossily gets no `hash`.
- **`KernelConfig::with_line_hasher`** chooses the line hash. The default
  is FNV-1a, 4 hex digits, matching kaijutsu's. `kaish_types::hashline`
  holds `LineHasher`, `fnv1a_line_hash`, and `lines`, the line split every
  anchor uses. Every builtin hashes with the kernel's hasher; a tool
  reaches it as `ToolCtx::line_hash`.
- **`Filesystem::replace` and `WriteMode::Replace`** replace a whole file
  atomically. `LocalFs` writes a temp file, syncs it, renames it over the
  target, and tries to sync the directory (a failed sync is ignored). The trait default calls `write`, which
  is atomic for `MemoryFs`. A `Filesystem` that wraps another must forward
  `replace`. `KernelBackend::patch` on the built-in backends uses it.
- **`Tool::refused_flags()`** lets a tool list flags it rejects on purpose,
  each as a `RefusedFlag` with a reason and the command to run instead. The
  default is none.

### Changed

- **`sed -i`, `patch`, and `kaish-vfs commit` replace files atomically.**
  They write a new file beside the target and rename it over the old one,
  as GNU `sed -i` does, so a crash leaves the old file or the new one,
  never a partial file. The file gets a new inode: it keeps its mode, is
  owned by the user kaish runs as, and stops sharing content with hard
  links. The directory must be writable. `>`, `tee`, and `write` still
  rewrite in place, as bash does. (#486)
- **API:** `ToolCtx` has a required `line_hash` method; the trait is
  sealed, so only the kernel implements it. `OutputFormat` has a
  `Hashline` variant, `OutputNode` a `hash` field, and `GlobalFlags` an
  `apply_hashline` method for a tool that declares `--hashline`. Only
  `cat`, `head`, `tail`, and `grep` declare it, so other tool schemas do
  not list it; elsewhere it exits 2. Clap-parsed builtins name those four;
  `edit` and `find` name the flag only.
- **API:** `KernelConfig` has a new public `line_hasher` field. Build it
  with `KernelConfig::agent()` and the other constructors plus `with_*`
  setters; a struct literal that lists every field no longer compiles.
- **A flag kaish drops on purpose names the reason and the fix.**
  `cp -p a b` prints `cp: -p is not supported: kaish cannot copy a file's
  mode, owner, or times; no builtin sets them from another file. Run
  `cp SRC DST`; the copy gets the current time.` and exits 2. Covered:
  `cp -p/-a/-f/-i`, `mv -f/-i`, `mkdir -m`, `echo -e`, `printf -v`,
  `grep -P`, `find -delete/-exec/-execdir/-ok/-okdir`. See `help limits`.

### Fixed

- `LocalBackend` and `VirtualOverlayBackend` treated a `WriteMode` they
  did not know as `Overwrite`. They now return `InvalidOperation` naming
  the mode.
- `grep` dropped a lone `\r` at the end of a file without a final newline.
  GNU grep prints it, and `cat` keeps it, so the line now ends with it.
- **`grep -U` matches across lines on every input path.** A single file
  searched without `-c`/`-o`/`-l`/`-q`/context and a pipe into a pipe were
  scanned one line at a time, so a match that spans lines was missed. Large
  input was searched in 256 KiB windows, so a match that crossed a window
  boundary was missed. `-U` now searches each input whole, in one call. A
  pattern that can match a newline (`\s`, `\W`, `[^a]`) now does so under
  `-U` on these paths too, as it already did for several files.
- Under `set -o trash`, `sed -i` and `patch` transformed a second read of
  the file, not the bytes the trash saved. A write between the two was
  replaced with no copy in the trash. They now transform the saved bytes
  and fail with "changed since" if the file no longer holds them.
- In overlay mode, a path with a symlink in it could name one file for a
  read and another for a write. A write through a link made a file that
  hid the link, a read through a link could return a copied-up file's old
  bytes or a removed file's bytes, and `ls` through a directory link
  showed removed files. Every overlay operation now follows links the way
  a real filesystem does: a write changes the link's target and the link
  stays. A link that leaves the root is refused with "path escapes root",
  as without the overlay.
- In overlay mode, `rm` of a file the overlay had already changed did not
  reach `kaish-vfs commit`. It is now a removal that commit applies.
- `kaish-vfs commit` refuses a new file whose path holds a dangling symlink
  in the target, instead of writing through the link.
- The overwrite conflict error now reads "changed since kaish read it, so
  it was not overwritten; read it again and retry". Under `set -o trash`,
  an error reading a target's metadata now fails the command instead of
  being read as a new file with nothing to snapshot.
- **An unknown-flag refusal ends its line.** Under `kaish -c`, the next
  output no longer runs onto `ls: --bogus is not supported (see `help ls`)`.
- `LocalFs::replace` set the old file's mode after writing the new bytes,
  so a 0600 file's replacement was readable at the default mode until
  then. The mode is now set first.
- `cp -n` wrote through a dangling symlink at the destination, creating the
  link's target. It now keeps any name that exists, link or not, as `mv -n`
  does, for a single file and for files inside `cp -rn`.
- `grep -cU` counted match regions, so a 3-line match printed `1`. It now
  counts every line a match covers, as `grep -c` does: `grep -cU '\s'` on 34
  lines prints `34`.
- **`ToolArgs::to_argv` renders a repeatable flag once per occurrence.** It
  emitted `--path a --path b` as one `--path=["a","b"]` token, so a clap
  `Vec` field got one wrong value. `ToolArgs.named_repeated` marks those keys.

## [0.18.0] - 2026-10-03

### Added

- **`ExecResult::stream_order()` and `ExecResult::chunks()`** record how
  stdout and stderr interleave: `OutputSpan { seq, stream, len }` runs
  numbered by a counter shared across a kernel and its forks. Statements in
  functions, loops, groups, and chains keep their order; an external
  command's chunks are ordered as kaish read them; stderr from pipeline
  stages and substitutions keeps the number it was written under; a single
  builtin is its stdout, then its stderr. Payloads and merges (`2>&1`) are
  unchanged. `scheduler::numbered_stderr_stream` creates a stderr stream
  that numbers writes in a kernel's sequence.
  `ToolResult` carries the spans, and serialized results include
  `stream_order` only when it is set.
- **Brace groups `{ a; b; }`** run a statement list in the current shell.
  Groups, `if`, `for`, `while`, and `case` accept trailing redirects, and
  planned commands report enclosing redirects so classifiers see the write.
- **Statement-level `!`** — `! cmd`, `! a | b` and `! for …; done` negate
  the whole pipeline, as in bash. A negated statement never trips `set -e`.
- **Backslash quoting outside strings** — `a\ b` is one literal word and
  `printf '<%s>\n' \( \)` passes literal parentheses. Escaped characters
  match literally in `case` and `[[ =~ ]]` patterns. An argument mixing
  escapes with unquoted globs is an error that names the quoted form.
- **`find` expressions** — AND, OR, `!`, quoted parenthesis groups, and
  ordered `-print` actions, up to 256 nodes and 64 nested groups or
  negations.
- **`cat -A`, `-v`, `-E`, `-T`**, `ls -d` (list a directory itself), and
  `grep -x` (match whole lines).
- **`jq -R`** reads each text line as a string; `-R -s` reads the whole
  input as one string. A failing line exits 1 while other lines still run.
  `-n -R` is refused with an alternative.
- **`grep -m`** is a short alias for `--max-count`, as in GNU grep.
- **`KernelBackend::walk_boundaries`** and **`WalkerFs::walk_boundaries`** —
  the mount points a recursive walk stays between. The backend default
  reports `mounts()`; the `WalkerFs` default reports none (crosses
  everything). `kaish_glob::WalkBoundaries` holds the rule, and
  `WalkOptions::cross_mounts` turns it off for one walk.
- **`set -o crossmounts`** and **`--cross-mounts`** on `grep`, `find`, `ls`,
  `tree`, and `glob` — let a recursive walk descend into other mounts.
- **`FileWalker::walk`** — returns the matches and `skipped_mounts`, the mount
  points a walk reached without entering. Those builtins name them once on
  stderr: `grep: skipped mounts /dev /v (use --cross-mounts to enter)`. The
  exit status is unchanged.
- **`command -v`, `command -V`, and `type`** — name what a command word
  runs: an alias, function, builtin, `.kai` script, or program on `PATH`.
  `command -v gcc >/dev/null || echo MISSING` now answers on a shell that
  only looks programs up. `command NAME ARGS` without `-v`/`-V` is refused
  with the fix. `CommandDispatcher::has_function` (default `false`) lets the
  builtins see functions.
- **`find -xdev`** (also `-mount`) — keeps the walk in its mount region even
  under `set -o crossmounts`. With `--cross-mounts` it is an error.
- **`Kernel::execute_background_with_options`** — run a whole program as a
  job and get its `JobId`; a program that fails to parse or validate
  registers no job. Stdout streams as the program runs; stderr reaches the
  job stream after each top-level statement.
- **`JobInfo.did_spill` / `JobInfo.original_code`** — a finished job says
  whether its exit code is its command's own. `failed:3` stays the status
  string for both a spill and a real exit 3; these fields separate them,
  in `jobs --json` too.
- **`kaish --plan` reports a `warnings` array** for a program it will still
  run. The first entry is W008, a literal operand a `[[ ]]` numeric
  comparison will refuse.
- **`Tool::execute_flow` and `ToolFlow`** — a tool that runs a user function
  for its caller (as `timeout` does) can return `ToolFlow::Exit` to end the
  script. The default wraps `execute`, so existing tools are unchanged.
  `CommandDispatcher::dispatch_flow` is the matching defaulted method.
- **`DirEntryKind::{CharDevice, BlockDevice, Fifo, Socket}`** and
  `DirEntry::is_special()` — `LocalFs` reports Unix special files as their own
  kinds. `is_file()` means a regular file, so `test -f /dev/null` is false.
  `OverlayFs` refuses to remove a lower special file with `Unsupported`.
- **`WalkOptions::yield_symlinks` and `yield_special`** — both true by
  default; a walk can leave out symlinks and special files.
- **`ToolSchema::options_end_at_operand`** — a wrapper tool reads its own
  options only up to the first operand. `ToolArgs.positional_syntax` keeps the
  operator kind of each word for the wrapped command.

### Changed

- **BREAKING: recursive walks stay in the mount they start in.** `grep -r`,
  `find`, `ls -R`, `tree`, `glob`, and bare-glob expansion (`**`) list a
  mount point they reach but do not descend into it, the reverse of GNU's
  `-xdev` opt-in: `grep -r x /` no longer searches `/v`, `/dev`, `/tmp`, or an
  embedder's mounts. Naming a mount walks it and the mounts nested in it
  (`grep -r x /v`). `--cross-mounts` on those builtins, or
  `set -o crossmounts`, crosses. A walk over `/` from an embedder whose
  writable directories are separate mounts no longer reaches them; see
  `KernelBackend::walk_boundaries`.
- **BREAKING**: `grep` without `-E` reads GNU BRE, as GNU grep does: bare
  `( ) { } | + ?` are literal (`grep 'fn consult('` works); use
  `grep -E '(a|b)'` for ERE.
- **BREAKING**: `sed` without `-E`/`-r` reads GNU BRE, as GNU sed does:
  `sed 's/fn main(/x/'` works, and `\(…\)`, `\{n\}`, `\|` are the operators.
  `awk` reads gawk's ERE, where `\(` is a literal paren.
- **BREAKING**: `--json` prints `{"code":N,"error":"..."}` for every nonzero
  formatted result, including `grep` no-match, `false`, differing `diff` or
  overlay results, and failed scatter workers. Partial results stay under
  `data` or `output`; success stays unwrapped.
- **BREAKING**: Plans report a fully literal argument or file redirect
  target as `{"literal":{"text":"…","value":"…"}}`. Read `value` for the
  argument or unresolved path, `text` for display. Expanding words stay
  `plain`. Job command strings use the plan's renderer.
- **BREAKING**: `sort < f > f` (one file as input and output) exits 1 and
  names the fix: write to a temp file, then `mv` it over `f`. `f` keeps its
  content; `kaish --plan` reports E023 when both paths are literal.
- **BREAKING**: A write to a read-only mount reports
  `ErrorKind::ReadOnlyFilesystem` instead of `PermissionDenied`. An embedder
  matching `PermissionDenied` on `/v/jobs`, `/v/bin`, or a read-only
  `LocalFs` mount must also match `ReadOnlyFilesystem`.
- **BREAKING** (`kaish-kernel`): `KernelConfig::allow_external_commands` and
  `ExecContext::allow_external_commands` are now `allow_unwrapped_commands`.
  The switch gates PATH lookup, `exec`, `spawn` and `env CMD`, never wrapped
  commands.
- **BREAKING** (`kaish-kernel`): `KernelError::Execution` is now
  `Execution { error, output }`. `output` holds what ran before the fault; a
  `KernelError::Execution(e)` pattern no longer compiles.
- **BREAKING** (`kaish-kernel`): `CommandDispatcher::eval_expr` takes
  `&mut ExecContext`. It evaluates a redirect operand on the calling
  command's context; the old `&ExecContext` was ignored.
- **BREAKING** (`kaish-tool-api`): `ToolCtx` is sealed. Tool authors receive
  a `ToolCtx` and never implement one, so no supported use changes. An
  out-of-tree implementation needs the hidden `kaish_tool_api::sealed::Sealed`
  and is unsupported.
- `Arg::ShortNamed { key, value }` is the parsed `-key=value` word. Every
  command receives it as the one word `-key=value`.
- `Kernel::execute_argv` no longer expands a leading `~` in an argv token;
  a token is literal, as it already was for globs and `$VAR`. Expand paths
  before passing them in.
- Usage errors exit 2 instead of 1 across the builtins: a missing operand,
  an unknown subcommand, a flag value the builtin cannot use. What a caller
  can fix decides the code: `rm` exits 2, `rm missing.txt` exits 1, and bad
  stdin or file content (`jq`, `base64 -d`) exits 1.
- `read` exits 1 at end of input, which ends a `while read` loop, and `glob`
  exits 1 when nothing matched; neither is a usage error.
- `grep` reserves exit 1 for "no lines matched". An invalid pattern, an
  unreadable file, or a missing pattern exits 2. `diff` argument errors exit
  2.
- A program kaish refuses (lex, parse, or validation) exits 2 from
  `kaish -c` and from a script file, as `kaish --plan` already documented.
- `kaish --plan` runs the validator. A program the kernel would reject
  reports `{"errors": [...]}` and exits 2.
- `exec` and `spawn` refuse with exit 127 when unwrapped commands are off,
  like PATH lookup and `env CMD`; they returned 1.
- A `!` glued to its operand at the start of a statement or condition is
  refused: `!true` names `! true`. `! cmd &` is refused with E022, which
  names a form that negates inside the job.
- `echo a\` with `b` at column 0 on the next line is refused as token
  pasting. It ran as two words; bash reads one word, `ab`.
- A kernel builtin dispatched with a context that is not the kernel's
  panics instead of exiting 1 with an internal message. Sealing `ToolCtx`
  makes that branch unreachable for supported use.
- `scatter` refuses its own redirects with exit 2 and names the fix: pipe the
  input in. `gather`'s `<` refusal moves from exit 1 to exit 2.
  `scatter < list | work | gather` ran with no items and exit 0.

### Deprecated

- `KernelConfig::with_allow_external_commands` — use
  `with_allow_unwrapped_commands`.

### Fixed

- `-name=value` is one word, like `--name=value`: `gcc -std=c11`,
  `pdflatex -interaction=nonstopmode`, `-Wl,-rpath=$dir`, `-I=~/inc`. Its
  value takes the substitutions and `~` that `--name=`'s takes. A `:` or
  `,` list glued to a short flag is one word: `-Wl,-rpath,/opt/lib` and
  `-F:a` reach an external command whole, and `cut -f1,3` and
  `sort -k2,2n` bind `1,3` and `2,2n` instead of reading `,3` as a file.
  `chmod +x f` and `echo ...` parse.
- `--a = b` with spaces is three words, as in bash; it was silently read
  as `--a=b`.
- `find` reports an entry or start path it cannot read or stat (`find: './d':
  permission denied`), keeps going, and exits 1. `-mtime` and `-size` are false
  for an entry with no stat data; they passed it and printed it.
- `xxd -l`, `xxd -s`, `base64 -w`, `diff -C`, and `patch -p` refuse a
  negative value, exit 2, and name the fix. A negative count wrapped to a
  huge one; `xxd -l -1` dumped the whole input. `xxd -s` has no seek from end.
- `readonly X=1` is reported as an unknown command by validation, like any
  other missing command. kaish has no `readonly` builtin, so it exits 127;
  the validator no longer treats it as known.
- `exit` inside a function or a sourced file ends the script, as in bash;
  it returned to the caller. `return` still stops at the function, `$( )`
  absorbs the exit, and a pipeline stage ends only itself.
- `break N` and `continue N` refuse a count below 1 (`break -1`, `break 0`)
  and name the fix. A negative count wrapped and left every enclosing loop.
- `rfc3339::parse` returns an error for non-ASCII input instead of
  panicking, so a malformed `JobInfo` timestamp cannot crash an embedder.
- Recursive `grep` skips devices, FIFOs, sockets, and discovered symlinks
  under `-r`; `-R` reads file symlinks but does not enter linked
  directories. Errors keep readable matches and exit 2. Recursive and
  multi-file searches read bounded chunks; `-q`, `-l`, and `-m` stop early.
- `cat`, `head`, `tail`, `tac`, `cut`, and `file` print readable files after
  an unreadable one and exit 1; `sort` exits 2. `uniq`, `base64`, and `xxd`
  refuse extra operands. `head -c` reads a byte prefix of each file.
- Lists, tables, and trees end their last text line with a newline, so
  `ls dir | wc -l` counts every row.
- `NAME --help` exits 0 on every builtin argument binder, including `scatter`
  and `gather`.
  An option value shaped like `--help` or `--json` stays data. An
  unsupported flag gets a short refusal that names the help topic.
- A redirect into a mount ancestor with no real directory names `mkdir -p`
  when the backend can create the parent, or a writable mounted path for an
  uncovered target or an immutable ancestor. It never suggests a read-only
  mount.
- Output redirect targets open, left to right, before the command runs. A
  missing parent directory refuses the command and names `mkdir -p`.
  `cat f | sort > f` is now racy, as in bash.
- `cmd > f 2>&1` writes both streams to `f`; stderr went to the terminal.
  `2>&1 > f` sends stderr to the old stdout, as in bash.
- A quoted `~` stays `~`: `echo '~'` and `x='~'; echo "$x"` printed `$HOME`.
  Only an unquoted `~` in the source expands, now also in globs, redirects,
  `for` items, and alias bodies.
- A bareword containing `==`, `!=`, or `!` is one literal word: `echo ===`,
  `export X==1`, and `echo !x` parse, as in bash. A word with a single `=`
  (`./bin=1`) or a substitution still needs quotes.
- `grep -E` and `sed -E` read GNU's escapes: `\d` is a literal `d`. An
  unknown class such as `[[:foo:]]` is refused in `grep`, `sed`, and `awk`.
- `[[:alpha:]]` and its eleven siblings are Unicode-aware in `grep`, `sed`,
  and `awk`, as in GNU grep in a UTF-8 locale. `[:digit:]` stays ASCII.
- `grep -E 'fn main() {'` matches: a `{` that starts no interval is literal,
  as in GNU grep, and `{,2}` is an interval in `-E`.
- An invalid `grep -E` pattern names the escape that fixes it (`\[`, `\(`,
  `\{`). A pattern with two faults gets no hint rather than a wrong one.
- `grep -w` keeps an alternation inside the word boundaries and accepts a
  pattern that ends on punctuation (`grep -w 'KjCaller {'`).
- `grep -o` prints only non-empty matches, as GNU grep does.
- A pattern from a variable (`p='[cast:'; grep "$p" f`) exits 2 like a
  literal one.
- `grep` reading from a pipe reports a read error with exit 2 instead of
  "no lines matched". A downstream close still keeps the match-based code.
- `sed` prints a literal `&` for `\&` in a replacement and refuses `\2` past
  the last group. `awk -v name` without `=` is refused, and a regex built
  from a string follows gawk's escapes: `p="cat\|dog"` alternates.
- `spawn --timeout` keeps what the child already wrote: partial stdout and
  stderr come with the 124, then the timeout line.
- A child killed by a signal inside `spawn --timeout` is no longer reported
  as a timeout (124).
- `spawn` runs its child in its own process group: `--timeout` and a cancel
  kill a backgrounded grandchild too, and a killed `spawn … &` job reads
  `killed:130`.
- `spawn`'s child inherits only the kernel's exported variables, never the
  host's, and runs in the shell's directory. `spawn`, `exec`, `which` and
  `env` refuse a bare name with no `PATH` in scope.
- A background `spawn … &` streams live to `/v/jobs/N/stdout`;
  `spawn /bin/echo a b c` passes all three arguments; stdin streams to the
  child instead of buffering to EOF.
- `exec()` restores the SIGPIPE disposition after a failed exec (such as
  `exec /nonexistent`), so a later write to a closed pipe no longer kills
  the process.
- `timeout` reaches an external command inside a function body, a piped
  function body, and a `$(...)` in that body's arguments; the command ran to
  completion.
- A `$(...)` in a here-string, a heredoc body, or a `< file` target runs
  under the cancel token and watchdog of the command it feeds.
- A per-call timeout or an embedder's interrupt stops a busy builtin
  (`seq 1 50000000`), and a cancelled `seq 1 50000000 | wc -l` exits 130.
- A cancel that fires before a program's first statement stops it.
- A cancelled call exits 130 even when it ends a child by signal; a single
  external command reported 143 or 137.
- A cancel ends the wait on a pipe a backgrounded grandchild holds open.
- A pipeline no longer hangs when a stage stops reading before its input
  ends: `seq 1 100000 | grep --no-such-flag x` exits 2, as in bash.
- A runtime fault keeps the output that ran before it, and a function that
  faults exits 1 with what it printed and the full cause.
- A fault inside a function, `source`, or a script no longer reaches its
  caller as a plain exit 2 that `if`, `!`, and `&&`/`||` read as false.
  `exit` and `return` are valueless, so a typed value survives them.
- A fault inside `$(...)` names each assignment: `y=$(x=$((1/0)))` reported
  the same message twice.
- `A=$((1/0)) cmd` names `A` in its error, like a plain assignment.
- A validation warning survives a later fault in the same program.
- A failing condition command (`if test 1 -eq abc`) prints its diagnostic
  once, not three times.
- A spilled statement no longer masks a later statement's exit:
  `original_code` belongs to the statement `code` reports. `did_spill`
  stays true once anything spilled.
- A function whose body spills reports `did_spill` and its real
  `original_code`, including after `exit` or a `set -e` abort.
- A background job's stdout stream (`/v/jobs/N/stdout`) holds only the
  job's own output, in order; output captured by `$(...)`, redirected with
  `>`, or read by `scatter` no longer appears in it.
- A background job's stderr stream fills live, in order and once, from
  builtins, externals, functions, compounds, and `$(…)`.
- An embedder tool's stdout and a tool's `--help` text reach a background
  job's stdout stream.
- A streaming caller (`kaish -c`, `execute_with_options_streaming`)
  receives stderr drained during an `exit` and the watchdog's timeout line,
  after any stderr the program wrote.
- An embedder tool no longer runs with the kernel's context lock held, so a
  tool that calls back into the kernel no longer blocks forever.
- An embedder tool sees the call's cancel token and watchdog, so a request
  timeout stops it.
- A command substitution no longer writes into the enclosing pipe and keeps
  its own stderr: `echo "got [$(cat f)]" | cat` printed only the file.
- A pipeline's last stage returns its ignore config and output limit, not
  only scope, cwd, and aliases: `echo x | kaish-output-limit off` turns the
  limit off.
- An unquoted heredoc body's `$(...)` finds its closing paren by tokens, so
  a `case` pattern's `)` inside it no longer ends it early.
- W008 covers `test abc -eq 1`, and a dynamic operand no longer hides W008
  or E020 on its literal siblings.
- A `--plan` rendering re-parses to the same values: `"1"`, `"true"`, and
  `"1.5"` stay quoted.
- `patch` refuses a byte offset inside a multi-byte character instead of
  aborting the kernel, and refuses line 0 instead of editing line 1.
- A wrapped command refuses `json_output()` on a verb with children; the
  declaration was accepted and ignored.
- A gather row keeps the worker's own exit code when its stdout is binary;
  `ok:false` and `err` carry the refusal, and the aggregate is still 123.
- `timeout 10 python3 -c '…'`, `env X=1 make -C dir`, and `spawn echo -n hi`
  hand the command its own flags; they failed with `unexpected argument '-c'`.
  `timeout`, `env`, `exec`, and `spawn` read their options up to the first
  operand. `timeout` keeps quoted dash operands and numerals as written. (#484)
- An input redirect's stdin belongs to its command. `seq 1 3 | jq -c length < f`
  reads `f`, and `read x < g` no longer leaves the rest of `g` as the
  session's stdin. After `gather`, `… | gather | echo x; cat` no longer prints
  gather's rows as session stdin.
- A nested pipeline keeps a typed array typed, and a redirect target computed
  by `$(cat)` is no longer an empty path.
- `f | scatter | … | gather` keeps the stderr of the lone stage before
  `scatter`; it was dropped when the stage exited 0.
- `sort < nofile > nofile` names the missing input file, not the same-file
  hazard.
- A function defined inside `$( )` no longer outlives it:
  `x=$(f() { echo hi; }); f` exits 127, as in bash. `source` and
  redefinitions inside `$( )` revert too.
- `^` is an ordinary word character (`git diff master^ master`, `HEAD^2`), and
  `~` inside a word is too (`git log HEAD~1`, `--from=HEAD~1`). A leading `~`
  still expands.
- A digit-leading word with a trailing dash is one word: `cut -c 9- f` and
  `cut -f 1-3,5- f` parse, and `printf '%s' 1--` no longer drops a piece.
- `exit 3` keeps its status through a failing redirect (`exit 3 > /dev/full`);
  it exited 1.
- A background job whose task panics closes its streams and writes the
  reason to `/v/jobs/N/stderr`. A reader waiting on the stream waited forever.
- `spawn --env '{FOO: bar}'` and `--argv '[1,2]'` run with the values dropped
  no longer: a malformed value is an error, and a kaish record is accepted.
- `ls a b c` exits with the worst code across its operands, not the last.
- `ls /nope` on `MemoryFs` or `OverlayFs` printed `not found: not found:
  /nope`; `cp` and `DevFs` repeated the phrase too. It prints once.
- `grep -A`, `-B`, and `-C` search the whole buffer; a match within the
  context distance of a 256 KiB chunk boundary lost the context lines. A
  context search over a larger file runs to the end before a timeout lands.

## [0.17.2] - 2026-09-09

### Fixed

- Literal paths such as `.git/HEAD`, `2026/report`, `./`, and `../` now parse
  as one word. Relative, absolute, and tilde paths accept `@` and `+`
  consistently; Git revision paths such as `HEAD:src/main.rs` stay one
  argument. Text joined with an expansion still requires quoting.
- Relative executable paths such as `.git/hooks/pre-commit` and `../bin/check`
  now parse. A command name attached to its first argument is refused instead
  of silently running a different executable (`./bin$x` as `./bin $x`).
- For-loop items now require whitespace between them. Quote a whole word to
  join text with interpolation; adjacent fragments are refused before the
  substitution or loop body runs, instead of becoming separate iterations.
- Numeric filenames and versions such as `123.txt` and `1.2.3` now stay
  literal words. Float-prefixed globs such as `1.0*` preserve their exact
  spelling and match filenames without changing scalar number rules.
- Keywords inside colon words and globs (`true:foo`, `do*`) now remain literal
  text. Embedded `+` and tilde paths containing `:` are accepted consistently;
  standalone keywords and plus-prefixed flags keep their meaning.
- Home-relative assignments such as `p=~/x` now keep the assignment delimiter
  separate from the path. The `=~` regex operator remains intact inside tests,
  including tests containing command substitutions with assignments.
- A command name that cannot start an assignment now reports glued words and
  names the word to quote. `./bin=1` and `2026/report=1` gave a generic
  "expected" list; they now name `./bin=1` and `2026/report=1`.
- Home-relative assignments accept a dash-number path: `p=~10-20` and
  `p=~2024-01-02` parse like `p=~user` instead of failing with an internal
  token name.

## [0.17.1] - 2026-09-02

### Migrating to 0.17.0

- **A zero-padded time or date field in a numeric comparison now fails, and it
  fails only part of the day.** `hour=$(date '+%H')` then `[[ "$hour" -lt 6 ]]`
  is a type error for `00` through `09` and works from `10` on, so it passes a
  daytime test run and fails overnight. `%H`, `%M`, `%S`, `%d`, and `%m` all
  pad. Write `date '+%-H'` to get an unpadded field, or `10#$hour` to read the
  padded one as decimal. Every other leading-zero refusal in 0.17.0 fails
  immediately; this one waits.

### Added
- **`kaish-help` publishes the pieces of a tool description** — `param_lines`,
  `examples_section`, `operations_line`, `command_aliases_line`, and
  `subcommand_roster`. `help` and `kaish-tools` both render from these, so a
  second surface cannot drift from the first by omission.
- **Nested verbs for wrapped commands** — `Verb::verb()` declares child verbs,
  so `git worktree list` is now declarable. Flags, positionals, tail, and
  stdin stay leaf-only, refused at `build()` on a node. See
  `docs/wrapped_command.md` for the full grammar.
- **`Filesystem::canonicalize` and `KernelBackend::canonicalize`** — a
  defaulted path canonicalizer; the default inherits whatever containment
  `lstat`/`read_link` already give. `LocalFs` overrides it with one
  `resolve_beneath` call, containment-checked; `VfsRouter` delegates to the
  owning mount. `readlink -f` and `realpath` are now thin callers instead of
  walking symlinks themselves.

### Fixed
- **A mount point's ancestors are navigable again** — with a backend at `/` and
  another mounted deeper, `stat`, `ls`, `cd`, and the file tests answered "not
  found" for the directories above the deeper mount. They synthesize as
  directories, as they already did when no backend covered `/`.
- **`help <tool>` and `kaish-tools <name>` only rendered one level of
  subcommands** (`kaish-tools` rendered none), hiding a nested verb
  (`worktree list`) and its flags. Both now recurse to any depth, one flat
  two-space line per full path (`worktree list — …`).
- **The same two surfaces also disagreed on a tool's examples, parameter
  aliases, declared effects, and command-level aliases** — each rendered on
  one side and silently dropped on the other. Both now render every field
  from one shared implementation.
- **`readlink -f`/`realpath` no longer leak a path outside a rooted mount** —
  they walked symlinks by re-routing every hop through the mount table, so a
  symlink escaping its own mount resolved against whatever else was mounted,
  including `/`, instead of being refused.

## [0.17.0] - 2026-08-31

### Changed
- **BREAKING: removed plan-side confirm-key redaction** — `PlannedValue::Redacted`,
  `StatementPlan::presented_keys`, `strip_confirm_tokens`, and `redact_keys` are
  gone. The credential they protected was removed in 0.14.0; `--confirm=<key>`
  now plans and renders like any other argument.

- **BREAKING: `ExecContext` gained two fields and is now `#[non_exhaustive]`** —
  it carries `kill_grace` and `background_job`, so a tool holding only an
  `ExecContext` can spawn a child with the kernel's external-command discipline.
  `tools::DEFAULT_KILL_GRACE` is 2s. A struct literal outside the crate no longer
  compiles: build one with `ExecContext::new` or a `with_*` constructor and set
  the fields you need. `#[non_exhaustive]` is the point — the next field the
  kernel adds will not break you again.

- **Arithmetic diverges from bash on purpose** — overflow, an unset/empty
  operand, and a leading zero are errors, never a wrap or 0; strings are
  values, not expressions; a skipped `&&`/`||`/`?:` branch's `$(...)` never
  runs.

### Added
- **`kaish_vfs::resolve_beneath(root, path, Follow)`** — the one root-scoped
  path resolver for a backend rooted at a host directory: sync, std-only,
  containment inside. `Follow::Final` follows the last component;
  `Follow::LinkItself` acts on the link (remove, rename, lstat, symlink).
- **`kaish_vfs::conformance`** (`conformance` feature) — 20 symlink cases a
  `Filesystem` backend runs against itself via `run_all(make_root)`. LocalFs,
  MemoryFs, and OverlayFs run them; DevFs is exempt, having no symlinks.
- **`[[ -L path ]]`** (alias `-h`) and `test -L` — true when the path is a
  symlink, including a dangling one.
- **`cp -P`/`-L`**; `cp -r` recreates a symlink as a link with the same
  target instead of copying through it, and no longer loops on a link cycle.
- **`find -type l`**; `find` classifies with `lstat`, so `-type f` no longer
  matches a link to a file, and a link operand is a leaf. `ls -l link` shows
  `l` and the target; `mv` across mounts keeps links inside a directory. **`stat`** describes the link itself by default,
  with its target; `stat -L` follows.
- **`random` builtin** — `random [--min N] [--max N]` prints one uniformly
  chosen integer, typed; the default range is bash's `$RANDOM` (0 to 32767).
- **`$(( ))` reads another base** (`0x`, `base#digits`, `base#$var`) and
  does checked 64-bit arithmetic with the full C operator set through `?:`;
  `$(...)` is an operand; bare `(( expr ))` is a condition, like `[[ ]]`.

- **Wrapped commands** (`kaish_kernel::tools::wrapped`, `subprocess` feature):
  register an external program as a tool with a declared grammar. Verbs and flags
  are deny-by-default, refused with exit 2 before any spawn; the kernel renders
  argv. It narrows rather than widens: `allow_external_commands = false` plus
  named wrappers is the intended shape. See `docs/wrapped_command.md`.
- **`ValidationIssue::command`** — the command an issue concerns, when one is
  genuinely known (`UndefinedCommand`'s name, a builtin's own regex/schema
  failure), so an embedder can route on it instead of parsing `message`.
  Absent, not a placeholder, for issues that aren't about a command at all
  (a bad assignment target, `break` outside a loop). `#[non_exhaustive]`
  already blocked struct-literal construction, so this is not breaking.

- **Plan JSON carries build identity** — `kaish_version`, `kaish_git_hash`,
  and `kaish_build_date` ride along on every `--plan`/`--plan-file`/`plan`
  document, success or error, so a consumer windowing measurements by build
  no longer shells out to `kaish --version` per call.

- **`KernelBackend::path_access` and `Filesystem::path_access`** — the per-path
  read/write/execute query behind the file tests. Both are defaulted, so
  existing implementations keep compiling; not breaking.

### Fixed
- **`printf` refuses an operand it cannot read as a number** — `printf '%d' 0xff`
  printed `0`; it now names `255` and `$(( 0xff ))`. `007`, `abc`, a fraction and
  a 64-bit overflow refuse too. A missing operand is still `0`; awk is unchanged.
- **`${path:-default}` inside `$(( ))` follows the ordinary `:-` contract** —
  unset, null, an empty string, a missing key, and an out-of-bounds index select
  the default; a shape error stays loud instead of quietly running the fallback.
- **`$((-16#$digits))` reaches `i64::MIN`** — the sign applies before the range
  check, as it already did for the literal `-16#8000000000000000`.
- **A refused numeral keeps its sign in the fix it names** — `$((-007))` names
  `-8#7` and `-7`, not the positive spellings that change the value.
- **`ArithError.span` carries byte offsets**, so a source with a multi-byte
  character before the error slices as the type promises.
- **`$(( ))` reads a nested `$(...)` the way an ordinary `$(...)` does** — a
  quoted or escaped parenthesis, a `#` comment, and a heredoc body no longer
  close the arithmetic scan early. `<<` inside a bare `(( ))` stays the shift
  operator.
- **A diagnostic is the first line again** — a validation failure or a runtime
  fault no longer arrives under `Error: execution failed` / `Caused by:`. The
  generic wrapper named the phase and nothing else, so it displaced the line
  that says what to fix, including the validator's suggested rewrite. A
  context that carries information, like `Failed to read script: <path>`,
  stays.
- **The glued-argv error names the word that needs quoting** — `git show
  HEAD:dir/x.py` blamed `show`, an innocent token three characters earlier.
  The span now covers the whole pasted run, so the advice points at the word
  it is about.
- **A comparison kaish cannot make is a fault, not `false`** — `[[ ]]`, `test`,
  and `(( ))` now agree: exit 2 where nothing reads the result as a boolean, and
  an abort where something does (`if`/`while`, `!`, the left operand of
  `&&`/`||`). `[[ $x -eq 1 ]] || echo no` no longer prints a conclusion drawn
  from a comparison that never happened. A command that merely failed is
  unaffected.
- **A `[[ ]]` type error is exit 2, not a false reading** — `[[ $x -eq 1 ]]`
  with a non-numeric `$x` now reports code 2 with the message, matching
  `(( ))` and `test`. It was leaving `Kernel::execute` as an error, which
  collapsed the code to 1 and made a bad operand look like a false comparison.
  A fault in an `if`/`while` CONDITION still aborts, where there is no
  exit-code channel to report through.
- **LocalFs sandbox escapes**: a write under a non-existent `..` chain
  (`../sibling/x`) created a directory beside the mount root, and a write
  through a dangling link whose target lay outside the root created that
  target. Both are refused before any I/O.
- `Filesystem::rename`'s default deleted the source when renamed to itself.
- `LocalFs` removed its own mount root on `rm ""`/`rm /` when empty; every
  backend now refuses to remove or rename its root (conformance row).
- `mv file link` on a local mount wrote through the link into its target;
  it now replaces the link, as rename(2) does. Onto a link to a directory it
  no longer fails EISDIR.
- `ln -sf` and `mv -n` treated a dangling link at the destination as absent;
  `-f` now replaces it and `-n` keeps it.
- **Symlink targets are relative.** A backend refuses an absolute target
  (`InvalidInput`); the VFS router rewrites `ln -s /abs/target link` relative
  to the link on the same mount and refuses a target on another mount by
  name. `readlink` shows the relative form; `readlink -f` gives the absolute.
- MemoryFs (`/v`, overlay uppers) resolved a relative link target from the
  mount root instead of the link's directory; a write through a link replaced
  the link with a file; `ls` and `touch` did not follow a link at all. All
  four now behave as the OS does.
- `Filesystem::rename`'s default followed a symlink source, so a backend
  without its own `rename` (OverlayFs) turned a moved link into a file copy.
  The default now moves the link and replaces a link at the destination.
- `Filesystem` and `KernelBackend` state the symlink policy of `stat`,
  `exists`, `remove`, `rename`, `lstat`, and `symlink`.
- `help <tool>` renders a tool's subcommands and their flags, and names each
  parameter's aliases. `help kj` and every wrapped command showed "No
  parameters." before.

- **A numeral argv word like `-0` or `007` lost its sign or leading zeros**
  when re-serialized from its typed value; `xargs -0 rm -f` ran as
  `xargs 0 rm -f`. External-command argv and `plan`/`--plan` now keep the
  source text exactly.

- **`007` is now the string `007`, not the number 7** — a leading zero is
  not a JSON number, and `fromjson` already refused it. `-0`, `0.10`, and
  `1.0` are unaffected; they stay numbers.

- **Where kaish needs a number, a leading zero is an error** — `break 007`,
  `$((010 + 1))`, `[[ 010 -eq 10 ]]`, and a list index name the number to
  write; kaish reads no octal.

- **An integer past 64 bits names the limit and the fix** instead of
  "invalid number", in both a bare numeral and `$(( ))`.

- **Arithmetic refuses a leading zero however it arrives** — `$((010 + 1))`
  and `x=010; $((x))` both name the decimal to write. Reading the text as
  decimal answered 10 where bash answers 8.

- **A record key like `"007"` could not be read back** — `${r[007]}` resolved
  to index 7 and `r[007]=v` was a parse error. Read and write now classify
  every numeral subscript alike, including `[-0]` and `[1.0]`.

- **A slice bound with a leading zero was silent** — `${xs[007:2]}` sliced
  from 7, inverted the range, and returned an empty list with exit 0.

- **`echo hi > -0` created a file named `0`** while `--plan` reported the
  target as `-0`. Redirect targets keep the source text, so a plan document
  and the run it describes agree.

- **A builtin's argv lost a numeral's exact text too** — `echo -0` printed
  `0`, `echo 0.10` printed `0.1`. `echo`, function calls, and script
  `$1`/`$2` now keep the source word, matching the external-command fix
  above.
- **File tests on virtual and real paths** — `-w` claimed read-only mounts and
  root-owned files were writable, and `-x` denied that a memory-backed
  directory is searchable. `-w`/`-r`/`-x` now answer from the owning mount plus
  the OS's effective access.

## [0.16.0] - 2026-08-23

### Added

- **`!` negates a condition** — `if ! cmd; then …` and `while ! cmd; do …` were
  parse errors. It negates a condition only: `! cmd` as a whole statement is
  still a parse error. `while ! cmd` is how kaish spells `until`, which it
  deliberately does not have.

- **`set -o pipefail` and `PIPESTATUS`** — a failed pipeline stage is
  detectable; `cat missing | wc -l` exited 0 with no second way to ask.
  `PIPESTATUS` is a list of every stage's code; `pipefail` reports the
  rightmost non-zero stage. The `set -euo pipefail` prelude no longer dies on
  line 1.

- **BREAKING: `KernelConfig::errexit_enabled` and `ExecuteOptions::errexit`** —
  a kernel-wide errexit default and a per-call override, for an embedder whose
  exit status gates a decision and that cannot rely on the script to write
  `set -e`. Both feed the state `set -e` mutates, so `set -o` reports it either
  way. Off by default; breaking only because two public structs gain a field.

- **`plan` builtin** — emits the same JSON `kaish --plan` does, reachable from
  inside a kaish body; takes the statement as one quoted argument, or reads it
  from stdin. Nothing executes and no substitution runs. `commands` descends
  into loop bodies, conditions, and `$(…)`. More than one word exits 2.

- **`ArgBinding::Verbatim` — a tool can parse its own argv.**
  `ToolSchema::with_verbatim_argv()` fills `ToolArgs::words` with every word
  after the tool name in source order, so a clap subcommand tree keeps order
  and repeated flags. `Typed` stays the default; nothing existing changes.
  `ArgBinding` is `#[non_exhaustive]` from the day it ships.

- **`KernelBackend::patch` states its batch contract** — operations apply in
  order to one snapshot and the result is written once, so a failed operation
  stops the batch before the write and leaves the file untouched. Pinned by
  tests against every in-tree backend.

- **`test` rejects `-a`/`-o`/`(`/`)` before the statement runs (E020).** They
  were refused at runtime, but an `if` reads only the exit code, so exit 2 took
  the `else` branch and the message reached nobody. Compose with `&&`/`||`, or
  use `[[ ]]`. Only the operator slot is judged: `test "-a" = "-a"` still
  compares two strings.

- **`set -o` reports every option and its state** (`errexit`, `glob`,
  `pipefail`, `output-limit`, `trash`), as a table so `--json` answers too.
  Option state could not be queried at all before.

### Changed

- **BREAKING (embedders): `execute`/`execute_with_options`/`execute_argv` (and
  siblings) return `Result<ExecResult, KernelError>`, not `anyhow::Result`.**
  Match `KernelError::is_rejected()` to route a validator/parse rejection
  separately from a runtime fault. `Display` text is byte-identical to
  before, so an embedder that only prints the error needs no change.

- **BREAKING (embedders): `kaish_client::ClientError` is now
  `#[non_exhaustive]` and gained a `Kernel(KernelError)` variant** —
  `EmbeddedClient` carries the kernel's typed error through it instead of
  flattening execution failures to `ClientError::Execution(String)`.

- **BREAKING:** Public enums in `kaish-kernel`'s AST, lexer, and error types
  are now `#[non_exhaustive]` — `Stmt`, `Expr`, `Token`, `LexerError`,
  `KernelOperation`, `VfsMountMode`, and 23 more. Every one of 0.15.0's five
  undeclared breaking changes was an enum growing a variant and silently
  breaking an exhaustive `match`. Add a `_ => …` arm that fails loudly, never a
  silent default. `BinaryOp`, `PipelinePosition`, and `TokenCategory` stay
  exhaustive by design.

- **BREAKING (embedders): `IssueCode` and `Severity` are `#[non_exhaustive]`.**
  Embedders are told to route on `IssueCode` rather than message text, and the
  list grows every cycle. An exhaustive `match` needs a wildcard arm.

- **BREAKING: `$(cmd)` binds a typed value only when the tool's data IS its
  value.** `y=$(cut -f2 f)` bound a list while `y=$(awk '{print $2}' f)`, doing
  the same job, bound text. A builtin with a POSIX counterpart now returns
  text — `cut`, `seq`, `find`, and `glob` join `grep`, `head`, `sort`, `sed`,
  `awk`, and `ls`; ask for the structure with `--json`. `fromjson`,
  `fromjsonl`, `jq`, `keys`, `values`, `split`, `gather`, `plan`, and `typeof`
  are unchanged, as are iteration and the pipeline sideband. **Embedders:** a
  tool that leaves `.data` unset is unaffected — `ExecResult::with_output`
  alone never bound. A tool that prints text AND attaches data must call
  `ToolSchema::with_typed_substitution()` to keep binding the data.

- **BREAKING: `--json` carries one line anchor, named `line`, typed as an
  integer.** `grep`'s integer `line_number`, `head`/`tail`'s string `NUM`, and
  `cat -n`'s formatted text were three spellings of the same thing. A row with
  no line to point at has no `line` key. Text output is unchanged everywhere.
  `OutputNode` is now `#[non_exhaustive]` — use `OutputNode::new`/`text` and
  the builders.

- **The interactive REPL prints line-anchored output as the builtin wrote
  it** — `head`, `tail`, and `grep` no longer render aligned tables. They print
  what `kaish -c` prints.

- **BREAKING: `GlobalFlags::apply_from_args` takes the tool's `raw_argv`
  flag** — `apply_from_args(&args, schema.raw_argv, ctx)`. Only a `raw_argv`
  tool keeps `--json` among its positionals, bounded by `--`.

- **BREAKING: plan `index` is the position in the `statements` list**, with no
  gaps: `statements[i].index == i`. It previously counted dropped empty
  statements, so a source opening with a comment numbered every statement one
  too high. A consumer that compensated for the offset must stop. **Embedders:**
  affected only if you store or display `index` — it changes which statement a
  saved index names.

- **BREAKING: `grep -r` prefixes matches with the operand as written,
  matching GNU.** `grep -r p dir` now reports `dir/a.txt`, not the bare
  `a.txt` kaish stripped it to. An explicit `.` is joined as GNU joins it
  (`./d/a.txt`); only a defaulted operand stays bare. Several directories
  or a mixed file+dir operand list were already correct.

### Fixed

- **A refused external command names the refusal, not "command not found".**
  A disabled-by-configuration shell and a binary built without `subprocess`
  each reported the same 127; each now gets its own message.
  Backend-registered tools still resolve either way.

- **`env CMD` no longer bypasses the external-commands gate.** `env` spawned
  the host binary directly with no capability check, so `env FOO=bar curl …`
  escaped a kernel built with external commands off. It now refuses with exit
  **127**, naming the condition. Present since the capability was introduced.

- **`ls -R` and `tree` no longer swallow a directory they cannot read.** Both
  dropped it silently at exit 0 — `tree` rendering it as a childless node,
  indistinguishable from an empty one. Both now report it on stderr and exit
  **1**, and `tree` marks the node `name [error opening dir]`, which carries
  into `tree --json`. `ls -R --json` has no equivalent marker yet.

- **`ls -R` headers the operand as written, matching GNU, instead of always
  printing `.`.** `ls -R dir` headered every level `.:`/`sub:` regardless of
  the operand; an absolute operand never appeared in the headers at all.
  `--json` node names are unchanged.

- **`ls -R` with several operands recurses into each.** The multi-operand path
  never read the `recursive` flag, so `ls -R d1 d2` silently produced no
  recursion and exited 0. `--json` now names each operand's group instead of
  rooting them all at `.`, where the second overwrote the first.

- **`tee -a` and `>>` now append through a real VFS `Filesystem::append`
  (`O_APPEND`):** no read permission needed, and the read-then-write race
  is closed. New trait method, default impl — no embedder break.

- **`ls`/`find`/`glob` refuse a filename containing a newline instead of
  miscounting it.** Text output uses one newline per path, so a two-file
  directory reported three items under `for f in $(ls dir)`. All three exit
  **2**, naming the path and `--json`, which reads it losslessly.

- **`${#x:-y}` is refused in a quoted string instead of reporting 0.** The `#`
  strip ran first, so `x:-y` became the whole path and its unset name measured
  0. bash rejects the form outright, and kaish's unquoted door already did.

- **An absolute path stays absolute through `glob`, `grep -r`, and every
  path-taking builtin.** `glob '/tmp/x/*.txt'` reported `tmp/x/z.txt`, and
  `grep -rl p /srv/log` reported bare names, so a result could not be used as
  a path. `cat`, `ls`, `wc`, `head`, `tail`, `file`, `checksum`, `base64`,
  `tac`, and `xxd` shared it whenever the cwd was an ancestor. Relative
  operands are unchanged; `find` never had it.

- **`$PWD` and `$OLDPWD` follow `cd`.** Both were whatever the process
  inherited, so `cd /tmp; echo $PWD` reported the startup directory while `pwd`
  reported `/tmp`. `$OLDPWD` is absent until the first `cd`, matching `cd -`'s
  existing refusal.

- **A spill stays reported when a later statement succeeds.** `did_spill` was
  assigned rather than OR-ed as a block accumulated, so
  `seq 1 100000; echo after` reported `did_spill: false` with output still
  truncated. `original_code` keeps the first one for the same reason. The exit
  code still belongs to the last statement.

- **`Kernel::execute("ls").output()` returns the structured tree, not
  `None`.** Three sites folded it into `.out` and dropped it, so an embedder
  rendering its own listing got nothing. The REPL's own colors came back
  with it.

- **Arithmetic inside a `$(…)` inside a double-quoted string works, and stops
  leaking an internal name.** `echo "$(echo $((1+1)))"` was a parse error, and
  `echo "$(echo '$((1+1))')"` printed the internal marker `${__ARITH:1+1__}`
  with no error at all. A `$(…)` in a string is now copied verbatim and scanned
  when its own body is parsed.

- **A double-quoted string may hold a `$(…)` whose body has its own quoted
  words.** `echo "$(basename "$p")"` was a parse error, as was every form with
  both levels double-quoted. A quote inside a `$(…)` is the substitution's, not
  the string's, at any depth.

- **An unterminated string says which thing is unterminated.** `echo "oops`
  reported "unexpected character" and now reports "unterminated string";
  `echo "pre $(echo hi"` names the missing `)`, since the paren is the mistake
  and the unclosed string only its consequence.

- **A file of unterminated openers no longer costs O(N²).** Lexer errors are
  capped at 64: 20000 unterminated `"$(echo "` openers went from 4.6s to 0.02s,
  and 20000 unterminated `${` from 1.1s to 0.01s.

- **An `if`/`while` condition's output reaches the author.** The condition's
  `ExecResult` was dropped once its exit code was read, so
  `if cat /nonexistent; then …` printed nothing and a command that failed
  loudly became a silent false. stdout now folds into the statement's result,
  reaching a pipe, a `$(…)` capture, and a redirect; stderr rides the
  statement's stderr. The condition's exit code is still the `if`'s answer.

- **Validation binds a `raw_argv` tool's words in source order**, the way
  execution does. It split them by token shape instead, so operand order was
  lost and `test "-a" = "-a"` and `test a = a -a b = b` had identical
  `ToolArgs`.

- **`test -e ""` and `[[ -e "" ]]` are both false.** The empty path resolved to
  the working directory, so every file operator answered true for it.

- **`test` with no operands is false**, as in bash, rather than exit 2. An
  operator missing its operand stays a loud error — a deliberate divergence,
  since bash reads `test -f` as a non-empty string.

- **`--json=VALUE` means the same thing on every builtin.** `--json=1` and
  `--json=yes` exited 2 on an ordinary builtin while `test` accepted them, and
  `--json=0` enabled JSON before erroring. The three argument binders now share
  one rule — off for `0`, `false`, and empty — exported as
  `global_flag_value_is_truthy`.

- **`cat -n` keeps the trailing newline past an empty operand.** An empty file
  contributes no line but still answered the trailing-newline question for the
  file before it.

- **`--` ends the options, including for `--flag=value` and `--json`.**
  `echo -- --flag=value` was a parse error, and `echo -- --json hi` answered in
  JSON because a positional `--json` was read back as the kernel's flag.
  `-n=1` is still not a word on either side of `--`.

- **A fragment glued after a `--key=value` word is refused.** `echo --a=1--b=2`
  split into separate arguments instead of reporting the pasting —
  `Arg::Named`/`Arg::WordAssign` were exempt from the no-token-pasting guard.

- **`env` reports a mixed-script variable name (W007).** `env PАTH=x cmd` and
  `env -u PАTH cmd` were both silent: `env` names variables in argv words, so
  no assignment reached the validator and `env` had no check of its own.

- **`for` reports a mixed-script loop variable (W007).** `for PАTH in a`, with
  Cyrillic А where Latin `A` belongs, bound a different variable than the
  source reads as and said nothing. The loop head was the last static door
  without the check.

- **`${#v}` counts characters, not UTF-8 bytes.** `v=日本語` reported `9` while
  `${v[0:1]}` sliced by character and returned `日` — two measures disagreeing
  inside one shell. `${#list}`/`${#record}`/`${#PIPESTATUS}` are unchanged, and
  `${#bytes}` stays a byte count, since bytes are not sliceable.

- **`test -r` and `[[ -r ]]` check the mode bits, not just existence.** A
  mode-000 file was `-r` true, contradicting `cat`'s own permission failure one
  line later. `-r` now checks `0o444`, matching `-w`/`-x`'s existing style.

## [0.15.0] - 2026-08-19

### Added
- **A compound statement can be a pipeline stage, in any position** —
  `for f in a b; do echo $f; done | grep a`, `printf "a\nb\n" | while read l; do
  echo "got $l"; done`, and a compound on both ends of the same pipe all run.
  Every form (`if`, `for`, `while`, `case`) reaches one grammar site, so they
  arrive together. A compound stage **buffers**: it runs to completion before
  the next stage sees a byte, so `for … done | head -n 1` runs every iteration
  where `sh` stops at the first line — same answer, more work. Streaming needs
  a writer threaded through nested statement execution (GH #369).
- **BREAKING (embedders):** `kaish_kernel::ast::Pipeline` now holds
  `stages: Vec<PipelineStage>` instead of `commands: Vec<Command>`, where
  `PipelineStage` is `Command(Command)` or `Compound(Box<Stmt>)`. A pipeline
  can no longer be assumed to be a list of commands. `CommandDispatcher` gains
  `dispatch_stmt`, defaulted to reject a compound stage, so an out-of-tree
  dispatcher keeps compiling.
- **`scatter`/`gather` in a pipeline with a compound stage exits 2** and names
  the condition — scatter's workers run plain commands, so a compound stage has
  nowhere to run there.
- **`W007` warns when a variable name mixes scripts** — `PАTH=/bin` with CYRILLIC
  CAPITAL LETTER A (U+0410) binds a second variable and leaves `$PATH` alone. The
  warning names the character, its codepoint, and the plain spelling the name
  reads as, on stderr at exit code 0; it fires for an assignment, `export`,
  `read`, `unset`, `push`, and `scatter --as`. UAX #39's Highly Restrictive
  profile is the rule, so `café`, `переменная`, and `変数x` stay quiet.
- **`E018` rejects an assignment target containing `#`** — `abc#3=5` bound a
  variable that nothing could read back, because `$abc#3` is itself an error.
- **Property tests over the parser** — `parse` answers rather than panicking for
  any composition of shell fragments, planning agrees with parsing about what is
  well-formed, and a plan's own `rendered` text parses back.
- **`kaish --plan <command>` prints the statement plans as JSON** — command analysis
  was reachable only from Rust before this.
- **`--plan` executes nothing and builds no kernel** — planning is a pure function of
  the source text, so it needs no capability feature.
- **`--plan` exits 0 with `{"statements": […]}` or 2 with `{"errors": […]}`** — always a
  JSON object, so a caller parses one shape.
- **`kaish --plan-file <path>` plans the source in a file, or stdin for `-`** — argv is
  capped, and a whole script does not belong in it.
- **BREAKING (embedders):** the `cmd &` job announcement moved from stdout to
  stderr — `[N]` is a shell message, as bash writes it, line-terminated; stdout
  stays clean so `$(cmd &)` captures no shell metadata, and the announcement
  can no longer fuse onto the next output.
- **`PlannedCommand.heredocs` publishes each heredoc a command reads** — delimiter
  word, `literal`, `strip_tabs`, the verbatim body, and the body's own free
  variables, so `python3 <<'PY'`'s program arrives with the shell framing off.
- **`Kernel::expand_fragment` expands one heredoc body against a caller-supplied
  scope** — nothing is read from session state, because a runtime binder like
  `read` makes a peeked value stale.
- **A `$(…)` in a body blocks expansion and returns a `Hole` carrying its plan** —
  running it is the same decision the caller is asking about, so the kernel
  returns the question rather than answering it.
- **A heredoc renders back with its own delimiter word** — `Plan::rendered` spelled
  every delimiter `EOF`, erasing the language hint the author chose.
- **`:` is the null command** — does nothing, exits 0, another spelling of
  `true`, for the places a statement is required and none is wanted
  (`if …; then :; fi`, `: > file`). It was already the literal `":"` in
  argument position (`awk -F:`), so only the command-name position changed;
  inside brackets and braces the colon stays structural.
- **BREAKING (embedders):** `LexerError` gained a `NonAsciiName { kind, text }`
  variant — `LexerError` is public and not `#[non_exhaustive]`, so an exhaustive
  match must add an arm.

### Changed
- **BREAKING: an ASCII variable name is letters, digits, and `_`** — `a-b=1`,
  `a@b=1`, and `a:b=1` bound variables that could not be read back through every
  spelling of a reference (`$a-b` reads `$a` then literal text; `a:b` had no read
  spelling at all). All three are now a loud error naming the character, at every
  door including `read`, `unset`, `push`, `scatter --as`, and `export`. Words are
  unaffected — `echo a-b`, `ls -l`, and `my-file.txt` still work.
- **Diagnostics are clinical: the fact, the data, and the fix — no rationale** —
  a name error keeps the character, codepoint, rule, and fix but drops the
  clause explaining why the rule exists; the `#`-in-target and mid-word-`#`
  messages state the rule and the fix; scatter's null-item message names the
  filter instead of narrating the refusal. The why stays in comments and docs;
  an agent reading a failure gets what is wrong and what to write next.
- **The parser graph is built once per thread instead of once per `parse()`** — an
  embedder's `execute()` round trip drops 63% of its allocations and 77% of its bytes.
- **BREAKING (embedders):** `ast::RedirectKind::HereDoc` carries a
  `HereDocMeta` payload (delimiter, `literal`, `strip_tabs`, verbatim body,
  `body_offset`) — a match arm on the unit variant becomes `HereDoc(_)`.
- **BREAKING (embedders):** `LexerError` gained a `HashInsideWord` variant, and
  `lexer::HereDocData` gained `source_body` and `delimiter` fields — neither
  type is `#[non_exhaustive]`, so an exhaustive match or a struct literal
  needs updating.
- **BREAKING (embedders):** `IssueCode` gained `UnreadableAssignmentTarget`
  (E018), `InvisibleAssignmentTarget` (E019), and `MixedScriptName` (W007).
  The enum is not `#[non_exhaustive]`, so an exhaustive match needs three arms.
- **BREAKING (embedders):** a heredoc's `PlannedRedirect.target` is now its
  delimiter word (`'PY'`), not a rendering of its body — the rendering spelled
  every delimiter `EOF`, and the body is `PlannedCommand.heredocs`'s job.
- **BREAKING (embedders):** `ExecContext::read_stdin_to_bytes` returns
  `Result<Option<Vec<u8>>, String>` — a broken pipe is `Err`, never `Ok(None)`,
  so an out-of-tree tool must handle the error arm.
- **BREAKING (embedders):** `validator::Validator::new` takes a third argument,
  `catalog: &[ToolSchema]` — the validator reads schemas from the kernel's
  catalog instead of rebuilding each one. Pass `ExecContext.tool_schemas`, or
  `&[]` to keep the old behavior.
- **Parsing a `$(...)`-heavy script is ~20-25% slower per token** — the fix
  below parses each substitution body through the full grammar via its own
  recursive parse call instead of a narrower hand-rolled one.
- **Agent-facing help and onboarding now lead with what kaish does** — the
  tagline and guidance state the capabilities (typed values, structured output,
  pre-execution validation) instead of defining against bash's hazards, because
  agents learn what to write from what the prose writes.
- **Help prose replaces colloquial terms with engineering terms** — `override`
  (a documented way past a restriction) and `hazard` (named with its fix) carry
  the old meanings, because engineering vocabulary transfers to a model reader
  without colloquial connotation.
- **The writing style guide gained weights for the model reader** — the same
  prose serves human and model contexts, the example carries the rule, and a
  rule repeats in its error, because the corpus is mostly read by LLMs. The
  guide is inlined in `AGENTS.md`, "Writing style".
- **The known-debt ledger left the repo** — `issues.md` never appeared in a
  release and is gone; known debt lives in the issue tracker, and the style
  guide's history lives in git.

### Removed
- **BREAKING (embedders):** seven internal helpers are no longer public —
  `validator::ScopeTracker`, `ast::spread_value_kind`,
  `ast::spread_non_list_message`, and the plan walk's `plan_statement`,
  `render_stmt`, `render_command`, and `render_expr`. They are kernel
  machinery that was reachable by accident, not API. The plan surface an
  embedder needs is unchanged: `plan_program`, `planned_commands`,
  `strip_confirm_tokens` (what a `PlanDigest` digests over), and `redact_keys`
  all stay public.
- **BREAKING (embedders):** the `LexerError::AmbiguousBoolean` and
  `AmbiguousBooleanLike` variants are gone — `LexerError` is public and not
  `#[non_exhaustive]`, so an embedder matching it exhaustively must drop the arms.

### Fixed
- **A whole class of dropped-I/O bugs was swept, not just patched** — a
  per-invocation I/O resource lived in one shared execution context, and a
  nested dispatch (a `$(…)` in a command's own arguments, a function body, a
  `source`d file) could take it and never give it back. Two instances were
  found and fixed; the remaining three members of the class were then audited
  field by field and pinned with tests that pass, so a sixth resource cannot
  join the class unnoticed. Each fix was written test-first, and the tests
  earned it: they rejected a wrong fix for the second instance, and they
  caught a case where only part of a stage's output was recovered.
- **The structured value a pipeline carries survives a `$(…)` or a function
  call in the consuming stage** — `seq 1 3 | jq -c .` returned `[1,2,3]` but
  `seq 1 3 | jq -c $(echo .)` failed with "trailing characters … looks like
  JSONL", because the nested dispatch took the sideband receiver out of the
  shared context and `jq` fell back to parsing the pipe text. Found by
  auditing the class below rather than by report.
- **A pipeline stage's stdout survives a `$(…)` or a function call inside it** —
  `echo $(echo sub) | cat` printed nothing at exit 0, and so did
  `f() { echo out; }; f | cat`. The kernel's `exec_ctx` is one shared slot: a
  stage moves its pipe writer into it for the whole dispatch, and a nested
  dispatch (a substitution in the stage's own argument list, a function body)
  snapshotted that writer and dropped it, leaving the stage with correct bytes
  and nowhere to send them. `source foo.kai | cat` lost its output the same
  way. Only a *non-last* stage was affected, and only when the nested work was
  a single command — a pipeline inside the substitution
  (`echo "$(echo a | cat)" | cat`) already worked, as did an assignment, which
  is not a pipeline stage at all. A substitution still reads the stage's
  stdin, as in bash.
- **A background job's stderr is the same stderr the foreground would see** —
  `execute_background` runs the pipeline without the statement-boundary drains
  that collect the kernel's stderr channel, so a pipeline stage's stderr and a
  command substitution's stderr inside `cmd &` were lost, and
  `/v/jobs/{id}/stderr` stayed empty where the foreground form reports. The
  background task now drains its own statement boundary.
- **The interactive REPL shows shell messages that ride stderr on a success** —
  the job announcement, `dd`'s status line, `read -p`'s prompt, and `which`'s
  partial-path diagnostic used to be dropped on success.
- **Every diagnostic kaish writes ends its own line** — `kaish -c 'cat /nope'`
  printed `cat: /nope: … (os error 2)` with no trailing newline, so the next
  output ran into it. kaish's own failure messages (builtins, the kernel's
  command-not-found and timeout) now end with exactly one newline; an external
  command's stderr stays byte-faithful, and a `read -p` prompt or a `1>&2`
  fold still passes through unterminated, as in bash. The `--json` error
  envelope carries the message as written.
- **A command substitution's stderr reaches the caller** — `x=$(cat /nope)` kept
  the exit code and discarded the reason; `echo $(cat /nope)` reported nothing at
  all. A substitution's stderr now joins the enclosing statement's stderr, as in
  `sh`, and never contaminates the substituted value.
- **An unterminated or malformed `$(` in a heredoc body is a loud error** — an
  unquoted heredoc expands like a double-quoted string, but a bad substitution
  was kept as literal text and the statement ran with it silently dropped.
  A quoted delimiter (`<<'EOF'`) is literal and unaffected.
- **The same in a `${VAR:-WORD}` default word**, at any nesting depth —
  `echo ${x:-$(echo hi}` exited 0.
- **An unterminated `$(` inside a double-quoted string is a loud parse error**
  — `echo "pre $(echo hi"` used to fabricate a closing `)` and run the
  substitution anyway whenever the remainder happened to parse on its own; it
  now reports "unterminated command substitution: missing `)`", matching the
  unquoted form.
- **`#` starts a comment only at the start of a word** — `echo abc#3` printed `abc`
  and silently dropped the rest of the line, `;` separators and whole commands
  included, at exit 0. It prints `abc#3` now, as bash and `sh` do.
- **A `#` that can join no word is a loud lexer error** — `echo $x#3` and
  `echo $(f)#3` name the quote fix instead of commenting the line away.
- **An arithmetic expansion after a mid-word `#` still expands** — the scanner
  extracted `$((…))` before the lexer and used the old comment rule, so
  `echo abc# $((1+2))` lost the expansion and failed to parse.
- **`echo $((1+2))#3` reports the mid-word `#` error** — a `#` glued to an
  expansion was re-lexed from the start of a fragment, where it looked like a
  fresh comment.
- **`"$café"` substitutes the variable named `café`, not the one named `caf`** —
  a double-quoted reference collected only the ASCII head of the name, silently
  substituted a *different* variable, and appended the rest as literal text.
- **`$😁` and `${😁}` reach the same variable** — the four doors to a name
  (`$x`, `${x}`, `x=`, and interpolation) each had their own rule for where a
  name ends; they now share one.
- **`for`, `read`, and `unset` reach the same variable a written name does** —
  each bound or removed a name without normalizing, so a loop variable or a
  `read` target spelled with a combining mark silently missed the value.
- **`export café=1` works, agreeing with `café=1`** — `export` kept an
  ASCII-only name rule and rejected what plain assignment accepted.
- **Every door refuses a name that does not read as what it is, not just the
  written spellings** — `for`, `read`, `unset`, `push`, `scatter --as`, and a
  quoted `"$x"` each took a name past the rule, so `a\u{200b}b` bound through
  one door and was refused by every read.
- **`export a.b=1` is refused and teaches the bracket form** — assignment
  already refused a dotted target and `${a.b}` is a loud brackets-only error,
  so `export` was the one door minting a variable no read could reach.
- **An argv `key=value` word is data, not a name** — `echo a\u{200b}b=bar` was
  refused as if the word were an assignment target; a word's bytes are its own.
- **E019: an assignment target holding an invisible character is refused in the
  syntax tree too** — the token scan cannot tell the second target in an
  env-scoped prefix (`x=1 BAD=2 cmd`) from an argv word, and the tree can.
- **`kaish -c`, a script, and the REPL print a parse or lexer failure's
  diagnostic directly** — `Error: execution failed` / `Caused by:` /
  `execution error: parse error:` used to bury the `line:col [parse]:
  <message>` and source snippet three layers deep; each now parses the
  source itself first and prints the diagnostic on its own. `--plan`/
  `--plan-file`'s JSON output, a validation failure, and every runtime
  failure (command not found, nonzero exit, a builtin error) are unchanged.
- **`yes`, `no`, `TRUE`, and `False` are ordinary words again** — the lexer rejected
  them as boolean-like, so `echo yes`, `cat no`, and `grep TRUE data.csv` failed
  before running, and `yes` could not even be named as a command.
- **Only lowercase `true` and `false` are boolean literals** — unchanged, and the
  rejection was never what made it so: `yes` was always a string.
- **`write` with no stdin and no content operand errors instead of truncating the
  file to zero bytes** — a missing operand destroyed an existing file and exited
  0, and `set -o trash` did not cover it. An empty pipe or redirect still
  truncates: that is an explicit request, a missing operand is not.
- **A binary value bound to an accumulating flag exits 1 instead of binding its
  base64 envelope as text** — `jq --arg`/`--argjson` and repeatable flags like
  `sed -e` used to bind `{"_type":"bytes",…}` as data. Same message and code as
  `printf`: decode with base64/xxd, or redirect to a file.
- **`grep --ftype`, `awk -v`, and `env -u` no longer call an envelope-shaped
  record "binary data"** — they sniffed the JSON shape, which the type gate
  above supersedes; a non-string value there is now a loud error, not a dropped
  filter.
- **A failed stdin pipe read is an error instead of "no stdin"** — the read path
  discarded the I/O error along with the bytes already read, so a stream that
  died halfway arrived as empty input.
- **An assignment with no command name takes the exit status of the last
  command substitution in its value, or 0 if there was none** (bash's rule,
  re-probed) — the status used to be swallowed, so `x="$(cmd)" || x="FALLBACK"`
  could never fire, `set -e` never tripped on a failed substitution, and
  `false; x=5` left `$?` stale at 1. Applies to `local` assignments too:
  kaish propagates the status where bash's `local` masks it.
- **`if`/`while`/`for`/`case` set `$?` to 0 when no body statement runs** —
  they used to leave the previous statement's status standing, so
  `for f in $(grep pat file); do …; done` with no matches left `$?` at grep's
  1 and a later `$?` read a failure that never happened. Only `$?` saw it:
  `||` and `set -e` always read the statement's own result, which was correct.
- **`touch` on an existing directory, or on a write-only (mode 0200) file,
  updates its timestamps and exits 0**, matching GNU `touch` — a directory
  can only be opened read-only (write raised EISDIR) and a write-only file
  can only be opened for write (read raised EACCES), so `LocalFs::set_mtime`
  now tries read, then falls back to write, covering both.
- **`$(...)` accepts `if`/`for`/`while`/`case` unquoted, matching the quoted
  form** — `x="$(for f in a b; do echo $f; done)"` already ran; the same body
  without quotes was a parse error, because `cmd_subst_parser` carried its
  own narrower pipeline/`&&`/`||` grammar with control structures declared
  out of scope. The body now parses through the same full program grammar as
  everywhere else, and a malformed body reports its error at the actual
  failure point instead of a generic message anchored at `$(`.
- **A `case` inside a nested `$(...)` no longer closes the substitution early
  on the case branch's own pattern `)`** — `X=$(echo $(case b in b) echo
  x;; esac))` exited 1 with "unterminated command substitution"; the body
  boundary is now a stack of `$(`/`(`/`case` frames instead of a flat depth
  counter, so a `)` resolves against the frame it actually belongs to.
- **`esac` used as an ordinary word inside `$(...)` no longer closes a case
  it doesn't belong to** — `esac` is also the literal bareword `"esac"` in
  argument position (same as `done`/`fi`), and a `case` genuinely still open
  around it (`X=$(case a in a) y=esac;; b) echo two;; esac)`) exited 1;
  the frame stack above pops a `case` frame only where a branch pattern (or
  the real `esac`) is actually expected — right after `case … in` or a `;;`
  — never mid-branch.
- **The same case-branch-`)` bug is fixed in `"$(...)"` (quoted) and in the
  lexer's argument-fusion pass** — both had their own, separately-broken
  version of the same flat counter; the quoted form now reuses the unquoted
  form's frame-stack scan instead of counting raw `(`/`)` characters, which
  also fixes a literal `(`/`)` inside a quoted argument of the substitution
  (`$(echo "(")`) breaking the same way.
- **A parenthesized case-branch pattern inside `$(...)` no longer leaves the
  branch stuck "awaiting a pattern"** — `X=$(case a in (a) y=esac;; b) echo
  two;; esac)` exited 1, because the `(` in `(a)` popped on its own `)`
  without telling the `case` frame beneath it the pattern was consumed, so a
  later bareword `esac` in the branch body closed the case early. The
  unparenthesized spelling (`a)`) already worked; both frame stacks (parser
  and lexer) now clear the case frame's `awaiting_pattern` when a pattern's
  leading `(` closes too.
- **`case` works as a `key=value` argv key inside `$(...)`** —
  `X=$(echo case=x)` exited 1 ("unterminated command substitution"), because
  the balance tracker pushed a case-statement frame on every `case` token,
  including one immediately followed by `=` (kaish already permits keywords
  as argv keys — `in=a`, `do=b`); the phantom frame then absorbed the
  substitution's real closing `)`. `case` is now excluded exactly like its
  keyword siblings when the next token is `=`.
- **BREAKING: a comment glued to a closing `)`, `]`, or `}` is a lexer
  error** — `case $x in a)# note` and `[[ -f f ]]# note` need a space before
  the `#`, where bash starts a comment. The lexer cannot tell a case pattern's
  `)` from a substitution's, and guessing would drop the rest of the line.
  This breaks *scripts*, not Rust: an embedder shipping `.kai` files should
  grep them for `)#`, `]#`, and `}#`, because the failure lands at runtime
  rather than at compile time. It is also a fix — `echo $(cmd)#7` used to
  silently become a comment and drop the rest of the line at exit 0, and is
  now loud. A `#` glued to a plain word (`abc12345#7`) is unaffected.
- **Unquoted barewords and paths accept any non-ASCII character** —
  `echo café`, `ls /tmp/日本語`, and `cd ~/文書` were lexer errors before this;
  every bareword/path rule now matches bash's "not whitespace, not an
  operator" word rule instead of an ASCII-only character class.
- **Flag names stay ASCII-only** — `--café` is still a loud lexer error,
  reported as a dedicated diagnostic instead of silently splitting into a
  truncated flag plus a stray bareword argument. `$café` is *not* an error:
  a later change in this release made variable names accept any script.
- **`set -o <name>` / `set +o <name>` on an unrecognized name exits 1 and
  names the valid set** (`glob`, `output-limit[=SIZE]`, `trash`) instead of
  silently no-opping — `set -o pipefail` used to exit 0 and leave an agent
  believing bash's pipefail safety was on, when `limits.md` documents kaish
  has none. `set -o output-limit=<unparseable size>` fails the same way
  instead of leaving the limit unchanged.
- **Variable names are identifiers in any script plus emoji, and are NFC-normalized** —
  `café=au-lait` and `😁=grin` work, and a name spelled with a combining mark and
  one spelled precomposed reach the same variable. Diverges from bash, which
  restricts names to `[a-zA-Z_][a-zA-Z0-9_]*`.
- **A name holding a character that does not show itself is a loud error naming the
  codepoint** — whitespace (`U+00A0`), zero-width characters (`U+200B`), and bidi
  controls (`U+202E`) make a name read as something other than what it is. The
  zero-width joiner stays legal between emoji, which is what makes a multi-glyph
  emoji one character.
- **Flag names stay ASCII-only** — `--café` is ambiguous between a flag and a
  literal word, so it is a loud lexer error naming the fix, rather than the
  generic "unexpected character" it was before.
- **`set -e` keeps the failing command's message, not just its exit code** —
  every site that turns a failure into `set -e`'s abort (a bare statement, a
  `for`/`while` loop body, a failed assignment substitution) discarded
  `out`/`err`/`data` in favor of an empty placeholder, so `set -e; cat /nope`
  exited 1 with nothing on stderr. `-e` still aborts the statement list
  exactly as before; only the reason now survives with it. `exit N`/`return
  N` are unaffected — those never carried a message of their own.

## [0.14.1] - 2026-08-14

### Added
- **`${s[0:5]}` slices a string** — the same brackets as a list slice and the
  same rules: start:end, end-exclusive, negatives counting from the end
  (`${s[-3:]}`), either bound omittable. Counts **characters, not bytes**, so a
  multi-byte character is never split. A string is sliceable but not indexable:
  `${s[0]}` is a loud error naming the slice form.

### Fixed
- **`${s:0:5}` is a loud error instead of silently expanding to nothing** —
  bash's `:offset:length` is a different convention from kaish's start:end
  brackets, and it used to vanish: `"${d:0:4}/file"` became `/file`, pointing a
  destructive command at the wrong path. The error names the form to write.
- **A pipeline no longer swallows the session's stdin** — `seq 1 2 | cat; cat`
  dropped everything piped into kaish, even though `seq` never reads stdin at
  all. What the first stage does not consume is left for the next statement,
  matching bash.
- **`read` takes one line and leaves the rest** (GH #199) — it drained stdin to
  EOF and kept only the first line, so `read x; read y` bound `x` and then
  failed "no input available", and everything after line one was gone.
  `read x; cat` now hands `cat` the remainder, over a buffered stdin and a
  streaming pipe alike.
- **`read` on empty stdin fails (exit 1) instead of binding an empty string** —
  end of input and a blank line were indistinguishable; `printf '' | kaish -c
  'read x'` now exits 1 and `printf '\n' | …` still binds `""` and exits 0,
  matching bash.
- **A pipeline's first stage now gets the whole of a combined stdin, not just
  the buffered half** — an embedder seeding both `ExecuteOptions::with_stdin`
  (a peeked prefix) and `execute_with_pipe_stdin` (the live remainder) on one
  call had the remainder silently dropped from the first stage: a non-empty
  buffered prefix was mistaken for a redirect, so the live half never rode
  along and any downstream filter (`grep`, `wc`) never saw it.
- **`grep` and `cat`'s streaming fast path no longer skips a buffered stdin
  prefix** — after `read x`, `read x | grep pattern` and `read x | cat`
  streamed only the live pipe, silently never searching or copying the bytes
  `read` had already buffered. `head` already guarded against this; `grep`
  and `cat` now do too.
- **Leaving a block early no longer discards what it already printed** —
  `for f in a b; do echo $f; exit 3; done` and `if true; then echo x; exit 1; fi`
  both exited with the right code and printed nothing. `exit`, `return`, and
  `break N`/`continue N` now carry the output out of loop bodies, `if`/`case`
  branches, and `&&`/`||` chains alike.

## [0.14.0] - 2026-08-13

### Added
- **`plan_program(source)` and `Kernel::plan_program(source)`** — every
  statement's `Plan` plus its parsed index, without executing anything, so an
  embedder can judge what a statement asked for before anything it names
  happens. Literal `--confirm` keys are redacted and never returned; the
  caller already holds the source.
- **`Plan`/`PlannedCommand`/`PlannedRedirect`/`PlannedValue`** — the statement
  rendered back unexpanded (`${HOME}` as written; truncated at 8 KiB with a
  marker naming the limit), every command it would run, and its variables:
  `free_variables` (names it reads) and `bound_variables` (names it lexically
  binds). A name that is both read and lexically bound lands bound, never
  free — the safe direction, since peeking it would judge the statement
  against a value it replaces.
- **`Kernel::get_var` over `free_variables`** closes the analysis loop — plan a
  statement, look up what it depends on, decide with live values in hand.
- **The read set is complete against a statement's *lexical* surface, not
  against runtime binders** — `read`, `export`, `unset`, and `push` take
  variable names as arguments, so `read TOKEN && curl -H "Authorization:
  $TOKEN"` reports `TOKEN` as free and peeks the value from before the `read`.
- **`PlanDigest`** — a content identity for a plan, digested over its rendered
  text with any presented credential stripped, so `rm x` and
  `rm --confirm=<key> x` digest the same. The embedder computes it; the type
  only carries it, which keeps `kaish-types` dependency-light.
- **`ToolSchema.operations`** — the dotted effect ids a tool declares
  (`fs.remove`, `fs.overwrite`, …), in `tools --json`, so an embedder learns
  that `rm` removes a path without having to recognize the name `rm`.
- **`KernelConfig::with_kill_children_on_parent_death(bool)`** —
  `PR_SET_PDEATHSIG(SIGKILL)` on external commands, so a killed kaish cannot
  orphan them. On by default for `agent()`/`agent_with_root()`, off elsewhere;
  Linux only.
- **`/v/jobs/{id}/stdout` and `/stderr` are back, and live** — an external
  command's output tees into the job's stream per 8 KiB chunk; a builtin still
  lands its output once at completion, and only a pipeline's last stage
  reaches `stdout`.
- **`JobManager::streams`/`read_stdout`/`read_stderr`** — `None` for an
  unknown job, `Some(vec![])` for one that has written nothing yet.
- **`BoundedStream::changed_since(seen_total_written)`** — await new data or
  close instead of poll-looping; returns immediately on a closed stream.
- **`KernelConfig::with_job_manager(Arc<JobManager>)`** — hand the kernel an
  embedder-owned `JobManager` so `cmd &` jobs survive a kernel built per
  request.
- **`Kernel::cancel_all_jobs()`** (GH #245) — cancel every tracked background
  job in one call, the same lever `kill %N` uses.
- **`JobId`/`JobStatus`/`JobInfo` derive `Serialize`/`Deserialize`** (GH #241)
  — `JobId` transparent as a bare integer; `JobStatus`'s pinned wire spelling
  is lowercase (`"running"`/`"stopped"`/`"done"`/`"killed"`/`"failed"`); `Display` stays capitalized for human-facing text;
  `schemars::JsonSchema` sits behind the `schema` feature.
- **`JobInfo` gains `exit_code`, `started_at`, `finished_at`, and `pgids`**
  (GH #243) — timestamps serialize as RFC 3339 UTC strings with millisecond
  precision on every surface, and `pgids` reports the real OS process groups.
- **`JobManager::try_result(JobId)`** (GH #243) — a non-blocking read of a
  finished job's result.
- **`JobId` implements `Ord`/`PartialOrd`** (GH #247) — sorts in spawn order.
- **`StreamStats` derives `Serialize`/`Deserialize`** (schema-gated
  `JsonSchema` too).
- **`kill` accepts the bash/POSIX signal shorthand** (GH #198) — `kill -9 %1`,
  `-STOP`, `-SIGSTOP`, case-insensitive; a fixed set of 9 names plus any
  numeric signal, and an unsupported name exits 2 naming the nine that work.
- **`kaish-help`: three missing Foundations fragments** — a compound statement
  cannot feed a pipe, `[ … ]` is not a command, and bare `yes`/`no` are lexer
  errors; all three now reach `Recipe::agent_onboarding()` and
  `tool_description()`.
- **`Selector::with_overlay()`/`without_overlay()`** (`kaish-help`) —
  chainable opt-in for the new `Concept::Overlay` on any `Recipe`.
- **Writing style guide** (`docs/style.md`) plus a Terms glossary in
  `README.md` and `CLAUDE.md` — weights, not gates, groomed at the point of
  touch.

### Changed

- **BREAKING: comma is significant only inside a `[...]`/`{...}` literal or
  pattern** — `sed -n 1,3p`, `cut -f 1,3`, `sort -k 2,2n`, and `echo a,b,c`
  work unquoted; comma stays a separate token wherever a bracket pair actually
  opens, so list/record literals and brace expansion are unaffected.
- **BREAKING: `Kernel::shutdown` takes `&self`** and waits at most
  `kill_grace + 3s` per job instead of blocking forever on one `sleep 3600 &`
  (GH #245).
- **BREAKING: `EmbeddedClient::shutdown` actually shuts the kernel down**
  (GH #245) — it was a no-op; it now blocks up to `kill_grace + 3s` per
  tracked job.
- **BREAKING: `kill %N` keeps the job** on the new terminal status
  `JobStatus::Killed` (wire `"killed"`, status file `killed:{code}`) with its
  result intact until reaped, so `wait %N` after a kill returns the result
  (#244).
- **BREAKING: `kill %N` confirms the death** — bounded by `kill_grace + 3s`,
  prints what it did, and `--no-wait` returns at dispatch (#244).
- **BREAKING: `jobs --json` emits the serialized `JobInfo`** plus a `path`
  field, so the wire shape follows the type; rows gain
  `exit_code`/`started_at`/`finished_at`/`pgids`, each present only when set.
- **BREAKING: `status` in `jobs --json` is lowercase** (`"failed"`, not
  0.13.0's `"Failed"`), matching `/v/jobs/N/status`'s vocabulary — the two
  disagreed before.
- **BREAKING: `kaish-help`'s overlay-mode guidance is opt-in** — the
  `--overlay` paragraph left the default recipes for its own
  `Concept::Overlay`; an overlay-using embedder opts back in with
  `.with_overlay()`.
- **`JobManager::list`/`list_ids` sort ascending by `JobId`** (GH #247) —
  `HashMap` iteration order flaked snapshots and MCP callers.
- `kill`/job polish (#244): at most 100 finished jobs retained
  (`set_finished_retention`), a stale process group
  (ESRCH) no longer aborts the kill, a stopped job also gets `CONT`, and
  `wait %N` reports `[N] Killed`, not `[N] Failed`.
- **`docs/EMBEDDING.md` documents three previously-silent job-system
  boundaries** (GH #245, #247) — `reset()` leaves background jobs running;
  only `kill %N`/`cancel_all_jobs`/`shutdown` reach a `&` job; a torn-down
  tokio runtime kills a background job silently.
- **Twenty-three builtins no longer publish clap mechanism as a parameter's
  description** — models were being shipped `Sink — to_argv() always emits --`.
- **`sed --in-place` documents the real `-i.bak` limit** (suffix tracked in
  GH #180); example labels in `sed`/`grep`/`kill`/`jq` are imperative.
- **`escape hatch` is a kaish term** (`README.md`, `CLAUDE.md`).
- **Retired the "passes `shellcheck --enable=all`" claim** (GH #201) — no
  ShellCheck dialect models kaish's extensions; the kaish validator is the
  only checker that sees them.
- Allocator churn cuts, behavior unchanged (GH #48): `grep` over a tree
  allocates 70% fewer bytes, many-command scripts make 18% fewer allocations,
  brace-free glob patterns skip brace expansion.

### Removed

- **BREAKING: the confirmation latch is removed, with nothing replacing it** —
  0.13.0 held `rm` and every truncating overwrite at exit 2 until it was re-run
  with `--confirm=<nonce>`; the operation now runs.
- **BREAKING: `--confirm=<token>` no longer parses** on `rm`, `tee`, `patch`,
  `sed`, `write`, `cp`, `mv`, or as `dd`'s `confirm=` operand — passing it is a
  usage error (exit 2), because the latch it answered is gone.
- **BREAKING: the latch's embedder surface is removed** —
  `Kernel::confirm`, `ExecResult.latch`/`latch_request()`, `LatchRequest`,
  `JobInfo.latch`, `JobStatus::Latched` (wire `"latched"`),
  `/v/jobs/{id}/latch`, `set -o latch`, `KAISH_LATCH`, and
  `KernelConfig::with_latch`.
- **An embedder that gated destructive operations through the latch now reads
  `plan_program(source)` and decides for itself** before running the statement —
  see `docs/EMBEDDING.md`, "Command analysis".
- **BREAKING: `kaish-trash empty` takes a bare `--confirm`** — it still refuses
  without it (exit 2), but the nonce round-trip went with the latch.
- **`set -o trash` is untouched** — an overwrite or delete stays recoverable,
  so the recoverable path out of a destructive operation survives the latch.

### Fixed
- **`help limits` and `docs/LANGUAGE.md` said scatter returns results in
  completion order** — it returns them in item order and always has.
- **`docs/LANGUAGE.md` listed the `test` builtin as nonexistent** — `test` has
  shipped since 0.11.0; only `[ ]` is missing.
- **A panicked background job no longer reports as an ordinary `exit 1`**
  (GH #247) — it is logged and named instead of reading as a clean failure.
- **`/v/jobs/N/status` reports `stopped` for a Ctrl-Z-stopped job** (#252) —
  it read `running` forever.
- **`grep -c` over multiple files prints a `name:count` line per file** (GNU
  parity), zero counts included.
- **`kill` signals every target** — `kill %1 %2` used to drop `%2` silently;
  a failing target no longer stops the rest, and any failure exits 1.
- Stopped-job liveness: a Ctrl-Z'd job no longer hangs `Kernel::shutdown`;
  `wait %N` on one fails immediately with the `bg`/`fg` hint instead of
  polling forever; a job that stops mid-`wait` no longer hangs the waiter;
  `bg`'s reaper waits with `WUNTRACED` so a re-stopped job reads `Stopped`.
- **`fg` marks a job Running only after `SIGCONT` succeeds** (GH #161) — a
  failed handoff reclaims the terminal and leaves the job `Stopped`.
- **REPL `exit` no longer waits on a backgrounded job** (GH #162) — matching
  bash's `huponexit`-off default.
- Spill contract (GH #212, #250): a background job that spills reports
  `failed:3`, a spilled scatter worker exits 3 so `gather` reports 123, a
  spilled `pre_scatter` stage short-circuits `scatter`, a post-overflow spill
  says `tail only at <path>`, and `apply_spill_contract` is idempotent.
- **`scatter`/`gather` option errors honor `--json`** (GH #222).
- **The test-only dispatch twin reports exit 126 for a directory or
  non-executable `/`-path** (GH #229), matching production.
- **`grep -r --encoding=<bad-label>` is a loud usage error (exit 2)** naming
  the label — it used to be indistinguishable from "no matches".
- Signal-name parity: `--signal NAME` is case-insensitive, and hermetic and
  `subprocess` builds read the same fixed 9-name table.
- **`--json` applies to `raw_argv` builtins** (`test`, `kill`).
- Doc fixes: `wait`'s flag description no longer claims a PID path;
  `help limits` recursion cap corrected to 48 (`MAX_RECURSION_DEPTH`);
  `cp`/`mv` publish real `-n`/`--no-clobber` descriptions;
  `cargo doc` builds warning-free and CI denies regressions.

## [0.13.0] - 2026-07-18

### Added
- **`OutputData.rich_json` now persists through serde** — the `--json` render
  override (set by `grep --json`, available to any builtin) was
  `#[serde(skip)]`, so an embedder could not store a builtin's rich structured
  output on a record and read it back. kaijutsu stores it on a CRDT block.
- `rich_json` serializes only when `Some`, so the common `None` case is
  unchanged on the wire.
- **Decoding a `Some` `rich_json` needs a self-describing format** — JSON and
  CBOR work; postcard and bincode lack the `deserialize_any` that
  `serde_json::Value` requires.

### Fixed
- **Arg-binding polish** (GH #189) — four gaps in the shared arg binder,
  verified against current code after #188 and #231:
  - A `key=value` after `--` is literal data for every word-assign builtin
    (`export -- A=1`, `alias -- ll=val`), as it always was for every other tool.
  - `unalias -- foo=bar` no longer fails with a clap "unexpected argument"
    error.
  - `--flag=true` and `--flag=false` now bind as flags for every schema-aware
    builtin; `seq --json=true` used to exit 2. This covers `--json`, which sits
    in no builtin's own schema.
  - An undeclared short flag (`-t explorer`) before an unconsumed positional
    under a `map_positionals` schema now raises the same ambiguity error the
    long form (`--type explorer`) has given since GH #188; it used to bind as a
    bare bool and misroute the value.
  - An unquoted glued redirect target (`> /tmp/$(echo x).txt`) gets a "quote
    the redirect target" hint instead of a generic parse error.
  - The no-token-pasting guard now covers args after `--` and a flag glued to a
    following fragment (`--flag$(echo x)`), which used to split silently into
    several positionals. Glued short-flag values (`cut -d,`, `grep -A1`) are
    unaffected.
- **BREAKING:** `ExecContext::stdin` and `ExecuteOptions::stdin` carry `Vec<u8>`
  instead of `String` (GH #176). `set_stdin`/`with_stdin` take
  `impl Into<Vec<u8>>`, so `&str` and `String` call sites still compile.
- A `< binfile` redirect over non-UTF-8 content, or an embedder's
  `ExecuteOptions::with_stdin(Vec<u8>)`, now reaches a byte-aware builtin
  (`wc -c`, `cat`, `cmp`) intact instead of erroring at redirect setup. A
  text-only builtin (`grep`, `sed`) still refuses binary loudly, at the point it
  asks for text.
- **BREAKING:** `ExecContext::read_stdin_to_string` is removed
  (embedder-facing) — it decoded lossily to `U+FFFD`. Use `read_stdin_to_text`
  (loud on binary) or `read_stdin_to_bytes` (byte-clean).
- **`wc -m`, `-w`, and the default now refuse invalid UTF-8 loudly** (GH #176)
  — lossy `U+FFFD` decoding over-counted a binary stream's chars and words.
  `wc -c` and `wc -l` are byte-level counts and are unaffected.
- **`xxd -r` refuses invalid UTF-8 loudly** instead of decoding a
  `U+FFFD`-mangled hex string into wrong or truncated bytes. Fixed for both the
  stdin and file-path input sources, which share a read path.
- **`push` accepts a bracket-path target** (`push services[web][tags] item`),
  not just a top-level bareword — the target is fused verbatim into a path
  instead of glob-expanded (GH #183).
- **A `]` inside a quoted subscript key no longer breaks the subscript**
  (`${r["weird]key"]}`) — a quoted key runs to its own closing quote before the
  terminator is looked for (GH #183).
- **An unquoted multi-word record value now names the mistake and shows the
  quoted fix** — `{msg: hello world}` used to give a generic parse error
  (GH #183).
- **A bad `$((...))` no longer fails silently** in three places: string
  interpolation (`"$((1/0))"`), and a scatter/gather flag value's bare and
  quoted forms (`scatter --limit $((1/0))`). All three now propagate the real
  arithmetic error (GH #183).

### Added
- **`ExecuteOptions::interrupt`** — a polled interrupt check for an embedder
  whose thread cannot fire `cancel_token` while execution runs, such as
  single-threaded wasm reading a SharedArrayBuffer flag the page's main thread
  flips.
- The kernel polls the check at its existing cancellation checkpoints and maps
  a firing check to the same exit-130 path as `Kernel::cancel()`; session state
  survives. It is per-call and cleared on every exit path. First consumer:
  state-preserving Ctrl-C in the kaish-extras browser playground.

### Added
- **Flag completion helpers in `kaish_client::completion`** (GH #202) —
  `current_command(line, pos)` returns the command word governing the statement
  under the cursor; `flag_candidates(params, word)` returns a tool's canonical
  `--long` and `-x` spellings from its `ParamSchema`s.
- Snake-case field-id aliases stay reachable but are not offered as candidates.
  First consumer: the kaish-extras browser playground; the native REPL can adopt
  the same pair.

### Fixed
- **An external command that cannot spawn under a virtual working directory**
  (CoW overlay, in-memory VFS mount, `/dev`) now names the real cause instead of
  a misleading `command not found`; the exit code is still 127.
- The message suggests a fix — a kaish builtin, `cd` to a real path, or
  `kaish-vfs commit` to materialize a CoW overlay.
- A command that genuinely is not in PATH still gets the plain
  `command not found` (GH #181; cross-layer symlink, whiteout, and mtime
  semantics stay parked in that issue).
- `cargo test -p kaish-client` alone no longer fails the cwd test — the tests
  assert localfs-flavored behavior and now declare `localfs` as a
  dev-dependency feature instead of inheriting it from a workspace sibling.

### Added
- **`kaish_client::completion`** — `CompletionContext`,
  `detect_completion_context`, and `word_start` move out of the REPL into the
  client crate, so every frontend answering Tab shares one detector. The REPL
  now consumes it.
- `EmbeddedClient` is browser-safe: its blob-id timestamp goes through
  `kaish_types::clock`.
- **`ToolArgs::to_argv_excluding`** — like `to_argv()` but skips the named keys
  given, so a builtin that reads one of its own named params raw keeps a
  `Value::Bytes` payload past the argv/text boundary (GH #218).
- `to_argv()` delegates to it with an empty exclude list; `write`'s `content`
  param is the first user.

### Removed
- **BREAKING:** `output_limit::spill_aware_collect` is gone, with its private
  helpers (`collect_stderr`, `collect_stdout_with_spill`, `handle_overflow`,
  `drain_in_memory`, `extend_ring`, `stream_to_spill`). Dead since GH #133
  item 2 moved external-process capture onto `BoundedStream`/`drain_to_stream`,
  with spill applied at the pipeline level after capture.
- `OutputLimitConfig` and the disk and memory spill machinery it drives are
  unaffected.

### Changed
- **BREAKING:** `ToolArgs::to_argv()` returns
  `Result<Vec<String>, ToolArgvError>` instead of `Vec<String>` (GH #164) — a
  named or flag argument holding `Value::Bytes` is now a loud error, not the
  silent `[binary: N bytes]` placeholder.
- Every clap-based builtin's named arguments are loud on binary; GH #120's
  `seq --separator` and `cut --fields`/`--characters` fixes simplify back to
  reading the clap-parsed field directly.
- Positional `Value::Bytes` is unaffected — a clap-reflected positional field is
  a validation-only sink no builtin reads, so `push` and `write` still accept
  binary content through positionals.
- **`uname -o` (and the tail of `uname -a`) now reports `kai`** instead of
  `Kaijutsu` — the shell's identity belongs to kaish, not to one embedder.
  Match `kai` when detecting the platform; sysname is still `kaish`.

### Added
- **The kernel runs in the browser** (`wasm32-unknown-unknown`) — any
  wall-clock touch, including mounting a `MemoryFs`, used to hit std's
  unsupported-platform shim and panic.
- Clock acquisition routes through `kaish_types::clock` (`system_now()` plus an
  `Instant` alias), which reads the JS clock via `web-time` on the browser
  target and is the std clock everywhere else. Native and WASI builds gain no
  dependency, and types stay `std::time` in every signature.
- Browser embedders enable getrandom's `wasm_js` backend per its docs; the
  kaish-extras `kaish-web` crate is a working embedding.

### Fixed
- **`awk -v` and `env -u` fail loudly on a binary occurrence** (GH #217, found
  by a kaibo review of PR #215) instead of dropping it — a binary occurrence of
  these repeatable-value flags vanished, and the builtin ran as if the flag had
  never been given.
- Both now delegate to the shared `read_repeatable_strings` helper that `grep`
  and `glob` use for `--ftype`, `--include`, and `--exclude`.
- **`scatter` and `gather` error paths honor `--json`** — a bad flag or a stdin
  read failure used to leak a plain-text message instead of the standard
  `{"error","code"}` envelope (found by a kaibo review of merged PR #215).
- `owns_output` now opts a tool out of the kernel's `--json` rendering only when
  the result succeeded. It used to skip failures too, across the whole
  `owns_output` class, clap parse failures included.
- **Case patterns accept dash and plus bare words** (GH #144) — `---`, `-`,
  `--`, `-x`, `+foo`, and alternations like `-h|--help) ...` used to fail to
  parse.
- A dash or plus bare word now stops at an unquoted shell operator (`()|&;<>`)
  instead of running to the next whitespace, so `---)` keeps its closing paren
  for the branch parser.
- **External-command output that overflows the 10MB capture buffer with output
  limiting off now exits 3** (GH #191) with a stderr marker naming the bytes
  lost and the total written. It used to report clean success with its head
  quietly gone.
- Output limiting is off by default in the REPL, embedded, and test
  configurations. The marker always lands in stderr, never prepended into
  stdout, since stdout may be binary.
- **Bare `${X:-${Y}}` works** (GH #173) — a nested braced reference in an
  unquoted default word was a parse error; the reference now extends to the
  balanced closing brace, matching the quoted form and bash.
- Defaults nest to any depth (`${A:-${B:-${C}}}`); an unbalanced reference is a
  loud `unterminated variable reference` error.
- **`printf`'s `%Ns` width pads by display width, not UTF-8 byte length**
  (GH #154) — a CJK or emoji argument to `%10s`, `%-10s`, or `%5c` was
  under-padded, the same class as #130's table-alignment fix. `awk`'s `sprintf`
  shares the formatter and the fix.
- `%.Ns` precision truncates by character count, so it cannot split a UTF-8
  codepoint.

### Added
- **GitHub Actions CI** (`.github/workflows/ci.yml`) — every PR and push to
  `main` runs the workspace test suite, clippy with warnings denied on test
  targets too, the kernel's no-default-features check, and the `wasm32-wasip1`
  build. Publishing to crates.io stays manual (the `/release` runbook).

### Changed
- **Lexer pipeline rewritten around one composed scanner** (GH #95) — one
  quote, escape, and comment aware pass extracts heredocs and arithmetic
  together and records a complete replacement table, so every token span is an
  exact original-source byte range, including everything after a heredoc. The
  token vocabulary is unchanged.
- **Arithmetic glued to a word is now a loud parse error** with a quoting hint;
  `echo $((1+2))abc` used to print raw internal marker text. kaish does not
  produce bash's `3abc` — quote the word instead.
- **`$((expr))` inside a bare `${...}` reference is a new loud lexer error**
  (`ArithmeticInVarRef`, e.g. `${X:-$((1+2))}`) instead of leaking marker text
  into the default value. The same construct inside a double-quoted string keeps
  working via string interpolation.
- **Heredoc delimiter words take bash-style whole-word quote removal**
  (`<<EO"F"` is delimiter `EOF`, literal), instead of stopping at the first
  closing quote.

### Fixed
- **`echo "a << b"` and `# see <<EOF` no longer misfire heredoc collection** —
  the heredoc scanner now understands quotes and comments.
- **An apostrophe in a heredoc body no longer breaks later arithmetic** —
  `don't` in a body used to disable every following `$((..))`. A literal `$((`
  in a `<<'EOF'` body is prose, not an unterminated-arithmetic error.
- **Arithmetic inside command substitution works** — `echo $(echo $((1+2)))`
  prints `3` (bash parity). Substitution bodies were skipped by the arithmetic
  pass and never re-lexed.
- **Fused words keep their exact source text** — `a:007` no longer collapses to
  `a:7`, and `007*` globs as `007*`.
- **An argv `=` no longer suppresses glob fusion** — `grep -E = [a-z]*` sees
  `GlobWord("[a-z]*")`; only real assignments (`x = [a b]`, `local x = [ab]`,
  subscripted lvalues, env-prefix chains) put their RHS at value position.
- **`$( )` bodies get fresh lexer context** — `[[ -n $(x=[a]) ]]` no longer
  leaks test-expression state into the substitution, and an unterminated
  literal inside `$( )` no longer poisons the enclosing statement.
- **`$#` before arithmetic** — the `#` of `$#` no longer opens comment state in
  the scanner (`echo $# $((1+2))` works).
- **Two heredocs on one line both collect their bodies**; the parser then
  rejects the ambiguous stdin with its own clear message. The second heredoc
  previously vanished into a mangled token stream.

## [0.12.0] - 2026-07-12

### Added
- **`jobs --json` rows and scatter/gather rows carry the confirmation-latch
  object** for a `Latched` entry (nonce, paths, hint, ttl) — a caller can act on
  a gate straight from the row instead of a second `/v/jobs/N/latch` read.
- **`Kernel::confirm` retires the originating background job after a successful
  confirm** — the job leaves `jobs` instead of lingering as `Latched`, mirroring
  the manual `kill --discard %N` path.
- `LatchRequest` gains an optional `job_id` back-reference, set when the gate
  came from a backgrounded job (`rm x &`).

### Changed
- **The reference REPL is ignore-aware by default** (GH #134) — interactive,
  `-c`, and script modes load `.gitignore` and the default ignore list (`.git`,
  `target`, `node_modules`, …) at Advisory scope.
- `glob`, `tree`, `grep`, and `ls` filter; `find` stays POSIX-unrestricted.
  `--no-ignore` unfilters one call, `kaish-ignore clear` a session.
- A new `IgnoreConfig::interactive()` preset carries this; bare embedded kernels
  (`transient`, `named`, `isolated`) keep the unfiltered default.

### Fixed
- **`seq --separator`, `cut --fields`/`--characters`, and `awk
  --field-separator` now error loudly on a binary value** (GH #120) instead of
  misbehaving silently. All three now read the raw `ToolArgs` value before their
  own clap-parsed field, mirroring the `checksum --check`/`patch --file` fix
  from GH #93 item 1.
- `to_argv()`'s re-serialization had already stringified the binary into a
  `[binary: N bytes]` placeholder by the time clap saw it, so a guard on the
  raw-value fallback alone never ran.
- `seq` spliced the placeholder text between the generated numbers.
- `cut` parsed the placeholder as zero valid field or character indices and
  emitted one blank line per input line.
- `awk` set the placeholder as the literal `FS`, so every line became a single
  field.
- **`scatter --timeout` no longer misclassifies a worker that completes right at
  the timeout boundary.** A worker that finished at or just before the deadline
  could still read the timeout flag and report `timed_out: true` with exit 124,
  and `gather` then penalized the whole run with exit 123.
- The worker's own result is now authoritative: completion wins ties.
- **The REPL's interactive table and column output align CJK/emoji cells
  correctly** (GH #130) — column widths came from UTF-8 byte length, so "你好"
  (6 bytes, 4 display columns) was under-padded and every later column
  misaligned. Width math now uses `unicode-width`.
- That fix is cosmetic and interactive-only; `--json` and other structured
  output are unaffected.
- **The REPL now warns on a failing rc-file line.** A typo'd command or a failed
  `source` in `~/.config/kaish/init.kai` or `~/.kaishrc` returns a nonzero exit
  code, not an `Err`, and `load_rc_file` only warned on the latter — leaving a
  half-loaded environment with no indication why.
- The warning names the exit code and any diagnostic text.
- **A confirmation latch raised mid-pipeline (`set -o latch`) now survives a
  later stage's success.** `rm x | echo done` used to exit 0 with `.latch` lost,
  even though `rm` genuinely gated and the file was never touched — only the
  last stage's result survived.
- A gated stage now sets the pipeline's exit code to 2 and carries its
  structured `.latch` through; the first latch wins if several stages gate.
- **`bg %1` and `fg %1` accept the POSIX jobspec form.** Both parsed the job
  argument as a bare number, so `%N` — already accepted by `kill`/`wait` —
  failed with "invalid job id: %1". Both now strip a leading `%`.
- **`wait %1 --json` on a latched background job surfaces the confirmation nonce
  under a `latch` key** instead of a bare `"[1] Latched\n"` JSON string with no
  way to fulfill the gate.
- A latched result's `--json` handling is now one canonical path regardless of
  whether the result also carries text output.
- **Shebang'd `.kai` scripts now report correct parse-error line numbers**
  (GH #127). `run_script` stripped the shebang line, shifting every later line
  number down by one — a syntax error on line 43 was reported at line 42. The
  line is now blanked out instead of removed.
- **`expand_paths` now goes loud on a list, record, bool, or null path operand**
  (GH #121), closing the gap the `Value::Bytes` guard (#117) left in the same
  catch-all. `cat`, `head`, `tail`, and `wc` used to drop such an argument and
  read stdin instead.
- **`bg` no longer marks a job Running when its `SIGCONT` fails.** The Stopped
  flag was cleared before the `killpg(SIGCONT)` call, so a failed signal left
  the job Running in `jobs`/`wait` with no live process and no reaper.
- `bg` now marks the job Running only after a confirmed `SIGCONT`.
- **`key=value` reassembly (`WordAssign`) now errors loudly on binary** instead
  of splicing the `[binary: N bytes]` placeholder (GH #116). This covers
  `-v a=$BIN` value-flag reassembly (`consume_flag_positionals`), `test`'s
  raw-argv binder, and the general `key=value` positional path (`dd if=$BIN`,
  `cat foo=$BIN`).
- The scheduler's sync `build_tool_args` twin, on the scatter/gather flag-value
  path, is fixed the same way.
- **`alias`, `unalias`, `unset`, and `kill --signal` now error loudly on a
  binary operand** instead of treating the `[binary: N bytes]` placeholder as a
  literal alias, variable, or signal name (GH #116).
- **A repeatable flag bound to binary (`grep --ftype=$BIN`, `glob
  --include=$BIN`) now errors loudly** (GH #116). A single binary occurrence
  used to vanish from the filter, so the flag was neither applied nor refused.
- **`kaish-ignore` changes now persist past their own statement.** Every runtime
  mutation (`add`, `clear`, `defaults`, `scope`) was dropped at the end of its
  statement, so the documented `kaish-ignore add .gitignore` rc-file recipe did
  nothing.
- The per-command context sync copied back cwd, aliases, and output limit, but
  not the ignore config.
- **Command substitution (`$(...)`) no longer leaks session-config mutations.**
  `x=$(kaish-ignore clear)`, `$(kaish-output-limit off)`, and `$(unalias name)`
  used to mutate the persistent kernel session past the end of the `$(...)`.
- `$(...)` already isolated `cd` and variable assignments; it now also isolates
  `aliases`, `ignore_config`, and `output_limit`, the same fields #138 fixed for
  the plain-statement path.
- **`glob --include` now actually filters.** It was a complete no-op: the walker
  consulted only exclude rules, so `glob '*' --include='*.rs'` listed
  everything.
- Include semantics are now rg-like — when include patterns exist a file must
  match one of them by relative path or basename; directories are still
  traversed so included files below them are reached, and exclude patterns still
  prune whole subtrees.
- `grep --include` half-worked through a separate walk-pattern hack, now removed
  in favor of the same filter.
- **Repeated `--include`/`--exclude` accumulate in `glob` and `grep`.** Both
  were bound single-valued, so repeating the flag kept only the LAST pattern —
  `grep -r TODO . --include='*.rs' --include='*.toml'` silently searched only
  the toml files, a false negative.
- `glob`'s own help already said the flag could be repeated. Repeats now
  accumulate like `--ftype` always has.
- **A malformed numeric flag value now errors** instead of silently meaning
  "unlimited" or "disabled". `glob --depth=abc`, `tree -L abc`, and
  `find -maxdepth xyz` all exited 0 and walked with no depth limit;
  `spawn timeout=abc` DISABLED the timeout, leaving an unbounded child.
- `split --limit` and `head -c` wrapped negative values through `usize`;
  negative values are now refused rather than wrapped.
- `glob --type=<unknown>` errored silently into "files only" and is now a usage
  error.
- **`spawn`'s own help examples didn't work.** `help spawn` taught
  `spawn command="cargo" argv=["build"]`, but that word-assign form never binds
  for spawn — the whole token became the program name and exited 127. The
  examples now show `spawn --command cargo --argv build`.
- **Unquoted `glob **/*.rs` now works: the pattern reaches the builtin as
  written.** The kernel's argv glob expansion pre-expanded the bare pattern, so
  `glob` bound the first path as its "pattern", ignored the rest, and printed
  exactly one file — after walking the tree twice.
- The builtin's own examples (and agents following them) spell the pattern
  unquoted. Quoted patterns behave as before.
- **A dash-only operand no longer loses its leading dashes.** `echo ---` printed
  `-` instead of `---`: the lexer's plain `--` literal always won a length tie
  against any
  `--`-prefixed word whose 3rd character wasn't a letter, truncating the word
  and leaving a spurious end-of-flags marker (#137).
- The same bug broke `echo --=x` (→ `= x`) and `echo --1` (→ `1`), and made
  `echo -- ---` a parse error. All now lex as one literal word.
- **`spawn --timeout` no longer leaks the child process.** On timeout the
  `wait_with_output()` future, and the `Child` it owned, was dropped without
  `kill_on_drop` set on the `Command`, so the OS process kept running past the
  124 exit — a real leak for an agent that times out spawns repeatedly.
- `kill_on_drop(true)` is now set at command construction.
- **`jq -n -s` now wraps the synthetic null input in an array.** `-n`/
  `--null-input` short-circuited to a bare `Value::Null` before the `-s`/
  `--slurp` branch was consulted, so `jq -n -s '.'` produced `null` instead of
  real jq's `[null]` — `-s` wraps its input unconditionally (GH #111).
- **`VirtualOverlayBackend` no longer reserves the whole `/v` tree — an embedder
  can mount its own storage under it** (GH #118), such as kaijutsu's CAS at
  `/v/cas`.
- Routing is now purely mount-coverage based, not lexical: an unclaimed `/v/*`
  path delegates to the embedder's backend and hits the embedder's own
  read-only/write gate. Such a path used to be shadowed to `NotFound` while
  surfaces that bypass the overlay saw the real content — two different `/v/x`
  depending on the surface.
- A synthesized shared-ancestor directory (a path like `/v` that sits above
  kaish's mounts but isn't one) is a read-only union directory for `stat`,
  `lstat`, `exists`, and `list` alike; a real kaish mount shadows a same-named
  embedder entry.
- Direct mutation of such a directory (`rm`, `mkdir`, `touch`, write, rename, …)
  is refused with a clear error instead of a misleading `NotFound`, closing a
  `rm -rf /v` half-delete risk.
- The same change fixes `ls /v` returning nothing, `ls /` dropping `dev`, and a
  stale `is_trash_excluded` `/v` clause that would have exempted an embedder's
  newly-reachable content under `/v` from trash and latch protection.

### Added
- **The REPL announces finished background jobs at the next prompt and reaps
  them automatically** (GH #131). `sleep 5 &` used to complete silently — no
  `[1] Done sleep 5` line — and the completed job stayed in the `JobManager`
  until an explicit `jobs --cleanup`.
- A `Latched` job (gated on a pending confirmation under `set -o latch`) is
  never auto-reaped or reported as finished; it stays tracked until confirmed or
  explicitly discarded.
- **`ToolSchema::glob_passthrough` (+ `with_glob_passthrough()`)** — a tool
  whose input *is* a glob pattern (like `glob`) can tell the argv binder to pass
  bare patterns through as literal text instead of expanding them. Embedder
  tools with pattern-shaped inputs opt in the same way.
- **`glob` accepts multiple patterns** (`glob **/*.rs **/*.toml`) — matches are
  the deduped union in pattern order; any pattern with zero matches fails the
  whole command (exit 1) naming the pattern that missed.
- **A backgrounded confirmation latch is now surfaced and fulfillable**
  (GH #96). A destructive op gated under `set -o latch` and run in the
  background (`rm x &`) stored its `LatchRequest`, but no consumer exposed it,
  so the nonce was unreachable and the gate could never be confirmed.
- `wait` now surfaces the request on the result's `.latch` field (exit 2, like a
  foreground gate); `jobs` and `/v/jobs/{id}/status` report `Latched` distinctly
  from a plain failure.
- A new `/v/jobs/{id}/latch` node renders the request as JSON (nonce, command,
  paths, hint), empty when the job isn't gated. An embedder fulfills it with
  `Kernel::confirm(&latch)`.
- **Embedders:** `JobStatus` gains a `Latched` variant (exhaustive matches must
  handle it) and `JobInfo` gains a `latch: Option<LatchRequest>` field.
- **Recursion is depth-guarded (`MAX_RECURSION_DEPTH` = 48)** (GH #46/#47, tuned
  by #48) — a runaway or mutually recursive script now returns a loud `maximum
  recursion depth exceeded` error instead of a `SIGSEGV` with no diagnostic.
- Command substitution, shell-function calls, `.kai` script execution, and
  `source`/`.` all re-enter the statement engine on the native stack.
- Two new `pub const`s let embedders size their runtime: `MAX_RECURSION_DEPTH`
  and the paired `RECOMMENDED_STACK_SIZE` (12 MiB). The cap trips before
  `cap × per-level-stack` can exceed the floor.
- #48's smaller interpreter frames let the cap rise from 32 to 48 and the floor
  drop from 16 to 12 MiB together, keeping the same safety margin.
- The guard only fires *before* an overflow on a thread that meets that floor.
  The reference REPL sizes its tokio worker threads (`thread_stack_size`) and
  its `block_on` driver thread to it; embedders should too (see
  `docs/EMBEDDING.md`).

### Changed
- **Interpreter allocation/stack pass** (GH #48) — the native stack consumed per
  statement-engine re-entry level (`$(…)`, shell functions, `source`) is cut
  ~46%: release ~92 KB/level down to ~50 KB, debug similarly.
- The saving comes from boxing the cold dispatch branches, the per-command
  `ExecContext`/scope snapshots, and `ExecResult`'s structured-output field, and
  from dropping the per-command tracing spans on the recursion ring.
- `kaish-kernel` and `kaish-types` now build at `opt-level = 1` in dev and test
  — a contained compile-time cost for a ~7× smaller debug stack. A new
  `recursion_stack_cost_tests` probe measures the per-level cost.
- **Removed the internal per-command/per-pipeline tracing spans** from the hot
  execution ring (GH #48); coarse spans remain on the outer execute entries.
- Embedders consuming kaish's `tracing` output now see one execution span per
  top-level call rather than one per nested command. Observability-shape change,
  not a behavior change.
- **BREAKING (embedders):** `ExecContext.tool_schemas` is now `Arc<[ToolSchema]>`
  instead of `Vec<ToolSchema>` (GH #48) — the ~70-entry schema catalog is shared
  by refcount rather than deep-cloned into every per-command context.
- `set_tool_schemas` still accepts a `Vec` and all read sites are unaffected
  (deref coercion to `&[ToolSchema]`); only direct assignment to the public
  field needs `.into()`.
- **Embedders:** `JobStatus`, `JobInfo`, and `ToolResult` are now
  `#[non_exhaustive]` (GH #93 items 3 and 4, plus a hygiene pass) — add a `_`
  arm to any exhaustive match, and construct them through their constructors.
  Future variants and fields won't break you.
- The constructors are `JobInfo::new()` plus
  `.with_output_file()`/`.with_pid()`/`.with_latch()`, and
  `ToolResult::success()`/`.failure()`/`.with_data()` plus the new
  `.with_output()`, `.with_content_type()`, `.with_baggage()`, `.with_latch()`,
  `.with_did_spill()`, and `.with_original_code()`.

### Fixed
- **A backgrounded confirmation latch can no longer be destroyed silently**
  (GH #96 follow-up). `jobs --cleanup` reaped a latched job like any completed
  one and `kill %N` removed it outright, both dropping the stored
  `LatchRequest` and leaving the gated operation permanently unconfirmable.
- `jobs --cleanup` now keeps latched jobs and says so; `kill %N` on a latched
  job refuses with a pointer to the nonce; the new `kill --discard %N` abandons
  the gate explicitly and loudly, and the gated operation never runs.
- **README install instructions pointed at a crate that doesn't exist.**
  `cargo install kaish` fails — there is no `kaish` package on crates.io; the
  binary named `kaish` ships in the `kaish-repl` crate. The README now says
  `cargo install kaish-repl`.
- The README was restructured for first-time visitors alongside: the exit-code
  table and output contract moved to `docs/EMBEDDING.md`, trash thresholds to
  `docs/LANGUAGE.md`.
- **`jq -s`/`--slurp` now wraps the `.data` pipeline path in an array-of-one,
  matching real jq** (GH #93 item 2). On the structured `.data` shortcut — a
  scalar or record from an upstream stage like `fromjson` — `-s` was a no-op, so
  `<scalar .data> | jq -s length` diverged.
- Plain `jq` with no `-s` on the `.data` path is unchanged.
- **Deep recursion no longer crashes the process** (GH #46). `f() { f; }; f`,
  mutual recursion, and deeply nested `$(...)` aborted with a bare stack
  overflow; they now hit the depth guard above and fail loudly.
- **`$(...)` in a redirect target now works on a bare `Kernel::execute`**
  (GH #90). A redirect target or heredoc body (`echo x > $(gen)`,
  `cat < $(gen)`, `cmd > $(gen)` in a pipeline stage) only ran it when the
  kernel was Arc-attached via `into_arc` — the REPL.
- Everywhere else — every embedder holding a `Kernel` by value, and the whole
  test harness — `ctx.dispatcher` was unset, so the target fell back to a sync
  evaluator that can't run `$()` and failed with "could not evaluate redirect
  target".
- The redirect evaluator now takes the dispatcher the runner already holds.
- **Binary (`Value::Bytes`) now goes loud at every remaining text sink**
  (GH #93 item 1), not just the primary ones 0.11.0 fixed.
- Newly covered: a path-coercing builtin positional (`mkdir`, `cp`, `rm`, `ls`,
  `find`, `grep`, `sed`, `uniq`, `jq`, `tree`, `write`, `ln`, `patch`,
  `checksum`, `cmp`, `spawn`, `cd`, `awk`, …), a `[[ -f $x ]]`/`test -f $x` file
  test, an exported env var reaching a spawned process, a redirect target
  (`cmd > $x`), a `case $x in`/`==`/`in` operand, and `exec`'s own argv.
- Most of those stringified it into the `[binary: N bytes]` placeholder — a
  wrong path, a wrong env var value, a comparison against placeholder text. A
  few (`cat`, `head`, `tail`, `wc`, `sed`, `uniq`, `jq`, `cd`, `awk`) instead
  dropped it and fell back to reading stdin or `$HOME`.
- **`&>` (`RedirectKind::Both`) streams structured output like `>`/`>>`**
  (GH #93 item 6) instead of building the whole output as one `String` first,
  aligning it with the lazy `take_output_for_stream`/`write_canonical` path the
  plain stdout redirects already use.
- **`grep -r PATTERN FILE`** (a file operand, not a directory) now searches that
  file instead of finding nothing (GH #105). `-r`/`-R` treated every operand as
  a walk root, and a file has nothing "under" it.
- The walk collected zero entries: 0 matches, exit 1, no error — a false
  negative a model reads as "not found".
- `-r` now governs only how *directories* expand: files are searched directly,
  directories walked, and a mixed `grep -r p file dir` operand list does both.
- **A backslash-escaped quote in a `${VAR:-default}` default word no longer
  corrupts the value** (GH #93 item 5). `${UNSET:-"hello \"world\""}` mangled to
  `hello \world\`, because any `"`/`'` flipped quote-tracking state regardless
  of a preceding `\`.
- Escape handling now tracks context, matching bash: outside any quotes both
  `\"` and `\'` unescape, so the `'it'\''s'` → `it's` embedding idiom resolves.
- Inside double quotes only `\"` unescapes; `\'` stays literal (`"a\'b"` →
  `a\'b`), since `'` is an ordinary character there.
- A single-quoted default word remains a fully literal region — zero escape
  processing, zero interpolation.
- **`ToolResult` no longer drops `did_spill`/`original_code` crossing the
  backend seam** (GH #93 item 3). `ExecResult` already tracked whether the
  output limiter capped a result and its pre-spill exit code; `ToolResult` had
  neither field.
- A backend-registered tool's capped result looked uncapped by the time it
  reached the kernel. Both fields now round-trip intact in both
  `ExecResult`↔`ToolResult` directions.

## [0.11.0] - 2026-07-04

### Added
- **`test` builtin** — POSIX condition evaluation as a command, following
  kaish's `[[` semantics (exit `0` true / `1` false / `2` usage-or-type error).
  File tests (`-e -f -d -r -w -x`) stat through the VFS, not the host FS; string
  equality (`= == !=`) is literal; numeric (`-eq -ne -gt -lt -ge -le`) uses
  kaish (JSON) number semantics, so floats compare (identical to `[[`) and a
  non-numeric operand is loud. Negation is a single leading `!`. Deliberately
  **no `-a`/`-o`/`( )`** (rejected loudly — chain with shell `&&`/`||` or use
  `[[ ]]`) and **no arg-count magic** (an operator missing its operand is a loud
  error, not a surprise-true). Replaces the previous shell-out to `/usr/bin/test`.
  Membership/regex/shape-guards remain `[[ ]]`-only.
- **`ToolSchema.raw_argv`** (embedder API) — a tool can opt into receiving its
  argv in source order with `Value` types preserved (no flag/positional split),
  for position-sensitive commands whose operands may look like flags (`test $x =
  -n`, `test 0 -gt -5`). Used by the `test` builtin.
- **The confirmation latch is now a first-class typed field with a
  fulfillment API** (GH #92). A gated destructive op returns exit 2 with the
  request on a dedicated `ExecResult.latch: Option<Box<LatchRequest>>`
  (control-plane), no longer serialized into the data-plane `.data`. Read it via
  `ExecResult::latch_request()` (unchanged); fulfill it via the new
  `Kernel::confirm(&LatchRequest)`, which replays the **exact captured argv**
  (`LatchRequest.tool` + `.argv`, new fields) with `--confirm=<nonce>` — precise
  even for paths with spaces/globs, where the human `hint` string can't round
  trip. **BREAKING (embedders/`--json`):** a latched `--json` result now surfaces
  the nonce under a `latch` key in the error envelope, not nested under `data`;
  embedders reading the nonce out of `.data` must switch to `latch_request()`.
- **Redirects now work inside `$(...)`** — `x=$(cmd > file)`, `$(cmd 2> err)`,
  `$(cmd >> log)` and friends parse and run, matching the top-level command
  grammar (the command-substitution body used to reject any redirect). Control
  structures inside `$()` remain out of scope.
- **`fromjsonl` / `tojsonl`** — the JSONL (NDJSON) doors, GH #80. `fromjsonl`
  parses strictly line-oriented JSONL text (one JSON document per line, blank
  lines skipped, any bad line — including a truncated trailing one — a loud
  error naming the line number; empty input is a legitimate zero-document
  stream → `[]`) into a typed list in `.data`. `tojsonl` is the egress mirror:
  a list in, one compact JSON document per line out (a record/scalar is one
  document — that's `tojson`'s job). Unlocks `curl … | fromjsonl | scatter`
  and re-ingesting kaish's own `gather` output (`cat results.jsonl | fromjsonl
  | jq …`).

### Changed
- **Comparison/negation operators reach commands as literal argv.** The command
  grammar now accepts `=`, `==`, `!=`, and `!` as literal positional words, so
  POSIX `test a = b` / `test ! -f x` reach the `test` command. As a side effect,
  a *spaced* `cmd key = value` now parses as `cmd` with three arguments (like
  bash) instead of a parse error; a *glued* `key=value` is still a shell
  assignment. The angle brackets `< > <= >=` remain redirection (unchanged).
- **Parser dependency migrated off a dead-ended prerelease**: chumsky
  `1.0.0-alpha.8` → `0.13` (GH #98). Zero code changes — kaish's combinator
  surface survived the upstream stabilization intact (verified by the full
  gate suite passing unchanged, snapshots included). Embedders see a smaller
  dependency tree (two stale transitive regex crates drop out).
- **`jq -s`/`--slurp` is now real jq slurp semantics**, not a no-op (GH #80).
  On the text path it parses the whole whitespace-separated document stream
  and always wraps the result in an array — even a single document
  (`printf '{"a":1}' | jq -s length` → `1`, the array length, not a no-op's
  accidental key count). On the `.data` pipeline path `-s` stays a no-op (the
  upstream stage already handed over one structured value). Plain `jq` (no
  `-s`) on JSONL-shaped text now names the document count and points at
  `fromjsonl`/`jq -s` instead of a bare "trailing characters" parse error; the
  runtime `cannot index [...] with ...` error gains a `.[] | …` hint (kaish
  jq is always-slurped).
- **BREAKING: scatter/gather is now the typed parallel map** (GH #73,
  panel-validated). `gather` emits one JSONL result record per worker, in item
  order, failures included — `{"i":N,"item":<typed>,"ok":…,"code":…,"out":…,
  "err":…}` plus `data`/`timed_out` when present (timeout → `code` 124). The
  same records are the structured data (`for r in $(… | gather)` iterates typed
  records; kaish `jq` receives them as one array — stream rows with `.[]`), and
  `gather --json` renders one JSON array. Worker bindings are TYPED: a JSON
  array fans out element-by-element with real types (`${ITEM[id]}` subscripts a
  record; `1` and `"1"` no longer conflate). Exit codes: `0` all ok · `123` any
  worker failed · `2` usage. `gather --format` and `--first` are REMOVED;
  new `gather --lines` emits raw successful outputs and hard-errors if any
  worker failed. Scatter ingress errors loudly on a single non-array object
  (with a select-the-array hint), `null` items, and binary input; blank text
  lines are skipped. A future `xargs` builtin (GH #78) will carry the POSIX
  bare-lines flavor.

### Changed
- **BREAKING:** **`sed` no longer rejects BRE idioms with a hint** — `\|`,
  `\(…\)`, and `\{N,M\}` used to be a loud `E006` error; they now behave as
  alternation/groups/intervals (see Added). Scripts that relied on the error, or
  on `-E`-free `\|` matching a literal pipe, must use `-E`/`-r` or a bracket
  class.
- **Enumeration guidance points at `keys`/`values`** — the `for x in $VAR` error
  (E012) now leads with `for x in $(values $coll)` / `for k in $(keys $coll)` as
  the way to iterate a collection, and the help gains a Collections syntax section
  plus a stronger onboarding line, so agents reach for the `$()` idiom instead of
  a bare-variable for-head (which stays an error — no implicit word splitting).
- **Agent onboarding composes in importance order** — the always-on instruction
  block an embedder ships (`Recipe::agent_onboarding`) now renders its Foundations
  fragments by an explicit importance rank (most-critical rules first), so the
  client model meets the load-bearing rules even when it skims or truncates. A
  size-budget test keeps the always-on spine lean.
- **BREAKING:** `kaish-help`'s `Fragment` gains a public `rank: u8` field (`0` =
  most important; `UNRANKED` default preserves registry order) plus a
  `Fragment::ranked()` builder. Constructing a `Fragment` literal directly now
  requires the field (a compile error, not silent) — the `en()`/`syntax_section()`
  builders set it for you, so registry authors are unaffected.
- **`help limits` no longer claims `[]` array syntax will never exist** — the
  brackets are reserved by kaish (`[[ ]]` today, native list literals per the
  arrays-and-hashes design). The `[` command stays banned permanently; a `test`
  builtin may return someday.
- **The `collections` help fragment now teaches native literal construction and
  `...` spread** — it previously only showed `fromjson`-based construction,
  stale since list/record literals landed. Membership (`in`/`not in`) is now
  always shown inside a full `if [[ … ]]; then … fi`, never a bare standalone
  test line (a prior regression against the shell's own teaching-note rule).
- **`help collections` documents the one remaining 0.11.0 known limitation** —
  `push` only accepts a top-level bareword target; a bracket-path target
  (`push services[web][tags] item`) fails loudly instead of appending, with the
  read/push/assign-back workaround shown inline. Two other suspected gaps
  (deeply-nested glued list literals, nested `${#path}`/`${path:-default}`)
  turned out already fixed on re-verification and needed no documentation.

### Added
- **`help regex`** — a compact syntax section (also in `help syntax`/`syntax.md`)
  covering the regex dialect in one screen: ERE everywhere (grep/sed/awk), the
  accepted GNU BRE spellings, the bracket-class/`-E` escape hatches for literal
  metas, and the no-backreferences-in-patterns rule.
- **`help collections`** — a new help topic, composed straight from the
  `collections` syntax reference fragment (single-sourced with `help syntax`,
  not a second hand-written doc). The underlying mechanism is generic: any
  `syntax_section` becomes queryable as `help <key>` for free.
- **Native collection literals** — `xs=[a b c]` (list), `{port: 8080}` /
  `{port:8080}` (record, colon may be spaced or unspaced), `xs=[]` / `xs=[dog]`
  (empty and single-element lists), multi-line records with a trailing comma,
  nesting (`{tags: [a b], meta: {active: true}}`), and spread
  (`new=[...$xs date]`, `[...$a ...$b]` — flattens a list operand's elements; a
  bare `$var` inside `[ ]` nests as ONE element instead). Literals are
  value-position only (assignment RHS, the `in`/`not in` RHS operand, and
  nested literal interiors) — never argv (`ls [dog]` stays a glob) or a
  `for`-head item (`for x in [a]` stays a word list). A `[`-leading glob at
  value position (`logs=[0-9]*.log`) is now a loud parse error instead of
  silently reinterpreting the glob; a multi-word bareword record value
  (`{msg: hello world}`) is a loud parse error too — quote it.
- **Native collection read access** — `${xs[0]}`, `${r[key]}`, `${r[$k]}`,
  `${r["weird-key"]}`, `${xs[-1]}` (negative index), `${xs[0:2]}` (end-exclusive
  slice → a list), and chained `${a[b][c]}`, over any `Value::Json` (e.g. from
  `fromjson` or `$()`). Brackets only — a bareword subscript is a literal key, a
  `$var` is dynamic, integers index lists; a subscript that lands on a JSON
  scalar unwraps to a native value (so `[[ ${cfg[healthy]} == false ]]` and
  `$(( ${cfg[port]} + 1 ))` are typed). `${#…}` now returns element count for a
  list and key count for a record (string length unchanged). Every bad access is
  a loud error, never a silent empty: dotted access (`${r.key}` → use `[key]`),
  out-of-bounds index, missing record key, a string key on a list, an integer
  index on a record, and subscripting a scalar. Literal construction
  (`xs=[a b c]`) and record iteration are not in this slice.
- **Collection membership — `[[ e in $coll ]]` / `[[ e not in $coll ]]`** — a
  list tests element membership with typed equality (`[[ 443 in ${servers[web]}
  ]]` matches the JSON number 443, not just the string "443"); a record tests
  key membership. Composes with `&&`/`||`/`!` and works inside a `for` loop like
  any other `[[ ]]` test. A scalar/string RHS is a loud error (never silently
  false/true) — use `=~`, glob (`[[ $s == *sub* ]]`), or `case` for substring
  tests instead.
- **`fromjson` / `tojson` builtins** — the JSON ingress/egress bridge for the
  value model. `fromjson` parses exactly one JSON document (from an argument or
  stdin) into a structured value in `.data`; empty input or trailing garbage is
  a loud line:column error, never a silent `null`, and an object shaped like the
  internal base64 byte-envelope stays a plain record (never silently decoded to
  bytes). `tojson` serializes one value to JSON text (compact, or `--pretty`) —
  the "serialize explicitly first" escape hatch for `export CFG_JSON=$(tojson
  $cfg)`; binary values are refused loudly. Both are pure data (present in every
  capability build). `fromjson "$(tojson $x)"` round-trips `$x` structurally.
- **`keys` / `values` builtins** — the native-collections OPS pair, jq
  semantics over both records and lists: for a **record**, `keys` returns its
  keys and `values` its values (insertion order, pairwise-aligned); for a
  **list**, `keys` returns its indices as integers (`0..N-1`) and `values` its
  elements. This makes `$(keys $c)` / `$(values $c)` the uniform iteration idiom
  over any collection (`for i in $(keys $xs)`, `for x in $(values $xs)`, `for k
  in $(keys $r)`). Both accept a collection directly (no nesting), land the
  result in `.data` for `$()` capture/iteration, and are pure data (present in
  every capability build). A non-collection argument (scalar, bytes, unset) is a
  loud error naming the actual type.
- **Shape guard — `typeof` builtin + `[[ -list ]]` / `[[ -record ]]` test
  operators** — the antidote to the "API sometimes returns an object instead
  of a list" trap. `typeof $x` returns the exact type name (`list`, `record`,
  `string`, `number`, `bool`, `null`, or `bytes`; no int/float split) in text
  output and `.data`, so `t=$(typeof $x)` and `case $(typeof $x) in ...` both
  work. `[[ -list $x ]]` / `[[ -record $x ]]` test the operand's *value*
  shape directly (like `-z`/`-n`, not a path stat like `-f`/`-d`) — the common
  guard idiom is `if [[ -record $data ]]; then ... elif [[ -list $data ]];
  then ... fi` before committing to `keys`/`values`/a `for` loop. A
  defined-but-wrong-shaped value is `false`; a bare unset `$var` is an
  undefined-variable error (like `-z`/`-n`), so a typo isn't silently false.
  `typeof` is pure data, present in every capability build.
- **Path-aware `${#…}` length and `${…:-default}`** — both now accept a
  subscripted path: `${#u[tags]}` is the element/key count of the nested value,
  and `${cfg[port]:-8080}` defaults on the resolved path. The default follows
  decision A — it fires on **absence** (unset root, missing key, out-of-bounds
  index) and on an empty value (JSON `null` or empty string), but never on a
  falsy-but-present value (`false`, `0`, `[]`, `{}`); a **shape** error (integer
  index on a record, string key on a list, subscripting a scalar, dotted access)
  stays loud even with `:-`. These were a loud "bind it first" placeholder
  before.
- **Bare subscripts in arithmetic — `$(( xs[i] ))`** — inside `$(( … ))` a
  bracket's contents are a numeric expression, so a bareword subscript is the
  **variable** `i` (the opposite of the interpolation form `${xs[i]}`, a literal
  key). `xs[0]`, `xs[i]`, `xs[i + 1]`, `xs[-1]`, and chained `grid[i][j]` all
  work; an out-of-bounds index is loud. Previously a bare subscript was dropped
  and failed as "variable is JSON, not a number".
- **Collection lvalue writes + `push`** — bracket paths are now assignment
  targets too: `xs[0]=9` (in-bounds list index update, negative indices work),
  `user[email]=x` (record key insert-or-update), and deep paths
  (`services[web][port]=9000`). No autovivification — every intermediate
  segment must already exist with the right shape; the ONLY thing a path-set
  may create is the final record key. An out-of-bounds index set, a missing
  intermediate, a scalar/undefined root, and a slice lvalue (`xs[0:2]=x`) are
  all loud errors, never silent. `push NAME VALUE...` appends to a top-level
  list variable in place (bareword target, like `read`/`unset`); the target
  must already exist and be a list. The validator now rejects a dotted
  assignment target (`user.email=x`, since the `Ident` token admits `.` for
  other uses) with a bracket-form suggestion, and a subscripted assignment
  whose root isn't already bound. Env-prefix assignment (`X=v cmd`) stays
  bare-ident-only — a subscripted target there is never captured as an
  exported command-scoped variable.
- **`json_to_value_no_envelope` (kaish-types)** — envelope-free JSON→`Value`
  conversion for external JSON, so byte-envelope-shaped objects are never
  silently decoded to `Value::Bytes`.
- **`ExecResult::latch_request()` + `LatchRequest` (kaish-types)** — typed
  embedder seam for the confirmation latch: decodes a latched result (exit 2 +
  nonce payload) into `{nonce, command, paths, hint, ttl}` so an embedder can
  apply preapproval policy or a model review before re-running with
  `--confirm=<nonce>`, instead of string-matching the error or digging `.data`
  by key. Returns `None` for plain (non-latch) exit-2 results.
- **`Kernel::classify_command(name) -> CommandKind` (kaish-types)** — supported,
  single-source-of-truth command classifier for embedders preflighting a script
  (e.g. a consent gate that walks the public AST and blocks until external
  commands are approved). Buckets a name into `Builtin` / `UserTool` / `Special`
  / `Dynamic` / `External`, mirroring the interpreter's real resolution order so
  the embedder never forks kaish's rules. `CommandKind::escapes_kernel()` flags
  the `External`/`Dynamic` cases a gate must scrutinize.
- **`grep`, `sed`, and `awk` accept the GNU BRE backslash-metas** (`\|`, `\+`,
  `\?`, `\(`, `\)`, `\{`, `\}`) as a superset of their ERE regex, so
  agent-idiomatic `grep 'foo\|bar'`, `sed 's/cat\|dog/X/'`, and
  `awk '/a\|b/'` now alternate (and `sed 's/\(a\)\(b\)/\2\1/'` groups) instead
  of silently matching a literal `|`/`(` and returning nothing (issue #60).
  Pass `-E` (`grep`) or `-E`/`-r` (`sed`) for strict ERE, where those escapes
  match the literal character — the escape hatch for a literal `|`/`+`; `awk`
  has no such flag and always rewrites. Bare ERE (`foo|bar`) and `-F` are
  unchanged. Narrow trade-off: in the default dialect a backslash before one of
  these metas is the operator, never a literal — match the character itself with
  a bracket class (`[+]`, `[|]`). A stray `\)`/`\{` that no longer parses fails
  loudly, with a hint naming the dialect, the bracket-class spelling, and
  (grep/sed) the strict-ERE flag. awk field splitting stays gawk-compatible:
  `-F '\|'`, `FS="\\|"`, and `split(s, a, "\\|")` split on a literal pipe (the
  rewrite runs before the single-char-FS-is-literal rule, matching gawk's
  demotion of `\|` to plain `|`).

### Removed
- Validator advisory **W006** (`PosixTestCommand`, which steered `test`/`[`
  toward `[[ ]]`) is retired — `test` is a first-class builtin now and validates
  through the registry like any other command.

### Fixed
- **`[[ ]]` file tests honor `cd`** (GH #101). A relative path in `[[ -f x ]]`
  (and `-e -d -r -w -x`) used to stat against the process cwd, so after a `cd` an
  existing file read as absent — a silent wrong `false` into `if`/`&&`. It now
  resolves against the session cwd, agreeing with the VFS-aware `test` builtin.
- **Binary data at text sinks is loud, not a silent placeholder** — a
  `Value::Bytes` value (e.g. `b=$(cat some-binary-file)`, since `cat` emits raw
  bytes for non-UTF-8 content) used to render the placeholder `[binary: N bytes]`
  when interpolated into a string (`"x=$b"`), passed as a bare word to an external
  command (`prog $b`), or printed by `echo`/`printf`. These text sinks now error (`binary
  data (N bytes) cannot be used as text — decode it (base64/xxd) or redirect to a
  file`); valid-UTF-8 bytes still coerce. Semantic uses (`==`, `in`, `${#…}`,
  `case`) are unchanged. Path-positional/env/redirect sinks remain a known gap.
- **Binary worker output no longer corrupts `gather`** — scatter/gather result
  rows and `gather --lines` lossily UTF-8-decoded (`U+FFFD`) a worker whose stdout
  was binary; a row now reports `ok:false` with a clear error and `--lines`
  hard-errors (exit 123) instead of emitting mangled bytes.
- **`scatter`/`gather` reject wrong-typed flag values loudly** — `--limit`,
  `--as`, and `--timeout` silently fell back to their defaults when handed a
  value of the wrong type (a string `--limit "5"` from a variable, a negative
  `--timeout`) or a `$(...)` the reduced sync binder can't evaluate; they now
  coerce where sensible (`--limit "5"` → 5) and otherwise fail with a usage error
  instead of running mis-configured.
- **`scatter` workers inherit the parent execution context** — workers ran with a
  from-scratch context that dropped the script watchdog (so a `ctx.patient` hold
  suspended a missing clock → false-positive request-timeout kills) and bypassed
  the output-limit memory cap (N parallel workers could each hold unbounded
  output). Workers now derive from the parent, carrying the watchdog, output limit
  (with a per-worker spill boundary), aliases, and ignore/external-command policy.
- **Backend-tool results keep their structured data across the kernel seam** — a
  backend-registered tool's `ToolResult` → `ExecResult` conversion carried only
  `.out`, dropping `.data`/`content_type`/`baggage` (so `x=$(embedder_tool)` lost
  a structured/collection result and OTel baggage). A symmetric conversion now
  preserves them, and a real backend execution error is reported as a failure
  rather than masked as exit-127 "command not found".
- **`source` / PATH `.kai` scripts accumulate output across statements** — they
  used to keep only the last statement's stdout, silently discarding everything
  earlier.
- **`Kernel::reset()` preserves embedder state** — it silently reverted the
  confirmation-latch/trash flags, the kernel's `$$` identity, and frontend-seeded
  `initial_vars` (HOME/PATH), so an embedder resetting between requests lost its
  latch gate. `reset()` now keeps all three.
- **`jq` no longer JSON-sniffs a `Value::String` `.data` payload** — `fromjson
  '"1"' | jq type` reported `"number"`; a string is now converted directly,
  honouring the no-sniffing invariant.
- **The argv door no longer panics on a non-ASCII short-flag bundle** —
  `execute_argv("ls", ["-lé"])` sliced mid-codepoint and panicked; the classifier
  now only accepts the lexer's real short-flag char class, falling back to a
  literal positional.
- **A bareword `key=value` positional after `--` parses** — `echo -- a=b` used to
  hard-fail.
- **A stdout redirect now clears the structured `.data` sideband too**, not just
  `.out`/`.output`. `.data` is the structured view of stdout, so `> file` /
  `>> file` / `&> file` take it along with the text: `x=$(cmd > file)` captures
  `""` (bash parity) and `cmd > file | consumer` no longer leaks a structured
  value past its own redirect. A pending confirmation-latch request is the one
  exception — it is a control-plane signal, not stdout, so it survives a
  redirect (a latched `rm precious > log` still gates). Consequence: recovering
  a redirected command's `.data` after the fact (`cmd > /dev/null; kaish-last`)
  no longer works — don't redirect the output you meant to capture.
- **`"$(cmd)"` no longer drops a `.data`-only result to `""`** — quoted command
  substitution used to read only a command's `.out` text; a tool that set
  structured `.data` (a list/record) but left `.out` empty interpolated to
  nothing, silently losing the collection. It now falls back to rendering
  `.data` the same way a bare `"$x"` renders a collection-valued variable
  (compact JSON for lists/records, plain form for scalars); non-empty `.out`
  still wins unchanged.
- **`gather`'s own trailing redirect (`… | gather > file`) is no longer silently
  dropped.** Found while wiring up the JSONL doors (GH #80): the scatter/gather
  special-cased pipeline path never applied `gather`'s redirects when it was
  the pipeline's last command — the JSONL rows landed back in the result
  instead of the file.
- **`Kernel::with_backend` now mounts `/dev` (DevFs) unconditionally** —
  custom-backend embedders (e.g. kaijutsu) previously had no `/dev/null`,
  `/dev/zero`, `/dev/random`, or `/dev/urandom` at all, and `VirtualOverlayBackend`
  hardcoded routing to the `/v/*` namespace only, so even an embedder that
  mounted its own `/dev` would have the mount silently ignored. The overlay now
  also routes any path covered by a real VFS mount (not just `/v/*`), and
  `with_backend` mounts `/dev` by default — a read-only embedder backend (like
  kaijutsu's read-only host root) no longer turns `cmd > /dev/null` into a
  filesystem error.
- **`${#path}` on an undefined subscripted root is now loud** — `${#nope[items]}`
  silently returned `0` (the bash-parity `${#unset}` → 0 rule leaked into
  subscripted paths), so a typo'd name in a length-guarded loop spun zero times
  with no diagnostic. Bare `${#unset}` stays `0`.
- **Double-quoted record-literal keys now interpolate** — `{"$k": v}` resolves
  `$k` like any double-quoted string instead of silently creating a literal
  `"$k"` key. Single quotes keep a literal `$` (`{'$k': v}`), same quoting
  contract as everywhere else.
- **A standalone `[[ ]]` test now writes `$?`** — `[[ 1 = 2 ]]; echo $?` printed
  `0` (the previous command's status; the test never stored its result), so
  `[[ -f x ]]; ok=$?` patterns silently read a stale status. A bare test
  statement now sets `$?` and honors `set -e` like any command, matching bash;
  `&&`/`||` operands and `if`/`while` conditions are unaffected.
- **awk invalid FS/`split()` separator errors name the separator as written**
  (not the internal ERE-rewritten form) and carry the GNU-BRE dialect hint when
  the rewrite is the likely culprit.
- **Collection read-access silent-corruption traps** (found by the collections
  milestone review) — five cases that returned a plausible wrong answer instead of
  erroring, all now loud:
  - Comparing a list/record to a scalar with `==`/`!=` (e.g. `[[ $list == x ]]`)
    was silently `false`; it is now a loud error hinting at `in`/`jq` (a JSON
    scalar still unwraps and compares typed).
  - `export`ing a structured value to a subprocess silently JSON-serialized it
    into the child's environment; it is now refused, pointing at `export
    CFG=$(tojson $CFG)`.
  - A `fromjson` array element shaped like the internal byte-envelope was silently
    decoded to binary during `for`/`jq` iteration; it now stays a record.
  - `${#…}` in the scatter/gather sync path returned the string byte-length
    instead of the element/key count (`${#xs}` on a 3-element list gave `7`);
    `${#…}` on binary now counts bytes.
  - A negative slice *end* (`${xs[0:-1]}`) was misread as a `:-default` and
    mangled to `1]`; the `:-` scanners are now subscript-aware. (Length and
    default on a *subscripted* path — `${#u[tags]}`, `${cfg[port]:-8080}` — were
    briefly a loud "bind it first" error; they are now fully path-aware, see
    Added.)
- **`scatter`/`gather`'s own flag values (`--as`, `--limit`, …) now fail loud on
  a bad/subscripted collection access** — the reduced sync arg binder they use
  (it runs once, before workers fork, so it can't recurse through the async
  pipeline) used to discard a missing-key/shape `PathError` as a silently
  dropped flag or an omitted `${#…}` length instead of erroring, unlike `echo`,
  assignment, `$(( ))`, and `"${…}"`. A bad `scatter --as ${u[nope]}` now fails
  the whole pipeline instead of quietly falling back to a bare boolean flag; a
  subscripted path on an entirely undefined root (`${nope[key]}`) is loud too,
  while a bare undefined `$VAR` keeps the bash-compatible coalesce.
- **A bare collection reaching an external command's argv or a redirect
  target silently JSON-serialized** (e.g. `curl -d $cfg` or `echo x > $cfg`);
  every process-boundary sink now refuses it with a `$(tojson $x)` hint. This
  covers the generic external-argv/redirect paths **and** the three subprocess
  builtins that build argv/env themselves (`spawn`, `exec`, `env`) — including
  `spawn`'s nested-collection argv elements and `env <cmd>`'s child-environment
  export (which previously bypassed the OS-env-export guard). A quoted `"$cfg"`
  is unaffected — string interpolation renders compact JSON before either sink
  sees it.
- **Scalar-only `[[ ]]` test operators silently stringified a collection
  operand** — `-z`/`-n`, `=~`/`!~`, ordering (`<`/`>`/`<=`/`>=`), and numeric
  (`-eq`/`-ne`/`-gt`/`-lt`/`-ge`/`-le`) now refuse a list/record operand with a
  loud Shape error naming the operator (e.g. an empty list no longer reads as
  `-z`-true via its JSON text `"[]"`). `==`/`!=` already errored; `in`/`not in`
  are unaffected (the one operator family that legitimately takes a
  collection).
- **`${x:-default}` no longer treats JSON `null` as present** — a variable
  holding `null` stringified to the non-empty `"null"`, so `${x:-fallback}`
  returned `null` instead of the default. `:-` now fires on `null` and empty
  string (decision A), while `false`/`0`/`[]`/`{}` stay present values.
- **`--help`/`-h` now passes through to `with_owned_output()` tools** — the
  kernel's generic help router no longer intercepts it for tools that re-parse
  their own argv, so a leaf request like `tool subcmd --help` reaches the tool
  and renders its subcommand help instead of the top-level whole-tool help. This
  also retires the per-tool workaround of advertising a synthetic root `help`
  param. Plain tools are unaffected.

## [0.10.0] - 2026-06-29

### Added
- **`grep --ftype <NAME>` / `--ftype-not <NAME>`** — filter the recursive (`-r`)
  walk to (or away from) a named file type, e.g. `grep -r needle . --ftype rust`
  (searches `*.rs`). Both are repeatable. `--ftype` is the kaish-wide file-type
  filter (distinct from file/dir *entry-kind*). An unknown type name is a loud
  exit-2 error, never a silent empty match.
- **`grep --ftype-list`** — print the known file types and their globs as a
  TYPE→globs table (works with `--json`); no pattern required.
- **`grep --hidden`** — include dotfiles/dot-directories in the recursive walk
  (off by default, bash no-dotglob semantics).
- **`grep --max-count <N>`** — stop after N matching lines per file (GNU
  semantics; `--max-count 0` matches nothing). Streaming single-file and piped
  searches stop reading once the cap is hit, so it bounds work on large inputs.
- **`glob --ftype <NAME>` / `--ftype-not <NAME>` / `--ftype-list`** — the same
  file-type filtering on `glob`, sharing grep's type registry. `--ftype` (rg-style
  file type, by extension) is distinct from glob's existing `-t`/`--type` (entry
  *kind*: file/dir); the two compose. A file-type filter narrows files only —
  directories pass it untouched. Unknown type → loud exit 2.
- **`Kernel::execute_argv(name, &[Value])`** (embedder API) — argv-native peer of
  `execute(&str)` for callers that already hold tokenized arguments. Runs one
  command with **literal** tokens (no glob/`$VAR`/command-substitution/splitting)
  and passes typed `Value`s (`Bytes`/`Json`) straight through as positionals
  without the lossy `to_argv()` stringification a re-quoted string would force. It
  reuses the full dispatch chain (`--json`, the confirmation latch, command
  resolution), so behavior matches the string door for single commands.
- **`file` builtin identifies files by content (magic bytes), not extension.**
  Reports a broad type word plus MIME (`photo: image (image/png)`); `-i`/`--mime`
  prints the MIME alone, `-b`/`--brief` drops the filename, `--json` emits a
  `FILE`/`TYPE`/`MIME` table. Reads a bounded prefix through the VFS (works in
  sandboxed/overlay backends) and classifies stdin when given no paths.
  Detection is magic-first with a UTF-8 text fallback (`text/plain`); zero bytes
  report `empty`, and otherwise-opaque bytes (headerless raw PCM, non-UTF-8
  binary) report `data` — never a guess. Detection lives in `kaish-glob`'s new
  `filetype` module
  (pure-Rust `infer`, no C deps) — `detect` for magic-only, `classify` for the
  text-aware path — so embedders can classify bytes the same way the shell does.
- **`sed -i` edits files in place** instead of streaming to stdout, across one or
  more file operands. It is always a truncating overwrite, so it routes through the
  same latch/trash gate as `tee`/`patch` below. With no file operands it's a loud
  error (editing a stream in place is meaningless). Each file is written with a
  whole-file compare-and-swap (like `patch`), so a concurrent change between read and
  write is a loud conflict, never a silent clobber; a per-file failure doesn't abort
  the batch and every error is reported. The GNU glued backup suffix (`-i.bak`) is
  **not yet supported** — kaish's lexer splits `-i.bak` at the dot; the trash snapshot
  under `set -o trash` already keeps a recoverable prior copy.
- **The write-model gate (`set -o latch` / `set -o trash`) covers every truncating
  overwrite** — `tee`, `patch`, `sed -i`, **and now `write`, `cp`, `mv`, and `dd of=`**
  (these four previously bypassed it) — like `rm` gates a delete. Overwriting an
  existing file under `trash` first copies its prior content to trash (recoverable,
  via the new `TrashBackend::trash_bytes`), leaving the file in place for the new
  content; under `latch` it needs `--confirm=<nonce>` (exit 2 until confirmed, one
  nonce scoping all files a command touches; `dd` uses its own `confirm=<nonce>`
  key=value idiom). A new file, an append (`tee -a`), `patch --dry-run`, or a copy/move
  *into* a directory never gates. The byte-oriented writers (`tee`/`write`/`dd`/`cp`)
  now compare-and-swap against the gate's snapshot, so a concurrent change between the
  gate and the write is a loud conflict rather than a silent clobber (`mv`'s same-mount
  rename is already atomic). A prior file too large to snapshot (over the trash
  max-size) falls through to `latch`/proceed, matching `rm`. Both gates are off by
  default, so default behavior is unchanged.
- **Validator advisory `W006` steers `test` to `[[ … ]]`.** Using a bare `test` as a
  command now surfaces a one-time stderr note (`use [[ … ]] …`) and still runs. A
  path-qualified form (`/usr/bin/test`, `./test`) is left alone — it's an explicit
  external-binary call, not the conditional footgun.
  This is the first *agent-surfaced* validation warning: most warnings stay
  trace-only (every external command fires `UndefinedCommand`), but a code can
  opt into surfacing via `IssueCode::surfaces_to_agent` — the seam for a broader
  "did-you-mean" guidance pass. The advisory matters because a bare `test` would
  otherwise resolve to an external `/usr/bin/test` that evaluates against the real
  host filesystem, bypassing the VFS/overlay (a silent wrong boolean into `if`/`&&`).

### Changed
- **BREAKING: `cp` no longer accepts `-p`/`--preserve`.** It was parsed and
  silently discarded (the VFS has no mode, mtime, or ownership to preserve), so
  `cp -p src dst` used to copy and exit 0; it now exits 2 as an unknown-argument
  usage error. Drop the flag — plain `cp` performs the same copy.
- **`jq` renders integral results without a trailing `.0`** — `6/2` → `3`,
  `1e10` → `10000000000` (were `3.0` / `10000000000.0`), and large integers print
  exactly on stdout. (jaq-core 3 / jaq-json 2.)
- **`jq` object keys now preserve insertion order** instead of being sorted
  alphabetically — `echo '{"b":1,"a":2}' | jq .` emits `{"b":1,"a":2}`, matching
  real jq. This comes from upgrading the native jq engine to jaq-core 3 / jaq-json 2
  and enabling `serde_json`'s `preserve_order` workspace-wide, so any tool emitting
  JSON objects (`--json` output, structured `.data`) now keeps source/insertion
  order rather than sorting keys. `jq keys` (sorted) is unchanged; `keys_unsorted`
  now correctly reports source order.

### Removed
- **BREAKING: the unused `Executor` trait and `NoOpExecutor` are removed from the
  public `interpreter` surface.** The sync expression evaluator no longer takes an
  executor — command substitution is resolved by the async evaluator, which
  pre-resolves operands to literals before any sync evaluation, so the sync path's
  command-substitution/file-test arms were dead code. Pre-1.0, breaking-in-name
  only; nothing implemented or consumed them.
- **BREAKING: the `test` builtin and `[` command are gone.** Use `[[ … ]]`, the one
  supported test form. The removed builtins never worked end-to-end through the
  parser anyway: `[` could not be a command name and `test`'s comparison operators
  (`test a = b`, `-eq`, `<`, `>`) were rejected in argument position — only unary
  `test -z`/`test -f` routed. `[[ … ]]` is preferred because the validator
  understands it and can catch a malformed test before runtime, where `test`/`[`
  hide their operators as runtime string arguments.

### Fixed
- **Listing a live directory no longer fails when one entry vanishes mid-scan.**
  `LocalFs::list` (`ls`, and any walk over a real directory) stats each entry in a
  step separate from the `read_dir` that yielded it, so a sibling unlinked in that
  window (a concurrent writer, a build churning `target/`, an editor's temp file)
  made the whole listing fail with `ENOENT` (`ls: .: not found`). A vanished entry
  is now skipped, the way `ls(1)` tolerates a file removed mid-scan; a *dangling*
  symlink still lists (its link stat succeeds), and other stat errors still surface.
- **`--json` no longer drops the structured payload of an error result.** A
  non-zero exit that carries both a diagnostic message and structured `.data`
  — notably the latch confirmation nonce from `rm`/`tee`/`patch`/`sed -i` — kept
  only `{error, code}` under `--json`, silently clobbering the nonce. The error
  envelope now nests the payload under `data`: `{error, code, data: {nonce, …}}`.
- **`sed -e <number>` is a loud error, not a silent drop.** A non-string `-e`
  expression (e.g. `sed -e 5`) now exits 2 with a usage error instead of being
  ignored — silently dropping it once let the *filename* be parsed as the program.
- **Unterminated arithmetic `$(( …` is a lexer error**, not a silent partial
  evaluation — `$(( 1 + 2` (no closing `))`) no longer evaluates to `3`.
- **`sed 's/x/y/0'` is a loud error**, matching GNU — the `0` occurrence flag
  ("replace the 0th match") was silently treated as the first match.
- **`printf '%c'` honors width and the left-align flag** (`printf '%5c' x` →
  `␠␠␠␠x`), and a `\c` in a `%b` argument — or in the format literal — now stops
  *all* output rather than only the rest of that argument, matching GNU `printf`.
- **File tests expand `~`.** `[[ -f ~/x ]]` resolves the tilde against the session
  `HOME` before stat'ing (it was always false). Hermetic kernels with no `HOME`
  keep `~` literal.
- **`<<-` strips leading tabs from the literal source only**, no longer eating
  tabs that came from an interpolated variable's value (bash strips source-line
  tabs before expansion).
- **`export NAME=VALUE` inside a function persists after the function returns**,
  matching a plain assignment and bash — it was previously dropped with the
  function frame.
- **`jq` no longer errors on indexing `null`** — `null | .a` yields `null` (jq
  parity), from the jaq-core 3 / jaq-json 2 upgrade.
- **`write` no longer corrupts binary content from `$(…)`.** `write FILE $(producer)`
  (and `producer | write FILE`) now persists the raw bytes of a `Value::Bytes`
  verbatim instead of stringifying it to the `[binary: N bytes]` placeholder — that
  placeholder reaching a file was silent corruption. Content from a positional,
  `--content`, or stdin is all read as bytes. (`tee` already read stdin as raw bytes
  and is unaffected; pinned by a regression test.)

## [0.9.1] - 2026-06-25

### Added
- **BREAKING: `diff --json` emits structured hunks** instead of the unified-diff text wrapped as a JSON string: `{old_file, new_file, differ:true, hunks:[{old_start, old_lines, new_start, new_lines, changes:[{tag, content, missing_newline}]}]}` (`tag` ∈ `equal`/`delete`/`insert`, `content` newline-stripped for clean `jq`, `missing_newline` flags a line with no terminal newline so a final-newline-only change stays distinguishable). Plain `diff` output is unchanged; `diff -q --json` reports `{old_file, new_file, differ:true}`. Identical files emit a consistent `{old_file, new_file, differ:false, hunks:[]}` object (exit 0, empty text) so a `--json` consumer always parses an object, never an empty string.

### Changed
- **BREAKING: `patch` now applies with offset search and fuzz, like GNU `patch`** — instead of hard-failing on any line drift. A hunk is located by matching its context near the header position (reporting `Hunk #N succeeded at L (offset O lines)` when it lands elsewhere) and, if exact context fails, by ignoring up to 2 lines of context at each end (`with fuzz F`, searched within a bounded window of the header position). Offsets/fuzz are reported loudly; a hunk that matches nowhere still fails loud (`Hunk #N FAILED`) and the file is left untouched (whole-file compare-and-swap write). A clean apply stays quiet. CRLF line endings are preserved. **Exit-code contract change:** a near-miss patch that previously exited non-zero (drift rejected) now applies and exits 0 — scripts that branched on `patch`'s exit to detect drift should read the `offset`/`fuzz` report instead. This relaxes kaish's previously stricter-than-GNU behavior so agents' near-miss diffs apply instead of looping; content-anchored editing remains an embedder concern (see `docs/editing-for-agents.md`).

### Security
- **Hermeticity: external-command resolution no longer falls back to the OS `PATH`.** `try_execute_external` (and the test-only `BackendDispatcher` spawn site) read `PATH` from kernel scope only — when it's absent they no longer reach into `std::env::var("PATH")`, which contradicted the "kernel never reads OS env" contract. A frontend that wants host `PATH` seeds it via `initial_vars` (the REPL already does, with `os_env_vars()`); an embedder that doesn't gets a kernel that can't resolve external commands at all (the strongest hermetic default). No behavior change for the REPL or any embedder that seeds env.

### Fixed
- **`grep -c` exits 1 when nothing matched** (GNU parity), instead of always exiting 0. The count is still printed; over multiple files it exits 1 only when no file matched.
- **`$(…)` command substitution strips only trailing newlines**, not all trailing whitespace — significant trailing spaces/tabs in the captured output now survive (`x=$(printf 'a  ')` keeps the spaces), matching the `"$(…)"` interpolation and for-loop paths. Previously a bare `$()` used `.trim_end()`.
- **`jq '. / 0'` fails loudly** instead of silently returning `null`. jaq evaluates `n/0` to a non-finite float (`inf`/`NaN`) that JSON can't represent, which was being coerced to `null`; any non-finite numeric result in jq output is now a loud `jq runtime error` (exit 1). (Modulo by zero already errored.)
- **Common-idiom words now lex as one bareword** instead of fragmenting into adjacent tokens and tripping the no-token-pasting guard (a loud-but-wrong parse error). Covered: bare `@` (`user@host`, `a@b.com`, `@scope/pkg`, the `date -d @0` epoch form); digit-leading hyphenated words — ISO dates (`2024-01-02`, leading zeros preserved), `N-M` ranges (`10-20`, `cut -f 1-3`), and float-dash forms (`1.5-2`); and minus-led numeric predicate values (`find -size -1k`, `-30d`). A plain `2024`/`1.5`/`-1` still lexes as `Int`/`Float`. **Behavior shift:** `tr -d 0-9` (an unquoted digit range) was previously made a loud error as a stopgap; it now reaches `tr` verbatim and deletes digits, matching bash/GNU. The no-pasting guard still fires on genuinely separate adjacent words like `echo 1,2,3`.
- **`glob` errors on zero matches** (exit 1 with a message naming the pattern) instead of silently exiting 0 — honoring kaish's documented strict-glob guarantee.
- **`env -u NAME` / `env -i` apply when listing** (no command operand), not only when running a command — `env -u SECRET` no longer prints `SECRET`. (`-u` is repeatable.)
- **`readlink -f` and `realpath` resolve symlinks** through the VFS (following chains, with a loop guard) instead of only normalizing `.`/`..`; `realpath` errors on a nonexistent path, and bare `readlink` on a non-symlink reports "not a symbolic link".
- **`ls -1` is the single-column flag** (was lexed as the integer `-1` and treated as a path operand).
- **`basename //` and `dirname //` return `/`** (POSIX), not `//` and `.`.
- **`tail -c +N` counts from byte N** (from the start) instead of treating `+N` like the last N bytes; `tail -c N` is unchanged.
- **`tree <nonexistent>` errors** (exit 1) instead of printing a bare root node with exit 0.
- **`diff --json` emits a consistent object shape** across all three paths — `old_file`, `new_file`, `differ` are always present; `hunks` is present whenever not in `-q` mode (the full-diff path was missing `differ`).
- **`dd skip=N` skips input even without `count=`** (the offset was only applied when a count was given).
- **`seq -w` pads negative numbers** to equal width (the sign is counted), instead of widening only the magnitude.
- **`scatter` treats a single JSON object/scalar `.data` as one item** instead of newline-splitting its pretty-printed text into bogus items; arrays still fan out per element.
- **A syntax error inside a quoted `"$(…)"` is now a loud parse error**, matching the unquoted `$(…)` form, instead of being silently demoted to literal text — `echo "$(if true; echo 1; fi)"` (malformed) errors at parse time rather than printing the literal string. (A malformed `$()` inside a `${VAR:-default}` *default word* still falls back to literal — a rare edge.)
- **`&&`/`||` now have equal precedence and associate left-to-right** (POSIX), instead of `&&` binding tighter than `||`. `true || echo A && echo B` prints `B` (was: nothing); the `[[ ]]` compound path was already correct.
- **Structured data now survives builtin→builtin pipelines** (`seq 1 3 | jq .`, `… | cut -f1 | jq length`). The consumer used to `try_recv` the producer's typed `.data` once at startup and — losing that race on a multi-thread runtime — fall back to parsing the pipe *text*, so `jq` choked with "invalid JSON … trailing characters". The consumer (`jq`, `scatter`) now resolves stdin by draining the pipe first (which can't deadlock a streaming upstream) and *then* awaiting the structured-data sideband, which is deterministic regardless of scheduling.
- **`printf` now applies flags, precision, and the missing conversions** instead of silently ignoring them: `+`/space/`#` flags; `.precision` for `%s` (truncate) and `%d`/`%x`/`%o` (min-digits, and precision overrides the `0` flag); and `%u`/`%E`/`%G`/`%b` (previously emitted the literal `%X`) plus the `\0NNN` octal escape. Width, `-`, and basic `%s`/`%d`/`%x`/`%f` were already correct.
- **`tr` interprets C-style escapes in SET1/SET2** (`\n` `\t` `\r` `\\` `\f` `\v` `\a` `\b` and octal `\NNN`) — `tr '\n' ' '` now matches a newline, not the literal letter `n`.
- **`sort -k` honors the key** — glued (`-k2n`) and separated (`-k 2`) field keys, `-k2,2` single-field range, per-key `n`/`r` modifiers, the field-to-EOL default, and `-u` deduping by the key (not the whole line); previously a `-k` spec silently fell back to full-line sort.
- **`cut` dedups and orders selected ranges** — `cut -f 1-3,2-4` no longer doubles the overlap and `cut -f 3,1` emits fields in ascending order (union semantics), for `-f`/`-c`/`-b`.
- **`cat -n` preserves the input's trailing newline** — it was dropping the final `\n` (a lossy `.lines().join`), silently corrupting the last line through a pipe.
- **`find` predicates work**: a regular-file operand prints itself; `-maxdepth 0` restricts to the start path; and `-mindepth`/`-path`/`-ipath` are parsed (they were swallowed as `-h` and printed help with exit 0).
- **`[[ … =~ … ]]` errors loudly on an uncompilable regex** instead of silently evaluating false (which was indistinguishable from a clean non-match). A valid non-match still returns exit 1.
- **Background jobs no longer deadlock under `wait`.** `JobManager::wait` held the `jobs` mutex across the awaited job's completion, so while a `wait %N` was parked every other job operation (a nested `&` spawn, `jobs`, status reads, `kill`) blocked until that job finished — a nested `&` under `wait %N` hung (exit 124). `wait` now polls for completion in short intervals, releasing the `jobs` lock between polls (so every other job op runs freely) and never carrying the job's handle off the map — a waiter dropped mid-wait (`timeout N wait %1`) leaves the result in place for a later `wait %1` instead of orphaning it. Relatedly, `JobManager::spawn` is now `async` and inserts under `lock().await` instead of busy-spinning on `try_lock` (which on a current-thread runtime could livelock the executor). *(Embedder note: `JobManager::spawn` changed from sync to `async` — add `.await`. Niche surface; not in the curated crate-root re-exports.)*
- **External commands no longer deadlock on large buffered stdin.** A buffered `String` stdin (e.g. `ExecuteOptions::with_stdin`, `printf … | kaish -c cmd`) was written to the child *inline*, before the output-drain spawned — so a child that emits a lot before consuming all its input filled both pipe buffers and hung forever (anything past ~a couple pipe-buffers' worth, e.g. a multi-MiB payload through `cat`). The write now runs in a detached task concurrent with the drain, matching the streaming-pipe path. A child that closes stdin early (`head`) is also handled cleanly now (a broken-pipe write is no longer reported as a command failure).
- **Safety: `rm -r <symlink-to-dir>` no longer deletes the link target's contents.** `rm`/`mv` followed a symlink through to its target (path resolution canonicalized the whole path, and the recursive walk `stat`'d *through* the link), so removing a symlink-to-dir descended into and deleted the real target. Both now route through one symlink-safe recursive remover on the backend: a symlink is `lstat`'d (never `stat`'d) and unlinked/renamed in place, never followed. `rm <symlink-to-dir>` (with or without `-r`) unlinks just the link; a symlink child inside a recursively-removed dir is unlinked, not descended; under `set -o trash` a symlink bypasses trash entirely (trashing would resolve through to the target) and is unlinked directly. `mv` of a symlink (incl. a dangling one) now renames/recreates the link rather than moving its target. Consolidation also removed two duplicate hand-rolled recursive removers (`rm`, `mv`) in favor of `backend.remove(path, recursive)`.
- **Validation no longer false-errors on glued value-flags with a file operand**: the pre-execution validator used a schema-blind arg-builder, so `sed -e1d -e2d FILE` (and `awk` equivalents) left `-e` unbound and fell back to parsing the *file path* as the program — a path-dependent false `E006` (e.g. a path containing `t` → "unknown command"). The validator now binds glued/value short-flags the same way execution does, so it sees the real expressions. Relatedly, the glued slash form `sed -es/a/b/` now reports the accurate "s command requires delimiter" instead of a misleading "unknown command".
- **Combined short flags now bind a trailing value flag** (`grep -ivC 3`, `grep -inC1`): the value-taking flag in a bundle used to be treated as a boolean, stranding its argument as a stray positional → arity error. Bool flags still stack (`ls -la`); the first value-taking flag in the bundle consumes the rest of the token (`-ivC3` → `C=3`) or, if it's the last char, the next positional (`-ivC 3` → `C=3`).
- **Glued repeatable short flags accumulate instead of clobbering**: the glued first-char form of a repeatable flag (e.g. `sed -e1d -e2d`) now keeps every value like the separated `-e 1d -e 2d`, instead of silently dropping all but the last.
- **`sed` no longer false-errors valid ERE as a BRE capture-group idiom**: a literal `\\1` in the replacement (escaped backslash + `1`) is no longer mistaken for a `\1` backref; a pattern that mixes a real ERE group `(a)` with literal escaped parens `\(b\)` plus a `\1` backref is accepted; and — conversely — a literal `(` inside a bracket class (`[(]\(x\)`) no longer *suppresses* the BRE error, so a genuine BRE capture-group mistake beside it still fails loud.

## [0.9.0] - 2026-06-18

### Added
- **`sort -V` / `--version-sort`** orders version-like strings naturally — digit runs compare by value, so `v1.2` < `v1.9` < `v1.10` (was an `unexpected argument` error).
- **`kaish -c '…'` (and `kaish script.kai`) now read piped stdin** when invoked non-interactively, so `printf 'data' | kaish -c 'sort'` feeds the top-level builtin instead of silently producing nothing. Stdin is fed **lazily**: a command that reads stdin drains it, but one that doesn't (`echo`) returns immediately even when stdin is an open pipe that never sends EOF — `sleep 10 | kaish -c 'echo hi'` prints `hi` and exits at once rather than hanging. Stdin is consumed by the first command that reads it (shell draining semantics); a redirect (`< file`/heredoc) still takes precedence; binary stdin survives losslessly. Two embedder seams: `ExecuteOptions::with_stdin(String)` for a ready buffer, and `Kernel::execute_with_pipe_stdin(_streaming)` taking a `PipeReader` for a lazy, byte-clean stream (the CLI uses the latter).
- **`sed` ergonomics pass** (gaps chosen from a cross-model usability panel — see `docs/designing-syntax-with-llms.md`): `;` now chains multiple commands in one expression (`sed 's/a/b/; s/c/d/'`); `s///N` / `s///Ng` act on the Nth match; `a TEXT`/`i TEXT`/`c TEXT` append/insert/change lines (all of `a\TEXT`, `a TEXT`, `aTEXT`); `y/abc/xyz/` transliterates; and `-E`/`-r` are accepted as no-ops (kaish sed is always ERE).
- **`awk` range patterns** `/start/,/end/` (and expression endpoints like `NR==2,NR==5`) — fire inclusively from the record matching `start` through the record matching `end`.
- **`awk` fails loud on unsupported constructs** instead of mis-parsing or silently doing nothing: output redirection (`print > f`, `>>`) — previously silently parsed as a `>` comparison — `getline`, command pipes, user-defined `function`s, and multi-dimensional subscripts `a[i,j]` now each error with a hint pointing at the kaish alternative.
- **`awk` `match()` sets `RSTART` and `RLENGTH`** (1-based start / match length, `0` and `-1` on no match), so the `substr($0, RSTART, RLENGTH)` extraction idiom works.
- **`awk` numeric builtins `int()` and `sqrt()`** are implemented. The rest of the math set (`sin`/`cos`/`atan2`/`exp`/`log`/`rand`/`srand`) errors with an honest "not supported" message — kaish awk is a text-processing subset.

### Changed
- **BREAKING: the `mcp()` config presets are renamed to `agent()`.** `KernelConfig::mcp()` → `KernelConfig::agent()`, `KernelConfig::mcp_with_root()` → `agent_with_root()`, `OutputLimitConfig::mcp()` → `OutputLimitConfig::agent()`, `IgnoreConfig::mcp()` → `IgnoreConfig::agent()`. These are the sandboxed-agent preset (sandboxed VFS, non-interactive, bounded memory/output) — never MCP-specific — and the old name was a misnomer after the `kaish-mcp` drop. Embedders update the call name only; behavior is identical. Parallels the existing `KernelConfig::repl()`.
- **`sed` rejects the BRE escapes that silently mis-behave under ERE**: kaish sed is *always* ERE, so BRE `\(…\)` capture groups, `\|` alternation, and `\{N,M\}` intervals used to match the wrong thing with no error. They now error with a hint to the ERE form (`(…)`, `a|b`, `a{2,5}`), and a pattern-side backreference (`\1` in the pattern) gets a sed-specific message instead of the raw engine error. `\+`/`\?` are left alone — they're valid ERE escapes for a literal `+`/`?`.
- **`awk` bare `length`** (no parentheses) now means `length($0)`, matching awk; it previously read as an unset variable (empty).
- **`awk` numeric output matches awk's `OFMT`**: integral values print in full (`100000000000000000`), non-integral values use `%.6g` (6 significant figures, e.g. `sqrt(2)` → `1.41421`). Previously fractions printed with 6 decimal places and large integers were truncated.

### Removed
- **BREAKING: the `kaish-mcp` crate (the MCP server) is removed.** kaish refocuses on being an embeddable shell library with a reference REPL; the MCP surface now lives in the embedders. The showcase is [kaibo](https://github.com/tobert/kaibo), a read-only codebase-analysis MCP that drives kaish, and [kaijutsu](https://github.com/tobert/kaijutsu) embeds kaish behind its own MCP interface. To run kaish as an MCP tool, embed the kernel and expose `execute()` — see `docs/EMBEDDING.md`. The `rmcp`/`opentelemetry-otlp` dependencies and the `kaish-mcp` binary are dropped with it.
- **BREAKING: the `git` builtin and `GitVfs` backend are removed**, and with them the `git` cargo feature and the entire `kaish-tools-git` crate (along with its `git2`/libgit2 dependency). Git is a complex, heavyweight subsystem that doesn't belong in kaish core: run your system `git` as an ordinary external command instead (`git status`, `git log` work via the `subprocess` capability). Embedders lose `GitVfs` and the `FileStatus`/`StatusSummary`/`LogEntry`/`WorktreeInfo` re-exports; the `full`/`native` feature aliases no longer include `git`. (`docs/EMBEDDING-GIT.md` is removed.)
- **BREAKING: the `rg` builtin is removed.** kaish's 80%-rule search surface is the single `grep` builtin; the separate ripgrep-flavored `rg` was redundant and carried the registry's largest flag surface. Use `grep` (recursive, gitignore-aware) instead — or your system's real `rg`, which now runs as an external command. Accepted lost features (rg-only, not ported to `grep`): `--type`/`-t`/`-T` (file-type filters), `--hidden`, `--max-count`, `--files`, `-P`/`--pcre2` (PCRE2 lookarounds/backrefs), and `--no-ignore`. The optional `pcre2` build feature and its `grep-pcre2` dependency are dropped with it.

### Fixed
- **`patch` follows `patch(1)` output** — it no longer prints a kaish-specific `N changes applied` summary line after `patching file <name>`.
- **`patch`, `write`, and `kaish-validate` read piped stdin** (`cmd | patch`, `cmd | write f`, `cmd | kaish-validate`). They read the buffered stdin field directly and so were starved by the lazy process-stdin pipe; they now drain it via the shared stdin reader like every other stdin-consuming builtin.
- **`tac`, `base64` (encode), and `xxd` now newline-terminate their output** (builtin-sweep trailing-newline policy), matching the consensus and kaish's line tools. `base64 -d` and `xxd -r` (decode/reverse) still emit raw bytes verbatim with no added newline.
- **`tr -c`/`-C`/`--complement` is now supported** — the common idiom `tr -cd '[:digit:]'` (keep only digits) used to be a clap parse error. `-c` complements SET1 across delete, translate, and squeeze modes.
- **`wc` single-count output is the bare number + newline** (`wc -l` → `2\n`) instead of a leading-tab, newline-less `\t2`; multi-count output is right-justified to a common width, single-space separated, newline-terminated. `wc -l` now counts newline characters (an unterminated final line is not counted: `a\nb` → 1, matching GNU).
- **`jq -c` (compact) now emits single-line JSON** instead of silently pretty-printing — the flag was parsed but ignored. `jq` output is also now newline-terminated (each value ends in `\n`, matching real jq and the builtin-sweep trailing-newline policy).
- **`cut -f` passes through a line that lacks the delimiter** instead of emitting an empty line (silent data loss). `cut -d, -f2` on a line with no comma now prints the whole line, matching GNU. The new `-s`/`--only-delimited` flag suppresses non-delimited lines.
- **`split --limit=N` caps the result at N fields** (N-1 splits, remainder intact) instead of N+1 — `split "a:b:c:d" ":" --limit=2` now yields `a` + `b:c:d`. Applies to literal, regex, and whitespace splitting. `split` also now emits a trailing newline (builtin-sweep trailing-newline policy).
- **`tail -n -N` and `tail -c -N` (explicit "from the end" sign) emit the last N lines/bytes** instead of the whole input. The negative count was cast to `usize`, wrapping to ~`usize::MAX`, so the skip computation silently passed everything through — `tail -n -2` printed the entire file. Both now mean the same as the plain `tail -n N` / `tail -c N` forms, matching `tail(1)`.
- **`tail -n +N` starts at line N** (1-based, "from line N to the end") instead of being silently treated as `tail -n N` (last N lines). The leading `+` was dropped when the count was parsed; `tail -n +2` now skips the first line, `tail -n +1` emits the whole input. Applies to single-stream and multi-file tail.
- **`head -n -N` prints all lines but the last N** instead of emitting everything. The negative count wrapped (`-1 as usize` → a giant `take`), so `head -n -1` silently passed the whole input through. Applies to streaming, single-file, and multi-file head (the streaming fast-path falls back to a buffered read since "all but last N" can't early-terminate).
- **External commands now receive piped stdin in any pipeline position**, streamed byte-for-byte. A non-first external stage (`seq 3 | /bin/cat`, `sort | /usr/bin/uniq`) previously got *empty* stdin because the external path read only the buffered-string stdin and ignored the streaming pipe — silent data loss. The pipe is now copied to the child concurrently (no pre-drain), so it also can't deadlock a still-producing upstream stage.
- **`cat` concatenates multiple files byte-verbatim** instead of inserting a newline between them: `cat a b` no longer adds a blank line after a newline-terminated file, and `cat x y` where `x` lacks a trailing newline now yields `xy` (joined) rather than `x\ny` — the old separator silently corrupted the byte stream.
- **`awk` lexes a regex pattern that starts a new rule** after a `}`, `;`, or newline (e.g. `/a/{print} /b/{print}`) — previously the leading `/` was mis-lexed as division (`unexpected token: Slash`). Division after a value (`x/2`, `$1/2`, `(a+b)/c`) is unaffected.
- **`awk` `split()` now populates the array** (it previously returned the field count but left the array empty — silent data loss). Fills 1-indexed keys, clears the target first, honors the whitespace/single-char/regex separator rules, and returns 0 on an empty input string (matching gawk).
- **`awk` `sub()`/`gsub()` now actually substitute** (they were silent no-ops returning 0). First-match (`sub`) / all-matches (`gsub`), `&` expands to the matched text and `\&` is a literal `&`, the result is written back to the target (`$0` by default, or a field/variable/array element), and the replacement count is returned. Writing a field rebuilds `$0` and raises `NF` when the field index extends the record. `match()`-style empty patterns don't loop.
- **`awk -F:` (and `--field-separator=:`) no longer errors at the parse layer**: the lexer now fuses a span-adjacent colon (a run of them, so `-F::` works too) directly onto a short flag into one `ShortFlag` token, so the canonical `awk -F: '{print $1}' /etc/passwd` parses and runs. Only `:` fuses — `;` and `|` are shell operators (a statement terminator and a pipe) and stay separate, exactly as in bash, so `awk -F';'`/`awk -F ';'` is how you get those separators. Bare `:` in argument position is also now a valid literal expression (for `--field-separator=:`), mirroring the existing `,` handling.
- **`sed -e EXPR -e EXPR` applies every expression**: repeated `-e` flags are now accumulated and applied in order instead of silently keeping only the last one (a "never silently corrupt" violation). `sed -e 's/a/b/' -e 's/c/d/'` chains both substitutions. The same fix corrects `sed -e EXPR file` reading the file (it previously misrouted to stdin). Repeatable value flags are now a first-class, opt-in schema property (`Vec<_>` value flags reflect as repeatable), so the kernel accumulates rather than overwrites — the mechanism generalizes to any future repeatable flag.
- **`sed 's/x/Y/2'` no longer silently ignores the occurrence count**, and `sed 's/a/b/;…'` no longer silently drops everything after the first `;` — both previously produced wrong output with no error.
- **`sed` `c` (change) on a range emits its text even when the range never closes**: `sed '2,/nomatch/c X'` (or a numeric end past EOF) previously deleted to end-of-input and emitted nothing — silent data loss. The replacement is now emitted once at EOF.
- **`sed` single-line numeric ranges span exactly one line**: `sed '2,2d'` (or any `N,N`, and descending `N,M` with `M ≤ N`) no longer also affects the following line.
- **`sed --expression=A --expression=B` applies both**: the `--flag=value` form now accumulates repeatable flags like the `-e` space form instead of silently keeping only the last (and mixing the two forms no longer clobbers or errors).
- **`awk` string/number comparison follows POSIX numeric-string (strnum) rules**: a field/`split()`/`-v`/array-subscript value compares numerically only when it *looks* like a number, while a string constant never does. `$1 == 0` with `$1="abc"` is now a string compare (`false`), not a silent `"abc" → 0.0` coercion (`true`); `$1="0"` still compares numerically. A field like `"0"` is also now false in a boolean context (`if ($1)`), and a referenced-but-absent field (`$5` on a 2-field line) is the string `""` so `$5 == 0` is false — both matching awk. (The old comparison forced numeric whenever *either* side was numeric.)
- **`awk length(arr)` returns the element count** instead of `0` — an array name was evaluated as a scalar (→ empty → length 0). Bare `length`/`length($0)` and `length(string)` are unchanged.
- **`awk exit N` sets the builtin's exit code** (`awk 'BEGIN{exit 3}'` → exit 3); the code was previously dropped and awk always exited 0. Prior output and `END` blocks still run, `exit` inside `END` overrides the code, and a *bare* `exit` (no argument) keeps the most recently set status rather than resetting it to 0 (matching awk).
- **`awk -v NAME=VALUE` (and `-v a=1 -v b=2`) now work in the natural unquoted form**, and every `-v` is applied (not just the last). `NAME=VALUE` lexes as an assignment token, which a value-taking flag previously skipped — so `-v` grabbed the *program* instead and the assignment leaked out as a stray argument (it only worked when the value was quoted). A single-value flag now consumes a following `key=value` token as its argument (getopt semantics), which also fixes the same class for other builtins' value flags; multi-value flags (`jq --arg NAME VAL`) are unaffected.
- **`awk $0 = expr` re-splits the record** into `$1..$NF` and resets `NF` (direct `$0` assignment previously left the fields and `NF` stale; `sub`/`gsub` already worked around it).
- **`awk` errors loudly on an invalid multi-character `FS` / `split()` separator regex** instead of silently falling back to a literal-string split (which silently miscounts fields). A single-character `FS` stays a literal separator (`-F '['` splits on `[`), matching awk.
- **`awk` (file input), `jq` (file input), and `head` (line-mode stdin) reject non-UTF-8 input loudly** instead of lossily replacing bad bytes with `U+FFFD`. `head` on binary stdin and `jq` on a binary file now error with a clear message rather than corrupting data (the strict-decode policy already applied to most stdin paths).
- **`head` on empty input emits nothing** instead of a bare newline: `true | head` (and any empty pipe) produced `"\n"` because the streaming path joined zero lines and appended `\n` unconditionally.
- **`kaish-validate -w`/`--warnings` actually gates warnings**: warnings (e.g. an unknown command) now show only with `-w`; without it the script reads as `valid`. The flag was inert — the gate was the tautology `A || B || !A` (always true), so warnings always printed.

## [0.8.4] - 2026-06-14

### Added
- **`diff` operand-count validation**: `diff` requires exactly two file operands — a wrong count among literal arguments is caught at pre-execution validation (error code `E011`) instead of only at runtime, and a glob/variable expansion to three or more files now errors loudly rather than silently dropping the extra operands.
- **`jq`/`sed` pre-execution validation**: a malformed `jq` filter (`E007`) or `sed` expression (`E006`) is now reported at validation time — before any pipeline runs — instead of only failing mid-execution. Filters/expressions built from variables or command substitution (`<dynamic>`) are skipped, as is a `jq` filter using `--arg`/`--argjson` bindings.
- **Glued short-flag values**: coreutils idioms like `cut -f1`, `head -c5`, `tail -c20`, `cut -f1-3`, and `grep -A1` now parse — the tail of a multi-char short-flag token binds as the flag's value when the leading char is a declared value-taking flag. A run of bare bool flags (`ls -la`) still splits per character. Generic at the arg binder, so every clap builtin benefits.
- **Bare comma in argv**: a lone `,` is accepted as the literal `","` in argument position (`cut -d, -f2`, `cut -d , -f2`, `tr -d ,`), mirroring `.`/`..`/`~`. Comma-touching runs (`echo 1,2,3`) still hit the no-token-pasting guard.

### Fixed
- **MCP suppresses no-op resource notifications**: `notifications/resources/list_changed` is now sent only when the VFS resource list actually changes between `execute` calls, instead of after every call.
- **Explicit-dot glob patterns match dotfiles**: the file walker no longer skips every `.`-leading entry before applying the pattern, so `.*`, `.github/*`, and `**/.env` reach dotfiles (bash no-`dotglob` semantics) — a `.` is matched only by a pattern segment that explicitly begins with a literal `.`, while `*`/`**`/`?`/`[…]` skip dotfiles. Previously these patterns matched nothing and shell expansion hard-errored `no matches`.
- **`grep`/`ls` report bad explicit operands**: a named operand that can't be read (`grep p real.txt typo.txt`, `ls real.txt gone.txt`) now writes `grep: typo.txt: …` / `ls: cannot access 'gone.txt': …` to stderr and exits nonzero (grep 2, ls 1), instead of silently dropping it. Recursive walks (`grep -r`) and glob expansions (`ls *.rs`) keep their benign skip-on-race tolerance.
- **`spawn --command true` keeps its value**: a value-taking flag given a bool literal (`true`/`false`) no longer has that value moved into the flag set, which had left `--command` empty and triggered clap's "a value is required". Bool *flags* still flagify as before.
- **Orphaned job files pruned on startup**: `JobManager` removes stale `kaish/jobs/` output files left by dead sessions (Linux liveness check via `/proc`), so background-job scratch files no longer accumulate. The scan runs once per process, off the job hot path.

## [0.8.3] - 2026-06-14

### Added
- **Binary data (`Value::Bytes`)**: first-class binary type throughout the pipeline — `Value::Bytes(Vec<u8>)` replaces the vestigial `Value::Blob` variant; base64 envelope on `--json`/MCP wire, xxd-style hex dump in the REPL.
- **`dd` builtin**: `if=/of=/bs=/count=/skip=` operands with k/M/G suffixes, 256 MiB transfer cap, reads via the VFS byte-range path so it terminates on endless devices, emits a `Bytes` result when no `of=` is given.
- **DevFs (`/dev/null`, `/dev/zero`, `/dev/urandom`, `/dev/random`)**: software-backed in Sandboxed/NoLocal modes; `/dev/null` discards writes and reads empty; `/dev/zero` yields exactly N zeros on counted reads; `/dev/urandom`/`/dev/random` use `getrandom` (CSPRNG); `cat /dev/zero` is a loud error naming `head -c` rather than hanging.
- **Streaming file reads**: `wc`, `cmp`, `grep` (single-file), `cat` (pipeline path), and `checksum` scan in 256 KiB windows via `read_range` — bounded memory, early-exit on broken-pipe, no full-file slurp.
- **`date` GNU rewrite**: `-d`/`--date` natural-language parser (now/today/yesterday/tomorrow, ±N units, next/last weekday, ISO absolute, nested offset idiom); `-I`/`--iso-8601`, `-R`/`--rfc-2822`, `--rfc-3339`; `-r FILE` mtime via VFS; `--json` bundle; `--tz`/`$TZ`/`-u` timezone chain; `%N`/`%3N` nanosecond translation; unknown format specifiers exit 2, not silent.
- **`ls -lR --json` children**: `OutputData::to_json` recurses into child nodes, so recursive long listings include file entries and sizes instead of collapsing to name-only objects.

### Changed
- **BREAKING:** `FOO=bar cmd` scopes assignments to that one command's environment (like bash) — assignments no longer persist past the command. A bare `FOO=bar` with no trailing command still sets the variable persistently.
- **Binary integrity through external commands**: external command stdout is captured as raw bytes (text when valid UTF-8), so `curl`, `gzip`, `base64` pipelines round-trip binary intact. Binary stdin is forwarded raw.
- External command binary output is preserved through `$()`, function bodies, and pipeline accumulation; `for x in $(binary-producer)` is now a loud error instead of iterating once over garbled text.

### Fixed
- **`MemoryFs`/`OverlayFs` streaming**: override `read_range` so chunked scans don't re-clone the entire file per window (was O(n²) on in-memory backends).
- **Text tools reject binary input**: `grep`, `sed`, `awk`, `sort`, `uniq`, `cut`, `tr`, `jq`, `tac`, `split`, `scatter`, `gather`, `read`, `tokens` error loudly on non-UTF-8 input instead of lossy-decoding with `U+FFFD`.
- **`grep` NUL handling**: falls back to whole-buffer (quiet stop) on a NUL byte rather than erroring, matching `grep-searcher` semantics; the chunk loop early-exits after a match with `-q`.
- **`dd` overflow**: `skip*bs` uses `checked_mul` (was `saturating_mul`, which could silently produce a wrong `ReadRange`).
- **`--json` on structured `.data`**: `apply_output_format` serializes the typed `.data` payload rather than re-wrapping rendered text as a JSON string — `jq '.a'` on `{"a":1}` returns the number, not the string `"1"`.
- **`dd if=` keyword token**: parser accepts statement-keyword tokens (`if`, `of`) as `key=` argv-assignment keys, unblocking `dd if=/dev/urandom`.
- **`glob` static-dir walk**: glob walks from the pattern's literal-prefix directory rather than `/`, so patterns rooted under hidden ancestors (e.g. `tempfile` paths like `/tmp/.tmpXXXX/*.txt`) no longer yield zero matches.
- **`kaish-last` binary preservation**: previous result stored as `Value::Bytes` rather than lossy-decoded.
- **Background job binary output**: job output file notes `[binary output: N bytes]` instead of logging garbled bytes.

### Removed
- `Value::Blob(BlobRef)` variant deleted — it was never constructed anywhere and only defended dead match arms.

## [0.8.2] - 2026-06-12

### Added
- **`$()` full statement grammar**: command substitution accepts `&&`/`||`/`;`/multiline/comments inside `$()`; the `Box<Pipeline>` representation is replaced by `Vec<Stmt>` with no legacy shim.
- **Command-scoped env (`Stmt::EnvScoped`)**: `FOO=bar cmd` applies prefix assignments as exported vars scoped to the body command only, then unwinds — no leak past the command (see the BREAKING note in 0.8.3).
- **Scatter newline-split**: `scatter` splits plain-text stdin on newlines (one worker per line), matching the `for $(cmd)` contract.

### Changed
- **BREAKING:** Glued argv words (`$VAR/suffix`, `/prefix/$(cmd)`) are now a parse error with a "quote the whole word" hint rather than silently splatting into multiple arguments. Single-token words (`file.txt`, `v1.2.3`) are unaffected.

### Fixed
- `grep`/`rg` value flags read from the clap `parsed` struct; the silent miss on kebab-case flags (e.g. `-A`/`-B`/`-C`) is closed.
- `kill %N` works in hermetic (no-subprocess-feature) builds via the cancellation token.
- `--json` on `test`/`[` no longer leaks the flag into the POSIX operand stream (was: "unknown binary operator: -json").
- Glob walker starts from the pattern's static-prefix directory rather than `/` (prevents zero-match on hidden-ancestor paths).
- Glob tests no longer leak `/tmp` directories — tempfile-backed tmp-builder applied.

### Removed
- **BREAKING:** Legacy `CommandSubst(Box<Pipeline>)` AST variant and the `stmt_to_pipeline` shim deleted — `$()` has one representation.

## [0.8.1] - 2026-06-11

### Added
- **OverlayFs (copy-on-write filesystem layer)**: reads prefer the upper layer, fall through to lower; first mutation snapshots the base; whiteouts hide removed lower paths; directory listings merge; `set_mtime` copies up. Inspection API: `changes()`, `reset()`, `commit_into()`, `fork_into()`.
- **`kaish-vfs` builtin**: `status` / `diff [path…]` / `commit` / `reset [path]` — inspect and finalize overlay transactions from the shell; `diff` renders unified hunks; `commit` pre-flights and resets on success with a numbered recovery procedure on partial failure.
- **`--overlay` session mode**: opt-in via `--overlay` flag (REPL + MCP) or `KernelConfig::with_overlay(true)` — all writes go into the in-memory overlay; the real filesystem is untouched until `kaish-vfs commit`. The overlay handle propagates through pipelines, forks, and scatter workers.
- **VFS byte budgets**: `KernelConfig::vfs_budget_bytes`; MCP profile defaults to 64 MiB ("vfs-memory"); `with_vfs_budget`/`without_vfs_budget` builders; `MountInfo.resident_bytes`; `kaish-mounts --json` gains a `budget` summary block. `ByteBudget` re-exported from `kaish_kernel::vfs`.
- **Suspendable timeout watchdog + `ToolCtx::patient` budgets**: movable-deadline `Watchdog` (tokio watch channel) replaces the fixed sleep; `ToolCtx::patient(budget)` returns a `PatientGuard` that freezes the script clock and governs the hold under its own budget; cancellation stays live during a hold; the `timeout` builtin is deliberately NOT suspended.
- **`kill %N` for background jobs**: per-job cancellation token cascades to builtin and external children; `kill --signal STOP/CONT/…` sends to recorded process groups. `%N` jobspec lexer token added (`wait %1`/`kill %N`).
- **`SpillMode::Memory`** forced automatically on `NoLocal` and `with_backend` kernels: large output stays memory-bounded with no host disk I/O, closing the VFS-bypass hole that disk spill left open for read-only embedders.
- **Runtime output-limit control**: `set -o output-limit=SIZE` (e.g. `set -o "output-limit=8K"`) parses and persists through the kernel's sync-back path.

### Changed
- `kaish-mounts --json` shape changed: `{mounts: [...], budget?: {...}}` (previously a flat array).
- `accumulate_result` no longer inserts an artificial newline between statement outputs — `printf "a" && printf "b"` now gives `ab` (matches bash); a trailing newline appears only when a command emits its own.

### Fixed
- `${VAR:-"default"}` — quote characters no longer leak into the expansion value.
- `! A || B` in `[[ ]]` — `!` binds tighter than `||` (was `!(A || B)`; now `(!A) || B`).
- `break N`/`continue N` preserve output printed before the signal.
- `with_backend` kernels no longer write to host `/tmp` for output spill or background-job files (side-channel closed).
- `MemoryFs::ensure_parents` TOCTOU window closed.
- `kaish-vfs status` reports session mode instead of erroring in kernels without an overlay.
- Internal hyphens in short-flag words (`-not-a-flag`) lex correctly.
- `scatter` gather line-format no longer silently drops failed workers — failures are reported and the command exits non-zero.

## [0.8.0] - 2026-06-08

### Added
- **`kaish-tool-api` crate** (new leaf): stable, auditable plugin API — `Tool`, `ToolCtx` (trimmed portable context), `KernelBackend` trait; `GlobalFlags`; `schema_from_clap`/`params_from_clap`/`validate_against_schema`. Public data types marked `#[non_exhaustive]` for semver safety.
- **`kaish-vfs` crate** (new leaf): `Filesystem` trait + `LocalFs` backend (behind `localfs`); runtime-free, builds for WASI.
- **`kaish-tools-git` crate** (new leaf): git builtin + `GitVfs` backend; `libgit2`/`git2` no longer enters the kernel build on default or localfs features.
- **`kaish-tools-host` crate** (new leaf): `ps` and host introspection tools moved out of the kernel behind the `host` feature.
- **`kaish-help` crate** (new leaf): composable help/instructions corpus; `content/en/*.md` moved here (symlinked from `docs/help`); `compose()` + `Recipe` API; `Concept`/`Variant`/`Audience`/`Depth` model; MCP tool description, MCP prompts, and REPL welcome single-sourced from recipes. `syntax.md` is generated from Syntax fragments with a drift test.
- **Per-subcommand tool schemas**: `ToolSchema.subcommands` tree + `select_leaf` literal-only routing in `build_args_async` — flags bind against the active leaf, not a flat union. `ToolSchema.aliases` on commands; required-subcommand-with-computed-positionals fails loud.
- **`owns_output` opt-out**: `ToolSchema.owns_output` — the kernel skips `apply_output_format` so a tool renders its own `--json` envelope.
- **OpenTelemetry trace context**: embedders supply W3C `traceparent`/`tracestate`/`baggage` on `ExecuteOptions`; kaish's span parents onto the embedder trace; baggage round-trips through MCP `_meta`, REPL env, and forked-span nesting.
- **Command substitution in redirect targets and heredoc bodies**: `cat < $(echo f)`, `echo x > $(echo out)` evaluate the substitution; unevaluable targets error instead of silently skipping the redirect.
- **`mktemp` entropy hardened**: `getrandom::fill` replaces the hand-rolled `/dev/urandom` + xorshift fallback; entropy failure is a hard error (no guessable names). Works on WASI.
- bash completion proof-of-life via `clap_complete`; `Kernel::try_set_cwd`/`exported_vars` accessors; REPL completion driven through the `KernelClient` trait.

### Changed
- **BREAKING:** Default feature set is now `["localfs"]`. The monolithic `native` feature decomposes into six opt-in axes: `localfs`, `subprocess`, `host`, `git`, `os-integration`, `tokens`; `full`/`native` remain as aliases for all six. Embedders must opt in to `subprocess`, `git`, `host`, etc. explicitly. `kaish-repl`/`kaish-mcp` request `full`; `kaish-wasi` stays `default-features=false`.
- **BREAKING:** `allow_external_commands` in `localfs` kernel constructors is now `cfg!(feature = "subprocess")` rather than hardcoded `true` — a localfs-only build no longer spawns subprocesses by default.
- **Clap migration complete**: all builtins moved from bespoke arg parsing to `clap_derive` across six sweep batches; `schema_from_clap` generates `ToolSchema` from the clap `Command` tree.
- `uname` node name comes from the exported `HOSTNAME` var (defaults to `"kaish"`); `--host`, `hostname`, and `~user`/`/etc/passwd` lookup gated behind the `host` feature. Hermetic `HOME`: the kernel never reads host env for `~`/`cd`/construction.
- `touch` routes `mtime` through the VFS (`set_mtime`); output redirects and stdin `< file` resolve through the VFS backend (were `std::fs`, a sandbox bypass).
- Bareword `key=value` in argv routes to `named` only for `export`/`alias`/`unalias`; everywhere else it is a positional string (matches bash). `--key=value` is always a named flag.
- `--json` output format is a kernel-level concern via `ctx.output_format`. MCP prompts now list 8 topics (added `ignore`, `output-limit`).

### Fixed
- `grep` searches all file operands, not just the first; `printf` cycles the format over extra operands (POSIX).
- Non-finite floats (`NaN`, `Infinity`) serialize to string rather than `null` in JSON output.
- `bare .` in argument position is the literal `.`, not `source` — `find .`, `ls .`, `echo .` work.
- `#` comments in the arithmetic preprocessor are skipped so apostrophes inside comments don't corrupt `$((…))`; bare backticks emit a dedicated lexer error with a `$(cmd)` hint.
- Clap-migration fallout: underscore id leak, multi-positional index mismatch, and five schema-fidelity/positional-index bugs; undeclared space-form flags to backend tools now fail loud.

## [0.7.0] - 2026-05-25

### Added
- **`rg` builtin** — ripgrep-backed search with full type filters (~100 built-in types), per-root VFS/host dispatch, stdin search, and `--files` mode; shares the new grep engine.
- **`kaish-last` builtin** — reads the previous command's structured `.data` as JSON (or its captured stdout); replaces the removed `${?.field}` syntax.
- **`for`-loop newline splitting** — `for line in $(cmd)` iterates one element per line when the substitution returns plain text, closing the `for line in $(cat file)` gap without implicit word-splitting elsewhere.
- **Cancellation cascade** — one `CancellationToken` propagates from the embedder through the kernel, forked sub-kernels, and spawned external children; SIGTERM → `kill_grace` → SIGKILL on cancel/timeout.
- **pidfd-bound child kill (Linux 5.3+)** — signals the direct child via `pidfd_send_signal`, eliminating the PID-reuse race between `waitpid` and `kill`.
- **Hermetic subprocess environment** — external commands see only variables kaish has explicitly exported; the kernel no longer inherits `std::env::vars()`. Embedders populate `KernelConfig::initial_vars`.
- **`execute_with_vars` / per-call vars overlay** — a transient variable frame scoped to one call (bash function-local semantics), popped reliably on panic via `VarsFrameGuard`. **Per-call `cwd` override** via `ExecuteOptions::cwd` with an RAII `CwdGuard`.
- **`$$` is now a kaish-session monotonic counter** — a per-kernel u64 counter instead of the host OS PID (meaningless when kaish is embedded or a long-lived MCP server).
- **REPL heredoc continuation prompt** — an unterminated heredoc triggers a continuation prompt instead of a syntax error.

### Changed
- **BREAKING:** `${?.field}` removed — use `kaish-last | jq '.field'`. The validator emits E015 with a `kaish-last` hint on lingering uses.
- **BREAKING:** `$?` returns the POSIX integer exit code only — structured data from the previous command is accessed via `kaish-last`.
- **`grep` engine replaced with `grep-searcher`** — adds `-U`/`--multiline`, `--encoding`, `--binary`; `grep --json` exposes `path`, `line_number`, `byte_offset`, `line_text`, and `submatches[{text,start,end}]`.
- **`ExecuteOptions` unifies execute variants** — `execute_with_options(input, opts)` (+ streaming form) replace the old `execute_with_vars`/`execute_streaming` family (kept as `#[deprecated]` shims).
- **`[[ ]]` comparison semantics** — `==`/`!=` use string equality for mixed types (matches bash); `-eq`/`-ne`/`-gt`/`-lt`/`-ge`/`-le` coerce operands numerically and error on non-numeric input.
- **Walker hardening** — `WalkOptions` gains `max_filesize`, `min_depth`, type filters; ancestor `.gitignore`/`.ignore`/`.rgignore` rules are loaded with rebased anchors.

### Fixed
- `sleep` responds to cancellation mid-sleep (exits 130).
- Digit-leading tokens (`019dda1c`, UUIDs) and dot-prefixed tokens (`.parent`, `.gitignore`) lex as single bareword argv tokens.
- Heredoc bodies preserve `\r` bytes verbatim; unterminated heredocs emit `LexerError::UnterminatedHeredoc` instead of silently truncating.

### Removed
- **BREAKING:** `${?.field}` syntax — replaced by `kaish-last`.
- Silent JSON sniffing of external command stdout — `.data` is opt-in via `success_with_data`; `return`/`exit` with a non-numeric string now errors instead of silently returning 0.
- Dead `BinaryOp` comparison variants never emitted by the parser, plus their eval arms and 16 inline unit tests.

## [0.6.0] - 2026-04-18

### Added
- **`kaish-wasi` crate** — `wasm32-wasip1` binary that reads scripts from stdin and writes `ExecResult` JSON to stdout; runs a `NoLocal` sandboxed kernel with no external commands. Verified with wasmtime.
- **`native` feature gate** — OS-specific deps (git2, trash, directories, tiktoken-rs, nix, procfs, tokio process/signal/fs) gated behind a default-on `native` feature; disabling it yields a pure-Rust sandbox.
- **`tac`, `base64`, `xxd`, `checksum`, `timeout` builtins** — line reverse; base64 encode/decode; hex dump/reverse; sha256/sha1/md5 with verify mode; deadline runner (exit 124).
- **Here-string `<<<`** — feeds the expanded word plus trailing newline to stdin; multiple stdin-source redirects on one command are a parse error.
- **`jq --arg`/`--argjson`/`-n`** — binds shell variables into jq filters using real jq CLI vocabulary (`consumes: 2` arity).
- **`Kernel::fork()`** — per-worker sub-kernel with snapshotted mutable state and shared read-only resources; background jobs, scatter workers, and concurrent pipeline stages each fork independently.
- **`ExecContext.dispatcher`** — builtins (e.g. `timeout`) re-dispatch inner commands through the full resolution chain (user tools → builtins → `.kai` scripts → external).
- **`ExecResult.baggage`** (W3C-Baggage context propagation) and **`ExecResult.content_type`** (MIME hint surfaced by the MCP handler).
- **`jq`/`cut` structured iteration** — both populate `ExecResult.data` as a JSON array so `for v in $(…)` iterates per element. Heredoc span tracking for validator pinpointing.

### Changed
- **BREAKING:** `kaish-mcp` is now server-only — the MCP client (wrapping external MCP servers' tools as builtins) is removed; `ExternalServerConfig`/`mcp_servers` deleted; `rmcp` is `default-features = false`.
- **`ExecResult.out`/`.output` fields are now private** — access via `text_out()`, `output()`, `set_out()`, `push_out()`, `take_output()`, `materialize()`, `from_parts()`, `with_code()`, etc.
- **`execute()` serialised per-kernel** — concurrent callers on the same kernel queue through a fair `tokio::sync::Mutex`; contention logs a `tracing::warn!`.
- **`timeout` dispatches through the full resolution chain** — previously reimplemented spawning, missing output limits, VFS redirects, and user-tool resolution.
- Table headers normalised to UPPERCASE across `ls`/`wc`/`stat`/`jobs`/`grep`/`head`/`tail` (consistent with `ps`/`vars`/`tools`/`mounts`); `ToolArgs::named` uses `BTreeMap` for deterministic order. Relative paths like `src/kaish` lex as a single `RelativePath` token.

### Fixed
- `test -r/-w/-x/-e/-f/-d` route through `ctx.backend.stat()` (VFS-aware), closing a sandbox-bypass probe of the host FS; test flags reconstructed from flags + positional so they are no longer eaten by the arg parser.
- `head -c`/`tail -c` count bytes (POSIX), not Unicode chars; `cat` with no args/stdin exits 0 with empty output.
- `MemoryFs::rename("a", "a/b")` returns `InvalidInput`; `rename("a","a")` is a no-op; `ensure_parents` rejects a file where a directory is expected.
- `accumulate_result` propagates `did_spill`/`original_code`/`content_type`/`baggage`; for-loop body and `&&`/`||` errors no longer leak scope frames or leave `errexit` suppressed.
- `patch` validates hunk counts against actual diff lines; VFS symlink-escape check does a canonical-path comparison; heredoc preprocessing preserves trailing newlines.

## [0.5.0] - 2026-03-14

### Added
- **Bare glob expansion** in argument and for-loop positions: `*.txt`, `src/**/*.rs`, `file?.log`, `[a-z].txt` expand to matching files before dispatch. Zero matches is an error (zsh-style). Toggle with `set -o glob` / `set +o glob` (default on).

### Changed
- Quoted patterns (`"*.txt"`) and variable content (`$VAR`) are never re-globbed.

### Removed
- Validator error E013 (ShellGlobPattern) — bare globs are now valid syntax, not a pre-execution error.

## [0.4.0] - 2026-03-10

### Added
- `--init <path>` for `kaish-mcp`: loads `.kai` init scripts before each `execute()`, re-read from disk every call so edits take effect without restart.
- `configure_tools` closure on `Kernel::with_backend()` — embedders register or shadow builtins at construction time. `ExecContext::verify_nonce()`/`latch_result()` helpers for nonce-based confirmation in custom builtins.
- **`kaish-confirm <nonce>` builtin** — a language-level command to confirm latched operations.
- **Spill signaling** — output-limit truncation exits 3 (terminal spill) or 2 (latch nonce available) instead of silently exiting 0; `ExecResult.data` carries structured latch state (`nonce`, `command`, `paths`, `hint`, `ttl`). `set -o output-limit[=SIZE]` for in-session configuration.

### Changed
- **BREAKING:** `--confirm=<nonce>` kernel escape hatch removed — use `kaish-confirm <nonce>`.
- **BREAKING:** Output-limit spill no longer exits 0 — agents relying on silent truncation now see exit 3. MCP default output limit lowered 64 KiB → 8 KiB.
- `ExecResult` canonical output is materialized lazily from `OutputData` (`text_out()`); `with_output_and_text()` for builtins needing a custom pipe representation. `ls --json` stores raw numeric sizes (alignment is the renderer's job); `ls -lR` returns `OutputData::table` with headers.

### Fixed
- **Pipeline deadlock** when pipe output exceeds 64 KiB — producer sends the structured-data oneshot before blocking on the pipe write; consumer starts dispatch before awaiting it.
- `$(cmd)` inside `[[ ]]`, `case`, `return`, `exit` executes via `eval_expr_async` (was the sync `NoOpExecutor`, silently empty).
- `[[ -f/-d/-e ]]` route through the VFS backend (`eval_test_async`), working with MemoryFs/JobFs/etc.
- POSIX multi-char short flags (`find -name`, `-type`) consult the tool schema before splitting into single-character flags.
- OOM-safe spill estimates `OutputData` size before materializing and streams large output (and `>`/`>>` redirects) directly to disk. Unquoted `::`/colon words (`host:8080`, `std::fs::File`) lex correctly.

## [0.3.4] - 2026-03-04

### Fixed
- Silent builtins (`cd`, `touch`, `rm`, `mkdir`, `mv`, `cp`, `ln`, and others) no longer print a blank line after each REPL invocation — they return `ExecResult::success("")` and the REPL emits `ProcessResult::Empty`. Removed the startup blank line before the first prompt.

## [0.3.3] - 2026-03-02

### Fixed
- `rm` trash exclusion incorrectly matched paths like `/tmp_file.txt` against the `/tmp` prefix via string `starts_with`; fixed to use `Path::starts_with` for component-boundary matching.

## [0.3.2] - 2026-03-02

### Added
- **`kaish-types` crate** — pure-data leaf crate extracted from `kaish-kernel` (`OutputData`, `ExecResult`, `Value`, `DirEntry`, `ToolSchema`, `ToolArgs`, `BackendError`, `JobInfo`, …). No async runtime, parser, or I/O; depends only on `serde`/`serde_json`/`thiserror` (+ optional `schemars`). All 70+ builtin files resolve unchanged via re-exports.
- **Confirmation latch** (`set -o latch` / `KAISH_LATCH=1`) — `rm` returns exit 2 with a nonce on first call; confirm with `rm --confirm=<nonce> <path>` (60 s TTL, idempotent).
- **Trash-on-delete** (`set -o trash` / `KAISH_TRASH=1`) — small files (≤10 MiB default) move to the freedesktop.org Trash; large files bypass trash and are gated by latch; directories always trash. `kaish-trash` builtin: `list`/`restore`/`empty` (always requires a nonce)/`config`.
- **`NonceStore`** Arc-shared across MCP `execute()` calls so latch nonces survive between requests; scoped to `{command, paths}`. `KernelConfig::allow_external_commands` flag gates all external execution paths.
- **Cancellation API** — `Kernel::cancel()`/`is_cancelled()`/`reset_cancel()`; REPL wires SIGINT via `tokio::select!`; checkpoints in statement/`for`/`while` loops; exit 130 on cancel. MCP `outputSchema` and tool annotations (`destructive`, `non-idempotent`, `open-world`).

### Changed
- **BREAKING:** `validate`, `vars`, `tools`, `mounts` renamed to `kaish-validate`, `kaish-vars`, `kaish-tools`, `kaish-mounts` (no back-compat aliases; convention in `docs/NAMING.md`).
- `kaish-schema` crate (Cap'n Proto IPC/RPC) removed; `IpcClient`/`KernelRpcServer` deleted.
- `set -e` no longer triggers on the left of `&&`/`||` (bash-compatible). `block_in_place` removed from hot paths (fixes MCP `current_thread` runtime panics).

### Fixed
- Stderr from pipeline stages inside control structures drains incrementally; stage panics report all stages, not just the last.
- Trash failure is exit 1 with an actionable message (was a silent fall-through to permanent delete). Path-scoped nonce `validate()` checks both command and authorized-path subset.

## [0.3.1] - 2026-02-23

### Added
- `lstat()` on the `KernelBackend` trait (local, overlay, test backends) and `is_dir()`/`is_file()`/`is_symlink()` predicates on `DirEntry`.

### Changed
- **BREAKING:** `vfs::Metadata`, `vfs::DirEntry`, and `backend::EntryInfo` unified into one `DirEntry` (carrying `modified`, `permissions`, `kind`, path); `stat()`/`lstat()` return it directly. `EntryType` renamed `DirEntryKind`; field `entry_type` renamed `kind`.

### Fixed
- `test -L` / `test -h` detect symlinks via `lstat()` (was hardcoded to false).
- External command dispatch no longer errors when the CWD is a virtual path — it falls through to backend-registered tools as intended.

## [0.3.0] - 2026-02-17

### Added
- **Streaming pipelines** — concurrent stages connected by bounded 64 KiB `PipeStream` ring buffers with backpressure; external stdout streams in 8 KiB chunks. `cat`/`grep`/`head` are streaming builtins; all others migrated to async `read_stdin_to_string()`.
- **Signal handling and Unix job control** — `fg`/`bg`/`kill` builtins, `Ctrl-Z` suspend, child process groups.
- **`alias`/`unalias`** — text-level first-word expansion (non-recursive), resolving in scripts and `$()` as well as the REPL.
- **RC/init loading** (`$KAISH_INIT`, `~/.config/kaish/init.kai`, `~/.kaishrc`) and a `kaish_prompt()` dynamic-prompt hook.
- **`/v/bin` virtual directory** exposing every builtin; absolute/relative path commands (`/bin/echo`, `./script.sh`, `../tool`) execute directly. Path normalization resolves `.`/`..` lexically.
- MCP: `logging` capability with severity filtering; help-content prompts; `roots`/`on_roots_list_changed` mount client workspaces as VFS roots; resource-list-changed notifications; `inotify`-backed VFS resource subscriptions emitting `notifications/resources/updated`.

### Changed
- **BREAKING:** `/command` REPL meta-commands removed — use `kaish-*` builtins (`kaish-ast`, `kaish-clear`, `kaish-version`, `kaish-status`).
- `scatter` requires structured data for multi-item iteration; `spawn` no longer splits plain-string args on whitespace. Help files rewritten for token density (~45% reduction). MCP HTTP transport removed (stdio-only); `/tmp` isolated per handler.

### Fixed
- `cd ..`, `cd ~`, bare `cd`, `../path` navigation; `HOME` lookup checks shell scope before process env. UTF-8 corruption when multi-byte chars split across 8 KiB read boundaries. Command-not-found exits 127. MCP `on_initialized` async deadlock (`list_roots()` now spawned). Arithmetic preprocessor is quote-aware. Full test suite time ~145 s → ~9 s.

## [0.2.1] - 2026-02-14

### Added
- Schema-aware positional-to-named mapping (`ToolSchema.map_positionals`) for MCP/external tools; builtins keep `map_positionals = false`.
- MCP: `logging` skeleton, `roots` handling, resource-list-changed notifications (rmcp 0.15), help-content prompts, progress notifications.
- `split` stdin fallback (`echo "a,b,c" | split ","`); validator rule E014 (`scatter` without `gather`).

### Changed
- **BREAKING:** MCP HTTP transport removed (stdio-only; tunnel or proxy for remote access).
- `scatter` requires structured data; `spawn` no longer whitespace-splits plain-string args. MCP `/tmp` isolated per handler (PID-scoped). All tests migrated to ephemeral temp paths.

### Fixed
- Double newlines in for-loop and multi-statement output. `glob` sets `result.data` (JSON array) so `$()` is iterable in `for`. MCP `on_initialized`/`on_roots_list_changed` async deadlock. Test suite ~145 s → ~9 s.

## [0.2.0] - 2026-02-13

### Added
- **OpenTelemetry instrumentation** across kernel execution and the MCP server — spans flow to any OTLP collector when `OTEL_EXPORTER_OTLP_ENDPOINT` is set; W3C `traceparent` propagated outbound from MCP `call_tool` `_meta`.
- `format_string` shared module — `printf` and `awk` `sprintf` support `width`/`alignment`/`precision`. Heredoc variable expansion (`<<EOF` expands, `<<'EOF'` literal). Case patterns accept path literals and variable references.

### Fixed
- `tr [:alpha:]` includes uppercase A–Z; heredoc preserves leading empty lines; `seq` uses proportional float tolerance.
- `cut` errors on multi-char delimiters; `-d`/`-f`/`-c` registered with aliases. Pipeline continues on command failure (shell semantics; `set -e` still exits, including in loop bodies).
- `MemoryFs` symlink loop returns `ELOOP` instead of stack overflow. `LocalFs` `lstat`/`read_link` validate path containment; symlink creation rejects sandbox-escaping absolute targets.
- `exit` preserves accumulated stdout; `if`/`case` branch bodies accumulate output across statements. `[[ ]]` accepts `=` as an alias for `==`.

## [0.1.8] - 2026-02-11

### Changed
- **BREAKING:** `Kernel::with_backend`, `with_backend_and_virtual_paths`, and `with_backend_and_custom_vfs` merged into one `Kernel::with_backend(backend, config, configure_vfs)` constructor.
- **BREAKING:** `/scratch` VFS mount removed — use `/tmp` (visible to external commands).

### Added
- `execute_streaming` on `EmbeddedClient` for per-statement output callbacks.

### Removed
- TOON output format (undocumented, excess dependency weight) — `--json` is the only structured-output flag.

### Fixed
- Scope and cwd restored unconditionally after `$()`, `execute_user_tool`, and `try_execute_script` — an error return no longer leaks variable assignments or `cd` side effects into the parent.

## [0.1.7] - 2026-02-11

### Added
- `CommandDispatcher` trait + `PipelinePosition` enum unify single-command and pipeline execution through one code path.
- Schema-aware short-flag value binding (`head -n 5`).
- MCP `execute` returns clean readable text by default (plain text passes through; structured data emits canonical TSV/newline; `--json` forces JSON).

### Fixed
- `$()` snapshots/restores scope and cwd so assignments and `cd` inside it don't leak. Scatter/gather workers route through `CommandDispatcher`. `PipelinePosition::Only` assigned for single-command pipelines. Scope frames are Arc copy-on-write (O(1) snapshot/restore).

## [0.1.6] - 2026-02-09

### Added
- MCP responses include both a plain-text `content` block and a full `ExecuteResult` JSON `structured_content` block; `is_error` set explicitly.

### Fixed
- README accuracy pass and docs consistency check added to the release workflow.

## [0.1.5] - 2026-02-09

### Added
- `/release` slash command covering the full publishing lifecycle (pre-flight, code review, version bump, commit, tag, push, publish in dependency order).

### Fixed
- Help topic content and builtin categorization corrected against the real builtin set (16 orphaned builtins categorized, 10 ghost entries removed, `ls -l` typo, accurate `scatter`/`gather` parameter table).

## [0.1.4] - 2026-02-09

### Added
- Streaming output for the script runner (`kaish script.kai`) and `-c` mode — external commands inherit stdio for real-time output; builtins flush per-statement.

### Fixed
- Help docs moved into the `kaish-kernel` crate source tree so `cargo install` packaging works.

## [0.1.3] - 2026-02-09

### Added
- **BREAKING:** `exec` builtin renamed to `spawn` (subprocess with output capture, env/cwd/timeout). A new `exec` provides POSIX process replacement via `execvp` (never returns on success).
- MCP protocol bumped to `2025-03-26`; `list_resource_templates()` exposes the `kaish://vfs/{+path}` URI template. Publish scripts for crates.io releases.

### Fixed
- Script runner inherits the caller's real working directory with passthrough FS instead of defaulting to `$HOME` with a sandboxed VFS.

### Changed
- Help docs consolidated under repo-root `docs/help/`; dependencies bumped.

## [0.1.2] - 2026-02-08

### Added
- Install section, contributing guidelines, and sister-project links in the README.

### Fixed
- Cap'n Proto generated code vendored so `cargo install` works without the `capnp` CLI. All crates point at the workspace-root README for crates.io.

## [0.1.1] - 2026-02-08

### Fixed
- Help documentation files copied into `kaish-kernel` for correct crates.io packaging (were missing from the published crate).

## [0.1.0] - 2026-02-08

Initial public release of **kaish** (会sh) — a predictable Bourne-like shell for AI agents, embeddable as a library and deployable as an MCP server.

### Added
- **Lexer + parser** (`logos` + `chumsky`): Bourne/bash-compatible syntax, arithmetic `$(( ))`, command substitution `$()`, heredocs, `elif`, regex match `=~`/`!~`, syntax-highlighting token categories.
- **Pre-execution validator** with typed error codes that catch mistakes before any command runs.
- **No implicit word splitting** — `$VAR` is always one value; `split` is explicit; `for x in $(cmd)` iterates on newlines only.
- **Interpreter** (Tokio async): pipelines, background jobs (`&`), `.kai` user functions, `if`/`for`/`while`/`case`, `set -e`/`set -o`.
- **In-process builtins** for text processing and file ops (`grep`, `jq`, `awk`, `sed`, `find`, `diff`, `patch`, `git`, `cat`, `head`, `tail`, `cut`, `wc`, `ls`, `cp`, `mv`, `rm`, `sort`, `uniq`, `tr`, `test`/`[`/`[[`, `scatter`/`gather`, `spawn`, `tokens`, and more) with a structured `OutputData` model and a global `--json` flag.
- **Virtual Filesystem (VFS)** with pluggable backends — `LocalFs` (sandboxed to `$HOME`), `MemoryFs`, `GitVfs` (libgit2), `JobFs` (`/v/jobs` observability).
- **Background jobs** (`cmd &`) observable at `/v/jobs`; **scatter/gather** parallel fan-out (`散`/`集`) with a concurrency limit. Transparent `PATH` fall-through for unknown commands.
- **`kaish-glob` crate** — standalone glob/gitignore-aware async walker with symlink-loop detection and ReDoS protection.
- **REPL** (`kaish-repl`) with multi-line input, completion, and history; **MCP server** (`kaish-mcp`) exposing `kaish_execute` with help resources and structured + plain-text content blocks.
- **`KernelClient` trait** + `EmbeddedClient` for in-process embedding; topic-based help system; `kaish-wasi` `wasm32-wasip1` target.

[Unreleased]: https://github.com/tobert/kaish/compare/v0.20.0...HEAD
[0.20.0]: https://github.com/tobert/kaish/compare/v0.19.0...v0.20.0
[0.19.0]: https://github.com/tobert/kaish/compare/v0.18.1...v0.19.0
[0.18.1]: https://github.com/tobert/kaish/compare/v0.18.0...v0.18.1
[0.18.0]: https://github.com/tobert/kaish/compare/v0.17.2...v0.18.0
[0.17.2]: https://github.com/tobert/kaish/compare/v0.17.1...v0.17.2
[0.17.1]: https://github.com/tobert/kaish/compare/v0.17.0...v0.17.1
[0.17.0]: https://github.com/tobert/kaish/compare/v0.16.0...v0.17.0
[0.16.0]: https://github.com/tobert/kaish/compare/v0.15.0...v0.16.0
[0.15.0]: https://github.com/tobert/kaish/compare/v0.14.1...v0.15.0
[0.14.1]: https://github.com/tobert/kaish/compare/v0.14.0...v0.14.1
[0.14.0]: https://github.com/tobert/kaish/compare/v0.13.0...v0.14.0
[0.13.0]: https://github.com/tobert/kaish/compare/v0.12.0...v0.13.0
[0.12.0]: https://github.com/tobert/kaish/compare/v0.11.0...v0.12.0
[0.11.0]: https://github.com/tobert/kaish/compare/v0.10.0...v0.11.0
[0.10.0]: https://github.com/tobert/kaish/compare/v0.9.1...v0.10.0
[0.9.1]: https://github.com/tobert/kaish/compare/v0.9.0...v0.9.1
[0.9.0]: https://github.com/tobert/kaish/compare/v0.8.4...v0.9.0
[0.8.4]: https://github.com/tobert/kaish/compare/v0.8.3...v0.8.4
[0.8.3]: https://github.com/tobert/kaish/compare/v0.8.2...v0.8.3
[0.8.2]: https://github.com/tobert/kaish/compare/v0.8.1...v0.8.2
[0.8.1]: https://github.com/tobert/kaish/compare/v0.8.0...v0.8.1
[0.8.0]: https://github.com/tobert/kaish/compare/v0.7.0...v0.8.0
[0.7.0]: https://github.com/tobert/kaish/compare/v0.6.0...v0.7.0
[0.6.0]: https://github.com/tobert/kaish/compare/v0.5.0...v0.6.0
[0.5.0]: https://github.com/tobert/kaish/compare/v0.4.0...v0.5.0
[0.4.0]: https://github.com/tobert/kaish/compare/v0.3.4...v0.4.0
[0.3.4]: https://github.com/tobert/kaish/compare/v0.3.3...v0.3.4
[0.3.3]: https://github.com/tobert/kaish/compare/v0.3.2...v0.3.3
[0.3.2]: https://github.com/tobert/kaish/compare/v0.3.1...v0.3.2
[0.3.1]: https://github.com/tobert/kaish/compare/v0.3.0...v0.3.1
[0.3.0]: https://github.com/tobert/kaish/compare/v0.2.1...v0.3.0
[0.2.1]: https://github.com/tobert/kaish/compare/v0.2.0...v0.2.1
[0.2.0]: https://github.com/tobert/kaish/compare/v0.1.8...v0.2.0
[0.1.8]: https://github.com/tobert/kaish/compare/v0.1.7...v0.1.8
[0.1.7]: https://github.com/tobert/kaish/compare/v0.1.6...v0.1.7
[0.1.6]: https://github.com/tobert/kaish/compare/v0.1.5...v0.1.6
[0.1.5]: https://github.com/tobert/kaish/compare/v0.1.4...v0.1.5
[0.1.4]: https://github.com/tobert/kaish/compare/v0.1.3...v0.1.4
[0.1.3]: https://github.com/tobert/kaish/compare/v0.1.2...v0.1.3
[0.1.2]: https://github.com/tobert/kaish/compare/v0.1.1...v0.1.2
[0.1.1]: https://github.com/tobert/kaish/compare/v0.1.0...v0.1.1
[0.1.0]: https://github.com/tobert/kaish/releases/tag/v0.1.0
