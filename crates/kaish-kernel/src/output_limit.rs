//! Configurable output size limits for agent safety.
//!
//! When output exceeds the threshold the result is capped and `ExecResult.out`
//! is replaced with a head+tail preview. Two strategies, selected at runtime by
//! [`SpillMode`]:
//! - [`SpillMode::Disk`] (default): the full output is written to a spill file
//!   on the real filesystem and the preview points at it. The agent can then
//!   selectively read the file.
//! - [`SpillMode::Memory`]: the output is truncated in memory only — no disk
//!   I/O, no recoverable file. For runtime read-only kernels (e.g. kaibo) that
//!   must not touch the host filesystem even when `localfs` is compiled in.
//!   Memory stays bounded regardless of how much the command produces.
//!
//! Either way the exit code is remapped to 3 (`did_spill`) so callers can tell
//! the output was capped.
//!
//! Per-mode defaults: sandboxed-agent kernels get an 8KB limit, REPL/test
//! kernels are unlimited. Runtime-switchable via the `kaish-output-limit` builtin.

use std::path::PathBuf;

use crate::interpreter::ExecResult;
#[cfg(feature = "localfs")]
use crate::paths;

/// Default output limit for the sandboxed-agent preset (8KB).
const DEFAULT_AGENT_LIMIT: usize = 8 * 1024;

/// Default head preview size (bytes of output start to keep).
const DEFAULT_HEAD_BYTES: usize = 1024;

/// Default tail preview size (bytes of output end to keep).
const DEFAULT_TAIL_BYTES: usize = 512;

/// Where overflow output goes when it exceeds the limit.
///
/// This is a *runtime* choice, distinct from the compile-time `localfs`
/// feature: a `localfs`-built kernel can still be told to truncate in memory.
/// A build without `localfs` always behaves as [`SpillMode::Memory`] regardless
/// of this setting, since disk I/O is unavailable.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[non_exhaustive]
pub enum SpillMode {
    /// Write overflow to a disk spill file under `paths::spill_dir()` and keep a
    /// head+tail preview in the result (the message carries the file path).
    /// Requires the `localfs` feature. This is the default.
    ///
    /// Auto-overridden to [`Memory`](Self::Memory) at kernel construction when
    /// the VFS mount is `NoLocal` (memory-only) — such a kernel has no host
    /// filesystem to spill to. See `Kernel::assemble`.
    #[default]
    Disk,
    /// Truncate in memory to head+tail only — no disk I/O, no recoverable file.
    /// For runtime read-only kernels (e.g. kaibo) that must never touch the host
    /// filesystem even when `localfs` is compiled in.
    Memory,
}

/// Configurable output size limit.
///
/// Threaded through `KernelConfig` → `ExecContext` → kernel pipeline execution.
/// Runtime-mutable via the `kaish-output-limit` builtin.
#[derive(Debug, Clone)]
pub struct OutputLimitConfig {
    max_bytes: Option<usize>,
    head_bytes: usize,
    tail_bytes: usize,
    spill_mode: SpillMode,
}

impl OutputLimitConfig {
    /// No limiting — REPL/embedded/test default.
    pub fn none() -> Self {
        Self {
            max_bytes: None,
            head_bytes: DEFAULT_HEAD_BYTES,
            tail_bytes: DEFAULT_TAIL_BYTES,
            spill_mode: SpillMode::Disk,
        }
    }

    /// Default limit used by `on` subcommand and `set -o output-limit`.
    pub fn default_limit() -> usize {
        DEFAULT_AGENT_LIMIT
    }

    /// Sandboxed-agent defaults: 8KB limit, 1KB head, 512B tail, disk spill.
    pub fn agent() -> Self {
        Self {
            max_bytes: Some(DEFAULT_AGENT_LIMIT),
            head_bytes: DEFAULT_HEAD_BYTES,
            tail_bytes: DEFAULT_TAIL_BYTES,
            spill_mode: SpillMode::Disk,
        }
    }

    /// Switch to in-memory truncation — no disk spill, no host filesystem
    /// writes. For runtime read-only kernels (e.g. kaibo). Builder form of
    /// [`set_spill_mode`](Self::set_spill_mode).
    ///
    /// Note: a `NoLocal` VFS mount forces this mode automatically at kernel
    /// construction, so an embedder only needs this for a `localfs`-mounted
    /// kernel it nonetheless wants to keep off the host disk.
    pub fn in_memory(mut self) -> Self {
        self.spill_mode = SpillMode::Memory;
        self
    }

    /// Whether output limiting is enabled.
    pub fn is_enabled(&self) -> bool {
        self.max_bytes.is_some()
    }

    /// The spill mode (disk vs in-memory truncation).
    pub fn spill_mode(&self) -> SpillMode {
        self.spill_mode
    }

    /// Set the spill mode.
    pub fn set_spill_mode(&mut self, mode: SpillMode) {
        self.spill_mode = mode;
    }

    /// The maximum output size in bytes, if set.
    pub fn max_bytes(&self) -> Option<usize> {
        self.max_bytes
    }

    /// Bytes of output head to preserve in truncated result.
    pub fn head_bytes(&self) -> usize {
        self.head_bytes
    }

    /// Bytes of output tail to preserve in truncated result.
    pub fn tail_bytes(&self) -> usize {
        self.tail_bytes
    }

    /// Set the output limit. `None` disables limiting.
    pub fn set_limit(&mut self, max: Option<usize>) {
        self.max_bytes = max;
    }

    /// Set the head preview size.
    pub fn set_head_bytes(&mut self, bytes: usize) {
        self.head_bytes = bytes;
    }

    /// Set the tail preview size.
    pub fn set_tail_bytes(&mut self, bytes: usize) {
        self.tail_bytes = bytes;
    }
}

/// Result of a spill operation.
pub struct SpillResult {
    pub path: PathBuf,
    pub total_bytes: usize,
}

/// Check if the result output exceeds the limit and spill to disk if so.
///
/// Mutates `result.out` in place: replaces with head+tail+pointer message.
/// Returns `Some(SpillResult)` if a spill file was written, `None` otherwise.
///
/// If the filesystem write fails, the result is replaced with an error.
/// Fail fast: truncating output silently could corrupt structured data
/// that an agent acts on. An explicit error is safer.
///
/// In [`SpillMode::Memory`], or in any build without the `localfs` feature,
/// performs in-memory head+tail truncation (no disk I/O) instead.
pub async fn spill_if_needed(
    result: &mut ExecResult,
    config: &OutputLimitConfig,
) -> Option<SpillResult> {
    let max = config.max_bytes?;

    // Remember whether a lower-level capture ring already overflowed before
    // this check ran (kernel.rs's `try_execute_external` / dispatch.rs's
    // test-only twin flip `did_spill` when the fixed ~10MB stdout ring evicts
    // output, independent of whether this output-limit is even enabled). If
    // so, `result`'s current bytes are ALREADY a ring-capped tail, not the
    // command's full output — any disk spill performed below would be
    // spilling that already-partial tail, so a "full output at <path>"
    // message would mislead (GH #212 part 2). Only read by the disk-spill
    // path below, which is itself `localfs`-only.
    #[cfg(feature = "localfs")]
    let ring_already_overflowed = result.did_spill;

    // Binary payloads are measured and spilled by RAW bytes. text_out() would
    // lossy-decode a Bytes result — corrupting the spill file and mis-measuring
    // the size (U+FFFD is 3 bytes per invalid byte). Handle them up front.
    if let Some(total) = result.out_bytes().map(|b| b.len()) {
        if total <= max {
            return None;
        }
        #[cfg(feature = "localfs")]
        if config.spill_mode == SpillMode::Disk {
            let bytes = result.out_bytes().unwrap_or_default().to_vec();
            return match write_spill_file(&bytes).await {
                Ok((path, written)) => {
                    result.set_out(format!(
                        "[binary output: {total} bytes spilled to {} — read it with `cat {}`]",
                        path.display(),
                        path.display()
                    ));
                    mark_spilled(result);
                    Some(SpillResult { path, total_bytes: written })
                }
                Err(e) => {
                    tracing::error!("binary output spill failed: {}", e);
                    *result = ExecResult::failure(
                        1,
                        format!(
                            "binary output exceeded {max} byte limit ({total} bytes) and spill \
                             to disk failed: {e}"
                        ),
                    );
                    None
                }
            };
        }
        // Memory mode (or no localfs): bounded head+tail of the raw bytes. The
        // result stays binary, just truncated.
        let bytes = result.out_bytes().unwrap_or_default().to_vec();
        let head_n = config.head_bytes.min(bytes.len());
        let tail_n = config.tail_bytes.min(bytes.len().saturating_sub(head_n));
        let mut truncated = bytes[..head_n].to_vec();
        truncated.extend_from_slice(&bytes[bytes.len() - tail_n..]);
        result.set_out_bytes(truncated);
        mark_spilled(result);
        return None;
    }

    // Disk spill requires `localfs` AND the caller selecting it. Memory mode
    // (or a build without `localfs`) falls through to in-memory truncation.
    #[cfg(feature = "localfs")]
    if config.spill_mode == SpillMode::Disk {
        // If result.out is already populated (external commands), check it directly
        if !result.text_out().is_empty() && !result.has_output() {
            let total = result.text_out().len();
            if total <= max {
                return None;
            }
            return spill_string(result, config, max, ring_already_overflowed).await;
        }

        // If we have structured OutputData, estimate size before materializing
        let estimate = result.output().map(|o| o.estimated_byte_size());
        if let Some(estimate) = estimate {
            if estimate <= max {
                // Re-check the actual size (the estimate is a lower bound) —
                // but measure WITHOUT folding the tree into `.out`. `text_out()`
                // renders the canonical string from `.output` when `.out` is
                // empty, so the exact size is observable while the tree
                // survives for an embedder to render: an `ls` listing keeps the
                // per-node `EntryType` that makes colorizing possible at all.
                if result.text_out().len() <= max {
                    return None;
                }
                // Spilling replaces `.out` with a summary, so the tree stops
                // describing this result and must not outlive it.
                result.materialize();
                return spill_string(result, config, max, ring_already_overflowed).await;
            }

            // Large — stream directly to spill file, never holding full String
            return spill_output_data(result, config, max, ring_already_overflowed).await;
        }

        return None;
    }

    // In-memory head+tail truncation (Memory mode or no `localfs`): no disk I/O.
    truncate_in_memory(result, config, max)
}

/// Record a spill and drop the typed `.data` payload. `.out` now holds only
/// the truncation summary, so a kept `.data` would hand `$(…)` and `--json`
/// the full value the spill exists to cap.
fn mark_spilled(result: &mut ExecResult) {
    result.did_spill = true;
    result.data = None;
    result.data_is_value = false;
}

/// Apply the kernel's spill/exit-3 contract to a raw `ExecResult`: run the
/// output-limit spill check when enabled, then remap the exit code to 3
/// whenever `did_spill` ends up set — whether `spill_if_needed` just set it,
/// or a lower-level capture-ring overflow already had (kernel.rs's
/// `try_execute_external`, GH #191).
///
/// This is the ONE seam every execution surface that produces a raw
/// `ExecResult` — the foreground pipeline (`Kernel::execute_pipeline`), a
/// background job (`Kernel::execute_background`), a scatter worker
/// (`run_parallel`) — must funnel through before treating that result as
/// final. Without it, spilled output silently reports its ORIGINAL exit code
/// instead of the loud 3, and a downstream success/failure decision (a
/// background job's `JobStatus`, gather's 0-vs-123 aggregation) reads the
/// wrong thing (GH #212).
pub async fn apply_spill_contract(result: &mut ExecResult, config: &OutputLimitConfig) {
    if config.is_enabled() {
        let _ = spill_if_needed(result, config).await;
    }
    if result.did_spill {
        // The spans counted bytes that are gone or moved to a file.
        result.clear_stream_order();
        // Idempotent: only capture `original_code` the first time. A result can
        // arrive already remapped — backend conversions preserve both fields
        // (`kaish-types/src/backend.rs`), so a pre-remapped result is supported
        // input, not impossible state. Overwriting unconditionally replaced a
        // real `Some(7)` with `Some(3)` and lost the actual exit code.
        if result.original_code.is_none() {
            result.original_code = Some(result.code);
        }
        result.code = 3;
    }
}

/// Truncate output in memory to head+tail, with no disk I/O.
///
/// Sets `did_spill = true` so the kernel remaps the exit code to 3 — the same
/// "output was capped" signal as a disk spill — but the message carries no file
/// path because there is no recoverable file. Returns `None` (no `SpillResult`,
/// since nothing was written); the caller distinguishes truncation via
/// `result.did_spill`.
///
/// Memory is bounded: large structured `OutputData` is streamed through a byte
/// budget rather than materialized into a full `String`, so a builtin emitting
/// a huge tree (e.g. a recursive `ls` of a giant directory) cannot OOM a
/// read-only kernel.
fn truncate_in_memory(
    result: &mut ExecResult,
    config: &OutputLimitConfig,
    max: usize,
) -> Option<SpillResult> {
    // Structured OutputData: estimate first. If it would clearly overflow,
    // render only a bounded head prefix via `write_canonical` rather than
    // materializing the whole thing.
    if let Some(output) = result.output() {
        let estimate = output.estimated_byte_size();
        if estimate > max {
            // Only stream `OutputData` when `.out` is empty; if the command
            // already populated formatted text (e.g. `ls -lR`, `grep`), fall
            // through to truncate that text so cells and prefixes survive.
            if let Some(output) = result.take_output_for_stream() {
                // Render a bounded head prefix only — no full materialization.
                let mut buf = Vec::with_capacity(config.head_bytes + 64);
                // write_canonical stops shortly after the budget; ignore the count.
                let _ = output.write_canonical(&mut buf, Some(config.head_bytes));
                let s = String::from_utf8_lossy(&buf);
                let head = truncate_to_char_boundary(&s, config.head_bytes);
                let truncated = format!(
                    "{}\n...\n[output truncated in memory: ~{} bytes (exceeds {} byte limit) — head only, no spill file]",
                    head, estimate, max
                );
                result.set_out(truncated);
                mark_spilled(result);
                return None;
            }
        }
        // Small enough to measure exactly, without folding the tree in.
    }

    let total = result.text_out().len();
    if total <= max {
        return None;
    }

    // Already-materialized text fits in memory (it was produced into RAM
    // regardless) — give a precise head+tail+total.
    let text = result.text_out().into_owned();
    let head = truncate_to_char_boundary(&text, config.head_bytes);
    let tail = tail_from_str(&text, config.tail_bytes);
    let truncated = format!(
        "{}\n...\n{}\n[output truncated in memory: {} bytes total — no spill file]",
        head, tail, total
    );
    result.set_out(truncated);
    // Same reason as above: the text is a summary now, not the tree.
    result.set_output(None);
    mark_spilled(result);
    None
}

/// Spill an already-materialized string in result.out.
///
/// `ring_already_overflowed` is `true` when a lower-level capture ring had
/// already flipped `did_spill` before this check ran (see `spill_if_needed`)
/// — the message then must not claim the spill file holds the "full output",
/// since it only holds the ring-capped tail (GH #212 part 2).
#[cfg(feature = "localfs")]
async fn spill_string(
    result: &mut ExecResult,
    config: &OutputLimitConfig,
    max: usize,
    ring_already_overflowed: bool,
) -> Option<SpillResult> {
    let total = result.text_out().len();
    match write_spill_file(result.text_out().as_bytes()).await {
        Ok((path, written)) => {
            let truncated =
                build_truncated_output(&result.text_out(), config, &path, total, ring_already_overflowed);
            result.set_out(truncated);
            mark_spilled(result);
            Some(SpillResult {
                path,
                total_bytes: written,
            })
        }
        Err(e) => {
            tracing::error!("output spill failed: {}", e);
            *result = ExecResult::failure(1, format!(
                "output exceeded {} byte limit ({} bytes) and spill to disk failed: {}",
                max, total, e
            ));
            None
        }
    }
}

/// Stream OutputData directly to a spill file without materializing the full String.
///
/// `ring_already_overflowed` — see `spill_string`'s doc comment; same caveat
/// applies to the "full output at" message built below.
#[cfg(feature = "localfs")]
async fn spill_output_data(
    result: &mut ExecResult,
    config: &OutputLimitConfig,
    max: usize,
    ring_already_overflowed: bool,
) -> Option<SpillResult> {
    // If `.out` already holds formatted text (e.g. `ls -lR` or `grep` via
    // `with_output_and_text`), spill that text directly so cells and prefixes
    // are not lost by `OutputData::write_canonical`.
    let Some(output) = result.take_output_for_stream() else {
        result.set_output(None);
        return spill_string(result, config, max, ring_already_overflowed).await;
    };

    let dir = paths::spill_dir();
    if let Err(e) = tokio::fs::create_dir_all(&dir).await {
        tracing::error!("output spill dir creation failed: {}", e);
        *result = ExecResult::failure(1, format!(
            "output exceeded {} byte limit and spill dir creation failed: {}", max, e
        ));
        return None;
    }

    let filename = generate_spill_filename();
    let path = dir.join(&filename);

    // Write OutputData directly to file via write_canonical
    let total = match std::fs::File::create(&path) {
        Ok(mut file) => {
            match output.write_canonical(&mut file, None) {
                Ok(n) => n,
                Err(e) => {
                    tracing::error!("output spill write failed: {}", e);
                    *result = ExecResult::failure(1, format!(
                        "output exceeded {} byte limit and spill to disk failed: {}", max, e
                    ));
                    return None;
                }
            }
        }
        Err(e) => {
            tracing::error!("output spill file creation failed: {}", e);
            *result = ExecResult::failure(1, format!(
                "output exceeded {} byte limit and spill to disk failed: {}", max, e
            ));
            return None;
        }
    };

    // Read head and tail from the spill file for the truncated preview
    let head = read_head_from_file(&path, config.head_bytes).await.unwrap_or_default();
    let tail = read_tail_from_file(&path, config.tail_bytes).await.unwrap_or_default();
    let path_str = path.to_string_lossy();

    result.set_out(format!(
        "{}\n...\n{}\n[output truncated: {}]",
        head, tail, spill_summary(total, ring_already_overflowed, &path_str)
    ));
    // `.out` is now a truncation summary, not a rendering of the tree.
    // Every renderer prefers `.output`, so leaving it would show the full
    // listing and hide the fact that output was spilled.
    result.set_output(None);
    mark_spilled(result);

    Some(SpillResult {
        path,
        total_bytes: total,
    })
}

/// Write output bytes to a new spill file. Returns (path, bytes_written).
#[cfg(feature = "localfs")]
async fn write_spill_file(data: &[u8]) -> Result<(PathBuf, usize), std::io::Error> {
    let dir = paths::spill_dir();
    tokio::fs::create_dir_all(&dir).await?;

    let filename = generate_spill_filename();
    let path = dir.join(filename);
    tokio::fs::write(&path, data).await?;
    Ok((path, data.len()))
}

/// The whole body of the `[output truncated: ...]` message: the byte count,
/// the word that qualifies it, and the pointer at the spill file.
///
/// The count and its qualifier are built together on purpose. `total` is the
/// number of bytes this spill wrote, which is the command's whole output only
/// when no capture ring evicted anything first (GH #212 part 2 — see
/// `spill_if_needed`'s `ring_already_overflowed`). After a ring overflow the
/// same number is just what survived, so the message says "captured" and sends
/// the reader to the stderr overflow marker, which reports the true size.
/// Splitting the number from its qualifier is how the two branches drifted into
/// contradicting each other the first time.
#[cfg(feature = "localfs")]
fn spill_summary(total: usize, ring_already_overflowed: bool, path: &str) -> String {
    if ring_already_overflowed {
        format!(
            "{total} bytes captured — tail only at {path}; earlier output was dropped \
             before the spill, so see the stderr overflow marker for the true size"
        )
    } else {
        format!("{total} bytes total — full output at {path}")
    }
}

/// Build the truncated output string with head, tail, and pointer.
#[cfg(feature = "localfs")]
fn build_truncated_output(
    full: &str,
    config: &OutputLimitConfig,
    spill_path: &std::path::Path,
    total_bytes: usize,
    ring_already_overflowed: bool,
) -> String {
    let head = truncate_to_char_boundary(full, config.head_bytes);
    let tail = tail_from_str(full, config.tail_bytes);
    let path_str = spill_path.to_string_lossy();
    format!(
        "{}\n...\n{}\n[output truncated: {}]",
        head, tail, spill_summary(total_bytes, ring_already_overflowed, &path_str)
    )
}

/// Truncate a string to at most `max_bytes`, respecting UTF-8 char boundaries.
fn truncate_to_char_boundary(s: &str, max_bytes: usize) -> &str {
    if s.len() <= max_bytes {
        return s;
    }
    // Find the last char boundary at or before max_bytes
    let mut end = max_bytes;
    while end > 0 && !s.is_char_boundary(end) {
        end -= 1;
    }
    &s[..end]
}

/// Get the last `max_bytes` of a string, respecting UTF-8 char boundaries.
fn tail_from_str(s: &str, max_bytes: usize) -> &str {
    if s.len() <= max_bytes {
        return s;
    }
    let start = s.len() - max_bytes;
    let mut adjusted = start;
    while adjusted < s.len() && !s.is_char_boundary(adjusted) {
        adjusted += 1;
    }
    &s[adjusted..]
}

/// Read the first N bytes from a file for head preview.
#[cfg(feature = "localfs")]
async fn read_head_from_file(path: &std::path::Path, max_bytes: usize) -> Result<String, std::io::Error> {
    use tokio::io::AsyncReadExt;

    let mut file = tokio::fs::File::open(path).await?;
    let mut buf = vec![0u8; max_bytes];
    let n = file.read(&mut buf).await?;
    buf.truncate(n);

    let s = String::from_utf8_lossy(&buf);
    // Truncate to char boundary
    let result = truncate_to_char_boundary(&s, max_bytes);
    Ok(result.to_string())
}

/// Read the last N bytes from a file for tail preview.
#[cfg(feature = "localfs")]
async fn read_tail_from_file(path: &std::path::Path, max_bytes: usize) -> Result<String, std::io::Error> {
    use tokio::io::{AsyncReadExt, AsyncSeekExt};

    let mut file = tokio::fs::File::open(path).await?;
    let metadata = file.metadata().await?;
    let len = metadata.len() as usize;

    if len <= max_bytes {
        let mut buf = Vec::new();
        file.read_to_end(&mut buf).await?;
        return Ok(String::from_utf8_lossy(&buf).into_owned());
    }

    let offset = len - max_bytes;
    file.seek(std::io::SeekFrom::Start(offset as u64)).await?;
    let mut buf = vec![0u8; max_bytes];
    let n = file.read(&mut buf).await?;
    buf.truncate(n);

    // Adjust to char boundary
    let s = String::from_utf8_lossy(&buf);
    Ok(s.into_owned())
}

/// Generate a unique spill filename using timestamp, PID, and monotonic counter.
#[cfg(feature = "localfs")]
fn generate_spill_filename() -> String {
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::time::SystemTime;

    static COUNTER: AtomicUsize = AtomicUsize::new(0);
    let seq = COUNTER.fetch_add(1, Ordering::Relaxed);
    let ts = SystemTime::now()
        .duration_since(SystemTime::UNIX_EPOCH)
        .unwrap_or_default();
    let pid = std::process::id();
    format!("spill-{}.{}-{}-{}.txt", ts.as_secs(), ts.subsec_nanos(), pid, seq)
}

/// Parse a size string with optional K/M suffix into bytes.
///
/// Accepts: "64K", "64k", "1M", "1m", "65536" (raw bytes).
pub fn parse_size(s: &str) -> Result<usize, String> {
    let s = s.trim();
    if s.is_empty() {
        return Err("empty size string".to_string());
    }

    let (num_str, multiplier) = if let Some(n) = s.strip_suffix('K').or_else(|| s.strip_suffix('k')) {
        (n, 1024)
    } else if let Some(n) = s.strip_suffix('M').or_else(|| s.strip_suffix('m')) {
        (n, 1024 * 1024)
    } else {
        (s, 1)
    };

    let digits = num_str.bytes().all(|b| b.is_ascii_digit());
    if !digits || (num_str.len() > 1 && num_str.starts_with('0')) {
        return Err(format!(
            "invalid size '{s}': use a decimal number without a leading zero (try: 65536, 64K, 1M)"
        ));
    }
    let num: usize = num_str
        .parse()
        .map_err(|e| format!("invalid size '{s}': {e} (try: 65536, 64K, 1M)"))?;

    num.checked_mul(multiplier).ok_or_else(|| {
        format!("size {s} is too large: the largest size is {} bytes", usize::MAX)
    })
}

/// Print a byte count the way [`parse_size`] reads it: `0`, `64K`, `1M`, `1500`.
pub(crate) fn format_size(bytes: usize) -> String {
    const MEBIBYTE: usize = 1024 * 1024;
    if bytes == 0 {
        "0".to_string()
    } else if bytes % MEBIBYTE == 0 {
        format!("{}M", bytes / MEBIBYTE)
    } else if bytes % 1024 == 0 {
        format!("{}K", bytes / 1024)
    } else {
        bytes.to_string()
    }
}

#[cfg(all(test, feature = "localfs"))]
mod tests {
    use super::*;

    #[test]
    fn test_none_is_disabled() {
        let config = OutputLimitConfig::none();
        assert!(!config.is_enabled());
        assert_eq!(config.max_bytes(), None);
    }

    #[test]
    fn test_agent_preset_is_enabled() {
        let config = OutputLimitConfig::agent();
        assert!(config.is_enabled());
        assert_eq!(config.max_bytes(), Some(8 * 1024));
        assert_eq!(config.head_bytes(), 1024);
        assert_eq!(config.tail_bytes(), 512);
    }

    #[test]
    fn test_set_limit() {
        let mut config = OutputLimitConfig::none();
        assert!(!config.is_enabled());

        config.set_limit(Some(1024));
        assert!(config.is_enabled());
        assert_eq!(config.max_bytes(), Some(1024));

        config.set_limit(None);
        assert!(!config.is_enabled());
    }

    #[test]
    fn test_set_head_tail() {
        let mut config = OutputLimitConfig::agent();
        config.set_head_bytes(2048);
        config.set_tail_bytes(1024);
        assert_eq!(config.head_bytes(), 2048);
        assert_eq!(config.tail_bytes(), 1024);
    }

    #[test]
    fn test_parse_size() {
        assert_eq!(parse_size("64K").unwrap(), 64 * 1024);
        assert_eq!(parse_size("64k").unwrap(), 64 * 1024);
        assert_eq!(parse_size("1M").unwrap(), 1024 * 1024);
        assert_eq!(parse_size("1m").unwrap(), 1024 * 1024);
        assert_eq!(parse_size("65536").unwrap(), 65536);
        assert!(parse_size("").is_err());
        assert!(parse_size("abc").is_err());
        assert!(parse_size(&format!("{}K", usize::MAX)).is_err());
        assert_eq!(parse_size(&usize::MAX.to_string()).unwrap(), usize::MAX);
    }

    #[test]
    fn test_format_size_reads_back() {
        for (bytes, text) in [(0, "0"), (1500, "1500"), (64 * 1024, "64K"), (1024 * 1024, "1M")] {
            assert_eq!(format_size(bytes), text);
            assert_eq!(parse_size(text).unwrap(), bytes);
        }
    }

    #[test]
    fn test_truncate_to_char_boundary() {
        assert_eq!(truncate_to_char_boundary("hello", 10), "hello");
        assert_eq!(truncate_to_char_boundary("hello", 3), "hel");
        // Multi-byte: "日" is 3 bytes
        assert_eq!(truncate_to_char_boundary("日本語", 3), "日");
        assert_eq!(truncate_to_char_boundary("日本語", 4), "日");
        assert_eq!(truncate_to_char_boundary("日本語", 6), "日本");
    }

    #[test]
    fn test_tail_from_str() {
        assert_eq!(tail_from_str("hello", 10), "hello");
        assert_eq!(tail_from_str("hello", 3), "llo");
        // Multi-byte
        assert_eq!(tail_from_str("日本語", 3), "語");
        assert_eq!(tail_from_str("日本語", 6), "本語");
    }

    #[test]
    fn test_generate_spill_filename() {
        let name = generate_spill_filename();
        assert!(name.starts_with("spill-"));
        assert!(name.ends_with(".txt"));
    }

    #[tokio::test]
    async fn test_spill_if_needed_under_limit() {
        let config = OutputLimitConfig::agent();
        let mut result = ExecResult::success("short output");
        let spill = spill_if_needed(&mut result, &config).await;
        assert!(spill.is_none());
        assert_eq!(&*result.text_out(), "short output");
        assert!(!result.did_spill);
    }

    #[tokio::test]
    async fn test_spill_if_needed_over_limit() {
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 20,
            tail_bytes: 10,
            spill_mode: SpillMode::Disk,
        };
        let big_output = "x".repeat(200);
        let mut result = ExecResult::success(big_output);
        let spill = spill_if_needed(&mut result, &config).await;
        assert!(spill.is_some());
        assert!(result.did_spill);

        let spill = spill.unwrap();
        assert_eq!(spill.total_bytes, 200);
        assert!(spill.path.exists());

        // Verify truncated output
        assert!(result.text_out().contains("..."));
        assert!(result.text_out().contains("[output truncated: 200 bytes total"));
        assert!(result.text_out().contains(&spill.path.to_string_lossy().to_string()));

        // Verify head (first 20 bytes)
        assert!(result.text_out().starts_with(&"x".repeat(20)));

        // Verify spill file has full content
        let spill_content = tokio::fs::read_to_string(&spill.path).await.unwrap();
        assert_eq!(spill_content.len(), 200);

        // Clean up
        let _ = tokio::fs::remove_file(&spill.path).await;
    }

    #[tokio::test]
    async fn test_spill_if_needed_disabled() {
        let config = OutputLimitConfig::none();
        let big_output = "x".repeat(200);
        let mut result = ExecResult::success(big_output.clone());
        let spill = spill_if_needed(&mut result, &config).await;
        assert!(spill.is_none());
        assert_eq!(&*result.text_out(), big_output);
        assert!(!result.did_spill);
    }

    // GH #212 part 2: when a lower-level capture ring already overflowed
    // (did_spill already true, e.g. kernel.rs's try_execute_external stdout
    // ring, GH #191) BEFORE this enabled-limit spill runs, the file it writes
    // is itself only the ring-capped tail — the message must say so instead
    // of claiming "full output at <path>".
    #[tokio::test]
    async fn test_spill_if_needed_tunes_message_when_ring_already_overflowed() {
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 20,
            tail_bytes: 10,
            spill_mode: SpillMode::Disk,
        };
        let big_output = "x".repeat(200);
        let mut result = ExecResult::success(big_output).with_code(0);
        // Simulate the ring having already overflowed before this check runs.
        result.did_spill = true;

        let spill = spill_if_needed(&mut result, &config).await;
        let spill = spill.expect("still over the limit, must spill");
        assert!(
            !result.text_out().contains("full output at"),
            "must not claim the spill file is the full output when the ring \
             already truncated it: {}",
            result.text_out()
        );
        // The byte count must be qualified as "captured", never "total": in
        // this branch it is only what survived the ring, and the message goes
        // on to say the true size is elsewhere.
        assert!(
            !result.text_out().contains("bytes total"),
            "the count is not the total after a ring overflow: {}",
            result.text_out()
        );
        assert!(
            result.text_out().contains("bytes captured — tail only at"),
            "should name the tail-only nature of the spill file: {}",
            result.text_out()
        );
        let _ = tokio::fs::remove_file(&spill.path).await;
    }

    // GH #212: `apply_spill_contract` is the one seam every execution surface
    // (foreground pipeline, background job, scatter worker) must funnel a raw
    // `ExecResult` through — these two tests pin its two responsibilities
    // directly, independent of any particular surface's plumbing.

    #[tokio::test]
    async fn apply_spill_contract_remaps_exit_code_when_spill_if_needed_flips_did_spill() {
        // Memory mode: no disk I/O, nothing to clean up (AGENTS.md: no real
        // system paths in tests) — the exit-code remap is identical either way.
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 20,
            tail_bytes: 10,
            spill_mode: SpillMode::Memory,
        };
        let mut result = ExecResult::success("x".repeat(200));
        apply_spill_contract(&mut result, &config).await;

        assert!(result.did_spill);
        assert_eq!(result.code, 3, "a spill must remap to exit 3");
        assert_eq!(result.original_code, Some(0), "original exit code preserved");
    }

    #[tokio::test]
    async fn a_spill_drops_the_stream_order() {
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 20,
            tail_bytes: 10,
            spill_mode: SpillMode::Memory,
        };
        let sequence = kaish_types::OutputSequence::new();
        let mut result = ExecResult::from_output(0, "x".repeat(200), "err\n");
        result.stamp_stream_order(&sequence);
        assert!(result.stream_order().is_some());
        apply_spill_contract(&mut result, &config).await;
        assert!(result.did_spill);
        assert_eq!(result.stream_order(), None);

        // A result that arrives spilled, its payloads untouched here.
        let mut result = ExecResult::from_output(0, "head\n", "err\n");
        result.stamp_stream_order(&sequence);
        result.did_spill = true;
        apply_spill_contract(&mut result, &OutputLimitConfig::none()).await;
        assert_eq!(result.stream_order(), None);
    }

    #[tokio::test]
    async fn apply_spill_contract_remaps_exit_code_when_did_spill_already_set_and_limit_disabled() {
        // Mirrors the disabled-limit ring-overflow path (GH #191): a lower
        // level already flipped `did_spill` with the ORIGINAL exit code still
        // in place, and the output limit itself is disabled (so
        // `spill_if_needed` never runs). The remap must still happen.
        let config = OutputLimitConfig::none();
        let mut result = ExecResult::success("small").with_code(0);
        result.did_spill = true;

        apply_spill_contract(&mut result, &config).await;

        assert_eq!(result.code, 3, "did_spill set anywhere must remap to exit 3");
        assert_eq!(result.original_code, Some(0));
    }

    #[tokio::test]
    async fn apply_spill_contract_is_idempotent_and_keeps_the_first_original_code() {
        // A result can reach this seam already remapped — backend conversions
        // preserve `did_spill`/`original_code` (kaish-types/src/backend.rs), so
        // an embedder's pre-remapped result is supported input. Applying the
        // contract twice used to overwrite `Some(7)` with `Some(3)`, destroying
        // the real exit code the caller needed to explain the failure.
        let config = OutputLimitConfig::none();
        let mut result = ExecResult::success("spilled").with_code(7);
        result.did_spill = true;

        apply_spill_contract(&mut result, &config).await;
        assert_eq!(result.code, 3);
        assert_eq!(result.original_code, Some(7), "first pass captures the real code");

        // Second pass: still 3, and the ORIGINAL 7 survives.
        apply_spill_contract(&mut result, &config).await;
        assert_eq!(result.code, 3, "still remapped");
        assert_eq!(
            result.original_code,
            Some(7),
            "a second pass must not overwrite the captured original with 3"
        );
    }

    #[test]
    fn test_build_truncated_output() {
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 5,
            tail_bytes: 3,
            spill_mode: SpillMode::Disk,
        };
        let full = "abcdefghijklmnop";
        let path = PathBuf::from("/tmp/test-spill.txt");
        let result = build_truncated_output(full, &config, &path, 16, false);
        assert!(result.starts_with("abcde"));
        assert!(result.contains("..."));
        assert!(result.contains("nop"));
        assert!(result.contains("[output truncated: 16 bytes total — full output at /tmp/test-spill.txt]"));
    }

    // GH #212 part 2: a spill that runs AFTER a lower-level capture-ring
    // overflow already flipped `did_spill` must not claim its spill file
    // holds the "full output" — it only holds the ring-capped tail.
    #[test]
    fn test_build_truncated_output_tunes_message_when_ring_already_overflowed() {
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 5,
            tail_bytes: 3,
            spill_mode: SpillMode::Disk,
        };
        let full = "abcdefghijklmnop";
        let path = PathBuf::from("/tmp/test-spill.txt");
        let result = build_truncated_output(full, &config, &path, 16, true);
        assert!(
            !result.contains("full output at"),
            "must not claim the spill file is the full output when the ring already \
             truncated it: {result}"
        );
        assert!(
            result.contains(
                "[output truncated: 16 bytes captured — tail only at /tmp/test-spill.txt; \
                 earlier output was dropped before the spill, so see the stderr overflow \
                 marker for the true size]"
            ),
            "the count must read as captured-not-total and point at the true size: {result}"
        );
    }

    #[tokio::test]
    async fn test_kernel_agent_truncates_large_output() {
        use crate::kernel::{Kernel, KernelConfig};

        // agent preset has 8K limit by default — use a smaller limit for testing
        let config = KernelConfig::agent()
            .with_output_limit(OutputLimitConfig {
                max_bytes: Some(200),
                head_bytes: 50,
                tail_bytes: 30,
                spill_mode: SpillMode::Disk,
            });
        let kernel = Kernel::new(config).expect("kernel creation");

        // seq 1 10000 produces lots of output
        let result = kernel.execute("seq 1 10000").await.expect("execute");
        assert!(result.text_out().contains("[output truncated:"));
        assert!(result.text_out().contains("full output at"));
        // Head should contain the first numbers
        assert!(result.text_out().starts_with("1\n"));
    }

    /// GH #177: every other Disk-mode test in this module re-specifies
    /// `spill_mode: SpillMode::Disk` explicitly, so none of them actually pin
    /// that a host-backed (`Sandboxed`) kernel's *untouched* default — no
    /// `.with_output_limit()` override at all — is `Disk`. This is the literal
    /// "`Kernel::new` without `.in_memory()`" scenario the issue names. The
    /// forcing logic in `Kernel::assemble` (`no_host_side_channel`) must leave
    /// a `Sandboxed` kernel's config alone; only `NoLocal`/`with_backend`
    /// override it to `Memory`.
    #[tokio::test]
    async fn test_agent_kernel_unmodified_default_spills_to_disk() {
        use crate::kernel::{Kernel, KernelConfig};

        // Untouched: OutputLimitConfig::agent() — 8K limit, SpillMode::Disk.
        let config = KernelConfig::agent();
        assert_eq!(config.output_limit.spill_mode(), SpillMode::Disk);
        let kernel = Kernel::new(config).expect("kernel creation");

        let big = "x".repeat(8 * 1024 + 200);
        let result = kernel.execute(&format!("echo '{}'", big)).await.expect("execute");
        assert_eq!(result.code, 3, "default 8K agent limit should trip the spill");
        assert!(
            result.text_out().contains("full output at"),
            "an unmodified agent() default must spill to a real file, not truncate in \
             memory: {}",
            result.text_out()
        );
    }

    #[tokio::test]
    async fn test_spill_exits_3() {
        use crate::kernel::{Kernel, KernelConfig};

        let config = KernelConfig::agent()
            .with_output_limit(OutputLimitConfig {
                max_bytes: Some(100),
                head_bytes: 30,
                tail_bytes: 20,
                spill_mode: SpillMode::Disk,
            });
        let kernel = Kernel::new(config).expect("kernel creation");

        let big = "x".repeat(200);
        let result = kernel.execute(&format!("echo '{}'", big)).await.expect("execute");
        assert_eq!(result.code, 3, "spill should always exit 3");
        assert_eq!(result.original_code, Some(0), "original command exit code preserved");
        assert!(result.text_out().contains("[output truncated:"));
    }

    #[tokio::test]
    async fn test_kernel_repl_no_truncation() {
        use crate::kernel::{Kernel, KernelConfig};

        // REPL has no limit
        let config = KernelConfig::repl();
        let kernel = Kernel::new(config).expect("kernel creation");

        let result = kernel.execute("seq 1 100").await.expect("execute");
        assert!(!result.text_out().contains("[output truncated:"));
        assert!(result.text_out().contains("100"));
    }

    #[tokio::test]
    async fn test_kernel_builtin_truncation() {
        use crate::kernel::{Kernel, KernelConfig};

        // Builtins go through post-hoc spill check
        let config = KernelConfig::agent()
            .with_output_limit(OutputLimitConfig {
                max_bytes: Some(100),
                head_bytes: 30,
                tail_bytes: 20,
                spill_mode: SpillMode::Disk,
            });
        let kernel = Kernel::new(config).expect("kernel creation");

        // echo with a large string
        let big = "x".repeat(200);
        let result = kernel.execute(&format!("echo '{}'", big)).await.expect("execute");
        assert!(result.text_out().contains("[output truncated:"));
    }

    // ── OutputData estimation and streaming tests ──

    #[test]
    fn test_estimated_byte_size_text() {
        use crate::interpreter::OutputData;
        let data = OutputData::text("hello world");
        assert_eq!(data.estimated_byte_size(), 11);
    }

    #[test]
    fn test_estimated_byte_size_table() {
        use crate::interpreter::{OutputData, OutputNode};
        let data = OutputData::table(
            vec!["NAME".into(), "SIZE".into()],
            vec![
                OutputNode::new("foo").with_cells(vec!["123".into()]),
                OutputNode::new("bar").with_cells(vec!["456".into()]),
            ],
        );
        // "foo\t123\nbar\t456\n" = 3+1+3 + 1 + 3+1+3 + 1 = 16
        assert_eq!(data.estimated_byte_size(), 16);
    }

    #[test]
    fn test_estimated_byte_size_tree() {
        use crate::interpreter::{OutputData, OutputNode};
        let data = OutputData::nodes(vec![
            OutputNode::new("src").with_children(vec![
                OutputNode::new("main.rs"),
                OutputNode::new("lib.rs"),
            ]),
        ]);
        // "src/{main.rs,lib.rs}\n" = 3 + 2 + 7 + 1 + 6 + 1 + 1 = 21
        assert_eq!(data.estimated_byte_size(), 21);
    }

    #[test]
    fn test_write_canonical_matches_to_canonical_string() {
        use crate::interpreter::{OutputData, OutputNode};

        let cases: Vec<OutputData> = vec![
            OutputData::text("hello world"),
            OutputData::nodes(vec![
                OutputNode::new("file1"),
                OutputNode::new("file2"),
            ]),
            OutputData::table(
                vec!["NAME".into(), "SIZE".into()],
                vec![
                    OutputNode::new("foo").with_cells(vec!["123".into()]),
                    OutputNode::new("bar").with_cells(vec!["456".into()]),
                ],
            ),
            OutputData::nodes(vec![
                OutputNode::new("src").with_children(vec![
                    OutputNode::new("main.rs"),
                    OutputNode::new("lib.rs"),
                ]),
            ]),
        ];

        for data in cases {
            let expected = data.to_canonical_string();
            let mut buf = Vec::new();
            let written = data.write_canonical(&mut buf, None).unwrap();
            let got = String::from_utf8(buf).unwrap();
            assert_eq!(got, expected, "write_canonical mismatch for {:?}", data);
            assert_eq!(written, expected.len(), "byte count mismatch");
        }
    }

    #[test]
    fn test_write_canonical_budget_stops_early() {
        use crate::interpreter::{OutputData, OutputNode};

        let data = OutputData::nodes(
            (0..1000).map(|i| OutputNode::new(format!("file_{:04}", i))).collect()
        );
        let mut buf = Vec::new();
        let written = data.write_canonical(&mut buf, Some(100)).unwrap();
        // Should have stopped shortly after 100 bytes
        assert!(written > 100, "should exceed budget slightly");
        assert!(written < 500, "should stop soon after budget: got {}", written);
    }

    #[tokio::test]
    async fn test_spill_if_needed_large_output_data_no_oom() {
        use crate::interpreter::{OutputData, OutputNode};

        let config = OutputLimitConfig {
            max_bytes: Some(1024),
            head_bytes: 100,
            tail_bytes: 50,
            spill_mode: SpillMode::Disk,
        };

        // 100K nodes — large enough to detect OOM if materialized carelessly,
        // but small enough to not slow down the test
        let nodes: Vec<OutputNode> = (0..100_000)
            .map(|i| OutputNode::new(format!("node_{:06}", i)))
            .collect();
        let data = OutputData::nodes(nodes);
        let mut result = ExecResult::with_output(data);

        let spill = spill_if_needed(&mut result, &config).await;
        assert!(spill.is_some(), "should have spilled");
        assert!(result.did_spill);
        assert!(result.text_out().contains("[output truncated:"));

        // Clean up
        if let Some(s) = spill {
            let _ = tokio::fs::remove_file(&s.path).await;
        }
    }

    // ── In-memory spill mode (SpillMode::Memory) ──

    #[test]
    fn test_in_memory_builder_and_default() {
        assert_eq!(OutputLimitConfig::agent().spill_mode(), SpillMode::Disk);
        assert_eq!(OutputLimitConfig::agent().in_memory().spill_mode(), SpillMode::Memory);

        let mut config = OutputLimitConfig::none();
        config.set_spill_mode(SpillMode::Memory);
        assert_eq!(config.spill_mode(), SpillMode::Memory);
    }

    #[tokio::test]
    async fn test_memory_mode_truncates_string_without_disk() {
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 20,
            tail_bytes: 10,
            spill_mode: SpillMode::Memory,
        };
        let mut result = ExecResult::success("x".repeat(200));
        let spill = spill_if_needed(&mut result, &config).await;

        // No SpillResult (no file written) but did_spill flags the truncation.
        assert!(spill.is_none(), "memory mode must not write a spill file");
        assert!(result.did_spill, "memory truncation must set did_spill for the exit-3 remap");

        let out = result.text_out();
        assert!(out.contains("truncated in memory"), "got: {}", out);
        assert!(out.contains("200 bytes total"), "got: {}", out);
        assert!(!out.contains("full output at"), "memory mode must not point at a file: {}", out);
        assert!(out.starts_with(&"x".repeat(20)), "head preserved");
    }

    #[tokio::test]
    async fn test_memory_mode_under_limit_untouched() {
        let config = OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 20,
            tail_bytes: 10,
            spill_mode: SpillMode::Memory,
        };
        let mut result = ExecResult::success("short");
        let spill = spill_if_needed(&mut result, &config).await;
        assert!(spill.is_none());
        assert!(!result.did_spill);
        assert_eq!(&*result.text_out(), "short");
    }

    #[tokio::test]
    async fn test_memory_mode_large_output_data_bounded() {
        use crate::interpreter::{OutputData, OutputNode};

        let config = OutputLimitConfig {
            max_bytes: Some(1024),
            head_bytes: 100,
            tail_bytes: 50,
            spill_mode: SpillMode::Memory,
        };

        // 100K nodes — would be a huge String if fully materialized.
        let nodes: Vec<OutputNode> = (0..100_000)
            .map(|i| OutputNode::new(format!("node_{:06}", i)))
            .collect();
        let mut result = ExecResult::with_output(OutputData::nodes(nodes));

        let spill = spill_if_needed(&mut result, &config).await;
        assert!(spill.is_none(), "memory mode writes no file");
        assert!(result.did_spill);
        let out = result.text_out();
        assert!(out.contains("truncated in memory"), "got: {}", out);
        assert!(out.starts_with("node_000000"), "head rendered: {}", out);
        // Head-only path for oversized structured data: no tail section echoed.
        assert!(out.contains("head only"), "got: {}", out);
    }

    #[tokio::test]
    async fn test_kernel_memory_mode_exits_3_preserves_original() {
        use crate::kernel::{Kernel, KernelConfig};

        let config = KernelConfig::agent().with_output_limit(OutputLimitConfig {
            max_bytes: Some(100),
            head_bytes: 30,
            tail_bytes: 20,
            spill_mode: SpillMode::Memory,
        });
        let kernel = Kernel::new(config).expect("kernel creation");

        let big = "x".repeat(200);
        let result = kernel.execute(&format!("echo '{}'", big)).await.expect("execute");
        assert_eq!(result.code, 3, "memory truncation still signals via exit 3");
        assert_eq!(result.original_code, Some(0), "original exit code preserved");
        assert!(result.text_out().contains("truncated in memory"));
        assert!(!result.text_out().contains("full output at"));
    }

    #[tokio::test]
    async fn test_nolocal_kernel_forces_memory_spill() {
        use crate::kernel::{Kernel, KernelConfig, VfsMountMode};

        // NoLocal mount + an explicit Disk spill mode: the kernel must override
        // to Memory so nothing is written to a host spill file, even though
        // `localfs` is compiled in.
        let config = KernelConfig::agent()
            .with_vfs_mode(VfsMountMode::NoLocal)
            .with_output_limit(OutputLimitConfig {
                max_bytes: Some(100),
                head_bytes: 30,
                tail_bytes: 20,
                spill_mode: SpillMode::Disk,
            });
        let kernel = Kernel::new(config).expect("kernel creation");

        let big = "x".repeat(200);
        let result = kernel.execute(&format!("echo '{}'", big)).await.expect("execute");
        assert_eq!(result.code, 3, "still signals truncation via exit 3");
        assert!(result.text_out().contains("truncated in memory"), "got: {}", result.text_out());
        assert!(
            !result.text_out().contains("full output at"),
            "NoLocal kernel must not write a host spill file: {}",
            result.text_out()
        );
    }

    #[cfg(feature = "localfs")]
    #[tokio::test]
    async fn spill_output_data_clears_structured_output_tree() {
        use crate::interpreter::{OutputData, OutputNode};

        let config = OutputLimitConfig {
            max_bytes: Some(50),
            head_bytes: 16,
            tail_bytes: 16,
            spill_mode: SpillMode::Disk,
        };
        let nodes: Vec<OutputNode> = (0..30).map(|i| OutputNode::new(format!("entry-{i:03}"))).collect();
        let mut result = ExecResult::with_output(OutputData::nodes(nodes));
        assert!(result.has_output());

        let spill = spill_if_needed(&mut result, &config).await;
        assert!(spill.is_some(), "oversize OutputData should spill to disk");
        assert!(result.did_spill);
        assert!(
            !result.has_output(),
            "spilled result must clear .output so renderers show the truncation summary"
        );
        if let Some(spill) = spill {
            let _ = tokio::fs::remove_file(&spill.path).await;
        }
    }

    #[cfg(feature = "localfs")]
    #[tokio::test]
    async fn spill_output_data_preserves_formatted_text_when_out_is_populated() {
        use crate::interpreter::{OutputData, OutputNode};

        let config = OutputLimitConfig {
            max_bytes: Some(50),
            head_bytes: 32,
            tail_bytes: 16,
            spill_mode: SpillMode::Disk,
        };
        let children: Vec<OutputNode> = (0..20)
            .map(|i| OutputNode::new(format!("file-{i:02}.txt")).with_cells(vec!["-".into(), "42".into()]))
            .collect();
        let tree = OutputData::table(
            vec!["NAME".into(), "TYPE".into(), "SIZE".into()],
            vec![OutputNode::new(".").with_children(children)],
        );
        let formatted: String = (0..20)
            .map(|i| format!("-rw-r--r-- 1 u g 42 Jan 1 00:00 file-{i:02}.txt\n"))
            .collect();
        let mut result = ExecResult::with_output_and_text(tree, formatted.clone());

        let spill = spill_if_needed(&mut result, &config).await.expect("should spill");
        assert!(result.did_spill);
        assert!(!result.has_output());
        let spilled = tokio::fs::read_to_string(&spill.path).await.unwrap();
        assert_eq!(spilled, formatted, "spill file must keep formatted text, not lose cells");
        let _ = tokio::fs::remove_file(&spill.path).await;
    }

}
