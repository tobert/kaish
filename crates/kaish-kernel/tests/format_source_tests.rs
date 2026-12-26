#![allow(clippy::unwrap_used, clippy::expect_used)]

use kaish_kernel::{FormatOptions, FormatOutcome, format_source, parser::parse};
use rstest::rstest;

#[rstest]
#[case::mixed_chain(
    "test -f notes.md && wc -l notes.md || echo missing; echo done",
    "test -f notes.md &&\n  wc -l notes.md ||\n  echo missing\necho done"
)]
#[case::adjacent_operators(
    "echo one|cat&&echo two;echo three",
    "echo one |\n  cat &&\n  echo two\necho three"
)]
#[case::quotes_and_escapes(
    r#"echo "left && right; still quoted" && echo a\;b; echo 'x | y || z'"#,
    "echo \"left && right; still quoted\" &&\n  echo a\\;b\necho 'x | y || z'"
)]
#[case::comments_and_existing_breaks(
    "echo a; # keep this\necho b && # also keep this\n  echo c ;  echo d",
    "echo a; # keep this\necho b && # also keep this\n  echo c\necho d"
)]
#[case::substitutions_and_test(
    "echo $(echo a && echo b; echo c) && [[ x == x && y == y ]]; echo d",
    "echo $(echo a && echo b; echo c) &&\n  [[ x == x && y == y ]]\necho d"
)]
#[case::case_within_substitution(
    "echo $(case x in x|y) echo a && echo b;; esac) || echo c",
    "echo $(case x in x|y) echo a && echo b;; esac) ||\n  echo c"
)]
#[case::compound_command(
    "if true; then echo a && echo b; fi; echo c || { echo d; echo e; }",
    "if true; then echo a && echo b; fi\necho c ||\n  { echo d; echo e; }"
)]
#[case::closing_keyword_in_loop_head(
    "for x in done; do echo a; echo b; done; echo c",
    "for x in done; do echo a; echo b; done\necho c"
)]
#[case::closing_keyword_in_case_subject(
    "case esac in a|b) echo hi | cat;; esac; echo done",
    "case esac in a|b) echo hi | cat;; esac\necho done"
)]
#[case::closing_keyword_in_case_body(
    "case x in x) echo in esac && echo ok;; esac; echo done",
    "case x in x) echo in esac && echo ok;; esac\necho done"
)]
#[case::closing_keyword_in_conditional_body(
    "if true; then echo then fi && echo a; fi; echo b",
    "if true; then echo then fi && echo a; fi\necho b"
)]
#[case::empty_loop(
    "for x in do done; do done; echo b",
    "for x in do done; do done\necho b"
)]
#[case::assignment_keyword(
    "echo if=demo && echo ok; x=done",
    "echo if=demo &&\n  echo ok\nx=done"
)]
#[case::crlf(
    "echo a && echo b; echo c\r\necho d",
    "echo a &&\r\n  echo b\r\necho c\r\necho d"
)]
#[case::heredoc_then_chain(
    "echo start && echo ready; cat <<'EOF'\na && b; c\nEOF\necho end && echo done",
    "echo start && echo ready; cat <<'EOF'\na && b; c\nEOF\necho end &&\n  echo done"
)]
#[case::original_continuation("echo a && \\\n  echo b", "echo a && \\\n  echo b")]
#[case::empty("", "")]
fn formats_copyable_source(#[case] source: &str, #[case] expected: &str) {
    let defaults = FormatOptions::default();
    let result = format_source(source, &defaults).expect("source is valid");
    let expected_outcome = if source == expected {
        FormatOutcome::Unchanged
    } else {
        FormatOutcome::Reflowed
    };
    assert_eq!(result.outcome, expected_outcome);
    let formatted = result.source;
    assert_eq!(formatted, expected);
    assert_eq!(
        parse(source).expect("original parses"),
        parse(&formatted).expect("formatted source parses")
    );
    let again = format_source(&formatted, &defaults).expect("format twice");
    assert_eq!(again.source, formatted);
    assert_eq!(again.outcome, FormatOutcome::Unchanged);
}

#[rstest]
#[case::missing_operand("echo a &&\n")]
#[case::unclosed_quote("echo 'a")]
fn returns_parse_diagnostics_for_invalid_source(#[case] source: &str) {
    let expected = parse(source).expect_err("invalid kaish source");
    let errors = format_source(source, &FormatOptions::default())
        .expect_err("invalid source cannot be formatted");
    assert_eq!(errors.len(), expected.len());
    for (error, expected) in errors.iter().zip(expected) {
        assert_eq!(error.span, expected.span);
        assert_eq!(error.message, expected.message);
    }
}

fn with_width(max_width: usize) -> FormatOptions {
    let mut options = FormatOptions::default();
    options.max_width = Some(max_width);
    options
}

#[rstest]
#[case::short_line_kept("a && b", 10, "a && b")]
#[case::exact_width_kept("a && b", 6, "a && b")]
#[case::long_line_reflowed("a && b", 5, "a &&\n  b")]
#[case::only_long_lines_reflowed(
    "short && x\nthis line is long && it breaks; echo z",
    12,
    "short && x\nthis line is long &&\n  it breaks\necho z"
)]
#[case::width_counts_characters("echo 会会会 && b", 14, "echo 会会会 && b")]
#[case::crlf_not_counted("a && b\r\nc", 6, "a && b\r\nc")]
fn max_width_limits_reflow_to_long_lines(
    #[case] source: &str,
    #[case] width: usize,
    #[case] expected: &str,
) {
    let result = format_source(source, &with_width(width)).expect("source is valid");
    assert_eq!(result.source, expected);
    assert_eq!(parse(source).expect("original parses"), parse(&result.source).expect("formatted parses"));
}

#[rstest]
#[case(0, "a &&\nb |\nc")]
#[case(4, "a &&\n    b |\n    c")]
fn indent_sets_operand_spaces(#[case] indent: usize, #[case] expected: &str) {
    let mut options = FormatOptions::default();
    options.indent = indent;
    let result = format_source("a && b | c", &options).expect("source is valid");
    assert_eq!(result.source, expected);
    assert_eq!(result.outcome, FormatOutcome::Reflowed);
}
