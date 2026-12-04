use kaish_kernel::{format_source, parser::parse};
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
    let formatted = format_source(source).expect("source is valid");
    assert_eq!(formatted, expected);
    assert_eq!(
        parse(source).expect("original parses"),
        parse(&formatted).expect("formatted source parses")
    );
    assert_eq!(format_source(&formatted).expect("format twice"), formatted);
}

#[rstest]
#[case::missing_operand("echo a &&\n")]
#[case::unclosed_quote("echo 'a")]
fn returns_parse_diagnostics_for_invalid_source(#[case] source: &str) {
    let expected = parse(source).expect_err("invalid kaish source");
    let errors = format_source(source).expect_err("invalid source cannot be formatted");
    assert_eq!(errors.len(), expected.len());
    for (error, expected) in errors.iter().zip(expected) {
        assert_eq!(error.span, expected.span);
        assert_eq!(error.message, expected.message);
    }
}
