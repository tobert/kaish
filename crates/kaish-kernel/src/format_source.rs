//! Copyable source layout for command lists.

use crate::lexer::{self, Spanned, Token};
use crate::parser::{ParseError, parse};

/// Layout choices for [`format_source`].
///
/// Build one with `FormatOptions::default()` and set the fields you need;
/// new fields arrive with defaults that keep earlier output unchanged.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct FormatOptions {
    /// Reflow only source lines longer than this many characters, and leave
    /// shorter lines as written. `None` reflows every line. Default: `None`.
    pub max_width: Option<usize>,
    /// Spaces before an operand that follows `&&`, `||`, or `|` on a new
    /// line. Default: 2.
    pub indent: usize,
}

impl Default for FormatOptions {
    fn default() -> Self {
        Self {
            max_width: None,
            indent: 2,
        }
    }
}

/// What [`format_source`] did with its input.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[non_exhaustive]
pub enum FormatOutcome {
    /// Nothing needed to change; the source is returned as written.
    Unchanged,
    /// The source was reflowed, and the result parses to the same program.
    Reflowed,
    /// A rewrite was found but did not parse to the same program, so the
    /// source is returned as written. Report it to the kaish maintainers.
    Unverified,
}

/// Formatted source and how it was produced.
#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub struct Formatted {
    /// The text to display or copy.
    pub source: String,
    /// Whether `source` was reflowed or returned as written.
    pub outcome: FormatOutcome,
}

/// Reflow the outer command list into copyable kaish source.
///
/// Breaks same-line statement separators and indents the operands that follow
/// `&&`, `||`, and `|`. Preserves comments, quoting, and the contents of
/// compound commands, substitutions, and literals. The entire prefix through
/// the last heredoc is preserved so its body and source offsets stay intact.
///
/// Returns parse errors for invalid input. A rewrite that would fail to parse
/// or change the parsed program is discarded, and the result's
/// [`FormatOutcome::Unverified`] says so.
///
/// ```
/// use kaish_kernel::{FormatOptions, FormatOutcome, format_source};
///
/// let source = "test -f notes.md && wc -l notes.md || echo missing; echo done";
/// let formatted = format_source(source, &FormatOptions::default()).expect("valid kaish source");
/// assert_eq!(formatted.outcome, FormatOutcome::Reflowed);
/// assert_eq!(
///     formatted.source,
///     "test -f notes.md &&\n  wc -l notes.md ||\n  echo missing\necho done"
/// );
/// ```
pub fn format_source(source: &str, options: &FormatOptions) -> Result<Formatted, Vec<ParseError>> {
    let original = parse(source)?;
    let tokens = lexer::tokenize(source)
        .map_err(|errors| errors.into_iter().map(ParseError::from).collect::<Vec<_>>())?;
    let candidate = reflow(source, &tokens, options);

    let unchanged = |outcome| Formatted {
        source: source.to_owned(),
        outcome,
    };
    if candidate == source {
        return Ok(unchanged(FormatOutcome::Unchanged));
    }
    // A candidate may put a separator in a different grammar context. Keep
    // the verified input if the parser rejects the candidate or its AST differs.
    match parse(&candidate) {
        Ok(program) if program == original => Ok(Formatted {
            source: candidate,
            outcome: FormatOutcome::Reflowed,
        }),
        Ok(_) | Err(_) => Ok(unchanged(FormatOutcome::Unverified)),
    }
}

fn reflow(source: &str, tokens: &[Spanned<Token>], options: &FormatOptions) -> String {
    let preserve_through = tokens
        .iter()
        .filter_map(|item| match &item.token {
            Token::HereDoc(document) => Some(document.body_start_offset),
            _ => None,
        })
        .max()
        .unwrap_or(0);
    let line_break = tokens
        .iter()
        .find(|item| item.token == Token::Newline)
        .and_then(|item| source.get(item.span.clone()))
        .filter(|text| *text == "\r\n")
        .unwrap_or("\n");

    let mut scopes = Vec::new();
    let mut formatted = String::with_capacity(source.len());
    let mut copied_through = 0;

    for (index, item) in tokens.iter().enumerate() {
        let previous = index.checked_sub(1).and_then(|index| tokens.get(index));
        let next = tokens.get(index + 1);
        match item.token {
            Token::Semi | Token::And | Token::Or | Token::Pipe if scopes.is_empty() => {
                let (Some(previous), Some(next)) = (previous, next) else {
                    continue;
                };
                if previous.span.end < preserve_through.max(copied_through)
                    || is_separator(&previous.token)
                    || is_separator(&next.token)
                    || !horizontal_space(source.get(previous.span.end..item.span.start))
                    || !horizontal_space(source.get(item.span.end..next.span.start))
                    || options
                        .max_width
                        .is_some_and(|width| line_width(source, item.span.start) <= width)
                {
                    continue;
                }

                formatted.push_str(&source[copied_through..previous.span.end]);
                let indentation = if item.token == Token::Semi {
                    0
                } else {
                    formatted.push(' ');
                    formatted.push_str(&source[item.span.clone()]);
                    options.indent
                };
                formatted.push_str(line_break);
                formatted.extend(std::iter::repeat_n(' ', indentation));
                copied_through = next.span.start;
            }
            _ => update_scopes(&mut scopes, tokens, index),
        }
    }

    formatted.push_str(&source[copied_through..]);
    formatted
}

enum Scope {
    Delimiter(Token),
    Substitution,
    Compound {
        closer: Token,
        body_start: Option<usize>,
    },
    Case {
        awaiting_pattern: bool,
    },
}

fn update_scopes(scopes: &mut Vec<Scope>, tokens: &[Spanned<Token>], index: usize) {
    let token = &tokens[index].token;
    let previous = index.checked_sub(1).and_then(|index| tokens.get(index));
    let next = tokens.get(index + 1);
    let previous_token = previous.map(|item| &item.token);
    let follows_separator = matches!(previous_token, Some(Token::Semi | Token::Newline));

    match token {
        Token::LBrace => scopes.push(Scope::Delimiter(Token::RBrace)),
        Token::LBracket => scopes.push(Scope::Delimiter(Token::RBracket)),
        Token::LParen => scopes.push(Scope::Delimiter(Token::RParen)),
        Token::CmdSubstStart => scopes.push(Scope::Substitution),
        Token::If | Token::For | Token::While if at_keyword_boundary(previous, next) => {
            scopes.push(Scope::Compound {
                closer: if *token == Token::If {
                    Token::Fi
                } else {
                    Token::Done
                },
                body_start: None,
            });
        }
        Token::Case if at_keyword_boundary(previous, next) => {
            scopes.push(Scope::Case {
                awaiting_pattern: true,
            });
        }
        Token::Then | Token::Else | Token::Do => {
            if let Some(Scope::Compound { closer, body_start }) = scopes.last_mut()
                && matches!(
                    (&*closer, token),
                    (Token::Fi, Token::Then | Token::Else) | (Token::Done, Token::Do)
                )
                && (follows_separator
                    || follows_body_start(*body_start, index)
                    || matches!(previous_token, Some(Token::RBracket | Token::ArithCond(_))))
            {
                *body_start = Some(index);
            }
        }
        Token::Fi | Token::Done => {
            // A bareword in a loop head or a command argument cannot close the body.
            if let Some(Scope::Compound {
                closer,
                body_start: Some(body_start),
            }) = scopes.last()
                && closer == token
                && (follows_separator
                    || follows_body_start(Some(*body_start), index)
                    || matches!(previous_token, Some(Token::RBrace)))
                && next.is_none_or(|item| item.token != Token::Eq)
            {
                scopes.pop();
            }
        }
        Token::RBrace | Token::RBracket if matches!(scopes.last(), Some(Scope::Delimiter(closer)) if closer == token) =>
        {
            scopes.pop();
        }
        Token::RParen => match scopes.last() {
            Some(Scope::Substitution) => {
                scopes.pop();
            }
            Some(Scope::Delimiter(Token::RParen)) => {
                scopes.pop();
                close_case_pattern(scopes);
            }
            _ => close_case_pattern(scopes),
        },
        Token::DoubleSemi => {
            if let Some(Scope::Case { awaiting_pattern }) = scopes.last_mut() {
                *awaiting_pattern = true;
            }
        }
        Token::Esac
            if matches!(
                scopes.last(),
                Some(Scope::Case {
                    awaiting_pattern: true
                })
            ) && matches!(
                previous_token,
                Some(Token::In | Token::DoubleSemi | Token::Newline)
            ) =>
        {
            scopes.pop();
        }
        _ => {}
    }
}

fn follows_body_start(body_start: Option<usize>, index: usize) -> bool {
    body_start.is_some_and(|start| start + 1 == index)
}

fn close_case_pattern(scopes: &mut [Scope]) {
    if let Some(Scope::Case { awaiting_pattern }) = scopes.last_mut() {
        *awaiting_pattern = false;
    }
}

fn at_keyword_boundary(previous: Option<&Spanned<Token>>, next: Option<&Spanned<Token>>) -> bool {
    // Keywords also appear as `key=value` arguments and as bareword values.
    next.is_none_or(|item| item.token != Token::Eq)
        && previous.is_none_or(|item| {
            lexer::is_statement_boundary(&item.token)
                || matches!(
                    item.token,
                    Token::LBrace
                        | Token::RBrace
                        | Token::RParen
                        | Token::CmdSubstStart
                        | Token::Bang
                )
        })
}

fn is_separator(token: &Token) -> bool {
    matches!(
        token,
        Token::Newline | Token::Semi | Token::DoubleSemi | Token::And | Token::Or | Token::Pipe
    )
}

fn horizontal_space(gap: Option<&str>) -> bool {
    gap.is_some_and(|text| text.bytes().all(|byte| matches!(byte, b' ' | b'\t')))
}

/// Characters on the source line that holds byte `offset`, excluding the
/// line break.
fn line_width(source: &str, offset: usize) -> usize {
    let start = source[..offset].rfind('\n').map_or(0, |index| index + 1);
    let end = source[offset..].find('\n').map_or(source.len(), |index| offset + index);
    source[start..end].trim_end_matches('\r').chars().count()
}
