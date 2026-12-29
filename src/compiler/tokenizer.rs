use super::*;
use std::iter::Peekable;
use std::str::Chars;

// Lexer: source text -> tokens. The token types and the numeric-literal
// helpers live here with `tokenize`.
#[derive(Debug, Clone)]
pub struct Token {
    pub kind: TokenKind,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum TokenKind {
    LParen,
    RParen,
    Symbol(String),
    Number(NumericToken),
    String(String), // String literal, "..." or #"..."#
    Quasiquote,     // `
    Unquote,        // ,
    UnquoteSplice,  // ,@
    SyntaxQuote,    // #'
    Quasisyntax,    // #`
    Unsyntax,       // #,
    UnsyntaxSplice, // #,@
    /// The `<` of `name<`, always right after its name's `Symbol`.
    TypeOpen,
    /// The `>` that ends it.
    TypeClose,
    /// Text that can't be read; `parse_sexpr` reports the message.
    Invalid(String),
}

/// An open bracket. `>` closes a type only directly inside `<...>`.
#[derive(Clone, Copy, PartialEq)]
enum Bracket {
    Paren,
    Type,
}

/// Whether `c` ends any symbol.
fn is_delimiter(c: char) -> bool {
    c.is_whitespace() || matches!(c, '(' | ')' | '`' | ',' | ';')
}

/// Whether a `<` right after `lexeme` opens type arguments: only after a name. So `<`,
/// `<=` and `<<` are symbols, and so is `5<`.
fn opens_type_after(lexeme: &str) -> bool {
    let unsigned = lexeme.strip_prefix(['-', '+']).unwrap_or(lexeme);
    !lexeme.is_empty()
        && !lexeme.starts_with('<')
        && !unsigned.starts_with(|c: char| c.is_ascii_digit() || c == '.')
}

/// Whether the text ending just before `column` is a type argument.
fn follows_argument(tokens: &[Token], line: usize, column: usize) -> bool {
    tokens.last().is_some_and(|t| {
        let is_argument = matches!(
            t.kind,
            TokenKind::Symbol(_) | TokenKind::Number(_) | TokenKind::RParen | TokenKind::TypeClose
        );
        is_argument && t.span.line == line && t.span.column + t.span.length == column
    })
}

#[derive(Debug, Clone)]
pub enum NumericToken {
    Int { value: i64, ty: Type },
    Float { value: f64, ty: Type },
}

/// The raw string that starts here, if one does: how many `#` open it, and its text, or
/// `None` when nothing closes it. `#"..."#` holds everything up to the first `"#`, with no
/// escapes; more `#`, as many at both ends, are for text that contains that. Wisp's reader
/// has the same rule (reader.wisp, raw-hashes).
fn raw_string(mut chars: Peekable<Chars>) -> Option<(usize, Option<String>)> {
    fn skip_hashes(chars: &mut Peekable<Chars>) -> usize {
        std::iter::from_fn(|| chars.next_if_eq(&'#')).count()
    }
    let hashes = skip_hashes(&mut chars);
    if hashes == 0 || chars.next() != Some('"') {
        return None;
    }
    let mut text = String::new();
    while let Some(c) = chars.next() {
        if c != '"' {
            text.push(c);
            continue;
        }
        let after = skip_hashes(&mut chars);
        if after >= hashes {
            return Some((hashes, Some(text)));
        }
        text.push('"');
        text.extend(std::iter::repeat_n('#', after));
    }
    Some((hashes, None))
}

pub fn tokenize(input: &str) -> Vec<Token> {
    let mut tokens = Vec::new();
    let mut chars = input.chars().peekable();
    let mut line = 1usize;
    let mut column = 1usize;
    let mut brackets: Vec<Bracket> = Vec::new();

    while let Some(&ch) = chars.peek() {
        match ch {
            '(' => {
                tokens.push(Token {
                    kind: TokenKind::LParen,
                    span: Span::new(line, column, 1),
                });
                brackets.push(Bracket::Paren);
                chars.next();
                column += 1;
            }
            ')' => {
                tokens.push(Token {
                    kind: TokenKind::RParen,
                    span: Span::new(line, column, 1),
                });
                // A type still open here is missing its `>`, which the parser reports.
                while brackets.pop() == Some(Bracket::Type) {}
                chars.next();
                column += 1;
            }
            '`' => {
                tokens.push(Token {
                    kind: TokenKind::Quasiquote,
                    span: Span::new(line, column, 1),
                });
                chars.next();
                column += 1;
            }
            ',' => {
                let start_col = column;
                chars.next();
                column += 1;
                if brackets.last() == Some(&Bracket::Type)
                    && (chars.peek().is_some_and(|c| c.is_whitespace())
                        || follows_argument(&tokens, line, start_col))
                {
                    tokens.push(Token {
                        kind: TokenKind::Invalid(
                            "type arguments are separated by spaces, not commas".into(),
                        ),
                        span: Span::new(line, start_col, 1),
                    });
                    continue;
                }
                if chars.peek() == Some(&'@') {
                    chars.next();
                    column += 1;
                    tokens.push(Token {
                        kind: TokenKind::UnquoteSplice,
                        span: Span::new(line, start_col, 2),
                    });
                } else {
                    tokens.push(Token {
                        kind: TokenKind::Unquote,
                        span: Span::new(line, start_col, 1),
                    });
                }
            }
            '#' => {
                if let Some((hashes, text)) = raw_string(chars.clone()) {
                    let Some(text) = text else {
                        let close = "#".repeat(hashes);
                        tokens.push(Token {
                            kind: TokenKind::Invalid(format!(
                                "unterminated raw string: no '\"{close}' closes the one that opens here"
                            )),
                            span: Span::new(line, column, hashes + 1),
                        });
                        break;
                    };
                    // Like a string's, its span ends with the line it opens on.
                    let size = text.chars().count() + 2 * (hashes + 1);
                    let length = match text.split_once('\n') {
                        Some((first, _)) => hashes + 1 + first.chars().count(),
                        None => size,
                    };
                    tokens.push(Token {
                        kind: TokenKind::String(text),
                        span: Span::new(line, column, length),
                    });
                    for c in chars.by_ref().take(size) {
                        if c == '\n' {
                            line += 1;
                            column = 1;
                        } else {
                            column += 1;
                        }
                    }
                    continue;
                }
                let start_col = column;
                chars.next();
                column += 1;
                match chars.peek() {
                    Some(&'\'') => {
                        chars.next();
                        column += 1;
                        tokens.push(Token {
                            kind: TokenKind::SyntaxQuote,
                            span: Span::new(line, start_col, 2),
                        });
                    }
                    Some(&'`') => {
                        chars.next();
                        column += 1;
                        tokens.push(Token {
                            kind: TokenKind::Quasisyntax,
                            span: Span::new(line, start_col, 2),
                        });
                    }
                    Some(&',') => {
                        chars.next();
                        column += 1;
                        if chars.peek() == Some(&'@') {
                            chars.next();
                            column += 1;
                            tokens.push(Token {
                                kind: TokenKind::UnsyntaxSplice,
                                span: Span::new(line, start_col, 3),
                            });
                        } else {
                            tokens.push(Token {
                                kind: TokenKind::Unsyntax,
                                span: Span::new(line, start_col, 2),
                            });
                        }
                    }
                    _ => {
                        // Treat # as start of a symbol (e.g., #t, #f)
                        let mut lexeme = String::from("#");
                        while let Some(&c2) = chars.peek() {
                            if c2.is_whitespace()
                                || c2 == '('
                                || c2 == ')'
                                || c2 == '`'
                                || c2 == ','
                                || c2 == ';'
                                || c2 == '\''
                            {
                                break;
                            }
                            lexeme.push(c2);
                            chars.next();
                            column += 1;
                        }
                        tokens.push(Token {
                            kind: TokenKind::Symbol(lexeme),
                            span: Span::new(line, start_col, column - start_col),
                        });
                    }
                }
            }
            ';' => {
                // Skip comments (everything until end of line)
                while let Some(&c) = chars.peek() {
                    chars.next();
                    if c == '\n' {
                        line += 1;
                        column = 1;
                        break;
                    } else {
                        column += 1;
                    }
                }
            }
            '"' => {
                // String literal. Its span is where it opens, to the end of that line if it
                // goes on to others: `column` then says nothing about its length.
                let start_line = line;
                let start_col = column;
                chars.next(); // consume opening quote
                column += 1;
                let mut content = String::new();
                let mut first_line_length = None;
                while let Some(&c) = chars.peek() {
                    chars.next();
                    column += 1;
                    if c == '"' {
                        break;
                    } else if c == '\\' {
                        // Handle escape sequences
                        if let Some(&escaped) = chars.peek() {
                            chars.next();
                            column += 1;
                            match escaped {
                                'n' => content.push('\n'),
                                't' => content.push('\t'),
                                'r' => content.push('\r'),
                                '"' => content.push('"'),
                                '\\' => content.push('\\'),
                                'e' => content.push('\x1b'),
                                '0' => content.push('\0'),
                                'x' => {
                                    // \xHH hex escape
                                    let mut hex = String::new();
                                    for _ in 0..2 {
                                        if let Some(&h) = chars.peek()
                                            && h.is_ascii_hexdigit()
                                        {
                                            hex.push(h);
                                            chars.next();
                                            column += 1;
                                        }
                                    }
                                    if hex.len() == 2 {
                                        let byte = u8::from_str_radix(&hex, 16).unwrap();
                                        content.push(byte as char);
                                    } else {
                                        content.push('\\');
                                        content.push('x');
                                        content.push_str(&hex);
                                    }
                                }
                                _ => {
                                    content.push('\\');
                                    content.push(escaped);
                                }
                            }
                        }
                    } else if c == '\n' {
                        content.push(c);
                        // up to the newline, which `column` is already past
                        first_line_length.get_or_insert_with(|| column - 1 - start_col);
                        line += 1;
                        column = 1;
                    } else {
                        content.push(c);
                    }
                }
                let length = first_line_length.unwrap_or_else(|| column - start_col);
                tokens.push(Token {
                    kind: TokenKind::String(content),
                    span: Span::new(start_line, start_col, length),
                });
            }
            '\n' => {
                chars.next();
                line += 1;
                column = 1;
            }
            _ => {
                if ch.is_whitespace() {
                    chars.next();
                    column += 1;
                    continue;
                }
                let start_col = column;
                let in_type = brackets.last() == Some(&Bracket::Type);
                if in_type && ch == '>' {
                    chars.next();
                    column += 1;
                    brackets.pop();
                    tokens.push(Token {
                        kind: TokenKind::TypeClose,
                        span: Span::new(line, start_col, 1),
                    });
                    let in_outer_type = brackets.last() == Some(&Bracket::Type);
                    let message = match chars.peek() {
                        Some('>') if in_outer_type => continue,
                        Some('>') => "unexpected '>': no type is open here",
                        Some(&c) if !is_delimiter(c) => {
                            "expected a space after the '>' that ends a type"
                        }
                        _ => continue,
                    };
                    tokens.push(Token {
                        kind: TokenKind::Invalid(message.into()),
                        span: Span::new(line, column, 1),
                    });
                    continue;
                }
                let mut lexeme = String::new();
                let mut opens_type = false;
                let mut joined_arrow = false;
                while let Some(&c2) = chars.peek() {
                    if is_delimiter(c2) {
                        break;
                    }
                    if c2 == '<' && opens_type_after(&lexeme) {
                        opens_type = true;
                        break;
                    }
                    // Directly inside `<...>` a `>` closes the type, unless it ends `->`.
                    if in_type && c2 == '>' && !lexeme.ends_with('-') {
                        break;
                    }
                    lexeme.push(c2);
                    chars.next();
                    column += 1;
                    if in_type && c2 == '>' {
                        joined_arrow =
                            lexeme != "->" || chars.peek().is_some_and(|&c| !is_delimiter(c));
                        break;
                    }
                }
                if joined_arrow {
                    tokens.push(Token {
                        kind: TokenKind::Invalid(
                            "'->' needs a space on each side, as in fn<s32 -> s32>".into(),
                        ),
                        span: Span::new(line, column - 2, 2),
                    });
                    continue;
                }
                let span = Span::new(line, start_col, lexeme.len());
                if let Some(num) = parse_numeric_token(&lexeme) {
                    tokens.push(Token {
                        kind: TokenKind::Number(num),
                        span,
                    });
                } else {
                    tokens.push(Token {
                        kind: TokenKind::Symbol(lexeme),
                        span,
                    });
                }
                if opens_type {
                    tokens.push(Token {
                        kind: TokenKind::TypeOpen,
                        span: Span::new(line, column, 1),
                    });
                    brackets.push(Bracket::Type);
                    chars.next();
                    column += 1;
                }
            }
        }
    }

    tokens
}

fn parse_numeric_token(raw: &str) -> Option<NumericToken> {
    let (base, explicit_type) = strip_numeric_suffix(raw)?;

    let is_float = base.contains('.') || matches!(explicit_type, Some(Type::F32 | Type::F64));
    if is_float {
        let value: f64 = base.parse().ok()?;
        let ty = explicit_type.unwrap_or(Type::F64);
        match ty {
            Type::F32 | Type::F64 => Some(NumericToken::Float { value, ty }),
            _ => None,
        }
    } else if let Some((ty, max)) = explicit_type.as_ref().and_then(unsigned_max) {
        // One out of range stays a symbol, which `parse_expr` reports.
        let value: u64 = base.parse().ok().filter(|v| *v <= max)?;
        Some(NumericToken::Int {
            value: value as i64,
            ty,
        })
    } else {
        let value: i64 = base.parse().ok()?;
        let ty = explicit_type.unwrap_or(Type::S32);
        match ty {
            Type::S32 | Type::S64 => Some(NumericToken::Int { value, ty }),
            _ => None,
        }
    }
}

/// An unsigned type and its largest value; `None` for any other type.
pub(crate) fn unsigned_max(ty: &Type) -> Option<(Type, u64)> {
    let max = match ty {
        Type::U8 => u8::MAX as u64,
        Type::U16 => u16::MAX as u64,
        Type::U32 => u32::MAX as u64,
        Type::U64 => u64::MAX,
        _ => return None,
    };
    Some((ty.clone(), max))
}

/// For a symbol that is an unsigned literal too large (or negative) for its suffix,
/// such as `300u8`: the type's name and its largest value.
pub(crate) fn out_of_range_literal(raw: &str) -> Option<(String, u64)> {
    let (base, ty) = strip_numeric_suffix(raw)?;
    let (ty, max) = unsigned_max(&ty?)?;
    let digits = base.strip_prefix(['-', '+']).unwrap_or(base);
    let is_number = !digits.is_empty() && digits.bytes().all(|b| b.is_ascii_digit());
    is_number.then_some((scalar_type_name(&ty)?, max))
}

fn strip_numeric_suffix(raw: &str) -> Option<(&str, Option<Type>)> {
    if raw.is_empty() {
        return None;
    }
    let suffixes = [
        ("s64", Type::S64),
        ("f32", Type::F32),
        ("f64", Type::F64),
        ("u8", Type::U8),
        ("u16", Type::U16),
        ("u32", Type::U32),
        ("u64", Type::U64),
    ];
    for (suffix, ty) in suffixes {
        if let Some(base) = raw.strip_suffix(suffix) {
            return Some((base, Some(ty)));
        }
    }
    Some((raw, None))
}
