#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum HudTokenKind {
    Word,
    Comma,
    Newline,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct HudToken {
    pub text: String,
    pub kind: HudTokenKind,
    pub quoted: bool,
    pub line: usize,
}

impl HudToken {
    fn word(text: String, quoted: bool, line: usize) -> Self {
        Self {
            text,
            kind: HudTokenKind::Word,
            quoted,
            line,
        }
    }
}

pub(crate) fn lex(source: &str) -> Vec<HudToken> {
    let chars: Vec<char> = source.chars().collect();
    let mut out = Vec::new();
    let mut i = 0;
    let mut line = 1;
    while i < chars.len() {
        match chars[i] {
            '\r' => i += 1,
            '\n' => {
                out.push(HudToken {
                    text: "\n".into(),
                    kind: HudTokenKind::Newline,
                    quoted: false,
                    line,
                });
                line += 1;
                i += 1;
            }
            c if c.is_whitespace() => i += 1,
            '/' if chars.get(i + 1) == Some(&'/') => {
                while i < chars.len() && chars[i] != '\n' {
                    i += 1;
                }
            }
            '/' if chars.get(i + 1) == Some(&'*') => {
                i += 2;
                while i < chars.len() {
                    if chars[i] == '*' && chars.get(i + 1) == Some(&'/') {
                        i += 2;
                        break;
                    }
                    if chars[i] == '\n' {
                        out.push(HudToken {
                            text: "\n".into(),
                            kind: HudTokenKind::Newline,
                            quoted: false,
                            line,
                        });
                        line += 1;
                    }
                    i += 1;
                }
            }
            ',' => {
                out.push(HudToken {
                    text: ",".into(),
                    kind: HudTokenKind::Comma,
                    quoted: false,
                    line,
                });
                i += 1;
            }
            '"' => {
                i += 1;
                let mut value = String::new();
                while i < chars.len() && chars[i] != '"' {
                    if chars[i] == '\n' {
                        line += 1;
                    }
                    if chars[i] == '\\' && i + 1 < chars.len() {
                        i += 1;
                        value.push(chars[i]);
                    } else {
                        value.push(chars[i]);
                    }
                    i += 1;
                }
                if chars.get(i) == Some(&'"') {
                    i += 1;
                }
                out.push(HudToken::word(value, true, line));
            }
            '\\' => {
                i += 1;
                let start = i;
                while i < chars.len()
                    && !chars[i].is_whitespace()
                    && !matches!(
                        chars[i],
                        ',' | '+' | '*' | '&' | '|' | '^' | '>' | '<' | '=' | '!' | '"'
                    )
                {
                    i += 1;
                }
                if i > start {
                    out.push(HudToken::word(
                        chars[start..i].iter().collect(),
                        false,
                        line,
                    ));
                }
            }
            '+' | '-'
                if chars
                    .get(i + 1)
                    .is_some_and(|c| c.is_ascii_digit() || *c == '.')
                    && (i == 0
                        || chars[i - 1].is_whitespace()
                        || matches!(
                            chars[i - 1],
                            ',' | '+' | '*' | '/' | '&' | '|' | '^' | '=' | '>' | '<'
                        )) =>
            {
                let start = i;
                i += 1;
                while i < chars.len()
                    && (chars[i].is_ascii_digit()
                        || matches!(chars[i], '.' | 'e' | 'E' | '+' | '-'))
                {
                    i += 1;
                }
                out.push(HudToken::word(
                    chars[start..i].iter().collect(),
                    false,
                    line,
                ));
            }
            '=' if chars.get(i + 1) == Some(&'=') => {
                out.push(HudToken::word("==".into(), false, line));
                i += 2;
            }
            '!' if chars.get(i + 1) == Some(&'=') => {
                out.push(HudToken::word("!=".into(), false, line));
                i += 2;
            }
            '>' | '<' if chars.get(i + 1) == Some(&'=') => {
                out.push(HudToken::word(format!("{}=", chars[i]), false, line));
                i += 2;
            }
            '&' | '|' if chars.get(i + 1) == Some(&chars[i]) => {
                out.push(HudToken::word(
                    format!("{}{}", chars[i], chars[i]),
                    false,
                    line,
                ));
                i += 2;
            }
            '+' | '-' | '*' | '/' | '&' | '|' | '^' | '>' | '<' | '!' => {
                out.push(HudToken::word(chars[i].to_string(), false, line));
                i += 1;
            }
            _ => {
                let start = i;
                while i < chars.len() {
                    if chars[i].is_whitespace()
                        || matches!(
                            chars[i],
                            ',' | '+' | '*' | '&' | '|' | '^' | '>' | '<' | '=' | '!' | '"'
                        )
                    {
                        break;
                    }
                    if chars[i] == '/' && matches!(chars[start], '%' | '#' | '.' | '0'..='9') {
                        break;
                    }
                    if chars[i] == '-' {
                        let before_path = chars[start..i].iter().any(|c| matches!(c, '/' | '\\'));
                        if !before_path {
                            break;
                        }
                    }
                    i += 1;
                }
                if i == start {
                    i += 1;
                } else {
                    let mut value: String = chars[start..i].iter().collect();
                    if value.starts_with('\\') {
                        value.remove(0);
                    }
                    out.push(HudToken::word(value, false, line));
                }
            }
        }
    }
    out
}
