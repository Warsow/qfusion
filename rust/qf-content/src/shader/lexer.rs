#[derive(Clone, Debug, PartialEq)]
pub(super) enum Tok {
    Word(String),
    Open,
    Close,
    Newline,
}

pub(super) fn tokenize(text: &str) -> Vec<Tok> {
    let mut out = Vec::new();
    let mut chars = text.chars().peekable();
    let mut word = String::new();
    fn flush(word: &mut String, out: &mut Vec<Tok>) {
        if !word.is_empty() {
            out.push(Tok::Word(std::mem::take(word)));
        }
    }
    while let Some(c) = chars.next() {
        match c {
            '/' if chars.peek() == Some(&'/') => {
                flush(&mut word, &mut out);
                for c in chars.by_ref() {
                    if c == '\n' {
                        out.push(Tok::Newline);
                        break;
                    }
                }
            }
            '/' if chars.peek() == Some(&'*') => {
                flush(&mut word, &mut out);
                chars.next();
                let mut prev = '\0';
                for c in chars.by_ref() {
                    if c == '\n' {
                        out.push(Tok::Newline);
                    }
                    if prev == '*' && c == '/' {
                        break;
                    }
                    prev = c;
                }
            }
            '"' => {
                flush(&mut word, &mut out);
                let mut quoted = String::new();
                for c in chars.by_ref() {
                    if c == '"' || c == '\n' {
                        break;
                    }
                    quoted.push(c);
                }
                out.push(Tok::Word(quoted));
            }
            '{' => {
                flush(&mut word, &mut out);
                out.push(Tok::Open);
            }
            '}' => {
                flush(&mut word, &mut out);
                out.push(Tok::Close);
            }
            '\n' => {
                flush(&mut word, &mut out);
                out.push(Tok::Newline);
            }
            c if c.is_whitespace() || c == '\0' => flush(&mut word, &mut out),
            c => word.push(c),
        }
    }
    flush(&mut word, &mut out);
    out
}

pub(super) struct Cursor {
    pub(super) toks: Vec<Tok>,
    pub(super) pos: usize,
}

impl Cursor {
    pub(super) fn peek(&self) -> Option<&Tok> {
        self.toks.get(self.pos)
    }

    pub(super) fn skip_newlines(&mut self) {
        while self.peek() == Some(&Tok::Newline) {
            self.pos += 1;
        }
    }

    /// Words up to (not including) the end of the current directive.
    pub(super) fn args(&mut self) -> Vec<String> {
        let mut args = Vec::new();
        while let Some(Tok::Word(w)) = self.peek() {
            args.push(w.clone());
            self.pos += 1;
        }
        args
    }

    pub(super) fn skip_line(&mut self) {
        while matches!(self.peek(), Some(Tok::Word(_))) {
            self.pos += 1;
        }
    }

    /// Skips the rest of a false `if` block, including nested ones; the cursor ends after
    /// the matching `endif`.
    pub(super) fn skip_to_endif(&mut self) {
        let mut depth = 1;
        let mut line_start = true;
        while let Some(tok) = self.peek() {
            match tok {
                Tok::Word(w) if line_start => {
                    if w.eq_ignore_ascii_case("if") {
                        depth += 1;
                    } else if w.eq_ignore_ascii_case("endif") {
                        depth -= 1;
                        if depth == 0 {
                            self.pos += 1;
                            return;
                        }
                    }
                    line_start = false;
                }
                Tok::Word(_) => {}
                _ => line_start = true,
            }
            self.pos += 1;
        }
    }
}

/// Capabilities assumed for `if` conditions: a GLSL-capable GPU with cube maps, no deluxe
/// maps and no portal captures.
fn condition_var(name: &str) -> Option<i64> {
    Some(match name.to_ascii_lowercase().as_str() {
        "glsl" | "texturecubemap" => 1,
        "deluxe" | "deluxemaps" | "portalmaps" => 0,
        "maxtexturesize" | "maxtexturecubemapsize" => 16384,
        "maxtextureunits" => 16,
        _ => return None,
    })
}

/// Evaluates a shader `if` condition left to right: `[!] var [op value]` clauses joined by
/// `&&` / `||`. Unknown variables are false.
pub(super) fn eval_condition(args: &[String]) -> bool {
    let args: Vec<String> = args
        .iter()
        .filter(|a| !matches!(a.as_str(), "(" | ")"))
        .cloned()
        .collect();
    let args = &args[..];
    let mut result: Option<bool> = None;
    let mut join_or = false;
    let mut i = 0;
    while i < args.len() {
        let mut negate = false;
        let mut name = args[i].as_str();
        if let Some(rest) = name.strip_prefix('!') {
            negate = true;
            name = rest;
            if name.is_empty() {
                i += 1;
                name = args.get(i).map_or("", String::as_str);
            }
        }
        i += 1;
        let mut value = condition_var(name);
        if let (Some(op), Some(rhs)) = (
            args.get(i),
            args.get(i + 1).and_then(|v| v.parse::<i64>().ok()),
        ) && matches!(op.as_str(), "<" | "<=" | ">" | ">=" | "==" | "!=")
        {
            value = value.map(|v| match op.as_str() {
                "<" => (v < rhs) as i64,
                "<=" => (v <= rhs) as i64,
                ">" => (v > rhs) as i64,
                ">=" => (v >= rhs) as i64,
                "==" => (v == rhs) as i64,
                _ => (v != rhs) as i64,
            });
            i += 2;
        }
        let clause = value.is_some_and(|v| v != 0) != negate;
        result = Some(match result {
            None => clause,
            Some(prev) if join_or => prev || clause,
            Some(prev) => prev && clause,
        });
        match args.get(i).map(String::as_str) {
            Some("||") => {
                join_or = true;
                i += 1;
            }
            Some("&&") => {
                join_or = false;
                i += 1;
            }
            _ => {}
        }
    }
    result.unwrap_or(false)
}
