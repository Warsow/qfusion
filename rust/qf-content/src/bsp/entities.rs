//! Entity-lump text parsing and key lookup.
//!
//! Entity lumps are whitespace-separated brace blocks containing quoted key/value
//! pairs.  Line and block comments are accepted outside keys and values.  Values
//! support the legacy `\n`, `\r`, `\t`, and escaped-quote/backslash-style escapes
//! understood by this parser.

use std::fmt;

/// One parsed map entity.
///
/// Properties preserve input order and may contain duplicate keys.  [`crate::bsp::entities::Entity::get`]
/// searches from the end, matching common last-value-wins lookup behavior.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Entity {
    /// Ordered `(key, value)` property pairs decoded from this entity block.
    pub properties: Vec<(String, String)>,
}

impl Entity {
    /// Looks up the last property with exactly the given key.
    ///
    /// Keys are case-sensitive and are not normalized.  Duplicate properties
    /// return the final occurrence.  Quoted entity values are returned without
    /// quote delimiters and with implemented escape sequences decoded.
    ///
    /// # Example
    ///
    /// ```rust
    /// use qf_content::bsp::entities::parse_entities;
    ///
    /// let entities = parse_entities(
    ///     "{ \"classname\" \"worldspawn\" \"message\" \"a\\\"b\" }"
    /// ).unwrap();
    /// assert_eq!(entities[0].get("classname"), Some("worldspawn"));
    /// assert_eq!(entities[0].get("message"), Some("a\"b"));
    /// assert_eq!(entities[0].get("MISSING"), None);
    /// ```
    pub fn get(&self, key: &str) -> Option<&str> {
        self.properties
            .iter()
            .rev()
            .find(|(k, _)| k == key)
            .map(|(_, v)| v.as_str())
    }
}

/// Syntax error reported by [`crate::bsp::entities::parse_entities`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EntityParseError {
    /// Zero-based byte offset in the UTF-8 input string where parsing failed.
    pub offset: usize,
    /// Static human-readable description of the parser state at `offset`.
    pub message: &'static str,
}

impl fmt::Display for EntityParseError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{} at byte {}", self.message, self.offset)
    }
}

impl std::error::Error for EntityParseError {}

/// Parses a complete Quake-style entity lump.
///
/// The input consists of zero or more `{ "key" "value" ... }` blocks.  ASCII
/// whitespace is accepted between tokens.  `//` comments run to end-of-line and
/// `/* ... */` comments may span lines.  Key and value strings must be quoted.
/// Backslash escapes `n`, `r`, and `t` into their corresponding control bytes;
/// any other escaped byte is emitted as that byte.  Invalid UTF-8 bytes are
/// replaced lossily with Rust's UTF-8 replacement decoding.
///
/// Trailing unconsumed text is rejected; an empty or whitespace/comment-only
/// input returns an empty vector.  No Quake value/coordinate interpretation is
/// performed: every value remains a `String`.
///
/// # Errors
///
/// Returns [`crate::bsp::entities::EntityParseError`] when an entity opener, quoted key/value,
/// closing brace, comment terminator, or trailing token is missing or malformed.
///
/// # Example
///
/// ```rust
/// use qf_content::bsp::entities::parse_entities;
///
/// let text = r#"// map metadata
/// { "classname" "worldspawn" "gridsize" "64 64 128" }
/// { "classname" "info_player_start" "origin" "128 32 64" }"#;
/// let entities = parse_entities(text).unwrap();
/// assert_eq!(entities.len(), 2);
/// assert_eq!(entities[1].get("origin"), Some("128 32 64"));
/// ```
pub fn parse_entities(input: &str) -> Result<Vec<Entity>, EntityParseError> {
    let mut parser = Parser {
        input: input.as_bytes(),
        offset: 0,
    };
    let mut entities = Vec::new();
    loop {
        parser.skip_space_and_comments()?;
        if parser.peek().is_none() {
            return Ok(entities);
        }
        parser.expect(b'{', "expected '{' to begin entity")?;
        let mut properties = Vec::new();
        loop {
            parser.skip_space_and_comments()?;
            match parser.peek() {
                Some(b'}') => {
                    parser.offset += 1;
                    break;
                }
                Some(b'"') => {
                    let key = parser.string()?;
                    parser.skip_space_and_comments()?;
                    let value = parser.string()?;
                    properties.push((key, value));
                }
                Some(_) => return Err(parser.error("expected quoted entity key or '}'")),
                None => return Err(parser.error("unterminated entity")),
            }
        }
        entities.push(Entity { properties });
    }
}

struct Parser<'a> {
    input: &'a [u8],
    offset: usize,
}

impl Parser<'_> {
    fn peek(&self) -> Option<u8> {
        self.input.get(self.offset).copied()
    }

    fn error(&self, message: &'static str) -> EntityParseError {
        EntityParseError {
            offset: self.offset,
            message,
        }
    }

    fn expect(&mut self, byte: u8, message: &'static str) -> Result<(), EntityParseError> {
        if self.peek() == Some(byte) {
            self.offset += 1;
            Ok(())
        } else {
            Err(self.error(message))
        }
    }

    fn skip_space_and_comments(&mut self) -> Result<(), EntityParseError> {
        loop {
            while self.peek().is_some_and(|b| b.is_ascii_whitespace()) {
                self.offset += 1;
            }
            if self.input.get(self.offset..self.offset + 2) == Some(b"//") {
                self.offset += 2;
                while self.peek().is_some_and(|b| b != b'\n') {
                    self.offset += 1;
                }
                continue;
            }
            if self.input.get(self.offset..self.offset + 2) == Some(b"/*") {
                self.offset += 2;
                while self.offset + 1 < self.input.len()
                    && self.input.get(self.offset..self.offset + 2) != Some(b"*/")
                {
                    self.offset += 1;
                }
                if self.offset + 1 >= self.input.len() {
                    return Err(self.error("unterminated comment"));
                }
                self.offset += 2;
                continue;
            }
            return Ok(());
        }
    }

    fn string(&mut self) -> Result<String, EntityParseError> {
        self.expect(b'"', "expected quoted string")?;
        let mut value = Vec::new();
        loop {
            let byte = self
                .peek()
                .ok_or_else(|| self.error("unterminated quoted string"))?;
            self.offset += 1;
            match byte {
                b'"' => return Ok(String::from_utf8_lossy(&value).into_owned()),
                b'\\' => {
                    let escaped = self
                        .peek()
                        .ok_or_else(|| self.error("unterminated escape"))?;
                    self.offset += 1;
                    value.push(match escaped {
                        b'n' => b'\n',
                        b'r' => b'\r',
                        b't' => b'\t',
                        other => other,
                    });
                }
                other => value.push(other),
            }
        }
    }
}
