//! HUD script loading, include expansion, and name normalization.
//!
//! The public loader accepts an ordinary HUD name or a VFS path and normalizes
//! it below `huds/`.  [`crate::hud::load_hud_script`] reads the root through
//! [`crate::vfs::Vfs`], lexes
//! each included file, replaces `include` lines, and then calls the parser.
//! [`crate::hud::parse_hud_script`] is the include-free equivalent for text already held by
//! Rust code.
//!
//! Include lookup first tries `huds/<name>.hud` and then
//! `huds/inc/<name>.hud`.  Backslashes are accepted and normalized to `/`.
//! Missing includes, include cycles, read failures for included files, and
//! include depths above 16 are warnings in [`crate::hud::HudProgram::warnings`]
//! and do not make the root load fail.  Reading the required root script is
//! fatal: [`crate::hud::HudError::NotFound`] is returned for a missing root and
//! [`crate::hud::HudError::Io`] wraps other VFS read errors.
//!
//! The lexer tracks 1-based line numbers, ignores `//` and `/* ... */`
//! comments.  LF and CRLF advance the 1-based line counter on `\n`; a lone
//! `\r` is skipped rather than emitted as a newline.  Quoted text removes
//! its quotes and honors the following-character escape form of `\x`;
//! backslash escapes outside quotes are also recognized by the lexer.  Parser
//! diagnostics are formatted as `source:line: message`.

use std::fmt;

use crate::hud::ast::HudProgram;
use crate::hud::lexer::{HudToken, HudTokenKind, lex};
use crate::hud::parser::parse_program;
use crate::vfs::Vfs;

/// A fatal error while loading the root of a HUD script.
///
/// Problems encountered after the root is opened, including missing includes
/// and include cycles, are reported through
/// [`crate::hud::HudProgram::warnings`] instead.  `HudError` is also an
/// `std::error::Error` with a human-readable [`std::fmt::Display`] value.
#[derive(Debug)]
pub enum HudError {
    /// The normalized root HUD path could not be found in the VFS.
    NotFound(String),
    /// Reading or opening the root script failed, or a VFS zip operation failed;
    /// the string contains the loader's implementation-facing error text.
    Io(String),
}

impl fmt::Display for HudError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::NotFound(path) => write!(f, "HUD `{path}` was not found"),
            Self::Io(message) => f.write_str(message),
        }
    }
}
impl std::error::Error for HudError {}

fn stem(name: &str) -> String {
    name.replace('\\', "/")
        .trim_start_matches('/')
        .strip_prefix("huds/")
        .unwrap_or(name)
        .trim_end_matches(".hud")
        .trim_end_matches('.')
        .to_string()
}

/// Converts a HUD script name to the canonical VFS path used by the loader.
///
/// This function replaces `\` with `/`, removes leading `/` characters, removes
/// an existing `huds/` prefix, appends `.hud` when the name does not already
/// end with that suffix case-insensitively, and finally prefixes `huds/`.
///
/// # Examples
/// ```rust
/// use qf_content::hud::normalize_hud_name;
/// assert_eq!(normalize_hud_name("classic"), "huds/classic.hud");
/// assert_eq!(normalize_hud_name(r"huds\classic.HUD"), "huds/classic.HUD");
/// ```
pub fn normalize_hud_name(name: &str) -> String {
    let mut value = name.replace('\\', "/").trim_start_matches('/').to_string();
    if let Some(rest) = value.strip_prefix("huds/") {
        value = rest.to_string();
    }
    if !value.to_ascii_lowercase().ends_with(".hud") {
        value.push_str(".hud");
    }
    format!("huds/{value}")
}

fn include_candidates(name: &str) -> Vec<String> {
    let clean = name.replace('\\', "/").trim_start_matches('/').to_string();
    let clean = clean.strip_prefix("huds/").unwrap_or(&clean);
    let suffix = if clean.to_ascii_lowercase().ends_with(".hud") {
        String::new()
    } else {
        ".hud".to_string()
    };
    let direct = format!("huds/{clean}{suffix}");
    let inc = format!("huds/inc/{clean}{suffix}");
    if direct == inc {
        vec![direct]
    } else {
        vec![direct, inc]
    }
}

fn split_lines(tokens: Vec<HudToken>) -> Vec<Vec<HudToken>> {
    let mut lines = Vec::new();
    let mut line = Vec::new();
    for token in tokens {
        if token.kind == HudTokenKind::Newline {
            if !line.is_empty() {
                lines.push(std::mem::take(&mut line));
            }
        } else {
            line.push(token);
        }
    }
    if !line.is_empty() {
        lines.push(line);
    }
    lines
}

fn expand_file(
    vfs: &Vfs,
    path: &str,
    active: &mut Vec<String>,
    warnings: &mut Vec<String>,
    missing_is_fatal: bool,
) -> Result<Vec<HudToken>, HudError> {
    let key = path.to_ascii_lowercase();
    if active.contains(&key) {
        warnings.push(format!(
            "{path}: include cycle detected ({})",
            active.join(" -> ")
        ));
        return Ok(Vec::new());
    }
    if active.len() >= 16 {
        warnings.push(format!("{path}: HUD include depth exceeded 16"));
        return Ok(Vec::new());
    }
    let data = match vfs.read(path) {
        Ok(data) => data,
        Err(error) if missing_is_fatal => {
            return Err(match error {
                crate::vfs::VfsError::NotFound(_) => HudError::NotFound(path.into()),
                other => HudError::Io(other.to_string()),
            });
        }
        Err(error) => {
            warnings.push(format!("{path}: {error}"));
            return Ok(Vec::new());
        }
    };
    active.push(key);
    let mut expanded = Vec::new();
    for line in split_lines(lex(&String::from_utf8_lossy(&data))) {
        if line[0].text.eq_ignore_ascii_case("include") {
            let include = line.get(1).map(|token| token.text.as_str()).unwrap_or("");
            let mut found = false;
            for candidate in include_candidates(include) {
                if vfs.exists(&candidate) {
                    expanded.extend(expand_file(vfs, &candidate, active, warnings, false)?);
                    found = true;
                    break;
                }
            }
            if !found {
                warnings.push(format!(
                    "{path}:{}: missing include `{include}`",
                    line[0].line
                ));
            }
        } else {
            expanded.extend(line);
            expanded.push(HudToken {
                text: "\n".into(),
                kind: HudTokenKind::Newline,
                quoted: false,
                line: 0,
            });
        }
    }
    active.pop();
    Ok(expanded)
}

/// Loads and parses a HUD script from a [`crate::vfs::Vfs`].
///
/// `name` is normalized with [`crate::hud::normalize_hud_name`].  The root file is required:
/// a missing root returns [`crate::hud::HudError::NotFound`] and a VFS I/O or archive error
/// returns [`crate::hud::HudError::Io`].  Includes are expanded recursively before parsing;
/// missing included files, cycles, excessive depth, and included-file read
/// failures are appended to `HudProgram::warnings` rather than returned as
/// fatal errors.
///
/// A cycle is detected case-insensitively by normalized path.  Expansion stops
/// before opening a file once the active include chain reaches 16 entries.
/// Included text keeps that file's 1-based lexer line numbers, but parser source
/// labels use the normalized root path in the returned program.
///
/// The result collects a deduplicated list of asset names from supported
/// statement fields in source and included text.
pub fn load_hud_script(vfs: &Vfs, name: &str) -> Result<HudProgram, HudError> {
    let path = normalize_hud_name(name);
    let mut warnings = Vec::new();
    let mut active = Vec::new();
    let tokens = expand_file(vfs, &path, &mut active, &mut warnings, true)?;
    Ok(parse_program(&tokens, stem(name), path, warnings))
}

/// Parses a self-contained HUD string without VFS include expansion.
///
/// This entry point is useful for loaders that already own their text and for
/// deterministic parser tools.  `name` is converted to a script stem for
/// [`crate::hud::HudProgram::name`], while `name` itself is retained as
/// [`crate::hud::HudProgram::source`].  Lines and comments are lexed as part of parsing,
/// but `include` directives are not resolved here.
///
/// Unknown commands and malformed or unknown numeric names produce warnings
/// and safe fallbacks instead of returning an error.  The returned AST remains
/// unevaluated until expressions are evaluated with a
/// [`crate::hud::HudStatProvider`].
///
/// # Example
/// ```rust
/// use qf_content::hud::{HudStmt, parse_hud_script};
///
/// let program = parse_hud_script(
///     "demo.hud",
///     "setCursor 10, 20\ndrawString \"ready\"\n",
/// );
/// assert!(program.warnings.is_empty());
/// assert_eq!(program.name, "demo");
/// assert!(matches!(&program.statements[0], HudStmt::SetCursor(_, _)));
/// assert!(matches!(
///     &program.statements[1],
///     HudStmt::DrawString(text) if text == "ready"
/// ));
/// ```
pub fn parse_hud_script(name: &str, text: &str) -> HudProgram {
    parse_program(&lex(text), stem(name), name.to_string(), Vec::new())
}

/// Lists top-level HUD script stems visible in the VFS `huds/` directory.
///
/// Names with a final `.hud` suffix are retained, nested paths below `huds/`
/// are excluded, and duplicate stems are removed after sorting.  The returned
/// strings are stems rather than full VFS paths, so `huds/classic.hud` becomes
/// `"classic"`.
///
/// Listing is case-sensitive for the `.hud` suffix and only reports immediate
/// children; nested files such as `huds/inc/base.hud` are not returned.
pub fn list_hud_scripts(vfs: &Vfs) -> Vec<String> {
    let mut names: Vec<String> = vfs
        .list("huds/")
        .into_iter()
        .filter(|path| path.ends_with(".hud"))
        .filter(|path| !path["huds/".len()..].contains('/'))
        .map(|path| stem(&path["huds/".len()..]))
        .collect();
    names.sort();
    names.dedup();
    names
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hud::HudStmt;
    use std::path::PathBuf;

    #[test]
    fn strips_comments_commas_and_escapes() {
        let p = parse_hud_script(
            "x",
            r#"setColor 1, 2, 3, 4
drawString "\% done, now" // x
/* y */drawClock
"#,
        );
        assert!(p.warnings.is_empty(), "{:?}", p.warnings);
        assert!(matches!(p.statements[0], HudStmt::SetColor(_)));
        assert!(matches!(&p.statements[1],HudStmt::DrawString(s) if s == "% done, now"));
    }
    #[test]
    fn resolves_includes_and_cycles_without_aborting() {
        let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("target")
            .join(format!("hud-test-{}", std::process::id()));
        let _ = std::fs::remove_dir_all(&root);
        std::fs::create_dir_all(root.join("huds/inc")).unwrap();
        std::fs::write(
            root.join("huds/foo.hud"),
            "include bar\nif 1\ndrawClock\nendif\n",
        )
        .unwrap();
        std::fs::write(
            root.join("huds/inc/bar.hud"),
            "include foo\nprecache gfx/test\n",
        )
        .unwrap();
        let mut vfs = Vfs::new();
        vfs.mount_dir(&root);
        assert!(list_hud_scripts(&vfs).contains(&"foo".to_string()));
        let program = load_hud_script(&vfs, "foo").unwrap();
        assert!(
            program
                .warnings
                .iter()
                .any(|warning| warning.contains("cycle")),
            "{:?}",
            program.warnings
        );
        assert!(program.precached_images.contains(&"gfx/test".to_string()));
        assert_eq!(program.statements.len(), 2);
        let _ = std::fs::remove_dir_all(root);
    }
}
