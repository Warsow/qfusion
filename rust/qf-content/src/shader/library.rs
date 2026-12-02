use std::collections::HashMap;

use super::lexer::{Cursor, Tok, eval_condition, tokenize};
use super::parse::parse_shader_body;
use super::types::Shader;
use crate::vfs::Vfs;

/// Mutable parsed shader and template collection.
///
/// Shader names are stored under slash-normalized, ASCII-lowercase keys.  Parsing does not
/// replace an existing key, so a library is suitable for incremental script loading from
/// mounted assets where the first definition has precedence.
#[derive(Default)]
pub struct ShaderLib {
    shaders: HashMap<String, Shader>,
    templates: HashMap<String, Vec<Tok>>,
    /// Non-fatal diagnostics collected while scanning or parsing scripts.
    ///
    /// Entries describe malformed directives, unknown directives, missing shader bodies,
    /// VFS read failures, and template cycles or depth limits.  A warning does not prevent
    /// the surrounding shader or library from being usable.
    pub warnings: Vec<String>,
}

pub(super) fn key(name: &str) -> String {
    name.replace('\\', "/").to_ascii_lowercase()
}

/// Scans top-level shader blocks into `(name, body_tokens)` pairs without including the
/// outer braces in `body_tokens`.
fn scan_blocks(text: &str, source: &str, warnings: &mut Vec<String>) -> Vec<(String, Vec<Tok>)> {
    let text = text.trim_start_matches('\u{feff}');
    let mut cur = Cursor {
        toks: tokenize(text),
        pos: 0,
    };
    let mut blocks = Vec::new();
    loop {
        cur.skip_newlines();
        let Some(tok) = cur.peek() else { break };
        let Tok::Word(name) = tok else {
            // Stray brace at top level.
            cur.pos += 1;
            continue;
        };
        let name = name.clone();
        cur.pos += 1;
        if name.eq_ignore_ascii_case("endif") {
            cur.skip_line();
            continue;
        }
        if name.eq_ignore_ascii_case("if") {
            let args = cur.args();
            if !eval_condition(&args) {
                cur.skip_to_endif();
            }
            continue;
        }
        cur.skip_line();
        cur.skip_newlines();
        if cur.peek() != Some(&Tok::Open) {
            warnings.push(format!("{source}: shader `{name}` has no body"));
            continue;
        }
        cur.pos += 1;
        let start = cur.pos;
        let mut depth = 1usize;
        let mut end = cur.toks.len();
        while let Some(tok) = cur.peek() {
            match tok {
                Tok::Open => depth += 1,
                Tok::Close => {
                    depth -= 1;
                    if depth == 0 {
                        end = cur.pos;
                        cur.pos += 1;
                        break;
                    }
                }
                _ => {}
            }
            cur.pos += 1;
        }
        blocks.push((name, cur.toks[start..end].to_vec()));
    }
    blocks
}

impl ShaderLib {
    /// Creates an empty shader library with no templates or warnings.
    pub fn new() -> Self {
        Self::default()
    }

    /// Returns the number of shader definitions currently stored.
    ///
    /// Duplicate definitions are not counted or inserted; use [`ShaderLib::parse_script`](crate::shader::ShaderLib::parse_script)
    /// and [`ShaderLib::load_vfs`](crate::shader::ShaderLib::load_vfs) to add definitions.
    pub fn len(&self) -> usize {
        self.shaders.len()
    }

    /// Reports whether no script shader definitions are stored.
    pub fn is_empty(&self) -> bool {
        self.shaders.is_empty()
    }

    /// Parses one complete shader script and adds its new definitions.
    ///
    /// `text` may contain comments, top-level `if` conditions, templates, and multiple
    /// shader blocks.  Names and lookup keys are normalized to slash-separated ASCII-
    /// lowercase paths.  The first definition of a normalized name wins, and later
    /// duplicates leave the existing [`Shader`](crate::shader::Shader) unchanged.  Template bodies are also
    /// remembered for later `$1`-style expansion.
    ///
    /// Malformed or unknown directives normally add entries to [`ShaderLib::warnings`](crate::shader::ShaderLib::warnings)
    /// instead of returning a `Result`; malformed template placeholders are deliberately
    /// suppressed.  This method always returns the number of new shader definitions added.
    /// `source` is used to identify missing-body warnings from this script; directive warnings
    /// use the surrounding shader name.
    ///
    /// # Examples
    ///
    /// ```
    /// use qf_content::shader::ShaderLib;
    ///
    /// let mut lib = ShaderLib::new();
    /// let script = "example/glass { surfaceparm trans { map glass.tga } }";
    /// assert_eq!(lib.parse_script(script, "example.shader"), 1);
    /// assert_eq!(lib.parse_script(script, "duplicate.shader"), 0);
    /// assert!(lib.get("EXAMPLE/GLASS").unwrap().is_translucent());
    /// ```
    pub fn parse_script(&mut self, text: &str, source: &str) -> usize {
        let blocks = scan_blocks(text, source, &mut self.warnings);
        for (name, body) in &blocks {
            self.templates
                .entry(key(name))
                .or_insert_with(|| body.clone());
        }
        self.parse_blocks(blocks)
    }

    fn parse_blocks(&mut self, blocks: Vec<(String, Vec<Tok>)>) -> usize {
        let mut added = 0;
        for (name, body) in blocks {
            let mut cur = Cursor { toks: body, pos: 0 };
            let shader = parse_shader_body(&mut cur, &name, &self.templates, &mut self.warnings);
            if self.shaders.insert_if_absent(key(&name), shader) {
                added += 1;
            }
        }
        added
    }

    /// Loads direct `scripts/*.shader` files from the VFS.
    ///
    /// Entry names are returned in normalized alphabetical order.  Files below subdirectories
    /// are skipped, as are names not ending in `.shader`.  Files are decoded with
    /// `String::from_utf8_lossy`, so malformed UTF-8 does not fail the whole load.
    /// Read failures become [`ShaderLib::warnings`](crate::shader::ShaderLib::warnings) entries.
    ///
    /// All blocks and templates encountered are collected before parsing.  Consequently,
    /// shader templates in one alphabetically earlier file can be referenced from another
    /// direct script file, while duplicate shader names still use the first definition.
    /// The return value is the number of newly added shader definitions.
    pub fn load_vfs(&mut self, vfs: &Vfs) -> usize {
        profiling::scope!("ShaderLib::load_vfs");
        tracing::debug!("loading shader library");
        let mut all_blocks = Vec::new();
        for name in vfs.list("scripts/") {
            if !name.ends_with(".shader") || name["scripts/".len()..].contains('/') {
                continue;
            }
            match vfs.read(&name) {
                Ok(data) => {
                    let text = String::from_utf8_lossy(&data);
                    let blocks = scan_blocks(&text, &name, &mut self.warnings);
                    for (shader_name, body) in &blocks {
                        self.templates
                            .entry(key(shader_name))
                            .or_insert_with(|| body.clone());
                    }
                    all_blocks.extend(blocks);
                }
                Err(e) => self.warnings.push(format!("{name}: {e}")),
            }
        }
        let added = self.parse_blocks(all_blocks);
        tracing::debug!(
            shaders = added,
            templates = self.templates.len(),
            warnings = self.warnings.len(),
            "loaded shader library"
        );
        added
    }

    /// Finds a parsed shader by name.
    ///
    /// Backslashes are replaced with `/` and the lookup key is ASCII-lowercased, matching
    /// the normalization used while parsing.  No implicit shader is synthesized here.
    pub fn get(&self, name: &str) -> Option<&Shader> {
        self.shaders.get(&key(name))
    }

    /// Finds a script shader or synthesizes the implicit plain-texture shader.
    ///
    /// When no parsed shader exists, this returns a [`Shader::implicit`](crate::shader::Shader::implicit) result.  The
    /// implicit shader's name and texture source use the original `name` argument.
    /// It is not inserted into the library, so repeated calls create equivalent standalone
    /// values.  Use [`ShaderLib::get`](crate::shader::ShaderLib::get) when the distinction between missing and implicit
    /// shaders matters.
    pub fn resolve(&self, name: &str) -> Shader {
        self.get(name)
            .cloned()
            .unwrap_or_else(|| Shader::implicit(name))
    }
}

trait InsertIfAbsent {
    fn insert_if_absent(&mut self, key: String, shader: Shader) -> bool;
}

impl InsertIfAbsent for HashMap<String, Shader> {
    fn insert_if_absent(&mut self, key: String, shader: Shader) -> bool {
        match self.entry(key) {
            std::collections::hash_map::Entry::Vacant(v) => {
                v.insert(shader);
                true
            }
            std::collections::hash_map::Entry::Occupied(_) => false,
        }
    }
}
