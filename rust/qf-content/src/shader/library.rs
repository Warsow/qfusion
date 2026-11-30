use std::collections::HashMap;

use super::lexer::{Cursor, Tok, eval_condition, tokenize};
use super::parse::parse_shader_body;
use super::types::Shader;
use crate::vfs::Vfs;

#[derive(Default)]
pub struct ShaderLib {
    shaders: HashMap<String, Shader>,
    templates: HashMap<String, Vec<Tok>>,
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
    pub fn new() -> Self {
        Self::default()
    }

    pub fn len(&self) -> usize {
        self.shaders.len()
    }

    pub fn is_empty(&self) -> bool {
        self.shaders.is_empty()
    }

    /// Parses a script; the first definition of a name wins. Returns shaders added.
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

    /// Loads every `scripts/*.shader` in the VFS (alphabetical, first definition wins).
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

    pub fn get(&self, name: &str) -> Option<&Shader> {
        self.shaders.get(&key(name))
    }

    /// Script shader if one exists, otherwise the implicit plain-texture shader.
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
