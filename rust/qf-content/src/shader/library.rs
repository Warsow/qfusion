use std::collections::HashMap;

use super::lexer::{Cursor, Tok, eval_condition, tokenize};
use super::parse::parse_shader_body;
use super::types::Shader;
use crate::vfs::Vfs;

#[derive(Default)]
pub struct ShaderLib {
    shaders: HashMap<String, Shader>,
    pub warnings: Vec<String>,
}

pub(super) fn key(name: &str) -> String {
    name.replace('\\', "/").to_ascii_lowercase()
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
        let text = text.trim_start_matches('\u{feff}');
        let mut cur = Cursor {
            toks: tokenize(text),
            pos: 0,
        };
        let mut added = 0;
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
                self.warnings
                    .push(format!("{source}: shader `{name}` has no body"));
                continue;
            }
            cur.pos += 1;
            let shader = parse_shader_body(&mut cur, &name, &mut self.warnings);
            if self.shaders.insert_if_absent(key(&name), shader) {
                added += 1;
            }
        }
        added
    }

    /// Loads every `scripts/*.shader` in the VFS (alphabetical, first definition wins).
    pub fn load_vfs(&mut self, vfs: &Vfs) -> usize {
        let mut total = 0;
        for name in vfs.list("scripts/") {
            if !name.ends_with(".shader") || name["scripts/".len()..].contains('/') {
                continue;
            }
            match vfs.read(&name) {
                Ok(data) => total += self.parse_script(&String::from_utf8_lossy(&data), &name),
                Err(e) => self.warnings.push(format!("{name}: {e}")),
            }
        }
        total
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
