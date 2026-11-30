use std::fmt;

use crate::hud::ast::HudProgram;
use crate::hud::lexer::{HudToken, HudTokenKind, lex};
use crate::hud::parser::parse_program;
use crate::vfs::Vfs;

#[derive(Debug)]
pub enum HudError {
    NotFound(String),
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

pub fn load_hud_script(vfs: &Vfs, name: &str) -> Result<HudProgram, HudError> {
    let path = normalize_hud_name(name);
    let mut warnings = Vec::new();
    let mut active = Vec::new();
    let tokens = expand_file(vfs, &path, &mut active, &mut warnings, true)?;
    Ok(parse_program(&tokens, stem(name), path, warnings))
}

/// Parses a self-contained HUD string. Useful for loaders with their own VFS and tests.
pub fn parse_hud_script(name: &str, text: &str) -> HudProgram {
    parse_program(&lex(text), stem(name), name.to_string(), Vec::new())
}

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
