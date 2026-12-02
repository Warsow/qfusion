//! Conversion of preprocessed HUD tokens into structured statements and
//! right-associated numeric expressions.
//!
//! Commands are matched ASCII-case-insensitively and ordinary `include` and
//! control directives are excluded from the resulting statement vector.
//! `if` and `ifnot` lines begin nested blocks; a matching `endif` closes the
//! block, and an unmatched top-level `endif` is ignored.  Numeric arguments are
//! parsed as [`crate::hud::NumExpr`] trees and remain unevaluated until a
//! [`crate::hud::HudStatProvider`] supplies runtime values.
//!
//! Expressions recognize floating-point literals, `%NAME` HUD references,
//! `#NAME` constants, item constants beginning with `ITEM_`, unary `+`, `-`,
//! and `!`, and the operators `+`, `-`, `*`, `/`, `&`, `|`, `^`, `==`, `!=`,
//! `>`, `>=`, `<`, `<=`, `&&`, and `||`.  Unknown references and constants
//! resolve to `0.0` with a warning; unknown numeric text is also a warning.
//! Binary expressions are intentionally right-associated.
//!
//! Commas split fixed-argument groups.  Short argument lists are padded with
//! `0.0`, and overlong lists are truncated where a fixed-arity statement only
//! consumes its expected number of values.  Unknown commands are omitted and
//! recorded in [`crate::hud::HudProgram::warnings`].
//!
//! Parser diagnostics use `source:line: message`, with `source` supplied by the
//! loader or in-memory parsing entry point.  The AST does not retain source
//! coordinates on individual statements or expressions.

use crate::hud::ast::{BinOp, FontSizeArg, HudProgram, HudStmt, NumExpr, StrOrExpr};
use crate::hud::constants::{HudStat, resolve_constant};
use crate::hud::lexer::{HudToken, HudTokenKind};

fn operator(text: &str) -> Option<BinOp> {
    Some(match text {
        "+" => BinOp::Add,
        "-" => BinOp::Sub,
        "*" => BinOp::Mul,
        "/" => BinOp::Div,
        "&" => BinOp::BitAnd,
        "|" => BinOp::BitOr,
        "^" => BinOp::BitXor,
        "==" => BinOp::Eq,
        "!=" => BinOp::Ne,
        ">" => BinOp::Gt,
        ">=" => BinOp::Ge,
        "<" => BinOp::Lt,
        "<=" => BinOp::Le,
        "&&" => BinOp::And,
        "||" => BinOp::Or,
        _ => return None,
    })
}

fn diagnostic(warnings: &mut Vec<String>, source: &str, line: usize, message: &str) {
    warnings.push(format!("{source}:{line}: {message}"));
}

fn atom(tokens: &[HudToken], warnings: &mut Vec<String>, source: &str) -> Option<(NumExpr, usize)> {
    let token = tokens.first()?;
    let text = &token.text;
    if text == "!" || text == "-" || text == "+" {
        let (inner, used) = atom(&tokens[1..], warnings, source)?;
        let expr = match text.as_str() {
            "-" => NumExpr::Binary(BinOp::Sub, Box::new(NumExpr::Literal(0.0)), Box::new(inner)),
            "!" => NumExpr::Binary(BinOp::Eq, Box::new(inner), Box::new(NumExpr::Literal(0.0))),
            _ => inner,
        };
        return Some((expr, used + 1));
    }
    if let Some(name) = text.strip_prefix("%") {
        if let Some(stat) = HudStat::from_name(name) {
            return Some((NumExpr::Stat(stat), 1));
        }
        diagnostic(
            warnings,
            source,
            token.line,
            &format!("unknown HUD reference `%{name}`"),
        );
        return Some((NumExpr::Literal(0.0), 1));
    }
    let constant = text.strip_prefix('#').unwrap_or(text);
    if text.starts_with('#') || constant.to_ascii_uppercase().starts_with("ITEM_") {
        if let Some(value) = resolve_constant(constant) {
            return Some((NumExpr::Constant(value), 1));
        }
        diagnostic(
            warnings,
            source,
            token.line,
            &format!("unknown HUD constant `{text}`"),
        );
        return Some((NumExpr::Literal(0.0), 1));
    }
    if let Ok(value) = text.parse::<f32>() {
        return Some((NumExpr::Literal(value), 1));
    }
    diagnostic(
        warnings,
        source,
        token.line,
        &format!("invalid numeric argument `{text}`"),
    );
    Some((NumExpr::Literal(0.0), 1))
}

pub(crate) fn parse_expr(tokens: &[HudToken], warnings: &mut Vec<String>, source: &str) -> NumExpr {
    let tokens = &tokens[tokens
        .iter()
        .position(|token| token.kind != HudTokenKind::Comma)
        .unwrap_or(tokens.len())..];
    let Some((left, used)) = atom(tokens, warnings, source) else {
        return NumExpr::Literal(0.0);
    };
    if let Some(op_token) = tokens.get(used)
        && let Some(op) = operator(&op_token.text)
    {
        let right = parse_expr(&tokens[used + 1..], warnings, source);
        NumExpr::Binary(op, Box::new(left), Box::new(right))
    } else {
        left
    }
}

fn split_args(tokens: &[HudToken]) -> Vec<&[HudToken]> {
    let mut out = Vec::new();
    let mut start = 0;
    for (index, token) in tokens.iter().enumerate() {
        if token.kind == HudTokenKind::Comma {
            out.push(&tokens[start..index]);
            start = index + 1;
        }
    }
    out.push(&tokens[start..]);
    out.retain(|part| !part.is_empty());
    out
}

fn args<const N: usize>(
    tokens: &[HudToken],
    warnings: &mut Vec<String>,
    source: &str,
) -> [NumExpr; N] {
    let groups = split_args(tokens);
    let mut values: Vec<NumExpr> = Vec::with_capacity(N);
    if groups.len() == N {
        values.extend(
            groups
                .into_iter()
                .map(|group| parse_expr(group, warnings, source)),
        );
    } else if !groups.is_empty() && groups.len() < N {
        let flat: Vec<_> = groups
            .into_iter()
            .flat_map(|group| {
                group
                    .iter()
                    .filter(|token| token.kind == HudTokenKind::Word)
            })
            .collect();
        for token in flat {
            if values.len() == N {
                break;
            }
            if operator(&token.text).is_some() {
                continue;
            }
            values.push(
                atom(std::slice::from_ref(token), warnings, source)
                    .unwrap()
                    .0,
            );
        }
        while values.len() < N {
            values.push(NumExpr::Literal(0.0));
        }
    } else {
        let flat: Vec<_> = tokens
            .iter()
            .filter(|token| token.kind == HudTokenKind::Word)
            .collect();
        for token in flat.iter().take(N) {
            let (_, used) = atom(std::slice::from_ref(token), warnings, source).unwrap();
            debug_assert_eq!(used, 1);
            values.push(
                atom(std::slice::from_ref(token), warnings, source)
                    .unwrap()
                    .0,
            );
        }
        while values.len() < N {
            values.push(NumExpr::Literal(0.0));
        }
    }
    values
        .try_into()
        .unwrap_or_else(|_| std::array::from_fn(|_| NumExpr::Literal(0.0)))
}

fn text(tokens: &[HudToken]) -> String {
    tokens
        .iter()
        .filter(|token| token.kind == HudTokenKind::Word)
        .map(|token| token.text.as_str())
        .collect::<Vec<_>>()
        .join(" ")
}

fn first_text(tokens: &[HudToken]) -> String {
    tokens
        .iter()
        .find(|token| token.kind == HudTokenKind::Word)
        .map(|token| token.text.clone())
        .unwrap_or_default()
}

fn string_or_expr(tokens: &[HudToken], warnings: &mut Vec<String>, source: &str) -> StrOrExpr {
    if tokens
        .iter()
        .any(|token| token.text.starts_with('%') || token.text.starts_with('#'))
        || tokens.len() > 1
    {
        StrOrExpr::Expr(parse_expr(tokens, warnings, source))
    } else {
        StrOrExpr::String(first_text(tokens))
    }
}

fn parse_line(tokens: &[HudToken], warnings: &mut Vec<String>, source: &str) -> Option<HudStmt> {
    let command_token = tokens.first()?;
    let command = command_token.text.to_ascii_lowercase();
    let values = &tokens[1..];
    let statement = match command.as_str() {
        "precache" => HudStmt::Precache(text(values)),
        "setscale" => HudStmt::SetScale(args::<1>(values, warnings, source)[0].clone()),
        "setcursor" => {
            let [x, y] = args(values, warnings, source);
            HudStmt::SetCursor(x, y)
        }
        "setcursorx" => HudStmt::SetCursorX(args::<1>(values, warnings, source)[0].clone()),
        "setcursory" => HudStmt::SetCursorY(args::<1>(values, warnings, source)[0].clone()),
        "movecursor" => {
            let [x, y] = args(values, warnings, source);
            HudStmt::MoveCursor(x, y)
        }
        "setalign" => {
            let [x, y] = args(values, warnings, source);
            HudStmt::SetAlign(x, y)
        }
        "setsize" => {
            let [x, y] = args(values, warnings, source);
            HudStmt::SetSize(x, y)
        }
        "setwidth" => HudStmt::SetWidth(args::<1>(values, warnings, source)[0].clone()),
        "setheight" => HudStmt::SetHeight(args::<1>(values, warnings, source)[0].clone()),
        "setcolor" => HudStmt::SetColor(args(values, warnings, source)),
        "setcoloralpha" => HudStmt::SetColorAlpha(args::<1>(values, warnings, source)[0].clone()),
        "setcolortoteamcolor" => {
            HudStmt::SetColorToTeamColor(args::<1>(values, warnings, source)[0].clone())
        }
        "setrotationspeed" => HudStmt::SetRotationSpeed(args(values, warnings, source)),
        "setfontfamily" => HudStmt::SetFontFamily(string_or_expr(values, warnings, source)),
        "setspecialfontfamily" => {
            HudStmt::SetSpecialFontFamily(string_or_expr(values, warnings, source))
        }
        "setfontsize" => HudStmt::SetFontSize(
            if values.len() == 1
                && !values[0].text.starts_with('%')
                && !values[0].text.starts_with('#')
                && operator(&values[0].text).is_none()
            {
                FontSizeArg::String(values[0].text.clone())
            } else {
                FontSizeArg::Expr(parse_expr(values, warnings, source))
            },
        ),
        "setfontstyle" => HudStmt::SetFontStyle(first_text(values)),
        "setcustomweaponicons" => {
            let shader = values.last().map(|v| v.text.clone()).unwrap_or_default();
            let nums = &values[..values.len().saturating_sub(1)];
            let [weapon, has_gun] = args(nums, warnings, source);
            HudStmt::SetCustomWeaponIcons {
                weapon,
                has_gun,
                shader,
            }
        }
        "resetcustomweaponicons" => HudStmt::ResetCustomWeaponIcons,
        "setcustomweaponselect" => HudStmt::SetCustomWeaponSelect(first_text(values)),
        "settouchweapondropoffset" => {
            let [x, y] = args(values, warnings, source);
            HudStmt::SetTouchWeaponDropOffset(x, y)
        }
        "drawpicbyname" => HudStmt::DrawPicByName(first_text(values)),
        "drawsubpicbyname" => {
            let name = first_text(values);
            let rest = &values[1..];
            let [s1, t1, s2, t2] = args(rest, warnings, source);
            HudStmt::DrawSubPicByName {
                name,
                s1,
                t1,
                s2,
                t2,
            }
        }
        "drawrotatedpicbyname" => {
            let name = first_text(values);
            HudStmt::DrawRotatedPicByName {
                name,
                angle: parse_expr(&values[1..], warnings, source),
            }
        }
        "drawpicbyindex" => HudStmt::DrawPicByIndex(parse_expr(values, warnings, source)),
        "drawpicbyitemindex" => HudStmt::DrawPicByItemIndex(parse_expr(values, warnings, source)),
        "drawpicbar" => {
            let name = values.last().map(|v| v.text.clone()).unwrap_or_default();
            let [val, max] = args(&values[..values.len().saturating_sub(1)], warnings, source);
            HudStmt::DrawPicBar { val, max, name }
        }
        "drawpicvar" => {
            let pattern = values.last().map(|v| v.text.clone()).unwrap_or_default();
            let nums = &values[..values.len().saturating_sub(1)];
            let [val, min, max, first_img, last_img] = args(nums, warnings, source);
            HudStmt::DrawPicVar {
                val,
                min,
                max,
                first_img,
                last_img,
                pattern,
            }
        }
        "drawbar" => {
            let [val, max] = args(values, warnings, source);
            HudStmt::DrawBar { val, max }
        }
        "drawnum" => HudStmt::DrawNum(parse_expr(values, warnings, source)),
        "drawstretchnum" => HudStmt::DrawStretchNum(parse_expr(values, warnings, source)),
        "drawstring" => HudStmt::DrawString(text(values)),
        "drawstringnum" => HudStmt::DrawStringNum(parse_expr(values, warnings, source)),
        "drawstringrepeat" => {
            let text = first_text(values);
            HudStmt::DrawStringRepeat {
                text,
                count: parse_expr(&values[1..], warnings, source),
            }
        }
        "drawstringrepeatconfigstring" => {
            let text = first_text(values);
            HudStmt::DrawStringRepeatConfigString {
                text,
                index: parse_expr(&values[1..], warnings, source),
            }
        }
        "drawstatstring" => HudStmt::DrawStatString(parse_expr(values, warnings, source)),
        "drawcleanstatstring" => HudStmt::DrawCleanStatString(parse_expr(values, warnings, source)),
        "drawitemname" => HudStmt::DrawItemName(parse_expr(values, warnings, source)),
        "drawlocationname" => HudStmt::DrawLocationName(parse_expr(values, warnings, source)),
        "drawplayername" => HudStmt::DrawPlayerName(parse_expr(values, warnings, source)),
        "drawcleanplayername" => HudStmt::DrawCleanPlayerName(parse_expr(values, warnings, source)),
        "drawclock" => HudStmt::DrawClock,
        "drawtimer" => HudStmt::DrawTimer(parse_expr(values, warnings, source)),
        "drawhelpstring" => HudStmt::DrawHelpString,
        "drawpointing" => HudStmt::DrawPointing,
        "drawteammates" => HudStmt::DrawTeamMates,
        "drawteaminfo" => HudStmt::DrawTeamInfo,
        "drawobituaries" => {
            let [internal_align, icon_size] = args(values, warnings, source);
            HudStmt::DrawObituaries {
                internal_align,
                icon_size,
            }
        }
        "drawawards" => HudStmt::DrawAwards,
        "drawcrosshair" => HudStmt::DrawCrosshair,
        "drawkeystate" => HudStmt::DrawKeyState(first_text(values)),
        "drawneticon" => HudStmt::DrawNetIcon,
        "drawchat" => {
            let shader = values.last().map(|v| v.text.clone()).unwrap_or_default();
            let [pad_x, pad_y] = args(&values[..values.len().saturating_sub(1)], warnings, source);
            HudStmt::DrawChat {
                pad_x,
                pad_y,
                shader,
            }
        }
        "drawweaponicon" => HudStmt::DrawWeaponIcon,
        "drawweaponicons" => {
            let [off_x, off_y, w, h] = args(values, warnings, source);
            HudStmt::DrawWeaponIcons { off_x, off_y, w, h }
        }
        "drawweaponweakammo" => {
            let [off_x, off_y, font_size] = args(values, warnings, source);
            HudStmt::DrawWeaponWeakAmmo {
                off_x,
                off_y,
                font_size,
            }
        }
        "drawweaponstrongammo" => {
            let [off_x, off_y, font_size] = args(values, warnings, source);
            HudStmt::DrawWeaponStrongAmmo {
                off_x,
                off_y,
                font_size,
            }
        }
        "drawweaponcross" => {
            let [ammo_offset, ammo_size] = args(values, warnings, source);
            HudStmt::DrawWeaponCross {
                ammo_offset,
                ammo_size,
            }
        }
        "drawcaptureareas" => {
            let [a, b, c] = args(values, warnings, source);
            HudStmt::DrawCaptureAreas(a, b, c)
        }
        "drawminimap" => {
            let [draw_player_names, draw_item_names] = args(values, warnings, source);
            HudStmt::DrawMiniMap {
                draw_player_names,
                draw_item_names,
            }
        }
        "drawmodelbyindex" => HudStmt::DrawModelByIndex(parse_expr(values, warnings, source)),
        "drawmodelbyname" => HudStmt::DrawModelByName {
            model: first_text(values),
            shader: values.get(1).map(|v| v.text.clone()).unwrap_or_default(),
        },
        "drawmodelbyitemindex" => {
            HudStmt::DrawModelByItemIndex(parse_expr(values, warnings, source))
        }
        "touchattack" => HudStmt::TouchAttack,
        "touchjump" => HudStmt::TouchJump,
        "touchspecial" => HudStmt::TouchSpecial,
        "touchcrouch" => HudStmt::TouchCrouch,
        "touchview" => HudStmt::TouchView,
        "touchmove" => HudStmt::TouchMove,
        "touchscores" => HudStmt::TouchScores,
        "touchquickmenu" => {
            HudStmt::TouchQuickMenu(values.first().map(|_| parse_expr(values, warnings, source)))
        }
        "touchdropitem" => HudStmt::TouchDropItem(first_text(values)),
        "touchclassaction" => HudStmt::TouchClassAction(parse_expr(values, warnings, source)),
        "if" | "ifnot" | "endif" | "include" => return None,
        _ => {
            diagnostic(
                warnings,
                source,
                command_token.line,
                &format!("unknown HUD command `{}`", command_token.text),
            );
            return None;
        }
    };
    Some(statement)
}

fn collect_assets(stmt: &HudStmt, out: &mut Vec<String>) {
    let names: Vec<&str> = match stmt {
        HudStmt::Precache(path)
        | HudStmt::SetCustomWeaponSelect(path)
        | HudStmt::DrawPicByName(path) => vec![path],
        HudStmt::SetCustomWeaponIcons { shader, .. } => vec![shader],
        HudStmt::DrawSubPicByName { name, .. } | HudStmt::DrawRotatedPicByName { name, .. } => {
            vec![name]
        }
        HudStmt::DrawPicBar { name, .. } => vec![name],
        HudStmt::DrawPicVar { pattern, .. } => vec![pattern],
        HudStmt::DrawChat { shader, .. } => vec![shader],
        HudStmt::DrawModelByName { model, shader } => vec![model, shader],
        HudStmt::If { body, .. } => {
            for child in body {
                collect_assets(child, out);
            }
            vec![]
        }
        _ => vec![],
    };
    for name in names {
        if !name.is_empty() && !out.iter().any(|existing| existing == name) {
            out.push(name.to_string());
        }
    }
}

pub(crate) fn parse_program(
    tokens: &[HudToken],
    name: String,
    source: String,
    warnings: Vec<String>,
) -> HudProgram {
    let mut lines = Vec::new();
    let mut line = Vec::new();
    for token in tokens {
        if token.kind == HudTokenKind::Newline {
            if !line.is_empty() {
                lines.push(std::mem::take(&mut line));
            }
        } else {
            line.push(token.clone());
        }
    }
    if !line.is_empty() {
        lines.push(line);
    }
    let mut index = 0;
    let mut warnings = warnings;
    let statements = parse_block(&lines, &mut index, &mut warnings, &source, false);
    let mut precached_images = Vec::new();
    for stmt in &statements {
        collect_assets(stmt, &mut precached_images);
    }
    HudProgram {
        name,
        source,
        statements,
        warnings,
        precached_images,
    }
}

fn parse_block(
    lines: &[Vec<HudToken>],
    index: &mut usize,
    warnings: &mut Vec<String>,
    source: &str,
    nested: bool,
) -> Vec<HudStmt> {
    let mut result = Vec::new();
    while *index < lines.len() {
        let line = &lines[*index];
        let command = line[0].text.to_ascii_lowercase();
        *index += 1;
        if command == "endif" {
            if nested {
                break;
            }
            continue;
        }
        if command == "if" || command == "ifnot" {
            let cond = parse_expr(&line[1..], warnings, source);
            let body = parse_block(lines, index, warnings, source, true);
            result.push(HudStmt::If {
                cond,
                negated: command == "ifnot",
                body,
            });
        } else if command != "include"
            && let Some(stmt) = parse_line(line, warnings, source)
        {
            result.push(stmt);
        }
    }
    result
}
#[cfg(test)]
mod tests {
    use super::*;
    use crate::hud::HudStatProvider;

    #[derive(Default)]
    struct Stats {
        strafe: f32,
        height: f32,
        width: f32,
        match_state: f32,
        race: f32,
    }
    impl HudStatProvider for Stats {
        fn stat(&self, stat: HudStat) -> f32 {
            match stat {
                HudStat::StrafeAngle => self.strafe,
                HudStat::VidHeight => self.height,
                HudStat::VidWidth => self.width,
                HudStat::MatchState => self.match_state,
                HudStat::Race => self.race,
                _ => 0.0,
            }
        }
    }

    fn expression(script: &str) -> (NumExpr, Vec<String>) {
        let mut program = crate::hud::parse_hud_script("test", &format!("drawNum {script}\n"));
        let expr = match program.statements.remove(0) {
            HudStmt::DrawNum(expr) => expr,
            other => panic!("{other:?}"),
        };
        (expr, program.warnings)
    }

    #[test]
    fn numeric_expressions_are_warsow_right_associative() {
        let (expr, warnings) = expression("0.03 * 4500 - %STRAFEANGLE");
        assert!(warnings.is_empty());
        assert!(
            (expr.eval(&Stats {
                strafe: 1000.0,
                ..Default::default()
            }) - 105.0)
                .abs()
                < 0.0001
        );
        let (expr, warnings) = expression("32 * 1.3333333333 * %VIDHEIGHT / %VIDWIDTH");
        assert!(warnings.is_empty());
        assert!(
            (expr.eval(&Stats {
                height: 600.0,
                width: 800.0,
                ..Default::default()
            }) - 32.0)
                .abs()
                < 0.0001
        );
        let program = crate::hud::parse_hud_script(
            "test",
            "if %MATCH_STATE == #MATCH_STATE_WARMUP && %RACE == 0\ndrawClock\nendif\n",
        );
        let HudStmt::If { cond, .. } = &program.statements[0] else {
            panic!()
        };
        assert_eq!(
            cond.eval(&Stats {
                match_state: 1.0,
                race: 0.0,
                ..Default::default()
            }),
            1.0
        );
        assert_eq!(
            cond.eval(&Stats {
                match_state: 0.0,
                race: 0.0,
                ..Default::default()
            }),
            0.0
        );
    }

    #[test]
    fn divide_by_zero_and_item_constants_are_safe() {
        let (expr, _) = expression("10 / 0");
        assert_eq!(expr.eval(&Stats::default()), 0.0);
        let program = crate::hud::parse_hud_script(
            "items",
            "setCursor #ITEM_QUAD, #ITEM_QUAD_DAMAGE\nmoveCursor #ITEM_REGEN, #ITEM_REGENERATION\nsetScale #ITEM_MEGA_HEALTH\nif %PICKUP_ITEM == ITEM_REGENERATION\nendif\n",
        );
        assert!(program.warnings.is_empty(), "{:?}", program.warnings);
        let HudStmt::SetCursor(quad, quad_damage) = &program.statements[0] else {
            panic!()
        };
        assert_eq!(
            quad.eval(&Stats::default()),
            quad_damage.eval(&Stats::default())
        );
        let HudStmt::MoveCursor(regen, regeneration) = &program.statements[1] else {
            panic!()
        };
        assert_eq!(
            regen.eval(&Stats::default()),
            regeneration.eval(&Stats::default())
        );
        let HudStmt::SetScale(mega) = &program.statements[2] else {
            panic!()
        };
        assert_eq!(mega.eval(&Stats::default()), 38.0);
    }

    #[test]
    fn nested_if_ifnot_blocks_remain_structured() {
        let program =
            crate::hud::parse_hud_script("nested", "if 1\nifnot 0\ndrawClock\nendif\nendif\n");
        assert!(program.warnings.is_empty());
        let HudStmt::If { body, .. } = &program.statements[0] else {
            panic!()
        };
        let HudStmt::If { negated, body, .. } = &body[0] else {
            panic!()
        };
        assert!(*negated);
        assert!(matches!(body[0], HudStmt::DrawClock));
    }
}
