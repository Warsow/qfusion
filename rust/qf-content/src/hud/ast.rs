//! Data types for the structured HUD language AST.
//!
//! The parser normally produces these values through
//! [`crate::hud::parse_hud_script`] or [`crate::hud::load_hud_script`].  Numeric
//! leaves remain unevaluated until [`crate::hud::NumExpr::eval`] is called with a
//! [`crate::hud::HudStatProvider`].  Conditional statements contain nested
//! [`crate::hud::HudStmt`] vectors, while asset-bearing statements can contribute names to
//! [`crate::hud::HudProgram::precached_images`].

use crate::hud::HudStat;

/// A binary operator in a parsed HUD numeric expression.
///
/// Arithmetic and bitwise operators operate on `f32` values; the implementation
/// converts values to `i32` only for the bitwise operators.  Comparison and
/// logical operators evaluate to `1.0` for true and `0.0` for false.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    /// Numeric addition, `left + right`.
    Add,
    /// Numeric subtraction, `left - right`.
    Sub,
    /// Numeric multiplication, `left * right`.
    Mul,
    /// Numeric division, `left / right`.  Evaluation produces `0.0` when the
    /// right operand is zero.
    Div,
    /// Bitwise integer AND after the operands are converted to `i32`.
    BitAnd,
    /// Bitwise integer OR after the operands are converted to `i32`.
    BitOr,
    /// Bitwise integer XOR after the operands are converted to `i32`.
    BitXor,
    /// Numeric equality, `left == right`.
    Eq,
    /// Numeric inequality, `left != right`.
    Ne,
    /// Strict greater-than comparison, `left > right`.
    Gt,
    /// Greater-than-or-equal comparison, `left >= right`.
    Ge,
    /// Strict less-than comparison, `left < right`.
    Lt,
    /// Less-than-or-equal comparison, `left <= right`.
    Le,
    /// Logical AND: true when both operands are non-zero.
    And,
    /// Logical OR: true when either operand is non-zero.
    Or,
}

/// A numeric expression in the HUD AST.
///
/// Expressions are immutable Rust values created by the parser and evaluated
/// later against a [`HudStatProvider`](crate::hud::HudStatProvider).  Binary
/// expressions form a right-associated tree because [`crate::hud::parser`] is
/// intentionally implemented as a right-associative expression parser.
#[derive(Debug, Clone, PartialEq)]
pub enum NumExpr {
    /// A parsed floating-point literal.
    Literal(f32),
    /// A named HUD runtime value, written in scripts as `%NAME`.
    Stat(HudStat),
    /// A resolved named numeric constant, written in scripts as `#NAME` or
    /// accepted as an item constant such as `ITEM_REGENERATION`.
    Constant(f32),
    /// A binary operation with its left and right operand subexpressions.
    Binary(BinOp, Box<NumExpr>, Box<NumExpr>),
}

/// A font-family or similar string-valued AST node that may instead reference
/// a numeric expression.
#[derive(Debug, Clone, PartialEq)]
pub enum StrOrExpr {
    /// An ordinary literal string.
    String(String),
    /// A numeric expression used by the executor to look up a config string.
    Expr(NumExpr),
}

/// The parsed argument to `setFontSize`.
#[derive(Debug, Clone, PartialEq)]
pub enum FontSizeArg {
    /// A numeric expression whose result becomes the font size.
    Expr(NumExpr),
    /// A symbolic font-size name or numeric string, such as a console-font
    /// preset, retained for the executor to interpret.
    String(String),
}

/// A top-level or nested HUD statement.
///
/// Statement variants correspond to HUD commands.  Numeric arguments are stored
/// as [`crate::hud::NumExpr`] nodes and are therefore evaluated with the current
/// [`HudStatProvider`](crate::hud::HudStatProvider) only when the program is
/// executed.  String-valued arguments have already undergone lexer text
/// assembly; include directives and ordinary control markers are not retained
/// as statements.
#[derive(Debug, Clone, PartialEq)]
pub enum HudStmt {
    /// Executes `body` when `cond` is non-zero.  `negated` is true for `ifnot`.
    If {
        /// The numeric condition selected by the `if` or `ifnot` command.
        cond: NumExpr,
        /// Whether to negate the condition.
        negated: bool,
        /// Statements contained by this conditional block.
        body: Vec<HudStmt>,
    },
    /// Registers the textual asset path for the program's precached-image list.
    /// The parser collects this value, while the current executor accepts the
    /// statement without a separate runtime draw operation.
    Precache(String),
    /// Sets the HUD scale mode.
    SetScale(NumExpr),
    /// Sets the cursor X and Y coordinates.
    SetCursor(NumExpr, NumExpr),
    /// Sets only the cursor X coordinate.
    SetCursorX(NumExpr),
    /// Sets only the cursor Y coordinate.
    SetCursorY(NumExpr),
    /// Adds X and Y offsets to the current cursor position.
    MoveCursor(NumExpr, NumExpr),
    /// Sets horizontal and vertical alignment.
    SetAlign(NumExpr, NumExpr),
    /// Sets the box width and height.
    SetSize(NumExpr, NumExpr),
    /// Sets only the box width.
    SetWidth(NumExpr),
    /// Sets only the box height.
    SetHeight(NumExpr),
    /// Sets the RGBA color channels, in `[red, green, blue, alpha]` order.
    SetColor([NumExpr; 4]),
    /// Changes only the current color's alpha channel.
    SetColorAlpha(NumExpr),
    /// Changes the current color to the selected team's color.
    SetColorToTeamColor(NumExpr),
    /// Sets the three-component X/Y/Z rotation-speed vector.
    SetRotationSpeed([NumExpr; 3]),
    /// Sets the normal font family.  A string is a literal family name; an
    /// expression indexes a config string.
    SetFontFamily(StrOrExpr),
    /// Sets the special font family.  A string is a literal family name; an
    /// expression indexes a config string.
    SetSpecialFontFamily(StrOrExpr),
    /// Sets the font size from a numeric expression or named/string preset.
    SetFontSize(FontSizeArg),
    /// Sets the font style using the first text word.
    SetFontStyle(String),
    /// Overrides gun and no-gun icons for a weapon slot.
    SetCustomWeaponIcons {
        /// Weapon-slot expression, one-based in the executor.
        weapon: NumExpr,
        /// Non-zero selects the gun icon; zero selects the no-gun icon.
        has_gun: NumExpr,
        /// Shader name used for the selected icon.
        shader: String,
    },
    /// Removes all custom weapon-icon overrides.
    ResetCustomWeaponIcons,
    /// Sets the custom shader used to mark the selected weapon.
    SetCustomWeaponSelect(String),
    /// Sets the X and Y offsets used for touch weapon-drop controls.
    SetTouchWeaponDropOffset(NumExpr, NumExpr),
    /// Draws a picture by shader name.
    DrawPicByName(String),
    /// Draws a sub-rectangle of a picture by shader name.
    DrawSubPicByName {
        /// Shader name for the picture.
        name: String,
        /// First texture coordinate along S.
        s1: NumExpr,
        /// First texture coordinate along T.
        t1: NumExpr,
        /// Second texture coordinate along S.
        s2: NumExpr,
        /// Second texture coordinate along T.
        t2: NumExpr,
    },
    /// Draws a named picture rotated by an angle.
    DrawRotatedPicByName {
        /// Shader name for the picture.
        name: String,
        /// Rotation angle expression.
        angle: NumExpr,
    },
    /// Draws a virtual image selected by numeric image index.
    DrawPicByIndex(NumExpr),
    /// Draws the icon belonging to an item tag.
    DrawPicByItemIndex(NumExpr),
    /// Draws a picture bar for a value against a maximum.
    DrawPicBar {
        /// Current bar value.
        val: NumExpr,
        /// Maximum bar value.
        max: NumExpr,
        /// Shader name used for the picture bar.
        name: String,
    },
    /// Selects and draws an image from a numeric range and `##` name pattern.
    DrawPicVar {
        /// Value used to select the image.
        val: NumExpr,
        /// Minimum value for the selection range.
        min: NumExpr,
        /// Maximum value for the selection range.
        max: NumExpr,
        /// Image number at the minimum of the range.
        first_img: NumExpr,
        /// Image number at the maximum of the range.
        last_img: NumExpr,
        /// Name pattern in which `##` is replaced by the selected image number.
        pattern: String,
    },
    /// Draws a filled numerical bar.
    DrawBar {
        /// Current bar value.
        val: NumExpr,
        /// Maximum bar value.
        max: NumExpr,
    },
    /// Draws a small-numbers image for an integer numeric value.
    DrawNum(NumExpr),
    /// Draws a stretched small-numbers image for an integer numeric value.
    DrawStretchNum(NumExpr),
    /// Draws a literal text string assembled by the lexer/parser.
    DrawString(String),
    /// Formats and draws a numeric value as text.
    DrawStringNum(NumExpr),
    /// Draws a literal string repeated by a numeric count.
    DrawStringRepeat {
        /// Text fragment to repeat.
        text: String,
        /// Numeric expression whose evaluated, integer count controls
        /// repetition; a negative result is treated as zero.
        count: NumExpr,
    },
    /// Draws a literal string repeated by the numeric value of a config string.
    DrawStringRepeatConfigString {
        /// Text fragment to repeat.
        text: String,
        /// Config-string index expression.
        index: NumExpr,
    },
    /// Draws a config string while preserving any embedded color tokens.
    DrawStatString(NumExpr),
    /// Draws a config string after removing embedded color tokens.
    DrawCleanStatString(NumExpr),
    /// Draws the display name of an item selected by tag.
    DrawItemName(NumExpr),
    /// Draws a location name obtained from a config string.
    DrawLocationName(NumExpr),
    /// Draws a player's name, preserving embedded color tokens.
    DrawPlayerName(NumExpr),
    /// Draws a player's name after removing embedded color tokens.
    DrawCleanPlayerName(NumExpr),
    /// Draws the match clock in the current HUD style.
    DrawClock,
    /// Draws tenths-of-a-second timer text from a numeric value; negative
    /// values suppress the timer.
    DrawTimer(NumExpr),
    /// Draws the environment-provided help text.
    DrawHelpString,
    /// Draws the pointing-player text when pointing UI is enabled.
    DrawPointing,
    /// Draws team locations and teammates when HUD state permits.
    DrawTeamMates,
    /// Draws the environment-provided team-information text.
    DrawTeamInfo,
    /// Draws obituaries with internal alignment and weapon-icon sizing.
    DrawObituaries {
        /// Horizontal alignment used within each obituary row.
        internal_align: NumExpr,
        /// Weapon-icon size expression.
        icon_size: NumExpr,
    },
    /// Draws the latest award when awards are visible.
    DrawAwards,
    /// Draws the crosshair unless it is explicitly hidden.
    DrawCrosshair,
    /// Draws the state icon for a named key action.
    DrawKeyState(String),
    /// Draws the network-status icon if one is available.
    DrawNetIcon,
    /// Draws an optional background picture and the current chat text.
    DrawChat {
        /// Horizontal offset applied before drawing chat text.
        pad_x: NumExpr,
        /// Vertical offset applied before drawing chat text.
        pad_y: NumExpr,
        /// Shader name used for the chat background.
        shader: String,
    },
    /// Draws the currently selected active weapon icon.
    DrawWeaponIcon,
    /// Draws the available weapon-icon strip.
    DrawWeaponIcons {
        /// Horizontal offset between weapon slots.
        off_x: NumExpr,
        /// Vertical offset between weapon slots.
        off_y: NumExpr,
        /// Weapon icon width.
        w: NumExpr,
        /// Weapon icon height.
        h: NumExpr,
    },
    /// Draws weak ammo numbers for eligible weapon slots.
    DrawWeaponWeakAmmo {
        /// Horizontal offset between weapon slots.
        off_x: NumExpr,
        /// Vertical offset between weapon slots.
        off_y: NumExpr,
        /// Small-number font size.
        font_size: NumExpr,
    },
    /// Draws strong/current ammo numbers for eligible weapon slots.
    DrawWeaponStrongAmmo {
        /// Horizontal offset between weapon slots.
        off_x: NumExpr,
        /// Vertical offset between weapon slots.
        off_y: NumExpr,
        /// Small-number font size.
        font_size: NumExpr,
    },
    /// Draws the timed weapon-cross indicator.
    DrawWeaponCross {
        /// Offset from the center for each cross part.
        ammo_offset: NumExpr,
        /// Size of the cross indicator's ammo segments.
        ammo_size: NumExpr,
    },
    /// Draws the `image_alpha` and `image_beta` capture-area pictures.  The
    /// three numeric arguments are the X origin, Y origin, and spacing/size.
    DrawCaptureAreas(NumExpr, NumExpr, NumExpr),
    /// Draws the mini-map with separately controlled player and item names.
    DrawMiniMap {
        /// Non-zero enables player-name labels.
        draw_player_names: NumExpr,
        /// Non-zero enables item-name labels.
        draw_item_names: NumExpr,
    },
    /// Draws the model associated with the evaluated item tag.
    DrawModelByIndex(NumExpr),
    /// Draws named models with an optional shader override.
    DrawModelByName {
        /// Model name.  The parser retains only the first text word.
        model: String,
        /// Optional shader override from the second text word.
        shader: String,
    },
    /// Draws the model associated with an item tag.
    DrawModelByItemIndex(NumExpr),
    /// Parsed touch attack command.  The current executor accepts this variant
    /// but performs no runtime draw operation.
    TouchAttack,
    /// Parsed touch jump command.  The current executor accepts this variant
    /// but performs no runtime draw operation.
    TouchJump,
    /// Parsed touch special command.  The current executor accepts this variant
    /// but performs no runtime draw operation.
    TouchSpecial,
    /// Parsed touch crouch command.  The current executor accepts this variant
    /// but performs no runtime draw operation.
    TouchCrouch,
    /// Parsed touch view command.  The current executor accepts this variant
    /// but performs no runtime draw operation.
    TouchView,
    /// Parsed touch movement command.  The current executor accepts this variant
    /// but performs no runtime draw operation.
    TouchMove,
    /// Parsed touch scores command.  The current executor accepts this variant
    /// but performs no runtime draw operation.
    TouchScores,
    /// Parsed touch quick-menu command.  The optional expression is present only
    /// when the command has an argument; the current executor performs no draw.
    TouchQuickMenu(Option<NumExpr>),
    /// Parsed touch drop-item command naming the item; the current executor
    /// performs no runtime draw operation.
    TouchDropItem(String),
    /// Parsed touch class-action command selected by an expression; the current
    /// executor performs no runtime draw operation.
    TouchClassAction(NumExpr),
}

/// The parsed, normalized result of one HUD script.
///
/// A program is a structured representation rather than executable code:
/// numeric expressions remain unevaluated until a runtime provider supplies
/// values.  Parsing never panics on an unknown command or malformed numeric
/// argument; it records a warning where coordinates are available and inserts
/// a safe fallback such as `0.0` or an omitted statement.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct HudProgram {
    /// Script stem supplied by the loader or caller, without a `huds/` prefix
    /// or `.hud` suffix when `load_hud_script` performs the normalization.
    pub name: String,
    /// Source label used by parser warnings.  It is the normalized VFS path for
    /// [`load_hud_script`](crate::hud::load_hud_script) and the caller-provided
    /// name for [`parse_hud_script`](crate::hud::parse_hud_script).
    pub source: String,
    /// Top-level statements in source order.  `if`/`ifnot` bodies are nested
    /// in this vector through [`crate::hud::HudStmt::If`].
    pub statements: Vec<HudStmt>,
    /// Non-fatal parse and preprocessing diagnostics.  Entries include include
    /// warnings and parser diagnostics formatted with source coordinates.
    pub warnings: Vec<String>,
    /// Deduplicated asset names collected from statement and precache fields.
    /// Collection is deliberately a convenience list; it does not prove that
    /// every executor consumer will use or find every asset.
    pub precached_images: Vec<String>,
}
