use crate::hud::HudStat;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BinOp {
    Add,
    Sub,
    Mul,
    Div,
    BitAnd,
    BitOr,
    BitXor,
    Eq,
    Ne,
    Gt,
    Ge,
    Lt,
    Le,
    And,
    Or,
}

#[derive(Debug, Clone, PartialEq)]
pub enum NumExpr {
    Literal(f32),
    Stat(HudStat),
    Constant(f32),
    Binary(BinOp, Box<NumExpr>, Box<NumExpr>),
}

#[derive(Debug, Clone, PartialEq)]
pub enum StrOrExpr {
    String(String),
    Expr(NumExpr),
}

#[derive(Debug, Clone, PartialEq)]
pub enum FontSizeArg {
    Expr(NumExpr),
    String(String),
}

#[derive(Debug, Clone, PartialEq)]
pub enum HudStmt {
    If {
        cond: NumExpr,
        negated: bool,
        body: Vec<HudStmt>,
    },
    Precache(String),
    SetScale(NumExpr),
    SetCursor(NumExpr, NumExpr),
    SetCursorX(NumExpr),
    SetCursorY(NumExpr),
    MoveCursor(NumExpr, NumExpr),
    SetAlign(NumExpr, NumExpr),
    SetSize(NumExpr, NumExpr),
    SetWidth(NumExpr),
    SetHeight(NumExpr),
    SetColor([NumExpr; 4]),
    SetColorAlpha(NumExpr),
    SetColorToTeamColor(NumExpr),
    SetRotationSpeed([NumExpr; 3]),
    SetFontFamily(StrOrExpr),
    SetSpecialFontFamily(StrOrExpr),
    SetFontSize(FontSizeArg),
    SetFontStyle(String),
    SetCustomWeaponIcons {
        weapon: NumExpr,
        has_gun: NumExpr,
        shader: String,
    },
    ResetCustomWeaponIcons,
    SetCustomWeaponSelect(String),
    SetTouchWeaponDropOffset(NumExpr, NumExpr),
    DrawPicByName(String),
    DrawSubPicByName {
        name: String,
        s1: NumExpr,
        t1: NumExpr,
        s2: NumExpr,
        t2: NumExpr,
    },
    DrawRotatedPicByName {
        name: String,
        angle: NumExpr,
    },
    DrawPicByIndex(NumExpr),
    DrawPicByItemIndex(NumExpr),
    DrawPicBar {
        val: NumExpr,
        max: NumExpr,
        name: String,
    },
    DrawPicVar {
        val: NumExpr,
        min: NumExpr,
        max: NumExpr,
        first_img: NumExpr,
        last_img: NumExpr,
        pattern: String,
    },
    DrawBar {
        val: NumExpr,
        max: NumExpr,
    },
    DrawNum(NumExpr),
    DrawStretchNum(NumExpr),
    DrawString(String),
    DrawStringNum(NumExpr),
    DrawStringRepeat {
        text: String,
        count: NumExpr,
    },
    DrawStringRepeatConfigString {
        text: String,
        index: NumExpr,
    },
    DrawStatString(NumExpr),
    DrawCleanStatString(NumExpr),
    DrawItemName(NumExpr),
    DrawLocationName(NumExpr),
    DrawPlayerName(NumExpr),
    DrawCleanPlayerName(NumExpr),
    DrawClock,
    DrawTimer(NumExpr),
    DrawHelpString,
    DrawPointing,
    DrawTeamMates,
    DrawTeamInfo,
    DrawObituaries {
        internal_align: NumExpr,
        icon_size: NumExpr,
    },
    DrawAwards,
    DrawCrosshair,
    DrawKeyState(String),
    DrawNetIcon,
    DrawChat {
        pad_x: NumExpr,
        pad_y: NumExpr,
        shader: String,
    },
    DrawWeaponIcon,
    DrawWeaponIcons {
        off_x: NumExpr,
        off_y: NumExpr,
        w: NumExpr,
        h: NumExpr,
    },
    DrawWeaponWeakAmmo {
        off_x: NumExpr,
        off_y: NumExpr,
        font_size: NumExpr,
    },
    DrawWeaponStrongAmmo {
        off_x: NumExpr,
        off_y: NumExpr,
        font_size: NumExpr,
    },
    DrawWeaponCross {
        ammo_offset: NumExpr,
        ammo_size: NumExpr,
    },
    DrawCaptureAreas(NumExpr, NumExpr, NumExpr),
    DrawMiniMap {
        draw_player_names: NumExpr,
        draw_item_names: NumExpr,
    },
    DrawModelByIndex(NumExpr),
    DrawModelByName {
        model: String,
        shader: String,
    },
    DrawModelByItemIndex(NumExpr),
    TouchAttack,
    TouchJump,
    TouchSpecial,
    TouchCrouch,
    TouchView,
    TouchMove,
    TouchScores,
    TouchQuickMenu(Option<NumExpr>),
    TouchDropItem(String),
    TouchClassAction(NumExpr),
}

#[derive(Debug, Clone, Default, PartialEq)]
pub struct HudProgram {
    pub name: String,
    pub source: String,
    pub statements: Vec<HudStmt>,
    pub warnings: Vec<String>,
    pub precached_images: Vec<String>,
}
