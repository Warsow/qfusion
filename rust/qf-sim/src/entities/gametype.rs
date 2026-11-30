/// Gametype facts `G_CanSpawnEntity` filters entities by.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Gametype {
    /// Matched case-insensitively against `gametype` / `not_gametype` lists.
    pub name: String,
    pub team_based: bool,
    pub max_players_in_team: i32,
    pub spawn_pickups: bool,
}

impl Gametype {
    pub fn free_for_all() -> Self {
        Self {
            name: "dm".into(),
            team_based: false,
            max_players_in_team: 0,
            spawn_pickups: true,
        }
    }

    /// Bomb and Defuse: team based, several players per team.
    pub fn bomb() -> Self {
        Self {
            name: "bomb".into(),
            team_based: true,
            max_players_in_team: 5,
            spawn_pickups: false,
        }
    }
}
