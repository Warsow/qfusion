/// Gametype facts `G_CanSpawnEntity` filters entities by.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Gametype {
    /// Matched case-insensitively against `gametype` / `not_gametype` lists.
    pub name: String,
    /// Whether entities and objective systems use team-based rules.
    pub team_based: bool,
    /// Maximum players per team; zero means no fixed team limit.
    pub max_players_in_team: i32,
    /// Whether normal pickup spawning is enabled for this gametype.
    pub spawn_pickups: bool,
}

impl Gametype {
    /// Creates a team-based freeplay configuration with unlimited team size.
    ///
    /// It enables normal pickup spawning and selects the `"freeplay"` gametype name.
    pub fn freeplay() -> Self {
        Self {
            name: "freeplay".into(),
            team_based: true,
            max_players_in_team: 0,
            spawn_pickups: true,
        }
    }

    /// Creates a non-team free-for-all configuration that spawns pickups.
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn freeplay_uses_team_based_unlimited_players_and_pickups() {
        let gametype = Gametype::freeplay();
        assert_eq!(gametype.name, "freeplay");
        assert!(gametype.team_based);
        assert_eq!(gametype.max_players_in_team, 0);
        assert!(gametype.spawn_pickups);
    }
}
