/// Pure map-spawn policy consumed during construction and not retained in the ECS.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct MapSpawnFilter {
    /// Mode tag matched case-insensitively against entity `gametype` / `not_gametype` keys.
    pub mode_tag: String,
    /// Whether team-only entity filtering applies.
    pub team_based: bool,
    /// Maximum players per team (`0` means unlimited).
    pub max_players_in_team: i32,
    /// Whether map item pickups are instantiated.
    pub spawn_pickups: bool,
}

impl MapSpawnFilter {
    pub fn new(mode_tag: impl Into<String>, team_based: bool, spawn_pickups: bool) -> Self {
        Self {
            mode_tag: mode_tag.into(),
            team_based,
            max_players_in_team: 0,
            spawn_pickups,
        }
    }

    pub fn free_for_all() -> Self {
        Self::new("dm", false, true)
    }
}

/// Legacy game facts kept only as a temporary compatibility bridge.
#[doc(hidden)]
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Gametype {
    pub name: String,
    pub team_based: bool,
    pub max_players_in_team: i32,
    pub spawn_pickups: bool,
}

impl From<&Gametype> for MapSpawnFilter {
    fn from(gametype: &Gametype) -> Self {
        Self {
            mode_tag: gametype.name.clone(),
            team_based: gametype.team_based,
            max_players_in_team: gametype.max_players_in_team,
            spawn_pickups: gametype.spawn_pickups,
        }
    }
}

impl Gametype {
    pub fn freeplay() -> Self {
        Self {
            name: "freeplay".into(),
            team_based: true,
            max_players_in_team: 0,
            spawn_pickups: true,
        }
    }
    pub fn free_for_all() -> Self {
        Self {
            name: "dm".into(),
            team_based: false,
            max_players_in_team: 0,
            spawn_pickups: true,
        }
    }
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
    fn filter_defaults_to_generic_free_for_all() {
        let filter = MapSpawnFilter::free_for_all();
        assert_eq!(filter.mode_tag, "dm");
        assert!(!filter.team_based);
        assert_eq!(filter.max_players_in_team, 0);
        assert!(filter.spawn_pickups);
    }

    #[test]
    fn legacy_mode_converts_to_transient_filter() {
        let filter = MapSpawnFilter::from(&Gametype::bomb());
        assert_eq!(filter.mode_tag, "bomb");
        assert!(filter.team_based);
        assert_eq!(filter.max_players_in_team, 5);
        assert!(!filter.spawn_pickups);
    }
}
