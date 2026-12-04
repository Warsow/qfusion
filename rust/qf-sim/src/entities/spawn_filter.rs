//! Transient, game-agnostic policy for selecting map entities at spawn time.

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
    /// Creates a filter with no per-team capacity limit.
    pub fn new(mode_tag: impl Into<String>, team_based: bool, spawn_pickups: bool) -> Self {
        Self {
            mode_tag: mode_tag.into(),
            team_based,
            max_players_in_team: 0,
            spawn_pickups,
        }
    }

    /// The generic non-team deathmatch policy, including map pickups.
    pub fn free_for_all() -> Self {
        Self::new("dm", false, true)
    }
}

#[cfg(test)]
mod tests {
    use super::MapSpawnFilter;

    #[test]
    fn free_for_all_uses_generic_dm_policy_and_spawns_pickups() {
        assert_eq!(
            MapSpawnFilter::free_for_all(),
            MapSpawnFilter {
                mode_tag: "dm".into(),
                team_based: false,
                max_players_in_team: 0,
                spawn_pickups: true,
            }
        );
    }

    #[test]
    fn new_filter_defaults_team_capacity_to_unlimited() {
        assert_eq!(
            MapSpawnFilter::new("custom", true, false),
            MapSpawnFilter {
                mode_tag: "custom".into(),
                team_based: true,
                max_players_in_team: 0,
                spawn_pickups: false,
            }
        );
    }
}
