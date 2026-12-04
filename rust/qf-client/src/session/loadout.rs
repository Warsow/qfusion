//! Bomb loadout choices and the script arguments used to synchronize them.
//!
//! The primary loadout is one of three two-weapon combinations. Weapon order is meaningful
//! and is preserved because the Bomb script selects the first weapon first.
//! The secondary is a single weapon name. These values are mirrored between the
//! local UI, this [`crate::session::Loadout`] value, and the game-host bomb script.

/// Player-selected Bomb primary weapons, secondary weapon, and carrier preference.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Loadout {
    /// The selected pair of primary weapon names.
    ///
    /// Supported pairs are exposed by [`crate::session::Loadout::PRIMARY_PAIRS`]. The strings
    /// use script names and are not display labels.
    pub primary: [&'static str; 2],
    /// The selected secondary weapon name.
    ///
    /// This should be one of [`crate::session::Loadout::SECONDARIES`]. Script names include
    /// `"pg"`, `"rg"`, `"mg"`, `"gl"`, and `"gb"`.
    pub secondary: &'static str,
    /// Whether the player prefers to carry the bomb.
    pub carrier_pref: bool,
}

impl Default for Loadout {
    fn default() -> Self {
        Self {
            primary: ["rl", "eb"],
            secondary: "pg",
            carrier_pref: true,
        }
    }
}

impl Loadout {
    /// Primary weapon combinations exposed by the loadout menu.
    ///
    /// Each pair contains distinct `"rl"`, `"lg"`, or `"eb"` script names. The order in a
    /// selected loadout remains meaningful and is preserved by `primary_args`.
    pub const PRIMARY_PAIRS: [[&'static str; 2]; 3] = [["rl", "lg"], ["rl", "eb"], ["lg", "eb"]];
    /// Valid secondary weapon names accepted by the bomb script.
    pub const SECONDARIES: [&'static str; 5] = ["pg", "rg", "mg", "gl", "gb"];

    /// Formats a primary pair as the argument string for the `"primary"` command.
    ///
    /// The pair must contain two distinct supported weapon names. The returned
    /// string preserves their supplied order, such as `"lg rl"`.
    /// Invalid or repeated names return [`None`] and are not sent by
    /// [`LocalGameSession::set_primary`](crate::session::LocalGameSession::set_primary).
    ///
    /// # Example
    ///
    /// ```rust
    /// use qf_client::session::Loadout;
    ///
    /// assert_eq!(Loadout::primary_args(["rl", "eb"]).as_deref(), Some("rl eb"));
    /// assert_eq!(Loadout::primary_args(["rl", "rl"]), None);
    /// assert_eq!(Loadout::primary_args(["pg", "eb"]), None);
    /// ```
    pub fn primary_args(pair: [&str; 2]) -> Option<String> {
        (pair[0] != pair[1]
            && pair
                .iter()
                .all(|weapon| ["rl", "lg", "eb"].contains(weapon)))
        .then(|| format!("{} {}", pair[0], pair[1]))
    }

    /// Returns the static array of supported primary pairs.
    pub fn primary_pairs() -> &'static [[&'static str; 2]; 3] {
        &Self::PRIMARY_PAIRS
    }

    /// Compares two primary pairs without regard to weapon order.
    pub fn primary_pairs_match(left: [&str; 2], right: [&str; 2]) -> bool {
        (left[0] == right[0] && left[1] == right[1]) || (left[0] == right[1] && left[1] == right[0])
    }

    /// Reports whether `weapon` is an accepted secondary script name.
    ///
    /// Names are matched exactly; `"RL"` and similar display strings are not
    /// accepted.
    pub fn is_valid_secondary(weapon: &str) -> bool {
        Self::SECONDARIES.contains(&weapon)
    }

    /// Returns the primary pair as an upper-case display label.
    ///
    /// For example, `["rl", "eb"]` becomes `"RL EB"`.
    pub fn primary_label(&self) -> String {
        format!("{} {}", self.primary[0], self.primary[1]).to_uppercase()
    }
}

#[cfg(test)]
mod tests {
    use super::Loadout;

    #[test]
    fn loadout_rules_match_script() {
        assert_eq!(
            Loadout::primary_args(["rl", "eb"]).as_deref(),
            Some("rl eb")
        );
        assert_eq!(
            Loadout::primary_args(["lg", "rl"]).as_deref(),
            Some("lg rl")
        );
        assert_eq!(Loadout::primary_args(["rl", "rl"]), None);
        assert!(!Loadout::is_valid_secondary("rl"));
        assert!(Loadout::primary_pairs_match(["lg", "rl"], ["rl", "lg"]));
        assert!(!Loadout::primary_pairs_match(["lg", "rl"], ["rl", "eb"]));
        assert_eq!(Loadout::PRIMARY_PAIRS.len(), 3);
        assert_eq!(Loadout::default().primary_label(), "RL EB");
    }
}
