#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Loadout {
    pub primary: [&'static str; 2],
    pub secondary: &'static str,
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
    pub const PRIMARY_PAIRS: [[&'static str; 2]; 3] = [["rl", "lg"], ["rl", "eb"], ["lg", "eb"]];
    pub const SECONDARIES: [&'static str; 5] = ["pg", "rg", "mg", "gl", "gb"];

    pub fn primary_args(pair: [&str; 2]) -> Option<String> {
        (pair[0] != pair[1]
            && pair
                .iter()
                .all(|weapon| ["rl", "lg", "eb"].contains(weapon)))
        .then(|| format!("{} {}", pair[0], pair[1]))
    }

    pub fn primary_pairs() -> &'static [[&'static str; 2]; 3] {
        &Self::PRIMARY_PAIRS
    }

    pub fn is_valid_secondary(weapon: &str) -> bool {
        Self::SECONDARIES.contains(&weapon)
    }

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
        assert_eq!(Loadout::primary_args(["rl", "rl"]), None);
        assert!(!Loadout::is_valid_secondary("rl"));
        assert_eq!(Loadout::PRIMARY_PAIRS.len(), 3);
        assert_eq!(Loadout::default().primary_label(), "RL EB");
    }
}
