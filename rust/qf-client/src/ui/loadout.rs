//! Bomb and Defuse loadout menus.

use super::menu::{Menu, MenuItem, UiAction};
use crate::command::LoadoutMenuId;
use crate::session::Loadout;

pub fn loadout_menu(loadout: &Loadout, id: LoadoutMenuId) -> Menu {
    match id {
        LoadoutMenuId::Loadout => Menu::new(
            "LOADOUT",
            vec![
                MenuItem {
                    label: format!("PRIMARY {}", loadout.primary_label()),
                    action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Primary),
                },
                MenuItem {
                    label: format!("SECONDARY {}", loadout.secondary.to_uppercase()),
                    action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Secondary),
                },
            ],
        ),
        LoadoutMenuId::Primary => Menu::new(
            "PRIMARY",
            Loadout::primary_pairs()
                .iter()
                .map(|pair| MenuItem {
                    label: format!(
                        "{}{} {}",
                        if *pair == loadout.primary { "> " } else { "" },
                        pair[0].to_uppercase(),
                        pair[1].to_uppercase()
                    ),
                    action: UiAction::SetPrimary(*pair),
                })
                .collect(),
        ),
        LoadoutMenuId::Secondary => Menu::new(
            "SECONDARY",
            Loadout::SECONDARIES
                .iter()
                .map(|weapon| MenuItem {
                    label: format!(
                        "{}{}",
                        if *weapon == loadout.secondary {
                            "> "
                        } else {
                            ""
                        },
                        weapon.to_uppercase()
                    ),
                    action: UiAction::SetSecondary(weapon),
                })
                .collect(),
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn loadout_menus_mark_current_selection() {
        let loadout = Loadout::default();
        let primary = loadout_menu(&loadout, LoadoutMenuId::Primary);
        assert_eq!(
            primary
                .items()
                .iter()
                .map(|item| item.label.as_str())
                .collect::<Vec<_>>(),
            ["RL LG", "> RL EB", "LG EB"]
        );
        let secondary = loadout_menu(&loadout, LoadoutMenuId::Secondary);
        assert_eq!(secondary.items()[0].label, "> PG");
        assert_eq!(secondary.items().len(), Loadout::SECONDARIES.len());
        let root = loadout_menu(&loadout, LoadoutMenuId::Loadout);
        assert_eq!(root.items()[0].label, "PRIMARY RL EB");
    }
}
