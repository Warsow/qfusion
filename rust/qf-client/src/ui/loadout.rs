//! Bomb and Defuse loadout menus.
//!
//! [`crate::ui::loadout::loadout_menu`] constructs the root loadout page or one of its primary/secondary submenus.
//! Current selections are marked with `> `, and every submenu includes a Back row that returns
//! to the loadout root.
//!
//! # Example
//!
//! ```
//! use qf_client::command::LoadoutMenuId;
//! use qf_client::session::Loadout;
//! use qf_client::ui::loadout::loadout_menu;
//!
//! let loadout = Loadout::default();
//! let root = loadout_menu(&loadout, LoadoutMenuId::Loadout);
//! assert!(root.items().iter().any(|item| item.label.starts_with("PRIMARY ")));
//! assert_eq!(root.back_action, qf_client::command::ClientCommand::BackToPause);
//! ```

use super::menu::{Menu, MenuItem, UiAction};
use crate::command::LoadoutMenuId;
use crate::session::Loadout;

/// Build the root, primary-pair, or secondary loadout menu for `loadout`.
///
/// The root menu shows current primary/secondary labels and carrier preference, and emits
/// submenu or carrier-preference actions.  The primary and secondary menus list all choices
/// from [`crate::session::Loadout::primary_pairs`] and [`crate::session::Loadout::SECONDARIES`], mark the current choice with
/// `> `, and add a Back row.  The returned menu is closed until the UI manager opens it.
pub fn loadout_menu(loadout: &Loadout, id: LoadoutMenuId) -> Menu {
    match id {
        LoadoutMenuId::Loadout => {
            let mut menu = Menu::new(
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
                    MenuItem {
                        label: format!(
                            "CARRIER PREF: {}",
                            if loadout.carrier_pref { "ON" } else { "OFF" }
                        ),
                        action: UiAction::SetCarrierPref(!loadout.carrier_pref),
                    },
                    MenuItem {
                        label: "BACK".into(),
                        action: UiAction::BackToPause,
                    },
                ],
            );
            menu.back_action = UiAction::BackToPause;
            menu
        }
        LoadoutMenuId::Primary => {
            let mut items: Vec<MenuItem> = Loadout::primary_pairs()
                .iter()
                .map(|pair| MenuItem {
                    label: format!(
                        "{}{} {}",
                        if Loadout::primary_pairs_match(*pair, loadout.primary) {
                            "> "
                        } else {
                            ""
                        },
                        pair[0].to_uppercase(),
                        pair[1].to_uppercase()
                    ),
                    action: UiAction::SetPrimary(*pair),
                })
                .collect();
            items.push(MenuItem {
                label: "BACK".into(),
                action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout),
            });
            let mut menu = Menu::new("PRIMARY", items);
            menu.back_action = UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout);
            menu
        }
        LoadoutMenuId::Secondary => {
            let mut items: Vec<MenuItem> = Loadout::SECONDARIES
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
                .collect();
            items.push(MenuItem {
                label: "BACK".into(),
                action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout),
            });
            let mut menu = Menu::new("SECONDARY", items);
            menu.back_action = UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout);
            menu
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn loadout_menus_mark_current_selection() {
        let loadout = Loadout::default();
        let mut primary = loadout_menu(&loadout, LoadoutMenuId::Primary);
        assert_eq!(
            primary
                .items()
                .iter()
                .map(|item| item.label.as_str())
                .collect::<Vec<_>>(),
            ["RL LG", "> RL EB", "LG EB", "BACK"]
        );
        let mut secondary = loadout_menu(&loadout, LoadoutMenuId::Secondary);
        assert_eq!(secondary.items()[0].label, "> PG");
        assert_eq!(secondary.items().len(), Loadout::SECONDARIES.len() + 1);
        let root = loadout_menu(&loadout, LoadoutMenuId::Loadout);
        primary.open();
        secondary.open();
        assert_eq!(root.items()[0].label, "PRIMARY RL EB");
        assert!(
            root.items()
                .iter()
                .any(|item| item.label == "CARRIER PREF: ON")
        );
        assert_eq!(root.items().last().unwrap().label, "BACK");
        assert_eq!(root.back_action, UiAction::BackToPause);
        assert_eq!(
            primary.back_action,
            UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout)
        );
        assert_eq!(
            secondary.back_action,
            UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout)
        );
        assert_eq!(
            primary.key(crate::ui::MenuKey::Back),
            Some(UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout))
        );
        assert_eq!(
            secondary.key(crate::ui::MenuKey::Back),
            Some(UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout))
        );
    }
}
