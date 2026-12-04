//! Schema-driven gametype options menus.
//!
//! The root page renders toggles inline and links selection options to paged submenus. All
//! labels and selection markers are derived from the latest server-authoritative values; actions
//! carry only the schema command and the selected argument string.
//!
//! # Example
//!
//! ```rust
//! use qf_client::ui::loadout::options_menu;
//! use qf_client::command::LoadoutMenuId;
//! use qf_protocol::{GametypeOptionDef, OptionKind};
//! use std::collections::BTreeMap;
//!
//! let schema = [GametypeOptionDef {
//!     id: "mode".into(), label: "Mode".into(), command: "mode".into(),
//!     kind: OptionKind::SingleSelect, choices: vec![],
//! }];
//! let menu = options_menu(&schema, &BTreeMap::new(), &LoadoutMenuId::Loadout);
//! assert_eq!(menu.items().last().unwrap().label, "BACK");
//! ```

use std::collections::{BTreeMap, BTreeSet};

use qf_protocol::{GametypeOptionDef, OptionChoice, OptionKind};

use super::menu::{Menu, MenuItem, UiAction};
use crate::command::LoadoutMenuId;

const OPTION_PAGE_SIZE: usize = 12;

/// Build the root options page or one server-defined option submenu.
///
/// Toggle rows stay inline. Single-select and supported two-choice multi-select options open
/// bounded, paged submenus. The displayed value always comes from the authoritative status map.
pub fn options_menu(
    schema: &[GametypeOptionDef],
    values: &BTreeMap<String, String>,
    id: &LoadoutMenuId,
) -> Menu {
    match id {
        LoadoutMenuId::Loadout => root_menu(schema, values),
        LoadoutMenuId::Option { id, page } => schema
            .iter()
            .find(|option| option.id.as_str() == id.as_str() && valid_option(option))
            .map_or_else(
                || root_menu(schema, values),
                |option| submenu(option, values, *page),
            ),
    }
}

fn root_menu(schema: &[GametypeOptionDef], values: &BTreeMap<String, String>) -> Menu {
    let mut items = schema
        .iter()
        .filter(|option| valid_option(option))
        .map(|option| match option.kind {
            OptionKind::Toggle => {
                let current = authoritative_value(option, values).and_then(parse_toggle);
                let label = match current {
                    Some(true) => "ON",
                    Some(false) => "OFF",
                    None => "UNKNOWN",
                };
                MenuItem {
                    label: format!("{}: {label}", display_name(option)),
                    action: UiAction::SetOption {
                        command: option.command.clone(),
                        args: toggle_target(option, current),
                    },
                }
            }
            OptionKind::SingleSelect | OptionKind::MultiSelect { .. } => MenuItem {
                label: format!(
                    "{}: {}",
                    display_name(option),
                    current_summary(option, values)
                ),
                action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Option {
                    id: option.id.clone(),
                    page: current_page(option, values),
                }),
            },
        })
        .collect::<Vec<_>>();
    items.push(MenuItem {
        label: "BACK".into(),
        action: UiAction::BackToPause,
    });
    Menu::new("OPTIONS", items).set_back_action(UiAction::BackToPause)
}

fn submenu(
    option: &GametypeOptionDef,
    values: &BTreeMap<String, String>,
    requested_page: usize,
) -> Menu {
    let mut items = Vec::new();
    let (page, page_count) = match option.kind {
        OptionKind::SingleSelect => {
            let choices = valid_single_choices(&option.choices);
            let pages = choices.len().div_ceil(OPTION_PAGE_SIZE);
            let page = clamp_page(requested_page, pages);
            add_previous_page(&mut items, option, page);
            let start = page.saturating_mul(OPTION_PAGE_SIZE);
            for choice in choices.iter().skip(start).take(OPTION_PAGE_SIZE) {
                let current = authoritative_value(option, values)
                    .is_some_and(|value| value == choice.value.as_str());
                items.push(MenuItem {
                    label: format!(
                        "{}{}",
                        if current { "> " } else { "" },
                        display_choice(choice)
                    ),
                    action: UiAction::SetOption {
                        command: option.command.clone(),
                        args: choice.value.clone(),
                    },
                });
            }
            add_next_page(&mut items, option, page, pages);
            (page, pages)
        }
        OptionKind::MultiSelect { count: 2 } => {
            let choices = valid_pair_choices(&option.choices);
            let pair_count = choices
                .len()
                .saturating_mul(choices.len().saturating_sub(1))
                / 2;
            let pages = pair_count.div_ceil(OPTION_PAGE_SIZE);
            let page = clamp_page(requested_page, pages);
            let current_pair = authoritative_value(option, values)
                .and_then(|value| parse_valid_pair(value, &option.choices));
            add_previous_page(&mut items, option, page);
            let first_rank = page.saturating_mul(OPTION_PAGE_SIZE);
            let last_rank = pair_count.min(first_rank.saturating_add(OPTION_PAGE_SIZE));
            for rank in first_rank..last_rank {
                let Some((left, right)) = pair_at_rank(&choices, rank) else {
                    continue;
                };
                let selected = current_pair
                    .as_ref()
                    .is_some_and(|pair| pair_matches(pair, left, right));
                items.push(MenuItem {
                    label: format!(
                        "{}{} {}",
                        if selected { "> " } else { "" },
                        display_choice(left),
                        display_choice(right),
                    ),
                    action: UiAction::SetOption {
                        command: option.command.clone(),
                        args: format!("{} {}", left.value, right.value),
                    },
                });
            }
            add_next_page(&mut items, option, page, pages);
            (page, pages)
        }
        OptionKind::Toggle | OptionKind::MultiSelect { .. } => (0, 0),
    };
    items.push(MenuItem {
        label: "BACK".into(),
        action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout),
    });
    let title = if page_count > 1 {
        format!("{} [{}/{}]", display_name(option), page + 1, page_count)
    } else {
        display_name(option)
    };
    Menu::new(&title, items).set_back_action(UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout))
}

fn add_previous_page(items: &mut Vec<MenuItem>, option: &GametypeOptionDef, page: usize) {
    if page > 0 {
        items.push(MenuItem {
            label: "PREVIOUS".into(),
            action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Option {
                id: option.id.clone(),
                page: page - 1,
            }),
        });
    }
}

fn add_next_page(
    items: &mut Vec<MenuItem>,
    option: &GametypeOptionDef,
    page: usize,
    page_count: usize,
) {
    if page + 1 < page_count {
        items.push(MenuItem {
            label: "NEXT".into(),
            action: UiAction::OpenLoadoutMenu(LoadoutMenuId::Option {
                id: option.id.clone(),
                page: page + 1,
            }),
        });
    }
}

pub(super) fn authoritative_page_id(
    schema: &[GametypeOptionDef],
    values: &BTreeMap<String, String>,
    id: &LoadoutMenuId,
) -> LoadoutMenuId {
    match id {
        LoadoutMenuId::Loadout => LoadoutMenuId::Loadout,
        LoadoutMenuId::Option { id, .. } => schema
            .iter()
            .find(|option| option.id == id.as_str() && valid_option(option))
            .map_or_else(
                || LoadoutMenuId::Option {
                    id: id.clone(),
                    page: 0,
                },
                |option| LoadoutMenuId::Option {
                    id: id.clone(),
                    page: current_page(option, values),
                },
            ),
    }
}

fn current_page(option: &GametypeOptionDef, values: &BTreeMap<String, String>) -> usize {
    let Some(value) = authoritative_value(option, values) else {
        return 0;
    };
    match option.kind {
        OptionKind::SingleSelect => valid_single_choices(&option.choices)
            .iter()
            .position(|choice| choice.value.as_str() == value)
            .map_or(0, |index| index / OPTION_PAGE_SIZE),
        OptionKind::MultiSelect { count: 2 } => parse_valid_pair(value, &option.choices)
            .and_then(|pair| pair_rank(&valid_pair_choices(&option.choices), &pair))
            .map_or(0, |rank| rank / OPTION_PAGE_SIZE),
        _ => 0,
    }
}

fn valid_option(option: &GametypeOptionDef) -> bool {
    !option.id.trim().is_empty() && !option.command.trim().is_empty()
}

fn authoritative_value<'a>(
    option: &GametypeOptionDef,
    values: &'a BTreeMap<String, String>,
) -> Option<&'a str> {
    values
        .get(&option.id)
        .or_else(|| values.get(&option.command))
        .map(String::as_str)
}

fn parse_toggle(value: &str) -> Option<bool> {
    if ["on", "true", "yes", "1"]
        .iter()
        .any(|truthy| value.eq_ignore_ascii_case(truthy))
    {
        Some(true)
    } else if ["off", "false", "no", "0"]
        .iter()
        .any(|falsey| value.eq_ignore_ascii_case(falsey))
    {
        Some(false)
    } else {
        None
    }
}

fn toggle_target(option: &GametypeOptionDef, current: Option<bool>) -> String {
    let target = !current.unwrap_or(false);
    option
        .choices
        .iter()
        .find(|choice| parse_toggle(&choice.value) == Some(target))
        .map(|choice| choice.value.clone())
        .unwrap_or_else(|| if target { "on" } else { "off" }.to_owned())
}

fn current_summary(option: &GametypeOptionDef, values: &BTreeMap<String, String>) -> String {
    let Some(value) = authoritative_value(option, values) else {
        return "UNKNOWN".into();
    };
    match option.kind {
        OptionKind::SingleSelect => valid_single_choices(&option.choices)
            .into_iter()
            .find(|choice| choice.value.as_str() == value)
            .map_or_else(|| "UNKNOWN".into(), display_choice),
        OptionKind::MultiSelect { count: 2 } => parse_valid_pair(value, &option.choices)
            .and_then(|pair| {
                let first = option
                    .choices
                    .iter()
                    .find(|choice| choice.value == pair[0])?;
                let second = option
                    .choices
                    .iter()
                    .find(|choice| choice.value == pair[1])?;
                Some(format!(
                    "{} {}",
                    display_choice(first),
                    display_choice(second)
                ))
            })
            .unwrap_or_else(|| "UNKNOWN".into()),
        _ => "UNKNOWN".into(),
    }
}

fn parse_valid_pair(value: &str, choices: &[OptionChoice]) -> Option<[String; 2]> {
    let mut tokens = value.split_ascii_whitespace();
    let first = tokens.next()?;
    let second = tokens.next()?;
    if tokens.next().is_some() || first == second {
        return None;
    }
    let valid = |token: &str| {
        choices.iter().any(|choice| {
            choice.value.as_str() == token
                && !choice.value.is_empty()
                && !choice
                    .value
                    .chars()
                    .any(|character| character.is_ascii_whitespace())
        })
    };
    (valid(first) && valid(second)).then(|| [first.to_owned(), second.to_owned()])
}

fn pair_matches(pair: &[String; 2], left: &OptionChoice, right: &OptionChoice) -> bool {
    (pair[0].as_str() == left.value.as_str() && pair[1].as_str() == right.value.as_str())
        || (pair[0].as_str() == right.value.as_str() && pair[1].as_str() == left.value.as_str())
}

fn valid_single_choices(choices: &[OptionChoice]) -> Vec<&OptionChoice> {
    let mut seen = BTreeSet::new();
    choices
        .iter()
        .filter(|choice| !choice.value.trim().is_empty() && seen.insert(choice.value.clone()))
        .collect()
}

fn valid_pair_choices(choices: &[OptionChoice]) -> Vec<&OptionChoice> {
    let mut seen = BTreeSet::new();
    choices
        .iter()
        .filter(|choice| {
            !choice.value.is_empty()
                && !choice
                    .value
                    .chars()
                    .any(|character| character.is_ascii_whitespace())
                && seen.insert(choice.value.clone())
        })
        .collect()
}

fn pair_at_rank<'a>(
    choices: &[&'a OptionChoice],
    mut rank: usize,
) -> Option<(&'a OptionChoice, &'a OptionChoice)> {
    for (index, _) in choices.iter().enumerate() {
        let row_pairs = choices.len().saturating_sub(index + 1);
        if rank < row_pairs {
            return Some((choices[index], *choices.get(index + 1 + rank)?));
        }
        rank -= row_pairs;
    }
    None
}

fn pair_rank(choices: &[&OptionChoice], pair: &[String; 2]) -> Option<usize> {
    let first = choices
        .iter()
        .position(|choice| choice.value.as_str() == pair[0].as_str())?;
    let second = choices
        .iter()
        .position(|choice| choice.value.as_str() == pair[1].as_str())?;
    let (left, right) = if first < second {
        (first, second)
    } else {
        (second, first)
    };
    let pairs_before =
        left.saturating_mul(choices.len().saturating_mul(2).saturating_sub(left + 1)) / 2;
    Some(pairs_before.saturating_add(right - left - 1))
}

fn clamp_page(page: usize, page_count: usize) -> usize {
    page.min(page_count.saturating_sub(1))
}

fn display_name(option: &GametypeOptionDef) -> String {
    let name = if option.label.trim().is_empty() {
        option.id.as_str()
    } else {
        option.label.as_str()
    };
    display_text(name)
}

fn display_choice(choice: &OptionChoice) -> String {
    let label = if choice.label.trim().is_empty() {
        choice.value.as_str()
    } else {
        choice.label.as_str()
    };
    display_text(label)
}

fn display_text(text: &str) -> String {
    let clean = text
        .trim()
        .chars()
        .map(|character| {
            if character.is_control() {
                ' '
            } else {
                character
            }
        })
        .take(64)
        .collect::<String>();
    if clean.is_empty() {
        "UNKNOWN".into()
    } else {
        clean.to_uppercase()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_protocol::OptionKind;

    fn choice(value: &str) -> OptionChoice {
        OptionChoice {
            value: value.to_owned(),
            label: value.to_uppercase(),
        }
    }

    fn option(
        id: &str,
        command: &str,
        kind: OptionKind,
        choices: Vec<OptionChoice>,
    ) -> GametypeOptionDef {
        GametypeOptionDef {
            id: id.into(),
            label: id.into(),
            command: command.into(),
            kind,
            choices,
        }
    }

    #[test]
    fn toggle_emits_exact_request_and_only_authoritative_values_change_display() {
        let schema = [option(
            "carrier",
            "carrier",
            OptionKind::Toggle,
            vec![choice("on"), choice("off")],
        )];
        let mut values = BTreeMap::from([("carrier".to_owned(), "on".to_owned())]);
        let on_menu = options_menu(&schema, &values, &LoadoutMenuId::Loadout);
        assert_eq!(on_menu.items()[0].label, "CARRIER: ON");
        assert_eq!(
            on_menu.items()[0].action,
            UiAction::SetOption {
                command: "carrier".into(),
                args: "off".into(),
            }
        );
        values.insert("carrier".into(), "off".into());
        let refreshed = options_menu(&schema, &values, &LoadoutMenuId::Loadout);
        assert_eq!(refreshed.items()[0].label, "CARRIER: OFF");
        assert_eq!(
            refreshed.items()[0].action,
            UiAction::SetOption {
                command: "carrier".into(),
                args: "on".into(),
            }
        );
    }

    #[test]
    fn single_select_submenu_marks_authoritative_choice_and_emits_schema_command() {
        let schema = [option(
            "secondary",
            "set-secondary",
            OptionKind::SingleSelect,
            vec![choice("pg"), choice("rg"), choice("mg")],
        )];
        let values = BTreeMap::from([("set-secondary".to_owned(), "rg".to_owned())]);
        let menu = options_menu(
            &schema,
            &values,
            &LoadoutMenuId::Option {
                id: "secondary".into(),
                page: 0,
            },
        );
        assert_eq!(menu.items()[1].label, "> RG");
        assert_eq!(
            menu.items()[0].action,
            UiAction::SetOption {
                command: "set-secondary".into(),
                args: "pg".into(),
            }
        );
        assert_eq!(
            menu.back_action,
            UiAction::OpenLoadoutMenu(LoadoutMenuId::Loadout)
        );
    }

    #[test]
    fn multiselect_two_pairs_accept_reversed_authoritative_value_but_emit_schema_order() {
        let schema = [option(
            "primary",
            "primary",
            OptionKind::MultiSelect { count: 2 },
            vec![choice("rl"), choice("lg"), choice("eb")],
        )];
        let values = BTreeMap::from([("primary".to_owned(), "lg rl".to_owned())]);
        let menu = options_menu(
            &schema,
            &values,
            &LoadoutMenuId::Option {
                id: "primary".into(),
                page: 0,
            },
        );
        assert_eq!(menu.items()[0].label, "> RL LG");
        assert_eq!(
            menu.items()[0].action,
            UiAction::SetOption {
                command: "primary".into(),
                args: "rl lg".into(),
            }
        );
        assert_eq!(menu.items().len(), 4);
    }

    #[test]
    fn single_select_choices_are_paged_and_root_opens_authoritative_page() {
        let choices = (0..20)
            .map(|index| choice(&format!("choice{index}")))
            .collect();
        let schema = [option("map", "map", OptionKind::SingleSelect, choices)];
        let values = BTreeMap::from([("map".to_owned(), "choice17".to_owned())]);
        let root = options_menu(&schema, &values, &LoadoutMenuId::Loadout);
        assert_eq!(
            root.items()[0].action,
            UiAction::OpenLoadoutMenu(LoadoutMenuId::Option {
                id: "map".into(),
                page: 1,
            })
        );
        let page = options_menu(
            &schema,
            &values,
            &LoadoutMenuId::Option {
                id: "map".into(),
                page: 1,
            },
        );
        assert_eq!(page.items()[0].label, "PREVIOUS");
        assert_eq!(page.items()[6].label, "> CHOICE17");
        assert_eq!(page.items().last().unwrap().label, "BACK");
    }

    #[test]
    fn empty_malformed_and_unknown_values_are_safe() {
        let schema = [
            option("toggle", "toggle", OptionKind::Toggle, vec![]),
            option("empty", "empty", OptionKind::SingleSelect, vec![]),
            option(
                "pair",
                "pair",
                OptionKind::MultiSelect { count: 2 },
                vec![choice("one"), choice("two")],
            ),
            option(
                "unsupported",
                "unsupported",
                OptionKind::MultiSelect { count: 3 },
                vec![choice("one"), choice("two"), choice("three")],
            ),
        ];
        let values = BTreeMap::from([
            ("toggle".to_owned(), "maybe".to_owned()),
            ("pair".to_owned(), "one one extra".to_owned()),
        ]);
        let root = options_menu(&schema, &values, &LoadoutMenuId::Loadout);
        assert_eq!(root.items()[0].label, "TOGGLE: UNKNOWN");
        assert_eq!(
            root.items()[0].action,
            UiAction::SetOption {
                command: "toggle".into(),
                args: "on".into(),
            }
        );
        for id in ["empty", "pair", "unsupported", "missing"] {
            let menu = options_menu(
                &schema,
                &values,
                &LoadoutMenuId::Option {
                    id: id.into(),
                    page: 0,
                },
            );
            assert!(!menu.items().is_empty());
            assert_eq!(menu.items().last().unwrap().label, "BACK");
        }
        assert_eq!(
            options_menu(&[], &BTreeMap::new(), &LoadoutMenuId::Loadout)
                .items()
                .iter()
                .map(|item| item.label.as_str())
                .collect::<Vec<_>>(),
            ["BACK"]
        );
    }

    #[test]
    fn large_multi_select_schema_is_paged_without_pair_explosion() {
        let choices = (0..5_000)
            .map(|index| choice(&format!("choice{index}")))
            .collect();
        let schema = [option(
            "many",
            "many",
            OptionKind::MultiSelect { count: 2 },
            choices,
        )];
        let menu = options_menu(
            &schema,
            &BTreeMap::new(),
            &LoadoutMenuId::Option {
                id: "many".into(),
                page: 0,
            },
        );
        assert_eq!(menu.items().len(), OPTION_PAGE_SIZE + 2);
        assert_eq!(menu.items()[OPTION_PAGE_SIZE].label, "NEXT");
        assert_eq!(menu.items().last().unwrap().label, "BACK");
        assert_eq!(
            menu.items()[OPTION_PAGE_SIZE].action,
            UiAction::OpenLoadoutMenu(LoadoutMenuId::Option {
                id: "many".into(),
                page: 1,
            })
        );
    }
}
