use hecs::{Entity, World};
use nat20_core::{
    components::{
        ability::AbilityScoreMap,
        damage::DamageResistances,
        effects::effect_manager::EffectManager,
        health::{hit_points::HitPoints, life_state::LifeState},
        id::{EntityIdentifier, FeatId, Name, SpeciesId, SubspeciesId},
        items::equipment::loadout::Loadout,
        level::{ChallengeRating, CharacterLevels},
        resource::ResourceMap,
        skill::SkillSet,
        species::{CreatureSize, CreatureType},
        spells::spellbook::Spellbook,
        time::{EntityClock, Lifetime},
    },
    engine::{
        command::{Command, PlayerId},
        engine_state::EngineState,
    },
    systems,
};
use strum::{Display, EnumIter};

use crate::{
    render::ui::{
        components::render_effect,
        inventory::{render_loadout, render_loadout_inventory},
        utils::{
            ImguiRenderable, ImguiRenderableWithContext, render_button_disabled_conditionally,
        },
    },
    table_with_columns,
};

#[derive(Clone, EnumIter, Display)]
pub enum CreatureRenderMode {
    Full,
    Inspect,
    Compact,
}

impl From<usize> for CreatureRenderMode {
    fn from(value: usize) -> Self {
        match value {
            0 => CreatureRenderMode::Full,
            1 => CreatureRenderMode::Inspect,
            2 => CreatureRenderMode::Compact,
            _ => CreatureRenderMode::Full,
        }
    }
}

impl ImguiRenderableWithContext<(&EngineState, &CreatureRenderMode)> for Entity {
    fn render_with_context(
        &self,
        ui: &imgui::Ui,
        (engine_state, mode): (&EngineState, &CreatureRenderMode),
    ) {
        match mode {
            CreatureRenderMode::Full => {
                let entity = *self;
                ui.text(format!(
                    "ID: {:?}",
                    EntityIdentifier::from_world(&engine_state.world, entity)
                ));

                if let Some(tab_bar) = ui.tab_bar(format!("CharacterTabs{:?}", entity)) {
                    if let Some(tab) = ui.tab_item("Overview") {
                        render_overview(ui, engine_state, entity, mode, false);
                        tab.end();
                    }

                    if let Some(tab) = ui.tab_item("Effects") {
                        render_effects(ui, &engine_state.world, entity);
                        render_if_present::<Vec<FeatId>>(ui, &engine_state.world, entity);
                        tab.end();
                    }

                    if let Some(tab) = ui.tab_item("Skills") {
                        systems::helpers::get_component::<SkillSet>(&engine_state.world, entity)
                            .render_with_context(ui, (engine_state, entity));
                        tab.end();
                    }

                    if has_gear(&engine_state.world, entity)
                        && let Some(tab) = ui.tab_item("Inventory")
                    {
                        render_loadout(ui, &engine_state.world, entity);
                        tab.end();
                    }

                    if let Some(tab) = ui.tab_item("Spellbook") {
                        systems::helpers::get_component::<Spellbook>(&engine_state.world, entity)
                            .render_with_context(
                                ui,
                                &systems::helpers::get_component::<ResourceMap>(
                                    &engine_state.world,
                                    entity,
                                ),
                            );
                        tab.end();
                    }

                    if let Some(tab) = ui.tab_item("Resources") {
                        render_if_present::<ResourceMap>(ui, &engine_state.world, entity);
                        tab.end();
                    }

                    tab_bar.end();
                }
            }

            CreatureRenderMode::Inspect => {
                let entity = *self;
                render_if_present::<Name>(ui, &engine_state.world, *self);

                if let Some(tab_bar) = ui.tab_bar(format!("CharacterTabs{:?}", entity)) {
                    if let Some(tab) = ui.tab_item("Overview") {
                        render_overview(ui, engine_state, entity, mode, false);
                        tab.end();
                    }

                    if let Some(tab) = ui.tab_item("Effects") {
                        render_effects(ui, &engine_state.world, entity);
                        render_if_present::<Vec<FeatId>>(ui, &engine_state.world, entity);
                        tab.end();
                    }

                    tab_bar.end();
                }
            }

            CreatureRenderMode::Compact => {
                render_if_present::<Name>(ui, &engine_state.world, *self);
                render_if_present::<CharacterLevels>(ui, &engine_state.world, *self);
                render_if_present::<ChallengeRating>(ui, &engine_state.world, *self);
                render_if_present::<LifeState>(ui, &engine_state.world, *self);
                render_if_present::<HitPoints>(ui, &engine_state.world, *self);
                render_effects_compact(ui, &engine_state.world, *self);
            }
        }
    }
}

pub fn render_if_present<T>(ui: &imgui::Ui, world: &World, entity: Entity)
where
    T: hecs::Component + 'static + ImguiRenderable,
{
    if let Ok(component) = world.get::<&T>(entity) {
        component.render(ui);
    }
}

/// Monsters without gear don't have anything to show
fn has_gear(world: &World, entity: Entity) -> bool {
    world.satisfies::<&Loadout>(entity).unwrap_or(false)
}

pub fn render_species_if_present(ui: &imgui::Ui, world: &World, entity: Entity) {
    let mut query = world
        .query_one::<(&SpeciesId, &Option<SubspeciesId>)>(entity)
        .unwrap();
    if let Some((species, subspecies)) = query.get() {
        (species.clone(), subspecies.clone()).render(ui);
    }
}

/// Returns whether the "Level Up" button was clicked
fn render_overview(
    ui: &imgui::Ui,
    engine_state: &EngineState,
    entity: Entity,
    mode: &CreatureRenderMode,
    show_level_up: bool,
) -> bool {
    let mut level_up = false;
    match mode {
        CreatureRenderMode::Full | CreatureRenderMode::Inspect => {
            let world = &engine_state.world;
            render_species_if_present(ui, world, entity);

            render_if_present::<CreatureSize>(ui, world, entity);
            ui.same_line();
            render_if_present::<CreatureType>(ui, world, entity);

            if let Ok(levels) = world.get::<&CharacterLevels>(entity) {
                levels.render_with_context(ui, true);
                if show_level_up {
                    ui.same_line();
                    level_up = render_button_disabled_conditionally(
                        ui,
                        &format!("Level Up##{:?}", entity),
                        [0.0, 0.0],
                        systems::combat::is_in_combat(engine_state, entity),
                        "You can't level up in combat.",
                    );
                }
            }
            render_if_present::<ChallengeRating>(ui, world, entity);
            render_if_present::<LifeState>(ui, world, entity);
            render_if_present::<HitPoints>(ui, world, entity);

            systems::movement::speed(engine_state, entity).render(ui);

            ui.separator_with_text("Armor Class");
            systems::loadout::armor_class(engine_state, entity).render(ui);
            systems::helpers::get_component::<AbilityScoreMap>(world, entity)
                .render_with_context(ui, (engine_state, entity));
            render_if_present::<DamageResistances>(ui, world, entity);
        }
        _ => {}
    }

    level_up
}

fn render_effects(ui: &imgui::Ui, world: &World, entity: Entity) {
    let time_mode = systems::helpers::get_component::<EntityClock>(world, entity).mode();
    if let Ok(effects) = world.get::<&EffectManager>(entity) {
        effects.effects.render_with_context(ui, (world, &time_mode));
    }
}

fn render_effects_compact(ui: &imgui::Ui, world: &World, entity: Entity) {
    let time_mode = systems::helpers::get_component::<EntityClock>(world, entity).mode();
    let effects = &systems::helpers::get_component::<EffectManager>(world, entity).effects;
    let conditions = effects
        .values()
        .filter(|e| !matches!(e.lifetime, Lifetime::Permanent))
        .collect::<Vec<_>>();
    ui.separator_with_text("Conditions");
    if !conditions.is_empty() {
        if let Some(table) = table_with_columns!(ui, "Conditions", "Condition", "Duration") {
            for effect in conditions {
                // TODO: Duplicated logic with EffectsMap#render_with_context
                if effect.parent.is_some() {
                    continue;
                }
                ui.table_next_column();
                render_effect(ui, effect, effects);
                ui.table_next_column();
                effect.lifetime.render_with_context(ui, (world, &time_mode));
            }
            table.end();
        }
    } else {
        ui.text("None");
    }
}

/// What a creature sheet can't do by itself, since it needs another window
pub enum CreatureAction {
    LevelUp,
}

/// The interactive counterpart of `CreatureRenderMode::Full`
pub fn render_creature_sheet(
    ui: &imgui::Ui,
    engine_state: &EngineState,
    entity: Entity,
    player: PlayerId,
    commands: &mut Vec<Command>,
) -> Option<CreatureAction> {
    let mut action = None;

    ui.text(format!(
        "ID: {:?}",
        EntityIdentifier::from_world(&engine_state.world, entity)
    ));

    if let Some(tab_bar) = ui.tab_bar(format!("CharacterTabs{:?}", entity)) {
        if let Some(tab) = ui.tab_item("Overview") {
            let can_level_up = engine_state
                .world
                .get::<&CharacterLevels>(entity)
                .is_ok_and(|levels| levels.can_level_up())
                && systems::control::controller(engine_state, entity) == Some(player);
            if render_overview(
                ui,
                engine_state,
                entity,
                &CreatureRenderMode::Full,
                can_level_up,
            ) {
                action = Some(CreatureAction::LevelUp);
            }
            tab.end();
        }

        if let Some(tab) = ui.tab_item("Effects") {
            render_effects(ui, &engine_state.world, entity);
            render_if_present::<Vec<FeatId>>(ui, &engine_state.world, entity);
            tab.end();
        }

        if let Some(tab) = ui.tab_item("Skills") {
            systems::helpers::get_component::<SkillSet>(&engine_state.world, entity)
                .render_with_context(ui, (engine_state, entity));
            tab.end();
        }

        if has_gear(&engine_state.world, entity)
            && let Some(tab) = ui.tab_item("Inventory")
        {
            render_loadout_inventory(ui, engine_state, entity, commands);
            tab.end();
        }

        if let Some(tab) = ui.tab_item("Spellbook") {
            let spellbook =
                systems::helpers::get_component::<Spellbook>(&engine_state.world, entity);
            let resources =
                systems::helpers::get_component::<ResourceMap>(&engine_state.world, entity);

            spellbook.render_with_context(ui, &*resources);

            tab.end();
        }

        if let Some(tab) = ui.tab_item("Resources") {
            render_if_present::<ResourceMap>(ui, &engine_state.world, entity);
            tab.end();
        }

        tab_bar.end();
    }

    action
}
