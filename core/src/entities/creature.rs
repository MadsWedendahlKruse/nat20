//! Characters and Monsters share a lot of functionality, so might as well put them
//! together in the same file :^)

use std::collections::HashMap;

use hecs::{Bundle, Entity};
use serde::{Deserialize, Serialize};
use tracing::{debug, error, info, warn};
use uom::si::{f32::Length, length::meter, velocity::meter_per_second};

use crate::{
    components::{
        ability::AbilityScoreMap,
        actions::{
            action::{ActionCooldownMap, ActionMap, ActionTimeline, DEFAULT_ACTIONS},
            execution::{ActionExecutor, Executing, ExecutionStatus},
        },
        activity::{ActivityState, ActivityStateTag},
        damage::DamageResistances,
        effects::effect_manager::EffectManager,
        faction::FactionSet,
        health::{
            hit_points::HitPoints,
            life_state::{DeathPolicy, LifeState},
        },
        id::{AIControllerId, BackgroundId, FeatId, MonsterId, Name, SpeciesId, SubspeciesId},
        items::{
            equipment::{
                armor::{ArmorTrainingMap, ArmorType, UnarmoredArmorClass},
                loadout::Loadout,
                weapon::WeaponProficiencyMap,
            },
            inventory::{Inventory, InventoryItemIdentifier, ItemInstance},
        },
        level::{ChallengeRating, CharacterLevels},
        level_up::LevelUpDecision,
        modifier::{KeyedModifiable, ModifierSource},
        proficiency::{Proficiency, ProficiencyLevel},
        resource::ResourceMap,
        saving_throw::SavingThrowSet,
        scratchpad::Scratchpad,
        skill::SkillSet,
        species::{CreatureSize, CreatureType},
        speed::Speed,
        spells::spellbook::Spellbook,
        time::{EntityClock, TimeStep},
    },
    engine::{action_prompt::ActionPromptKind, engine_state::EngineState},
    entities::{
        self,
        common::{EntityTemplate, EntityUpdater},
    },
    registry::{
        self,
        registry::{ItemsRegistry, MonstersRegistry, rules},
        serialize::creature::MonsterDefinition,
    },
    systems::{
        self, combat::CombatState, entities::EntityKind, geometry::Pose,
        level_up::session::ApplyLevelUpError, movement::MoveMode, time::RestKind,
    },
};

#[derive(Bundle, Clone)]
pub struct Character {
    pub entity_kind: EntityKind,
    /// Only used while no player controls this character
    pub brain: AIControllerId,
    pub pose: Pose,
    pub time: EntityClock,
    pub activity_state: ActivityState,
    pub combat_state: CombatState,
    pub name: Name,
    pub species: SpeciesId,
    pub subspecies: Option<SubspeciesId>,
    pub size: CreatureSize,
    pub creature_type: CreatureType,
    pub speed: Speed,
    pub background: BackgroundId,
    pub levels: CharacterLevels,
    pub hit_points: HitPoints,
    pub life_state: LifeState,
    pub death_policy: DeathPolicy,
    pub ability_scores: AbilityScoreMap,
    pub skills: SkillSet,
    pub saving_throws: SavingThrowSet,
    pub resistances: DamageResistances,
    pub weapon_proficiencies: WeaponProficiencyMap,
    pub armor_training: ArmorTrainingMap,
    pub inventory: Inventory,
    pub loadout: Loadout,
    pub spellbook: Spellbook,
    pub resources: ResourceMap,
    pub effects: EffectManager,
    pub feats: Vec<FeatId>,
    pub actions: ActionMap,
    pub action_executor: ActionExecutor,
    pub cooldowns: ActionCooldownMap,
    pub factions: FactionSet,
    pub scratchpad: Scratchpad,
    pub resting: Option<RestKind>,
}

impl Character {
    pub fn new(name: Name) -> Self {
        Self {
            entity_kind: EntityKind::Character,
            // TODO: Update to an actual ID
            brain: registry::ai::RANDOM_CONTROLLER_ID.clone(),
            pose: Pose::identity(),
            time: EntityClock::new(),
            activity_state: ActivityState::default(),
            combat_state: CombatState::default(),
            name,
            species: SpeciesId::new("nat20_core", ""),
            subspecies: None,
            background: BackgroundId::new("nat20_core", ""),
            size: CreatureSize::Medium,
            creature_type: CreatureType::Humanoid,
            speed: Speed::default(),
            levels: CharacterLevels::new(),
            hit_points: HitPoints::new(1),
            life_state: LifeState::Normal,
            death_policy: DeathPolicy::Unconscious,
            ability_scores: AbilityScoreMap::new(),
            skills: SkillSet::default(),
            saving_throws: SavingThrowSet::default(),
            resistances: DamageResistances::new(),
            armor_training: ArmorTrainingMap::default(),
            weapon_proficiencies: WeaponProficiencyMap::default(),
            loadout: Loadout::new(),
            inventory: Inventory::new(),
            spellbook: Spellbook::new(),
            resources: ResourceMap::default(),
            effects: EffectManager::new(),
            feats: Vec::new(),
            actions: DEFAULT_ACTIONS.clone(),
            action_executor: ActionExecutor::default(),
            cooldowns: HashMap::new(),
            factions: FactionSet::from([rules().default_character_faction.clone()]),
            scratchpad: Scratchpad::default(),
            resting: None,
        }
    }
}

impl Default for Character {
    fn default() -> Self {
        Character::new(Name::new("John Doe"))
    }
}

pub struct CharacterUpdater;

impl EntityUpdater for CharacterUpdater {
    fn should_update(&self, engine_state: &EngineState, entity: Entity) -> bool {
        should_update(engine_state, entity)
    }

    fn update(&self, engine_state: &mut EngineState, delta_time: f32, entity: Entity) {
        update(engine_state, delta_time, entity);
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CharacterTemplate {
    pub name: Name,
    pub levels: u8,
    // TODO: Should these be stored somewhere else?
    pub level_up_decisions: Vec<LevelUpDecision>,
}

impl EntityTemplate for CharacterTemplate {
    type TemplateError = ApplyLevelUpError;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError> {
        let character = Character::new(self.name.clone());
        let entity = entities::common::spawn_bundle(engine_state, character, id);
        if let Err(error) = systems::level_up::session::apply_level_up_decision(
            engine_state,
            entity,
            self.levels,
            &self.level_up_decisions,
        ) {
            // Don't leave a half-built character behind
            engine_state.despawn(entity).unwrap();
            return Err(error);
        }

        systems::helpers::get_component_mut::<CharacterLevels>(&mut engine_state.world, entity)
            .add_experience(
                rules()
                    .experience_per_level
                    .get(&self.levels)
                    .cloned()
                    .unwrap_or(0),
            );

        systems::time::on_rest_end(engine_state, &[entity], &RestKind::Long, None);

        Ok(entity)
    }
}

#[derive(Bundle, Clone)]
pub struct Monster {
    pub entity_kind: EntityKind,
    pub name: Name,
    // Monsters can be player controlled e.g. if they're Mind Controlled
    pub brain: AIControllerId,
    pub pose: Pose,
    pub time: EntityClock,
    pub activity_state: ActivityState,
    pub combat_state: CombatState,
    pub challenge_rating: ChallengeRating,
    pub hit_points: HitPoints,
    pub life_state: LifeState,
    pub death_policy: DeathPolicy,
    pub size: CreatureSize,
    pub creature_type: CreatureType,
    pub speed: Speed,
    pub abilities: AbilityScoreMap,
    pub skills: SkillSet,
    pub saving_throws: SavingThrowSet,
    pub resistances: DamageResistances,
    // TODO: alignment?
    pub spellbook: Spellbook,
    pub resources: ResourceMap,
    pub effects: EffectManager,
    pub actions: ActionMap,
    pub action_executor: ActionExecutor,
    pub cooldowns: ActionCooldownMap,
    pub factions: FactionSet,
    pub scratchpad: Scratchpad,
}

/// What a monster needs to use items. Characters always have these.
#[derive(Bundle, Clone, Default)]
pub struct MonsterGear {
    pub loadout: Loadout,
    pub inventory: Inventory,
    pub weapon_proficiencies: WeaponProficiencyMap,
    pub armor_training: ArmorTrainingMap,
}

impl Monster {
    pub fn new(
        name: Name,
        brain: AIControllerId,
        challenge_rating: ChallengeRating,
        hit_points: HitPoints,
        size: CreatureSize,
        creature_type: CreatureType,
        speed: Speed,
        abilities: AbilityScoreMap,
        factions: FactionSet,
    ) -> Self {
        Self {
            entity_kind: EntityKind::Monster,
            name,
            brain,
            pose: Pose::default(),
            time: EntityClock::new(),
            activity_state: ActivityState::default(),
            combat_state: CombatState::default(),
            challenge_rating,
            hit_points,
            life_state: LifeState::Normal,
            death_policy: DeathPolicy::Die,
            size,
            creature_type,
            speed,
            abilities,
            skills: SkillSet::default(),
            saving_throws: SavingThrowSet::default(),
            resistances: DamageResistances::default(),
            spellbook: Spellbook::new(),
            resources: ResourceMap::default(),
            effects: EffectManager::new(),
            actions: DEFAULT_ACTIONS.clone(),
            action_executor: ActionExecutor::default(),
            cooldowns: ActionCooldownMap::default(),
            factions,
            scratchpad: Scratchpad::default(),
        }
    }
}

pub struct MonsterUpdater;

impl EntityUpdater for MonsterUpdater {
    fn should_update(&self, engine_state: &EngineState, entity: Entity) -> bool {
        should_update(engine_state, entity)
    }

    fn update(&self, engine_state: &mut EngineState, delta_time: f32, entity: Entity) {
        update(engine_state, delta_time, entity);
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MonsterTemplate {
    pub monster_id: MonsterId,
}

#[derive(Debug, Clone)]
pub enum MonsterTemplateError {
    MonsterNotFound(MonsterId),
}

impl EntityTemplate for MonsterTemplate {
    type TemplateError = MonsterTemplateError;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError> {
        let Some(monster) = MonstersRegistry::get(&self.monster_id) else {
            return Err(MonsterTemplateError::MonsterNotFound(
                self.monster_id.clone(),
            ));
        };

        Ok(spawn_monster(engine_state, monster, id))
    }
}

fn spawn_monster(
    engine_state: &mut EngineState,
    monster: &MonsterDefinition,
    id: Option<Entity>,
) -> Entity {
    let entity = entities::common::spawn_bundle(engine_state, Monster::from(monster.clone()), id);

    if let Some(total) = monster.unarmored_armor_class {
        let armor_class = UnarmoredArmorClass::from_total(
            total,
            &systems::helpers::get_component::<AbilityScoreMap>(&engine_state.world, entity),
        );
        systems::helpers::set_component(&mut engine_state.world, entity, armor_class);
    }

    if monster.gear.is_some() {
        engine_state
            .world
            .insert(entity, MonsterGear::default())
            .expect("Monster was just spawned");
    }

    systems::effects::add_permanent_effects(
        engine_state,
        entity,
        &monster.effects,
        &ModifierSource::Base,
        None,
    );

    for item_id in monster.gear.iter().flatten() {
        let index = systems::inventory::add_item(&mut engine_state.world, entity, item_id.clone());

        // Monsters are considered proficient with all their equipment
        // so we can add proficiency for what they equip
        match ItemsRegistry::get(item_id).unwrap() {
            ItemInstance::Armor(armor) => {
                systems::helpers::get_component_mut::<ArmorTrainingMap>(
                    &mut engine_state.world,
                    entity,
                )
                .set_proficient(armor.armor_type.clone(), ModifierSource::Base);
            }
            ItemInstance::Shield(_) => {
                systems::helpers::get_component_mut::<ArmorTrainingMap>(
                    &mut engine_state.world,
                    entity,
                )
                .set_proficient(ArmorType::Shield, ModifierSource::Base);
            }
            ItemInstance::Weapon(weapon) => {
                systems::helpers::get_component_mut::<WeaponProficiencyMap>(
                    &mut engine_state.world,
                    entity,
                )
                .set_proficient(weapon.category().clone(), ModifierSource::Base);
            }
            _ => {}
        }

        if let Err(error) =
            systems::inventory::equip(engine_state, entity, &InventoryItemIdentifier::Index(index))
        {
            warn!(
                "Failed to equip item {:?} on entity {:?}: {:?}",
                item_id, entity, error
            );
        }
    }

    for action in &monster.actions {
        systems::actions::add_action(&mut engine_state.world, entity, action);
    }

    for (skill, bonus) in &monster.skills {
        systems::helpers::get_component_mut::<SkillSet>(&mut engine_state.world, entity)
            .set_proficiency(
                skill,
                Proficiency::new(ProficiencyLevel::Proficient, ModifierSource::Base),
            );

        // Add whatever modifier is necessary to reach the desired bonus
        let result = systems::helpers::get_component::<SkillSet>(&engine_state.world, entity)
            .get(skill)
            .roll_hooks(engine_state, entity);
        let total = result.modifier_result.total();
        if total < *bonus {
            systems::helpers::get_component_mut::<SkillSet>(&mut engine_state.world, entity)
                .add_modifier(skill, ModifierSource::Base, bonus - total);
        }
    }

    entity
}

fn should_update(engine_state: &EngineState, entity: Entity) -> bool {
    if let Some(scope) = engine_state.scope_for_entity(entity)
        && let Some(pending_event) = scope.pending_events().front()
    {
        pending_event.blocked_by.contains(&entity)
    } else {
        true
    }
}

fn update(engine_state: &mut EngineState, delta_time: f32, entity: Entity) {
    // Whoever can react is still updated, so they can perform their reaction, but they
    // shouldn't get a new turn just because someone takes their time to decide
    let is_waiting_for_reactions = engine_state
        .scope_for_entity(entity)
        .is_some_and(|scope| !scope.pending_events().is_empty());
    if !is_waiting_for_reactions {
        let time_step = TimeStep::RealTime {
            delta_seconds: delta_time,
        };
        systems::time::advance_time(engine_state, entity, time_step);

        // Not in the middle of anything, e.g. if it still has an arrow in the air
        if engine_state.world.get::<&Executing>(entity).is_err()
            && systems::conjured::has_ended(&engine_state.world, entity)
        {
            let _ = engine_state.despawn(entity);
            return;
        }
    }

    systems::effects::remove_expired_effects(engine_state, entity);

    systems::combat::end_turn_if_unable_to_act(engine_state, entity);

    handle_ai(engine_state, entity);

    update_activity(engine_state, delta_time, entity);
}

fn handle_ai(engine_state: &mut EngineState, entity: Entity) {
    if systems::control::controller(engine_state, entity).is_none()
        && systems::helpers::get_component::<ActivityState>(&engine_state.world, entity).is_idle()
        && let Some(prompt) = engine_state.next_prompt_entity(entity).cloned()
        && prompt.kind.actors().contains(&entity)
    {
        if matches!(prompt.kind, ActionPromptKind::Action { .. })
            && !systems::health::is_alive(&engine_state.world, entity)
        {
            return;
        }

        if let Some(activity) = systems::ai::decide_activity(engine_state, &prompt, entity) {
            let result = engine_state.submit_activity(activity);
            info!("AI submitted activity: {:?}", result);
        } else {
            let result = systems::combat::end_turn(engine_state, entity);
            info!(
                "Entity {:?} has no decided activity, ending turn: {:?}",
                entity, result
            );
        }
    }
}

fn update_activity(engine_state: &mut EngineState, delta_time: f32, entity: Entity) {
    let tag = systems::helpers::get_component::<ActivityState>(&engine_state.world, entity).tag();

    match tag {
        ActivityStateTag::Idle => { /* Do nothing */ }
        ActivityStateTag::Moving => update_moving(engine_state, delta_time, entity),
        ActivityStateTag::Acting => update_acting(engine_state, delta_time, entity),
        ActivityStateTag::Displaced => update_displaced(engine_state, delta_time, entity),
    }
}

fn update_moving(engine_state: &mut EngineState, delta_time: f32, entity: Entity) {
    let target_point = {
        let activity =
            systems::helpers::get_component::<ActivityState>(&engine_state.world, entity);
        let ActivityState::Moving {
            path,
            current_target,
            ..
        } = &*activity
        else {
            return;
        };

        if *current_target >= path.points.len() {
            warn!(
                "Current target index {} is out of bounds for path with length {}. Target appears to have reached goal, but follow up state was not set correctly. Did the action submission fail?",
                current_target,
                path.points.len()
            );
            None
        } else {
            Some(path.points[*current_target])
        }
    };

    let Some(target_point) = target_point else {
        warn!(
            "Entity {:?} is moving but has no target point. Setting to idle.",
            entity
        );
        systems::helpers::get_component_mut::<ActivityState>(&mut engine_state.world, entity)
            .set_idle();
        return;
    };

    let position = systems::geometry::get_foot_position(&engine_state.world, entity).unwrap();
    let direction = target_point - position;
    let distance_to_target = direction.norm();

    let speed = systems::movement::speed(engine_state, entity);
    let walking_speed = speed.walking_speed().get::<meter_per_second>();
    let mut movement_distance = (walking_speed * delta_time).min(distance_to_target);

    // The path goes all the way to the goal, whether they can get there or not. Movement
    // isn't limited out of combat, but someone who can't move at all (e.g. Paralyzed)
    // still has to stop.
    if systems::combat::is_in_combat(engine_state, entity) || !speed.can_move() {
        movement_distance = movement_distance.min(speed.remaining_movement().get::<meter>());
    }

    if distance_to_target != 0.0 {
        systems::movement::move_entity(
            engine_state,
            entity,
            &(position + direction.normalize() * movement_distance),
            MoveMode::Voluntary,
        );
    }

    let out_of_movement = !systems::movement::speed(engine_state, entity).can_move();

    // Haven't reached the target yet
    if distance_to_target > movement_distance && !out_of_movement {
        return;
    }

    // Actually reached the target, or as close as they could get. We're reborrowing since
    // moving can trigger an opportunity attack which can change the activity state
    let follow_up = {
        let Ok(mut activity) = engine_state.world.get::<&mut ActivityState>(entity) else {
            return;
        };
        let ActivityState::Moving {
            path,
            current_target,
            action,
        } = &mut *activity
        else {
            return;
        };

        let path_length = path.points.len();
        *current_target += 1;

        // Haven't reached the end of the path yet
        if *current_target < path_length && !out_of_movement {
            return;
        }

        // Reached the end of the path. If that's because they ran out of movement, they
        // still try the follow-up action, which is rejected if it's out of range
        debug!(
            "Entity {:?} stopped moving towards {:?}",
            entity, target_point
        );

        let follow_up = action.take();
        activity.set_idle();
        follow_up
    };

    let Some(action_decision) = follow_up else {
        return;
    };

    debug!(
        "Entity {:?} has a follow-up action, performing it after movement",
        entity
    );
    if let Err(error) = engine_state.submit_decision(action_decision) {
        error!("Failed to submit action decision: {:?}", error);
    }
}

fn update_acting(engine_state: &mut EngineState, delta_time: f32, entity: Entity) {
    let status = systems::actions::execution_status(engine_state, entity);

    let (advance, finished) = {
        let Ok(mut activity) = engine_state.world.get::<&mut ActivityState>(entity) else {
            return;
        };
        let ActivityState::Acting {
            timeline:
                ActionTimeline {
                    total_duration,
                    perform_time,
                    step_spacing,
                },
            elapsed_time,
            phase_cooldown,
            blocking_event,
        } = &mut *activity
        else {
            return;
        };

        *elapsed_time += delta_time;

        let mut advance = false;
        if *elapsed_time >= *perform_time && status == Some(ExecutionStatus::Running) {
            *phase_cooldown += delta_time;

            if *phase_cooldown >= *step_spacing {
                debug!(
                    "Action phase cooldown elapsed for entity {:?}, advancing execution",
                    entity
                );
                *phase_cooldown = 0.0;
                advance = true;
            }
        }

        let finished = *elapsed_time >= *total_duration && status.is_none();

        if finished {
            debug!(
                "Entity {:?} finished action after {:?} seconds",
                entity, total_duration
            );

            let scope = engine_state.scope_id_for_entity(entity);
            if let Some(blocking_event) = blocking_event {
                engine_state
                    .prompts
                    .scope_mut(scope)
                    .clear_blocker(blocking_event, entity);
            }

            activity.set_idle();
        }

        (advance, finished)
    };

    if advance {
        systems::actions::advance_execution(engine_state, entity);
    }

    if !finished {
        return;
    }

    debug!(
        "Action completed for entity {:?}, clearing blockers and resuming pending events if ready",
        entity
    );

    let scope = engine_state.scope_id_for_entity(entity);
    engine_state.resume_pending_events_if_ready(scope);
}

fn update_displaced(engine_state: &mut EngineState, delta_time: f32, entity: Entity) {
    let (new_position, fall_distance) = {
        let Ok(mut activity) = engine_state.world.get::<&mut ActivityState>(entity) else {
            return;
        };
        let ActivityState::Displaced {
            trajectory,
            elapsed_time,
        } = &mut *activity
        else {
            return;
        };

        let (max_time, origin_y) = (trajectory.max_time, trajectory.origin.y);

        *elapsed_time += delta_time;
        let new_position = trajectory.position_at_time(elapsed_time.min(max_time));

        if *elapsed_time < max_time {
            (new_position, None)
        } else {
            debug!(
                "Entity {:?} finished displacement after {:?} seconds",
                entity, max_time
            );
            (
                new_position,
                Some(Length::new::<meter>(origin_y - new_position.y)),
            )
        }
    };

    systems::movement::move_entity(engine_state, entity, &new_position, MoveMode::Displace);

    let Some(fall_distance) = fall_distance else {
        return;
    };

    systems::movement::apply_fall_damage(engine_state, entity, fall_distance);

    let Ok(mut activity) = engine_state.world.get::<&mut ActivityState>(entity) else {
        return;
    };
    if matches!(*activity, ActivityState::Displaced { .. }) {
        activity.set_idle();
    }
}

#[cfg(test)]
mod tests {
    use rstest::rstest;
    use serde_json::{Value, json};

    use super::*;
    use crate::{components::modifier::FlatModifiable, test_utils::fixtures::engine::engine_state};

    fn armor_class(dexterity: u8, unarmored: Option<i32>, gear: Value) -> i32 {
        let monster: MonsterDefinition = serde_json::from_value(json!({
            "id": "nat20_core::monster.test",
            "name": "Test",
            "brain": "nat20_core::ai_controller.random",
            "challenge_rating": "1",
            "hit_points": 1,
            "size": "medium",
            "creature_type": "construct",
            "speed": "30 ft",
            "abilities": {
                "strength": 10,
                "dexterity": dexterity,
                "constitution": 10,
                "intelligence": 10,
                "wisdom": 10,
                "charisma": 10
            },
            "factions": [],
            "unarmored_armor_class": unarmored,
            "gear": gear
        }))
        .unwrap();
        let mut engine_state = engine_state();
        let entity = spawn_monster(&mut engine_state, &monster, None);
        systems::loadout::armor_class(&engine_state, entity).total()
    }

    #[rstest]
    #[case::default(14, None, Value::Null, 12)]
    #[case::without_gear(14, Some(17), Value::Null, 17)]
    #[case::negative_dexterity(8, Some(11), Value::Null, 11)]
    #[case::weapons_do_not_matter(16, Some(14), json!(["nat20_core::item.shortbow"]), 14)]
    #[case::shield_is_added(14, Some(15), json!(["nat20_core::item.shield"]), 17)]
    #[case::armor_is_used_instead(14, Some(18), json!(["nat20_core::item.leather_armor"]), 13)]
    fn monster_armor_class(
        #[case] dexterity: u8,
        #[case] unarmored: Option<i32>,
        #[case] gear: Value,
        #[case] expected: i32,
    ) {
        assert_eq!(armor_class(dexterity, unarmored, gear), expected);
    }
}
