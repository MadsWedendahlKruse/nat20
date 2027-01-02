use std::{collections::HashSet, fmt::Debug, fs, path::Path, u32};

use hecs::{Component, Entity, World};
use parry3d::{na::Point3, utils::hashmap::HashMap};
use tracing::subscriber::DefaultGuard;
use tracing_subscriber::{EnvFilter, util::SubscriberInitExt};
use uom::si::{f32::Length, length::meter};

use crate::{
    components::{
        ability::Ability,
        actions::{
            action::{ActionContext, ActionResultComponent, AttackRollProvider},
            action_builder::{ActionBuilder, ReactionBuilder},
            targeting::TargetInstance,
        },
        activity::{Activity, ActivityError, ActivityState, ActivityStateTag},
        d20::{AdvantageType, D20Check, D20CheckDC, D20CheckKind, D20CheckOutcome, RollMode},
        damage::{
            DamageComponent, DamageComponentResult, DamageResistances, DamageRollResult, DamageType,
        },
        health::{
            hit_points::HitPoints,
            life_state::{DEATH_SAVING_THROW_FAILURE_THRESHOLD, LifeState},
        },
        id::{
            ActionId, ActionVariantId, EffectId, EntityIdentifier, FactionId, ItemId, ResourceId,
        },
        items::{
            equipment::{loadout::Loadout, slots::EquipmentSlot},
            inventory::{Inventory, InventoryItemIdentifier},
        },
        level::CharacterLevels,
        modifier::{
            FlatModifiable, FlatModifierMap, Modifiable, ModifierKind, ModifierKindResult,
            ModifierMap, ModifierResult, ModifierSource,
        },
        resource::{ResourceAmountMap, ResourceBudgetKind, ResourceMap},
        skill::{Skill, SkillSet},
        spells::{concentration::ConcentrationInstance, spellbook::Spellbook},
        time::{TimeMode, TimeStep, TurnBoundary},
    },
    engine::{
        action_prompt::{ActionData, ActionDecision, ActionDecisionKind},
        command::PlayerId,
        encounter::EncounterId,
        engine_state::EngineState,
        event::{
            Event, EventCallback, EventFilter, EventKind, EventKindTag, EventScope, ListenerSource,
        },
    },
    entities::{
        common::EntityTemplate,
        creature::{CharacterTemplate, MonsterTemplate},
        item::WorldItem,
    },
    persistence::{
        self,
        engine::{EngineLoadBlocker, EngineSaveBlocker, SaveFileSource, SaveFileTarget},
        registry::LoadPolicy,
    },
    systems::{
        self,
        actions::ActionUsabilityError,
        combat::EndTurnError,
        entities::EntityKind,
        inventory::{InventoryEquipError, ItemLocation, TakeItemError},
        time::RestKind,
    },
    test_utils::{creature_builder::CreatureBuilder, fixtures},
};

pub const SAVE_FILE_PATH: &str = "save_file.json";

type ListenerCounts = HashMap<(ListenerSource, Option<Vec<EventKindTag>>), usize>;

pub struct Scenario {
    pub engine_state: EngineState,
    /// Every named entity, whatever its kind (creatures, world items)
    entities: HashMap<String, Entity>,
    pub encounter_id: Option<EncounterId>,
    saved_listeners: ListenerCounts,
    _log_guard: DefaultGuard,
}

impl Default for Scenario {
    fn default() -> Self {
        Self::new()
    }
}

impl Scenario {
    pub fn from_engine_state(engine_state: EngineState) -> Self {
        Self {
            engine_state,
            entities: HashMap::default(),
            encounter_id: None,
            saved_listeners: ListenerCounts::default(),
            _log_guard: Self::init_test_logging(),
        }
    }

    pub fn new() -> Self {
        Self::from_engine_state(fixtures::engine::engine_state())
    }

    fn init_test_logging() -> DefaultGuard {
        tracing_subscriber::fmt()
            .with_env_filter(
                EnvFilter::try_from_default_env().unwrap_or_else(|_| EnvFilter::new("debug")),
            )
            .with_test_writer() // print!() — cargo captures, shows on failure only
            .with_target(true)
            .with_level(true)
            .with_ansi(true) // ANSI escapes look ugly in cargo's captured output
            .finish()
            .set_default()
    }

    pub fn probe(&mut self, handle: impl Into<String>) -> ScenarioProbe<'_> {
        ScenarioProbe {
            scenario: self,
            handle: handle.into(),
        }
    }

    #[track_caller]
    pub fn entity(&self, handle: &str) -> Entity {
        *self
            .entities
            .get(handle)
            .unwrap_or_else(|| panic!("No entity with handle {handle} in scenario"))
    }

    #[track_caller]
    pub fn entity_identifier(&self, handle: &str) -> EntityIdentifier {
        EntityIdentifier::from_world(&self.engine_state.world, self.entity(handle))
    }

    #[track_caller]
    pub fn target(&self, handle: &str) -> TargetInstance {
        TargetInstance::entity(self.entity_identifier(handle))
    }

    #[track_caller]
    pub fn position(&self, handle: &str) -> Point3<f32> {
        systems::geometry::get_foot_position(&self.engine_state.world, self.entity(handle))
            .unwrap_or_else(|| panic!("{handle} has no position"))
    }

    /// Names an entity the scenario didn't spawn itself, e.g. a summoned creature
    #[track_caller]
    pub fn add_handle(&mut self, handle: String, entity: Entity) {
        if self.entities.contains_key(&handle) {
            panic!("An entity with handle {handle} already exists in scenario");
        }
        self.entities.insert(handle, entity);
    }

    #[track_caller]
    pub fn spawn_hero(
        &mut self,
        handle: impl Into<String>,
        template: &str,
    ) -> ScenarioCreatureBuilder<'_, CharacterTemplate> {
        let builder = CreatureBuilder::hero(template);
        ScenarioCreatureBuilder::new(self, handle, builder)
    }

    #[track_caller]
    pub fn spawn_monster(
        &mut self,
        handle: impl Into<String>,
        monster_id: &str,
    ) -> ScenarioCreatureBuilder<'_, MonsterTemplate> {
        let builder = CreatureBuilder::monster(monster_id);
        ScenarioCreatureBuilder::new(self, handle, builder)
    }

    #[track_caller]
    pub fn despawn(&mut self, handle: &str) {
        let entity = self.entity(handle);
        self.entities.remove(handle);
        self.engine_state
            .despawn(entity)
            .unwrap_or_else(|err| panic!("Failed to despawn {handle}: {err:?}"));
    }

    #[track_caller]
    pub fn assert_world_item(&self, handle: &str, item: Option<&str>) -> &Self {
        let actual = self
            .engine_state
            .world
            .get::<&WorldItem>(self.entity(handle))
            .ok()
            .map(|world_item| world_item.item.clone());
        assert_eq!(
            actual,
            item.map(ItemId::from),
            "Unexpected world item {handle}"
        );
        self
    }

    /// Every item lying in the world, in any order
    #[track_caller]
    pub fn assert_world_items(&self, items: &[&str]) -> &Self {
        let mut expected = items
            .iter()
            .map(|&item| ItemId::from(item))
            .collect::<Vec<_>>();
        let mut actual = self
            .engine_state
            .world
            .query::<&WorldItem>()
            .iter()
            .map(|(_, world_item)| world_item.item.clone())
            .collect::<Vec<_>>();
        expected.sort();
        actual.sort();
        assert_eq!(actual, expected, "Unexpected items in the world");
        self
    }

    /// Everyone in the scenario's encounter, and who has the turn
    #[track_caller]
    pub fn assert_turn_order(&self, expected: &[&str], current: &str) -> &Self {
        let encounter = self
            .encounter_id
            .and_then(|id| self.engine_state.encounter(&id))
            .expect("Scenario has no encounter");
        let order: Vec<Entity> = encounter
            .initiative_order()
            .iter()
            .map(|(entity, _)| *entity)
            .collect();
        let expected: Vec<Entity> = expected.iter().map(|handle| self.entity(handle)).collect();
        assert_eq!(order, expected, "Unexpected turn order");
        assert_eq!(
            encounter.current_entity(),
            self.entity(current),
            "Unexpected current turn"
        );
        self
    }

    pub fn encounter<'s>(&'s mut self) -> ScenarioEncounterBuilder<'s> {
        ScenarioEncounterBuilder {
            scenario: self,
            initiative_order: Vec::new(),
        }
    }

    pub fn act<'s>(
        &mut self,
        handle: impl Into<String>,
        action: impl Into<ActionId>,
    ) -> ScenarioActionBuilder<'_> {
        let handle = handle.into();
        let entity = self.entity(&handle);
        let mut builder = ActionBuilder::available(&self.engine_state, entity);
        builder.action(&self.engine_state, &action.into());
        ScenarioActionBuilder {
            scenario: self,
            builder,
            auto_update: true,
        }
    }

    pub fn react<'s>(&mut self, handle: impl Into<String>) -> ScenarioReactionBuilder<'_> {
        let handle = handle.into();
        let entity = self.entity(&handle);
        let builder = ReactionBuilder::new(&self.engine_state, entity);
        ScenarioReactionBuilder {
            scenario: self,
            builder,
        }
    }

    pub fn submit_action_decision(
        &mut self,
        decision: ActionDecisionKind,
    ) -> Result<(), ActivityError> {
        let decision = match self.engine_state.next_prompt_entity(decision.actor()) {
            Some(prompt) => ActionDecision {
                response_to: prompt.id,
                kind: decision,
            },
            None => ActionDecision::without_response_to(decision),
        };

        let result = self
            .engine_state
            .submit_activity(Activity::Act { action: decision });

        if result.is_ok() {
            for _ in 0..10 {
                self.engine_state.update(0.5);
            }
        }

        result
    }

    pub fn movement(&mut self, handle: impl Into<String>, position: impl Into<Point3<f32>>) {
        let handle = handle.into();
        let entity = self.entity(&handle);
        let result = self.engine_state.submit_activity(Activity::Move {
            entity,
            goal: position.into(),
        });
        match result {
            Ok(_) => self.finish_activity(entity),
            Err(err) => panic!("Failed to submit movement activity: {:?}", err),
        }
    }

    /// How long someone walks depends on their Speed and the rules, so it can't be a fixed
    /// number of updates
    fn finish_activity(&mut self, entity: Entity) {
        const MAX_UPDATES: usize = 1000;

        let mut updates = 0;
        while systems::helpers::get_component::<ActivityState>(&self.engine_state.world, entity)
            .is_moving()
        {
            self.engine_state.update(0.5);
            updates += 1;
            assert!(updates < MAX_UPDATES, "{entity:?} never stopped moving");
        }

        // TODO: Do this in a more elegant way
        for _ in 0..10 {
            self.engine_state.update(0.5);
        }
    }

    pub fn update(&mut self, delta_time: f32) {
        self.engine_state.update(delta_time);
    }

    pub fn filter_events(&self, event_filter: EventFilter) -> Vec<&Event> {
        self.engine_state
            .event_log
            .events
            .iter()
            .rev()
            .filter(|event| event_filter.matches(event))
            .collect()
    }

    pub fn event_filter(&self) -> ScenarioEventFilterBuilder<'_> {
        ScenarioEventFilterBuilder {
            scenario: self,
            actor: None,
            scope: None,
            parent: None,
            kind: None,
        }
    }

    pub fn save_to_target(
        &mut self,
        save_target: impl Into<SaveFileTarget>,
    ) -> Result<SaveFileSource, EngineSaveBlocker> {
        let save = persistence::engine::save_engine_state(&self.engine_state, save_target)?;
        self.saved_listeners = self.persistent_listeners();
        Ok(save)
    }

    pub fn save(&mut self) -> Result<SaveFileSource, EngineSaveBlocker> {
        self.save_to_target(SAVE_FILE_PATH)
    }

    /// Panics if the load didn't bring back the listeners there were when saving. Those
    /// are closures, so it has to register them again, and forgetting to doesn't show
    /// until something should have happened.
    #[track_caller]
    pub fn load_from_source(
        &mut self,
        save_source: impl Into<SaveFileSource>,
        policy: LoadPolicy,
        delete_after_load: bool,
    ) -> Result<(), EngineLoadBlocker> {
        let save_source = save_source.into();

        let path = if let SaveFileSource::Path(path) = &save_source {
            Some(path.clone())
        } else {
            None
        };

        self.engine_state = persistence::engine::load_engine_state(save_source, policy)?;

        if let Some(path) = path
            && delete_after_load
        {
            if std::fs::remove_file(&path).is_err() {
                // Ignore errors, as the file might not exist
            }
        }

        // Other policies can drop whatever the listeners belong to
        if policy == LoadPolicy::Strict {
            assert_eq!(
                self.persistent_listeners(),
                self.saved_listeners,
                "listeners after loading vs. when saving (see systems::entities::register_listeners)"
            );
        }

        Ok(())
    }

    /// Those that belong to something in the world, and how many of each
    fn persistent_listeners(&self) -> ListenerCounts {
        let mut listeners = ListenerCounts::default();
        for (_, listener) in self.engine_state.event_dispatcher.listeners() {
            match listener.source {
                ListenerSource::EffectInstance { .. } | ListenerSource::Entity(_) => {
                    let mut kinds = listener.kinds.clone();
                    if let Some(kinds) = &mut kinds {
                        kinds.sort();
                    }
                    *listeners
                        .entry((listener.source.clone(), kinds))
                        .or_default() += 1;
                }
                ListenerSource::EventResponse { .. } | ListenerSource::Other => {}
            }
        }
        listeners
    }

    #[track_caller]
    pub fn load(&mut self, delete_after_load: bool) -> Result<(), EngineLoadBlocker> {
        let result = self.load_from_source(SAVE_FILE_PATH, LoadPolicy::Strict, delete_after_load);
        result
    }
}

#[must_use = "ScenarioCreatureBuilder must be used by calling spawn()"]
pub struct ScenarioCreatureBuilder<'s, T> {
    scenario: &'s mut Scenario,
    handle: String,
    builder: CreatureBuilder<T>,
    spawned: bool,
}

impl<'s> ScenarioCreatureBuilder<'s, CharacterTemplate> {
    pub fn level(mut self, level: u8) -> Self {
        self.builder.level(level);
        self
    }
}

impl<'s, T: EntityTemplate> ScenarioCreatureBuilder<'s, T>
where
    T::TemplateError: Debug,
{
    pub fn owner(mut self, owner: Option<PlayerId>) -> Self {
        self.builder.owner(owner);
        self
    }

    #[track_caller]
    fn new(
        scenario: &'s mut Scenario,
        handle: impl Into<String>,
        builder: CreatureBuilder<T>,
    ) -> Self {
        let handle = handle.into();
        if scenario.entities.contains_key(&handle) {
            panic!("An entity with handle {handle} already exists in scenario");
        }
        Self {
            scenario,
            handle,
            builder,
            spawned: false,
        }
    }

    pub fn position(mut self, position: impl Into<Point3<f32>>, on_ground: bool) -> Self {
        self.builder.position(position, on_ground);
        self
    }

    pub fn time_mode(mut self, time_mode: TimeMode) -> Self {
        self.builder.time_mode(time_mode);
        self
    }

    pub fn faction(mut self, faction: impl Into<FactionId>) -> Self {
        self.builder.faction(faction.into());
        self
    }

    pub fn spawn(mut self) {
        let creature = self.builder.spawn(&mut self.scenario.engine_state);
        self.scenario.add_handle(self.handle.clone(), creature.id());
        self.spawned = true;
    }
}

impl<T> Drop for ScenarioCreatureBuilder<'_, T> {
    fn drop(&mut self) {
        if !self.spawned && !std::thread::panicking() {
            panic!(
                "ScenarioCreatureBuilder for handle {} was dropped without calling spawn()",
                self.handle
            );
        }
    }
}

pub struct ScenarioEncounterBuilder<'s> {
    scenario: &'s mut Scenario,
    /// The order in which creatures take their turns, by handle
    initiative_order: Vec<String>,
}

impl<'s> ScenarioEncounterBuilder<'s> {
    pub fn initiative_order(mut self, initiative_order: Vec<impl Into<String>>) -> Self {
        self.initiative_order = initiative_order.into_iter().map(|s| s.into()).collect();
        self
    }

    #[track_caller]
    pub fn build(self) {
        let world = &self.scenario.engine_state.world;
        let participants = self
            .scenario
            .entities
            .values()
            .copied()
            .filter(|&entity| {
                world
                    .get::<&EntityKind>(entity)
                    .is_ok_and(|kind| kind.is_creature())
            })
            .collect::<HashSet<_>>();

        if self.initiative_order.len() > participants.len() {
            panic!(
                "Initiative order has more entries ({}) than creatures in the scenario ({})",
                self.initiative_order.len(),
                participants.len()
            );
        }

        for (i, handle) in self.initiative_order.iter().enumerate() {
            let entity = self.scenario.entity(handle);
            if !participants.contains(&entity) {
                panic!("Initiative order contains handle {handle}, which isn't a creature");
            }

            // More than the d20 and the creatures' own bonuses can make up for
            let initiative_bonus = (participants.len() - 1 - i) * 100;
            let skills = systems::helpers::get_component_mut::<SkillSet>(
                &mut self.scenario.engine_state.world,
                entity,
            );
            skills
                .get_mut(&Skill::Initiative)
                .modifiers_mut()
                .add_modifier(
                    ModifierSource::Custom("Test scenario initiative order".to_string()),
                    initiative_bonus as i32,
                );
        }

        self.scenario.encounter_id = Some(systems::combat::start_encounter(
            &mut self.scenario.engine_state,
            participants,
        ));
    }
}

pub struct ScenarioActionBuilder<'s> {
    scenario: &'s mut Scenario,
    builder: ActionBuilder,
    auto_update: bool,
}

impl ScenarioActionBuilder<'_> {
    pub fn variant(mut self, variant: impl Into<ActionVariantId>) -> Self {
        self.builder
            .variant(&self.scenario.engine_state.world, &variant.into());
        self
    }

    pub fn context_index(mut self, index: usize) -> Self {
        self.builder
            .context_index(&self.scenario.engine_state.world, index);
        self
    }

    pub fn context_filter(
        mut self,
        filter: impl Fn(&ActionContext, &ResourceAmountMap) -> bool,
    ) -> Self {
        self.builder
            .context_filter(&self.scenario.engine_state.world, filter);
        self
    }

    pub fn context_spell_level(mut self, spell_level: u8) -> Self {
        self.builder
            .context_spell_level(&self.scenario.engine_state.world, spell_level);
        self
    }

    pub fn target(mut self, target: TargetInstance) -> Self {
        self.builder.target(&mut self.scenario.engine_state, target);
        self
    }

    pub fn target_point(mut self, point: impl Into<Point3<f32>>) -> Self {
        self.builder
            .target_point(&mut self.scenario.engine_state, point);
        self
    }

    pub fn target_entity(mut self, handle: impl Into<String>) -> Self {
        let entity = self.scenario.entity(&handle.into());
        self.builder
            .target_entity(&mut self.scenario.engine_state, entity);
        self
    }

    pub fn target_entities(mut self, handles: Vec<impl Into<String>>) -> Self {
        let targets = handles
            .into_iter()
            .map(|handle| self.scenario.entity(&handle.into()))
            .collect::<Vec<_>>();
        for target in targets {
            self.builder
                .target_entity(&mut self.scenario.engine_state, target);
        }
        self
    }

    pub fn auto_update(mut self, auto_update: bool) -> Self {
        self.auto_update = auto_update;
        self
    }

    pub fn perform(self) {
        let actor = self.builder.actor().id();
        self.builder.perform_ok(&mut self.scenario.engine_state);
        if self.auto_update {
            self.scenario.finish_activity(actor);
        }
    }

    /// For actions that are usable in general, but not on a specific target
    #[track_caller]
    pub fn assert_perform_fails(self) {
        if self
            .builder
            .perform(&mut self.scenario.engine_state)
            .is_ok()
        {
            panic!("Expected perform to fail, but it succeeded");
        }
    }
}

pub struct ScenarioReactionBuilder<'s> {
    scenario: &'s mut Scenario,
    builder: ReactionBuilder,
}

impl ScenarioReactionBuilder<'_> {
    pub fn option_none(mut self) -> Self {
        self.builder.option_none();
        self
    }

    pub fn option_index(mut self, index: usize) -> Self {
        self.builder.option_index(index);
        self
    }

    pub fn option_filter(mut self, filter_fn: impl Fn(&ActionData) -> bool) -> Self {
        self.builder.option_filter(filter_fn);
        self
    }

    pub fn option_id(mut self, option_id: impl Into<ActionId>) -> Self {
        self.builder.option_id(option_id);
        self
    }

    pub fn perform(self) {
        self.builder.perform_ok(&mut self.scenario.engine_state);
        // TODO: Do this in a more elegant way
        for _ in 0..10 {
            self.scenario.engine_state.update(0.5);
        }
    }

    #[track_caller]
    pub fn assert_perform_fails(self) {
        if self
            .builder
            .perform(&mut self.scenario.engine_state)
            .is_ok()
        {
            panic!("Expected perform to fail, but it succeeded");
        }
    }
}

/// A handle-scoped view over one creature in a `Scenario`. All the assertions
/// and interactions operate on that creature, borrowing the scenario's
/// `EngineState` as needed. Chainable methods return `&mut Self` so calls can be
/// strung together.
pub struct ScenarioProbe<'s> {
    scenario: &'s mut Scenario,
    handle: String,
}

impl ScenarioProbe<'_> {
    #[track_caller]
    fn creature(&self) -> EntityIdentifier {
        self.scenario.entity_identifier(&self.handle)
    }

    #[track_caller]
    fn entity(&self) -> Entity {
        self.scenario.entity(&self.handle)
    }

    fn world(&self) -> &World {
        &self.scenario.engine_state.world
    }

    fn engine_state(&self) -> &EngineState {
        &self.scenario.engine_state
    }

    // -- Actions --

    pub fn act(&mut self, action: impl Into<ActionId>) -> ScenarioActionBuilder<'_> {
        self.scenario.act(&self.handle, action)
    }

    pub fn react(&mut self) -> ScenarioReactionBuilder<'_> {
        self.scenario.react(&self.handle)
    }

    // -- World mutations --

    /// End this creature's turn, which also starts the next one: the next
    /// participant's inside an encounter, this creature's own outside one. Ending
    /// your turn is the only turn control a player has, so it's the only one the
    /// harness offers. Assertions about the start of a turn go after the
    /// `end_turn` that leads into it.
    pub fn end_turn(&mut self) -> &mut Self {
        let entity = self.entity();
        if systems::combat::is_in_combat(self.engine_state(), entity) {
            // The encounter fires both boundaries and moves initiative on
            assert!(systems::combat::end_turn(&mut self.scenario.engine_state, entity).is_ok());
            self.scenario.engine_state.update(0.0);
            self
        } else {
            self.turn_boundary(TurnBoundary::End)
                .turn_boundary(TurnBoundary::Start)
        }
    }

    fn turn_boundary(&mut self, boundary: TurnBoundary) -> &mut Self {
        let entity = self.entity();
        systems::time::advance_time(
            &mut self.scenario.engine_state,
            entity,
            TimeStep::TurnBoundary(boundary),
        );
        // The update sweeps any effects that expired at the boundary
        self.scenario.engine_state.update(0.0);
        self
    }

    pub fn apply_effect(&mut self, effect: impl Into<EffectId>) -> &mut Self {
        let entity = self.entity();
        systems::effects::add_permanent_effect(
            &mut self.scenario.engine_state,
            entity,
            effect.into(),
            &ModifierSource::Custom("Test effect".to_string()),
            None,
        );
        self
    }

    pub fn equip(&mut self, item: impl Into<ItemId>) -> &mut Self {
        let entity = self.entity();
        let creature = self.creature();
        let item_id = item.into();
        if systems::loadout::equip(&mut self.scenario.engine_state, entity, &item_id).is_err() {
            panic!("Failed to equip {item_id} on {:?}", creature);
        }
        self
    }

    pub fn unequip(&mut self, slot: &EquipmentSlot) -> &mut Self {
        let entity = self.entity();
        systems::loadout::unequip(&mut self.scenario.engine_state, entity, slot);
        self
    }

    pub fn give_item(&mut self, item: impl Into<ItemId>) -> &mut Self {
        let entity = self.entity();
        systems::inventory::add_item(&mut self.scenario.engine_state.world, entity, item.into());
        self
    }

    pub fn try_equip_from_inventory(
        &mut self,
        item: InventoryItemIdentifier,
    ) -> Result<(), InventoryEquipError> {
        let entity = self.entity();
        systems::inventory::equip(&mut self.scenario.engine_state, entity, &item)
    }

    #[track_caller]
    pub fn equip_from_inventory(&mut self, item: InventoryItemIdentifier) -> &mut Self {
        if let Err(error) = self.try_equip_from_inventory(item.clone()) {
            panic!(
                "Failed to equip {item:?} from the inventory of {:?}: {error:?}",
                self.creature()
            );
        }
        self
    }

    #[track_caller]
    pub fn unequip_to_inventory(&mut self, slot: &EquipmentSlot) -> &mut Self {
        let entity = self.entity();
        if let Err(error) =
            systems::inventory::unequip(&mut self.scenario.engine_state, entity, slot)
        {
            panic!(
                "Failed to unequip {slot:?} on {:?}: {error:?}",
                self.creature()
            );
        }
        self
    }

    pub fn teleport(&mut self, position: impl Into<Point3<f32>>) -> &mut Self {
        let entity = self.entity();
        systems::geometry::teleport_to(
            &mut self.scenario.engine_state.world,
            entity,
            &position.into(),
        );
        self
    }

    pub fn try_drop_item(&mut self, location: ItemLocation) -> Result<Vec<Entity>, TakeItemError> {
        let entity = self.entity();
        systems::inventory::drop_item(&mut self.scenario.engine_state, entity, &location)
    }

    /// Drops exactly one item, which can then be referred to as `handle`
    #[track_caller]
    pub fn drop_item(&mut self, location: ItemLocation, handle: &str) -> &mut Self {
        let dropped = self
            .try_drop_item(location.clone())
            .unwrap_or_else(|error| {
                panic!(
                    "Failed to drop {location:?} for {:?}: {error:?}",
                    self.creature()
                )
            });
        assert_eq!(dropped.len(), 1, "Expected to drop exactly one item");
        self.scenario.add_handle(handle.to_string(), dropped[0]);
        self
    }

    pub fn damage(&mut self, amount: u32, damage_type: DamageType) -> &mut Self {
        let mut damage = DamageRollResult {
            components: vec![DamageComponentResult {
                result: ModifierResult::from_iter([(
                    ModifierSource::Custom("Test damage".to_string()),
                    ModifierKindResult::Flat(amount as i32),
                )]),
                damage_type,
            }],
            total: amount as i32,
            crit: false,
        };

        let entity = self.entity();

        let _ = systems::health::damage(
            &mut self.scenario.engine_state,
            entity,
            &mut damage,
            None,
            None,
        );

        self
    }

    pub fn kill(&mut self) -> &mut Self {
        self.damage(1_000_000, DamageType::default())
    }

    /// Also kills creatures that `kill` only knocks unconscious
    pub fn kill_outright(&mut self) -> &mut Self {
        // Each hit while unconscious is a failed death save
        for _ in 0..=DEATH_SAVING_THROW_FAILURE_THRESHOLD {
            self.kill();
        }
        self.assert_life_state(LifeState::Dead)
    }

    /// Brings a dead creature back with full HP
    #[track_caller]
    pub fn revive(&mut self) -> &mut Self {
        let entity = self.entity();
        let max_hp = self.max_hp();
        systems::health::revive(&mut self.scenario.engine_state.world, entity, max_hp)
            .expect("Only a dead creature can be revived");
        self
    }

    #[track_caller]
    pub fn assert_life_state(&mut self, expected: LifeState) -> &mut Self {
        self.component(|life_state: &LifeState| assert_eq!(*life_state, expected));
        self
    }

    #[track_caller]
    pub fn rest(&mut self, kind: RestKind) -> &mut Self {
        let entity = self.entity();
        let participants = vec![entity];

        systems::time::start_rest(&mut self.scenario.engine_state, participants.clone(), &kind)
            .unwrap_or_else(|err| panic!("Failed to start {kind:?} rest: {err:?}"));
        systems::time::finish_rest(&mut self.scenario.engine_state, participants)
            .unwrap_or_else(|err| panic!("Failed to finish {kind:?} rest: {err:?}"));

        self
    }

    pub fn d20_check(&mut self, dc: &D20CheckDC) -> &mut Self {
        let entity = self.entity();
        let event = systems::d20::check(&mut self.scenario.engine_state, entity, dc);
        self.scenario.engine_state.process_event(event);
        self
    }

    pub fn try_end_turn(&mut self) -> Result<(), EndTurnError> {
        let entity = self.entity();
        systems::combat::end_turn(&mut self.scenario.engine_state, entity)
    }

    pub fn try_move_to(&mut self, goal: impl Into<Point3<f32>>) -> Result<(), ActivityError> {
        let entity = self.entity();
        self.scenario.engine_state.submit_activity(Activity::Move {
            entity,
            goal: goal.into(),
        })
    }

    pub fn d20_check_with_callback(
        &mut self,
        dc: &D20CheckDC,
        callback: EventCallback,
    ) -> &mut Self {
        let entity = self.entity();
        let event = systems::d20::check(&mut self.scenario.engine_state, entity, dc);
        self.scenario
            .engine_state
            .process_event_with_response_callback(event, callback);
        self
    }

    pub fn d20_force_outcome(&mut self, kind: D20CheckKind, outcome: D20CheckOutcome) -> &mut Self {
        let entity = self.entity();
        systems::d20::get_mut(&mut self.scenario.engine_state.world, entity, kind)
            .set_forced_outcome(ModifierSource::Custom("Test outcome".to_string()), outcome);
        self
    }

    pub fn d20_clear_forced_outcome(&mut self, kind: D20CheckKind) -> &mut Self {
        let entity = self.entity();
        systems::d20::get_mut(&mut self.scenario.engine_state.world, entity, kind)
            .clear_forced_outcome();
        self
    }

    // -- Value getters --

    pub fn component<T>(&self, f: impl FnOnce(&T))
    where
        T: Component + 'static,
    {
        f(&*systems::helpers::get_component::<T>(
            self.world(),
            self.entity(),
        ));
    }

    pub fn hp(&self) -> u32 {
        systems::helpers::get_component::<HitPoints>(self.world(), self.entity()).current()
    }

    pub fn armor_class(&self) -> i32 {
        systems::loadout::armor_class(&self.scenario.engine_state, self.entity()).total()
    }

    pub fn max_hp(&self) -> u32 {
        systems::helpers::get_component::<HitPoints>(self.world(), self.entity()).max()
    }

    pub fn is_alive(&self) -> bool {
        self.hp() > 0
    }

    pub fn movement_speed(&self) -> Length {
        systems::movement::speed(self.engine_state(), self.entity()).total_speed()
    }

    pub fn total_movement(&self) -> Length {
        systems::movement::speed(self.engine_state(), self.entity()).total_movement()
    }

    pub fn remaining_movement(&self) -> Length {
        systems::movement::speed(self.engine_state(), self.entity()).remaining_movement()
    }

    pub fn preview_attack_roll(
        &self,
        target: impl Into<String>,
        action: impl Into<ActionId>,
        slot: EquipmentSlot,
    ) -> D20Check {
        let (entity, target) = (self.entity(), self.scenario.entity(&target.into()));
        let context = ActionContext::melee_weapon(slot);

        let (_, mut check) = systems::loadout::loadout(self.world(), entity).attack_roll(
            self.world(),
            entity,
            target,
            &context,
        );
        check.set_action(action.into());
        systems::d20::preview_attack_roll(self.engine_state(), entity, target, &mut check);
        check
    }

    pub fn position(&self) -> Point3<f32> {
        systems::geometry::get_foot_position(self.world(), self.entity())
            .unwrap_or_else(|| panic!("No position for creature {:?}", self.creature()))
    }

    pub fn resource(&self, resource: impl Into<ResourceId>) -> u8 {
        let resource = resource.into();
        let resources = systems::helpers::get_component::<ResourceMap>(self.world(), self.entity());
        let Some(amount) = resources.get(&resource) else {
            panic!(
                "Expected creature {:?} to have resource {:?}, but it was not found. Current resources: {:#?}",
                self.creature(),
                resource,
                resources
            );
        };
        let ResourceBudgetKind::Flat(budget) = amount else {
            panic!(
                "Expected resource {:?} to have a flat budget, but it was {:?}",
                resource, amount
            );
        };
        budget.current_uses()
    }

    #[track_caller]
    pub fn resource_tiered(&self, resource: impl Into<ResourceId>, tier: u8) -> u8 {
        let resource = resource.into();
        let resources = systems::helpers::get_component::<ResourceMap>(self.world(), self.entity());
        let Some(amount) = resources.get(&resource) else {
            panic!(
                "Expected creature {:?} to have resource {:?}, but it was not found. Current resources: {:#?}",
                self.creature(),
                resource,
                resources
            );
        };
        let ResourceBudgetKind::Tiered(budgets) = amount else {
            panic!(
                "Expected resource {:?} to have a tiered budget, but it was {:?}",
                resource, amount
            );
        };
        let Some(budget) = budgets.get(&tier) else {
            panic!(
                "Expected resource {:?} to have a tier {} budget, but it has tiers {:?}",
                resource,
                tier,
                budgets.keys().collect::<Vec<_>>()
            );
        };
        budget.current_uses()
    }

    pub fn effect_remaining_turns(&self, effect: impl Into<EffectId>) -> Option<u32> {
        systems::effects::effect_remaining_duration(
            &self.scenario.engine_state,
            self.entity(),
            &effect.into(),
        )
        .map(|duration| duration.as_turns())
    }

    // -- Assertions --

    #[track_caller]
    pub fn assert_position(
        &mut self,
        expected: impl Into<Point3<f32>>,
        tolerance: Length,
    ) -> &mut Self {
        let expected = expected.into();
        let position = self.position();
        let distance = (position - expected).norm();
        assert!(
            distance <= tolerance.get::<meter>(),
            "Expected creature {:?} to be within {:?} m of {:?}, but it was at {:?} ({:?} m away)",
            self.creature(),
            tolerance.get::<meter>(),
            expected,
            position,
            distance
        );
        self
    }

    #[track_caller]
    pub fn assert_has_action(&mut self, action: impl Into<ActionId>) -> &mut Self {
        let action: ActionId = action.into();
        let actions = systems::actions::all_actions(self.engine_state(), self.entity());
        assert!(
            actions.contains_key(&action),
            "Expected creature {:?} to have action {:?}, but it was not found. Available actions: {:#?}",
            self.creature(),
            action,
            actions
        );
        self
    }

    #[track_caller]
    pub fn assert_no_action(&mut self, action: impl Into<ActionId>) -> &mut Self {
        let action: ActionId = action.into();
        let actions = systems::actions::all_actions(self.engine_state(), self.entity());
        assert!(
            !actions.contains_key(&action),
            "Expected creature {:?} to not have action {:?}, but it was found. Available actions: {:#?}",
            self.creature(),
            action,
            actions
        );
        self
    }

    #[track_caller]
    pub fn assert_action_available(&mut self, action: impl Into<ActionId>) -> &mut Self {
        let action: ActionId = action.into();
        let actions =
            systems::actions::available_actions(&self.scenario.engine_state, self.entity());
        assert!(
            actions.contains_key(&action),
            "Expected creature {:?} to have action {:?}, but it was not found. Available actions: {:#?}",
            self.creature(),
            action,
            actions
        );
        self
    }

    /// Whether the action (in its first context) could be performed on `target`
    /// right now, without the action builder walking the creature into range.
    #[track_caller]
    pub fn usable_on(
        &self,
        action: impl Into<ActionId>,
        target: TargetInstance,
    ) -> Result<(), ActionUsabilityError> {
        let action: ActionId = action.into();
        let actions = systems::actions::all_actions(self.engine_state(), self.entity());
        let (context, resource_cost) = actions
            .get(&action)
            .and_then(|contexts| contexts.first())
            .unwrap_or_else(|| panic!("{:?} doesn't have {action:?}", self.creature()));
        systems::actions::action_usable_on_targets(
            self.engine_state(),
            self.entity(),
            &action,
            None,
            context,
            resource_cost,
            &[target],
            &[],
        )
    }

    #[track_caller]
    pub fn assert_action_unavailable(&mut self, action: impl Into<ActionId>) -> &mut Self {
        let action: ActionId = action.into();
        let actions =
            systems::actions::available_actions(&self.scenario.engine_state, self.entity());
        assert!(
            !actions.contains_key(&action),
            "Expected creature {:?} to not have action {:?}, but it was found. Available actions: {:#?}",
            self.creature(),
            action,
            actions
        );
        self
    }

    #[track_caller]
    pub fn assert_resource(
        &mut self,
        resource: impl Into<ResourceId>,
        operator: Operator<u8>,
    ) -> &mut Self {
        let resource = resource.into();
        let current_uses = self.resource(resource.clone());
        assert!(
            operator.evaluate(&current_uses),
            "Resource {:?} expected to satisfy condition {:?} but was {:?}",
            resource,
            operator,
            current_uses
        );
        self
    }

    #[track_caller]
    pub fn assert_resource_tiered(
        &mut self,
        resource: impl Into<ResourceId>,
        tier: u8,
        operator: Operator<u8>,
    ) -> &mut Self {
        let resource = resource.into();
        let current_uses = self.resource_tiered(resource.clone(), tier);
        assert!(
            operator.evaluate(&current_uses),
            "Resource {:?} tier {} expected to satisfy condition {:?} but was {:?}",
            resource,
            tier,
            operator,
            current_uses
        );
        self
    }

    #[track_caller]
    pub fn assert_no_resource(&mut self, resource: impl Into<ResourceId>) -> &mut Self {
        let resource = resource.into();
        let resources = systems::helpers::get_component::<ResourceMap>(self.world(), self.entity());
        assert!(
            resources.get(&resource).is_none(),
            "Expected creature {:?} to not have resource {:?}, but it was found. Current resources: {:#?}",
            self.creature(),
            resource,
            resources
        );
        drop(resources);
        self
    }

    #[track_caller]
    pub fn has_effect(&self, effect_id: impl Into<EffectId>) -> bool {
        systems::effects::has_effect(self.engine_state(), self.entity(), &effect_id.into())
    }

    #[track_caller]
    pub fn assert_effect(&mut self, effect_id: impl Into<EffectId>) -> &mut Self {
        let effect_id = effect_id.into();
        let effects = systems::effects::effects(self.world(), self.entity());
        assert!(
            effects
                .iter()
                .any(|(_, instance)| instance.effect_id == effect_id),
            "Expected creature {:?} to have effect {:?}, but it was not found. Current effects: {:#?}",
            self.creature(),
            effect_id,
            effects
        );
        drop(effects);
        self
    }

    #[track_caller]
    pub fn assert_no_effect(&mut self, effect_id: impl Into<EffectId>) -> &mut Self {
        let effect_id = effect_id.into();
        let effects = systems::effects::effects(self.world(), self.entity());
        assert!(
            !effects
                .iter()
                .any(|(_, instance)| instance.effect_id == effect_id),
            "Expected creature {:?} to not have effect {:?}, but it was found. Current effects: {:#?}",
            self.creature(),
            effect_id,
            effects
        );
        drop(effects);
        self
    }

    #[track_caller]
    pub fn assert_effect_instances(
        &mut self,
        effect_id: impl Into<EffectId>,
        expected: usize,
    ) -> &mut Self {
        let effect_id = effect_id.into();
        let count = systems::effects::effects(self.world(), self.entity())
            .values()
            .filter(|instance| instance.effect_id == effect_id)
            .count();
        assert_eq!(
            count,
            expected,
            "Expected creature {:?} to have {} instances of effect {:?}, but found {}",
            self.creature(),
            expected,
            effect_id,
            count
        );
        self
    }

    #[track_caller]
    pub fn assert_damage_resistance(&mut self, damage_type: DamageType) -> &mut Self {
        let resistances =
            systems::helpers::get_component::<DamageResistances>(self.world(), self.entity());
        assert!(
            resistances.effective_resistance(damage_type).is_some(),
            "Expected creature {:?} to have {:?} resistance, but it was not found. Current resistances: {:#?}",
            self.creature(),
            damage_type,
            resistances
        );
        drop(resistances);
        self
    }

    #[track_caller]
    pub fn assert_no_damage_resistance(&mut self, damage_type: DamageType) -> &mut Self {
        let resistances =
            systems::helpers::get_component::<DamageResistances>(self.world(), self.entity());
        assert!(
            resistances.effective_resistance(damage_type).is_none(),
            "Expected creature {:?} to not have {:?} resistance, but it was found. Current resistances: {:#?}",
            self.creature(),
            damage_type,
            resistances
        );
        drop(resistances);
        self
    }

    #[track_caller]
    pub fn assert_on_cooldown(&mut self, action_id: impl Into<ActionId>) -> &mut Self {
        let action_id = action_id.into();
        let cooldown = systems::actions::on_cooldown(self.world(), self.entity(), &action_id);
        assert!(
            cooldown.is_some(),
            "Expected creature {:?} to have action {:?} on cooldown, but it was not found",
            self.creature(),
            action_id,
        );
        self
    }

    #[track_caller]
    pub fn assert_experience(&mut self, operator: Operator<u32>) -> &mut Self {
        let current =
            systems::helpers::get_component::<CharacterLevels>(self.world(), self.entity())
                .experience();
        assert!(
            operator.evaluate(&current),
            "Expected creature {:?} to have experience satisfying condition {:?}, but it was {:?}",
            self.creature(),
            operator,
            current
        );
        self
    }

    #[track_caller]
    pub fn assert_hp(&mut self, operator: Operator<u32>) -> &mut Self {
        let current = self.hp();
        assert!(
            operator.evaluate(&current),
            "Expected creature {:?} to have HP satisfying condition {:?}, but it was {:?}",
            self.creature(),
            operator,
            current
        );
        self
    }

    #[track_caller]
    pub fn assert_movement_speed(&mut self, operator: Operator<Length>) -> &mut Self {
        let speed = self.movement_speed();
        assert!(
            operator.evaluate(&speed),
            "Expected creature {:?} to have movement speed satisfying condition {:?}, but it was {:?}",
            self.creature(),
            operator,
            speed
        );
        self
    }

    #[track_caller]
    pub fn assert_free_movement(
        &mut self,
        source: ModifierSource,
        operator: Operator<f32>,
    ) -> &mut Self {
        let speed = systems::movement::speed(self.engine_state(), self.entity());
        assert!(
            speed
                .free_movement_multipliers()
                .get(&source)
                .map(|v| operator.evaluate(v))
                .unwrap_or(false),
            "Expected creature {:?} to have free multiplier movement from {:?} satisfying condition {:?}, but it has: {:#?}",
            self.creature(),
            source,
            operator,
            speed.free_movement_multipliers()
        );
        self
    }

    #[track_caller]
    pub fn assert_d20_ability(&mut self, kind: &D20CheckKind, ability: &Ability) -> &mut Self {
        let d20_check = self.get_d20_check(kind);
        assert_eq!(
            d20_check.ability(),
            Some(*ability),
            "Expected creature {:?} to have ability {:?} on {:?} check, but it was {:?}",
            self.creature(),
            ability,
            kind,
            d20_check.ability()
        );
        self
    }

    #[track_caller]
    pub fn assert_d20_advantage(
        &mut self,
        kind: &D20CheckKind,
        source: &ModifierSource,
        advantage_type: AdvantageType,
    ) -> &mut Self {
        {
            let d20_check = self.get_d20_check(kind);
            assert!(
                d20_check
                    .advantage_tracker()
                    .summary()
                    .get(source)
                    .map(|a| *a == advantage_type)
                    .unwrap_or(false),
                "Expected creature {:?} to have {:?} {:?} on {:?} check, but it was not found. Current advantages: {:#?}",
                self.creature(),
                advantage_type,
                source,
                kind,
                d20_check.advantage_tracker().summary()
            );
        }

        self
    }

    #[track_caller]
    pub fn assert_d20_no_advantage(
        &mut self,
        kind: &D20CheckKind,
        source: &ModifierSource,
        advantage_type: AdvantageType,
    ) -> &mut Self {
        {
            let d20_check = self.get_d20_check(kind);
            assert!(
                d20_check
                    .advantage_tracker()
                    .summary()
                    .get(source)
                    .map(|a| *a != advantage_type)
                    .unwrap_or(true),
                "Expected creature {:?} to not have {:?} {:?} on {:?} check, but it was found. Current advantages: {:#?}",
                self.creature(),
                advantage_type,
                source,
                kind,
                d20_check.advantage_tracker().summary()
            );
        }

        self
    }

    #[track_caller]
    pub fn assert_d20_crit_threshold_reduction(
        &mut self,
        kind: &D20CheckKind,
        source: &ModifierSource,
        operator: Operator<i32>,
    ) -> &mut Self {
        {
            let d20_check = self.get_d20_check(kind);
            let reduction = d20_check.crit_threshold_reduction().get(source);
            assert!(
                reduction.map(|r| operator.evaluate(r)).unwrap_or(false),
                "Expected creature {:?} to have critical threshold reduction from {:?} on {:?} check satisfying condition {:?}, but it was {:?}. Current reductions: {:#?}",
                self.creature(),
                source,
                kind,
                operator,
                reduction,
                d20_check.crit_threshold_reduction()
            );
        }

        self
    }

    fn get_d20_check(&self, kind: &D20CheckKind) -> D20Check {
        let mut d20_check = (*systems::d20::get(self.world(), self.entity(), kind.clone())).clone();

        systems::effects::effects(self.world(), self.entity()).pre_d20_check(
            &self.scenario.engine_state,
            self.entity(),
            &mut d20_check,
        );

        d20_check
    }

    /// See [`Self::assert_concentration_on`] for zones and summoned creatures
    #[track_caller]
    pub fn assert_concentration(&mut self, effect_id: impl Into<EffectId>) -> &mut Self {
        let effect_id = effect_id.into();
        self.assert_concentration_instance(
            &effect_id,
            |instance| matches!(instance, ConcentrationInstance::Effect { effect, .. } if *effect == effect_id),
        )
    }

    /// For spells that created an entity, rather than applying an effect
    #[track_caller]
    pub fn assert_concentration_on(&mut self, entity: Entity) -> &mut Self {
        let expected =
            ConcentrationInstance::Entity(EntityIdentifier::from_world(self.world(), entity));
        self.assert_concentration_instance(&expected, |instance| *instance == expected)
    }

    #[track_caller]
    fn assert_concentration_instance(
        &mut self,
        expected: &dyn Debug,
        is_expected: impl Fn(&ConcentrationInstance) -> bool,
    ) -> &mut Self {
        let spellbook = systems::helpers::get_component::<Spellbook>(self.world(), self.entity());
        let instances = spellbook.concentration_tracker().instances();
        assert!(
            instances.iter().any(is_expected),
            "Expected creature {:?} to be concentrating on {:?}, but it was not found. Current concentration instances: {:#?}",
            self.creature(),
            expected,
            instances
        );
        drop(spellbook);
        self
    }

    #[track_caller]
    pub fn assert_no_concentration(&mut self) -> &mut Self {
        let spellbook = systems::helpers::get_component::<Spellbook>(self.world(), self.entity());
        assert!(
            spellbook.concentration_tracker().instances().is_empty(),
            "Expected creature {:?} to not be concentrating, but it has concentration instances: {:#?}",
            self.creature(),
            spellbook.concentration_tracker().instances()
        );
        drop(spellbook);
        self
    }

    #[track_caller]
    pub fn assert_armor_class(&mut self, modifiers: &FlatModifierMap) -> &mut Self {
        let entity = self.entity();
        let armor_class = systems::loadout::armor_class(&self.scenario.engine_state, entity);
        assert_eq!(
            armor_class.modifiers(),
            modifiers,
            "Expected creature {:?} to have armor class modifiers {:#?}, but it was {:#?}",
            self.creature(),
            modifiers,
            armor_class.modifiers()
        );
        self
    }

    #[track_caller]
    pub fn assert_inventory(&mut self, items: &[&str]) -> &mut Self {
        let expected = items
            .iter()
            .map(|&item| ItemId::from(item))
            .collect::<Vec<_>>();
        let inventory = systems::helpers::get_component::<Inventory>(self.world(), self.entity());
        assert_eq!(
            inventory.items(),
            expected.as_slice(),
            "Unexpected inventory for creature {:?}",
            self.creature()
        );
        drop(inventory);
        self
    }

    pub fn equipped_item(&self, slot: &EquipmentSlot) -> Option<ItemId> {
        systems::helpers::get_component::<Loadout>(self.world(), self.entity())
            .item_in_slot(slot)
            .cloned()
    }

    #[track_caller]
    pub fn assert_equipped(&mut self, slot: &EquipmentSlot, item: Option<&str>) -> &mut Self {
        let expected = item.map(ItemId::from);
        let loadout = systems::helpers::get_component::<Loadout>(self.world(), self.entity());
        assert_eq!(
            loadout.item_in_slot(slot),
            expected.as_ref(),
            "Unexpected item in {slot:?} for creature {:?}",
            self.creature()
        );
        drop(loadout);
        self
    }

    #[track_caller]
    pub fn assert_activity_state(&mut self, expected: ActivityStateTag) -> &mut Self {
        let activity_state =
            systems::helpers::get_component::<ActivityState>(self.world(), self.entity());
        assert_eq!(
            activity_state.tag(),
            expected,
            "Expected creature {:?} to have activity state {:?}, but it was {:?}",
            self.creature(),
            expected,
            activity_state.tag()
        );
        drop(activity_state);
        self
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Operator<T> {
    Equal(T),
    NotEqual(T),
    Greater(T),
    Less(T),
    AtLeast(T),
    AtMost(T),
}

impl<T: PartialOrd + PartialEq> Operator<T> {
    pub fn evaluate(&self, value: &T) -> bool {
        match self {
            Operator::Equal(target) => value == target,
            Operator::NotEqual(target) => value != target,
            Operator::Greater(target) => value > target,
            Operator::Less(target) => value < target,
            Operator::AtLeast(target) => value >= target,
            Operator::AtMost(target) => value <= target,
        }
    }
}

// TODO: Not sure if this is overkill?
pub struct ScenarioEventFilterBuilder<'s> {
    scenario: &'s Scenario,
    actor: Option<Entity>,
    scope: Option<EventScope>,
    kind: Option<EventFilterKind>,
    parent: Option<EventKindTag>,
}

impl ScenarioEventFilterBuilder<'_> {
    pub fn actor(mut self, handle: impl Into<String>) -> Self {
        let handle = handle.into();
        self.actor = Some(self.scenario.entity(&handle));
        self
    }

    /// Only events that happened in the scenario's encounter
    #[track_caller]
    pub fn in_encounter(mut self) -> Self {
        let encounter_id = self
            .scenario
            .encounter_id
            .expect("Scenario has no encounter");
        self.scope = Some(EventScope::Encounter(encounter_id));
        self
    }

    /// Only events that are children of an event of this kind
    pub fn parent(mut self, parent: EventKindTag) -> Self {
        self.parent = Some(parent);
        self
    }

    pub fn action_requested(mut self, action_id: impl Into<ActionId>) -> Self {
        self.kind = Some(EventFilterKind::ActionRequested {
            action_id: action_id.into(),
        });
        self
    }

    pub fn action_performed(mut self, action_id: impl Into<ActionId>) -> Self {
        self.kind = Some(EventFilterKind::ActionPerformed {
            action_id: action_id.into(),
        });
        self
    }

    pub fn d20_modifier<T>(mut self, kind: D20CheckKind, source: ModifierSource, value: T) -> Self
    where
        T: Into<ModifierKind>,
    {
        self.kind = Some(EventFilterKind::D20Check {
            kind,
            modifier: Some((source, value.into())),
            advantage: None,
            roll_mode: None,
            dc: None,
        });
        self
    }

    pub fn d20_advantage(
        mut self,
        kind: D20CheckKind,
        source: ModifierSource,
        advantage_type: AdvantageType,
    ) -> Self {
        self.kind = Some(EventFilterKind::D20Check {
            kind,
            modifier: None,
            advantage: Some((source, advantage_type)),
            roll_mode: None,
            dc: None,
        });
        self
    }

    pub fn d20_roll_mode(mut self, kind: D20CheckKind, roll_mode: RollMode) -> Self {
        self.kind = Some(EventFilterKind::D20Check {
            kind,
            modifier: None,
            advantage: None,
            roll_mode: Some(roll_mode),
            dc: None,
        });
        self
    }

    pub fn d20_dc(mut self, kind: D20CheckKind, dc: i32) -> Self {
        self.kind = Some(EventFilterKind::D20Check {
            kind,
            modifier: None,
            advantage: None,
            roll_mode: None,
            dc: Some(dc),
        });
        self
    }

    pub fn damage_roll(mut self, damage: DamageComponent) -> Self {
        self.kind = Some(EventFilterKind::DamageRoll { damage });
        self
    }

    pub fn damage_dealt(mut self, target: impl Into<String>, damage: DamageComponent) -> Self {
        let target = target.into();
        let target = self.scenario.entity(&target);
        self.kind = Some(EventFilterKind::DamageDealt { target, damage });
        self
    }

    pub fn heal_roll(mut self, target: impl Into<String>, healing: ModifierMap) -> Self {
        let target = self.scenario.entity(&target.into());
        self.kind = Some(EventFilterKind::HealRoll { target, healing });
        self
    }

    pub fn life_state_changed(mut self, entity: impl Into<String>, new_state: LifeState) -> Self {
        let entity = self.scenario.entity(&entity.into());
        self.kind = Some(EventFilterKind::LifeStateChanged { entity, new_state });
        self
    }

    pub fn item_picked_up(mut self, entity: impl Into<String>, item: impl Into<ItemId>) -> Self {
        let entity = self.scenario.entity(&entity.into());
        self.kind = Some(EventFilterKind::ItemPickedUp {
            entity,
            item: item.into(),
        });
        self
    }

    fn build(&self) -> EventFilter {
        EventFilter::new({
            let actor = self.actor;
            let scope = self.scope;
            let kind = self.kind.clone();
            move |event| {
                if scope.is_some_and(|scope| scope != event.scope) {
                    return false;
                }

                if let Some(actor) = actor
                    && let Some(event_actor) = event.actor()
                    && actor != event_actor
                {
                    return false;
                }

                if let Some(kind) = &kind {
                    kind.matches(event)
                } else {
                    true
                }
            }
        })
    }

    pub fn filter(&self) -> Vec<&Event> {
        let event_log = &self.scenario.engine_state.event_log;
        self.scenario
            .filter_events(self.build())
            .into_iter()
            .filter(|event| {
                let Some(expected_parent) = self.parent else {
                    return true;
                };
                event
                    .parent
                    .and_then(|parent| event_log.get(&parent))
                    .is_some_and(|parent| {
                        EventKindTag::from(&parent.kind) == expected_parent
                            && parent.children.contains(&event.id)
                    })
            })
            .collect()
    }

    #[track_caller]
    pub fn assert_event(&self) {
        assert!(
            !self.filter().is_empty(),
            "Expected event matching filter, but no such event was found. \
            \n--- \
            \nFilter: {:?} \
            \n--- \
            \nEvent log: {}",
            self,
            self.dump_event_log()
        );
    }

    #[track_caller]
    pub fn assert_event_count(&self, expected_count: usize) {
        let events = self.filter();
        assert!(
            events.len() == expected_count,
            "Expected {} events matching filter, but found {}. \
            \n--- \
            \nFilter: {:?} \
            \n--- \
            \nEvent log: {}",
            expected_count,
            events.len(),
            self,
            self.dump_event_log()
        );
    }

    /// The full log is far too big for a panic message, so it goes to
    /// `target/event_logs/<test name>.log` and the message just links to it
    fn dump_event_log(&self) -> String {
        let test_name = std::thread::current()
            .name()
            .unwrap_or("unnamed")
            .replace("::", "__");
        let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
            .parent()
            .unwrap()
            .join("target")
            .join("event_logs");
        let path = dir.join(format!("{test_name}.log"));

        let contents = format!("{:#?}", self.scenario.engine_state.event_log.events);
        match fs::create_dir_all(&dir).and_then(|_| fs::write(&path, contents)) {
            Ok(()) => path.display().to_string(),
            Err(err) => format!("<failed to write {}: {err}>", path.display()),
        }
    }
}

impl std::fmt::Debug for ScenarioEventFilterBuilder<'_> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("ScenarioEventFilterBuilder")
            .field("actor", &self.actor)
            .field("scope", &self.scope)
            .field("parent", &self.parent)
            .field("kind", &self.kind)
            .finish()
    }
}

#[derive(Debug, Clone)]
pub enum EventFilterKind {
    ActionRequested {
        action_id: ActionId,
    },
    ActionPerformed {
        action_id: ActionId,
    },
    D20Check {
        kind: D20CheckKind,
        modifier: Option<(ModifierSource, ModifierKind)>,
        advantage: Option<(ModifierSource, AdvantageType)>,
        roll_mode: Option<RollMode>,
        dc: Option<i32>,
    },
    DamageRoll {
        damage: DamageComponent,
    },
    DamageDealt {
        target: Entity,
        damage: DamageComponent,
    },
    HealRoll {
        target: Entity,
        healing: ModifierMap,
    },
    LifeStateChanged {
        entity: Entity,
        new_state: LifeState,
    },
    ItemPickedUp {
        entity: Entity,
        item: ItemId,
    },
}

impl EventFilterKind {
    pub fn matches(&self, event: &Event) -> bool {
        match (self, &event.kind) {
            (
                EventFilterKind::ActionRequested { action_id },
                EventKind::ActionRequested { action },
            ) => {
                return action.action_id == *action_id;
            }

            (
                EventFilterKind::ActionPerformed { action_id },
                EventKind::ActionResult { action, .. },
            ) => {
                let Some(result_action) = action else {
                    return false;
                };
                return result_action == action_id;
            }

            (
                EventFilterKind::D20Check {
                    kind,
                    modifier,
                    advantage,
                    roll_mode,
                    dc: expected_dc,
                },
                EventKind::D20CheckResolved { result, dc, .. },
            ) => {
                if *kind != dc.kind() {
                    return false;
                }

                if let Some(expected_dc) = expected_dc
                    && dc.total() != *expected_dc
                {
                    return false;
                }

                if let Some((modifier_source, modifier_value)) = modifier {
                    let Some(event_modifier) = result.modifier_result.get(modifier_source) else {
                        return false;
                    };

                    if !event_modifier.matches_kind(modifier_value) {
                        return false;
                    }
                }

                if let Some((advantage_source, advantage_type)) = advantage
                    && !result
                        .advantage_tracker()
                        .summary()
                        .get(advantage_source)
                        .map(|a| *a == *advantage_type)
                        .unwrap_or(false)
                {
                    return false;
                }

                if let Some(roll_mode) = roll_mode
                    && result.advantage_tracker().roll_mode() != *roll_mode
                {
                    return false;
                }

                true
            }

            (
                EventFilterKind::DamageRoll {
                    damage: expected_damage,
                },
                EventKind::DamageRollResolved { result, .. },
            ) => {
                for component in &result.components {
                    if component.damage_type == expected_damage.damage_type
                        && result_contains_expected(expected_damage.modifiers(), &component.result)
                    {
                        return true;
                    }
                }

                false
            }

            (
                EventFilterKind::HealRoll { target, healing },
                EventKind::ActionResult { result, .. },
            ) => {
                return result.target.id() == *target
                    && result.components().iter().any(|component| {
                        matches!(component, ActionResultComponent::Healing(result)
                            if result.healing.matches_map(healing))
                    });
            }

            (
                EventFilterKind::DamageDealt {
                    target: expected_target,
                    damage: expected_damage,
                },
                EventKind::ActionResult { result, .. },
            ) => {
                if result.target.id() != *expected_target {
                    return false;
                }

                for component in result.components() {
                    if let ActionResultComponent::Damage(damage_result) = component
                        && let Some(damage_result) = &damage_result.damage_taken
                    {
                        for component in &damage_result.components {
                            if component.damage_type == expected_damage.damage_type
                                && result_contains_expected(
                                    expected_damage.modifiers(),
                                    &component.original,
                                )
                            {
                                return true;
                            }
                        }
                    }
                }

                false
            }

            (
                EventFilterKind::LifeStateChanged {
                    entity: expected_entity,
                    new_state: expected_state,
                },
                EventKind::LifeStateChanged {
                    entity, new_state, ..
                },
            ) => entity.id() == *expected_entity && new_state == expected_state,

            (
                EventFilterKind::ItemPickedUp {
                    entity: expected_entity,
                    item: expected_item,
                },
                EventKind::ItemPickedUp { entity, item },
            ) => entity.id() == *expected_entity && item == expected_item,

            _ => false,
        }
    }
}

fn result_contains_expected(expected: &ModifierMap, result: &ModifierResult) -> bool {
    expected.iter().all(|(source, expected_kind)| {
        result
            .get(source)
            .map(|r| r.matches_kind(expected_kind))
            .unwrap_or(false)
    })
}
