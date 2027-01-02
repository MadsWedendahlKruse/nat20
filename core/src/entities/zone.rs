use std::{collections::BTreeSet, convert::Infallible, mem, ops::Deref, sync::Arc};

use hecs::{Bundle, Entity, World};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
use tracing::debug;

use crate::{
    components::{
        actions::{
            action::{ActionConditionResolution, ActionContext, ActionPhaseSpec},
            execution::{ActionExecutor, Executing, PhaseState},
            targeting::{AreaShape, EntityFilter, TargetInstance},
        },
        conjured::Conjured,
        effects::effect::EffectInstance,
        id::{EffectId, EntityIdentifier, IdProvider, ZoneId},
        modifier::ModifierSource,
        time::{Lifetime, TimeDuration},
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        event::{
            CallbackResult, Event, EventCallback, EventFilter, EventKind, EventKindTag,
            EventListener, EventScope, ListenerSource,
        },
    },
    entities::{
        self,
        common::{EntityTemplate, EntityUpdater},
    },
    registry::registry::ZonesRegistry,
    systems::{
        self,
        entities::EntityKind,
        geometry::{Pose, ShapeTransform},
    },
};

pub type ShapeFunction = dyn Fn(&World, Entity, &ActionContext) -> AreaShape + Send + Sync;

pub struct Zone {
    pub id: ZoneId,
    pub shape: Arc<ShapeFunction>,
    pub allowed_entities: Vec<EntityFilter>,
    /// Everyone it affects has these for as long as they're inside
    pub effects_while_inside: Vec<EffectId>,
    pub triggers: Vec<ZoneTrigger>,
}

pub struct ZoneTrigger {
    /// Which events set it off, if their actor is inside. However many of them happen, a
    /// creature only does so once per turn.
    pub events: Vec<EventKindTag>,
    pub phase: ActionPhaseSpec,
}

impl IdProvider for Zone {
    type Id = ZoneId;

    fn id(&self) -> &Self::Id {
        &self.id
    }
}

impl Zone {
    fn affects(&self, world: &World, owner: Entity, creature: Entity) -> bool {
        self.allowed_entities
            .iter()
            .all(|filter| filter.matches(world, creature, Some(owner)))
    }
}

/// What a zone is, which doesn't change after it's spawned. Where it is and who's in it
/// are components of their own, and so is who it belongs to (`Conjured`).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ZoneInstance {
    pub(crate) id: ZoneId,
    /// `None`: stays where it was created
    follows: Option<EntityIdentifier>,
}

fn owner(world: &World, zone: Entity) -> Entity {
    systems::helpers::get_component::<Conjured>(world, zone).conjurer()
}

/// Every creature inside the zone, whether the zone affects them or not. Otherwise e.g.
/// being revived in there would look like entering it.
#[derive(Debug, Clone, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct ZoneOccupants(BTreeSet<Entity>);

impl Deref for ZoneOccupants {
    type Target = BTreeSet<Entity>;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

/// Which of the zone's triggers a creature set off, as an index
type Triggered = (usize, EntityIdentifier);

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct ZoneTriggers {
    /// What the zone still has to deal with, once it's done waiting for reactions
    queue: Vec<Triggered>,
    /// What has already been triggered on the current turn
    triggered: Vec<Triggered>,
}

/// The area a zone covers. Not part of [`systems::geometry::get_shape`], since zones
/// shouldn't e.g. block line of sight.
pub fn get_zone_shape(world: &World, entity: Entity) -> Option<ShapeTransform> {
    let instance = world.get::<&ZoneInstance>(entity).ok()?;
    let pose = world.get::<&Pose>(entity).ok()?;
    let conjured = world.get::<&Conjured>(entity).ok()?;
    let zone = ZonesRegistry::get(&instance.id)?;

    // An emanation starts at the edge of this creature, so it depends on how big they are.
    // Where the zone is only depends on its pose.
    let emanates_from = instance
        .follows
        .as_ref()
        .and_then(|followed| followed.live_entity(world))
        .unwrap_or(conjured.conjurer());
    systems::geometry::get_shape(world, emanates_from)?;

    let shape = (zone.shape)(world, conjured.conjurer(), &conjured.action.context);
    // TODO: Cones and lines also need a direction
    Some(shape.parry3d_shape(world, emanates_from, false, &pose.translation.vector.into()))
}

#[derive(Bundle, Debug, Clone)]
pub struct ZoneBundle {
    entity_kind: EntityKind,
    zone: ZoneInstance,
    conjured: Conjured,
    pose: Pose,
    occupants: ZoneOccupants,
    triggers: ZoneTriggers,
    /// To execute the zone's triggers on behalf of its owner, as part of the cast that
    /// created it
    action_executor: ActionExecutor,
}

pub struct ZoneUpdater;

impl EntityUpdater for ZoneUpdater {
    fn should_update(&self, engine_state: &EngineState, entity: Entity) -> bool {
        // Without its owner it only has to disappear
        systems::conjured::conjurer(&engine_state.world, entity)
            .is_none_or(|owner| systems::entities::should_update(engine_state, owner))
    }

    fn update(&self, engine_state: &mut EngineState, _delta_time: f32, entity: Entity) {
        if systems::conjured::has_ended(&engine_state.world, entity) {
            let _ = engine_state.despawn(entity);
            return;
        }
        let zone = {
            let instance =
                systems::helpers::get_component::<ZoneInstance>(&engine_state.world, entity);
            ZonesRegistry::get(&instance.id)
        };
        let Some(zone) = zone else {
            return;
        };

        refresh(engine_state, entity, zone);
        trigger_queued(engine_state, entity, zone);
    }
}

pub fn register_listener(engine_state: &mut EngineState, entity: Entity) {
    let zone = {
        let instance = systems::helpers::get_component::<ZoneInstance>(&engine_state.world, entity);
        ZonesRegistry::get(&instance.id)
    };
    let Some(zone) = zone else {
        return;
    };

    // Every zone has to know when it's a new turn to clear who has triggered it
    let mut kinds = vec![EventKindTag::TurnStarted];
    for kind in zone.triggers.iter().flat_map(|trigger| &trigger.events) {
        if !kinds.contains(kind) {
            kinds.push(*kind);
        }
    }

    engine_state.event_dispatcher.register_listener(
        EventListener::new(
            EventFilter::new(move |event| match &event.kind {
                EventKind::ZoneEntered { zone, .. } => zone.id() == entity,
                _ => true,
            }),
            EventCallback::new(move |engine_state, event, _| {
                on_event(engine_state, entity, zone, event);
                CallbackResult::None
            }),
            ListenerSource::Entity(entity),
            false,
        )
        .with_kinds(kinds),
    );
}

fn on_event(engine_state: &mut EngineState, entity: Entity, zone: &Zone, event: &Event) {
    if let EventKind::TurnStarted { entity: creature } = &event.kind {
        forget_triggered(engine_state, entity, creature.id(), event.scope);
    }

    let Some(actor) = event.actor() else {
        return;
    };
    let kind = EventKindTag::from(&event.kind);
    if !zone
        .triggers
        .iter()
        .any(|trigger| trigger.events.contains(&kind))
    {
        return;
    }

    // Whoever announces it waits until everyone has entered before triggering the zone,
    // so that it affects them all at once
    if kind == EventKindTag::ZoneEntered {
        queue_triggers(&mut engine_state.world, entity, zone, kind, actor);
        return;
    }

    // Either of them could have moved since the last update
    refresh(engine_state, entity, zone);
    let is_inside = systems::helpers::get_component::<ZoneOccupants>(&engine_state.world, entity)
        .contains(&actor);
    if is_inside {
        queue_triggers(&mut engine_state.world, entity, zone, kind, actor);
    }
    trigger_queued(engine_state, entity, zone);
}

/// In an encounter it's a new turn for everyone in it, no matter whose it is
fn forget_triggered(
    engine_state: &mut EngineState,
    zone: Entity,
    creature: Entity,
    scope: EventScope,
) {
    let mut triggers =
        systems::helpers::get_component_clone::<ZoneTriggers>(&engine_state.world, zone);
    triggers.triggered.retain(|(_, triggered)| {
        triggered
            .live_entity(&engine_state.world)
            .is_some_and(|triggered| {
                let is_new_turn = triggered == creature
                    || scope != EventScope::Global
                        && engine_state.scope_id_for_entity(triggered) == scope;
                !is_new_turn
            })
    });
    *systems::helpers::get_component_mut::<ZoneTriggers>(&mut engine_state.world, zone) = triggers;
}

/// Announces everyone who entered. Doesn't trigger the zone yet.
fn refresh(engine_state: &mut EngineState, entity: Entity, zone: &Zone) {
    follow(&mut engine_state.world, entity);
    let entered = update_occupants(&mut engine_state.world, entity);
    update_effects(engine_state, entity, zone);

    for creature in entered {
        let world = &engine_state.world;
        engine_state.process_event(Event::new(EventKind::ZoneEntered {
            zone: EntityIdentifier::from_world(world, entity),
            entity: EntityIdentifier::from_world(world, creature),
        }));
    }
}

/// Stays put if the creature it follows is gone
fn follow(world: &mut World, entity: Entity) {
    let position = systems::helpers::get_component::<ZoneInstance>(world, entity)
        .follows
        .as_ref()
        .and_then(|followed| followed.live_entity(world))
        .and_then(|followed| systems::geometry::get_shape(world, followed))
        .map(|shape| shape.position());

    if let Some(position) = position {
        systems::geometry::teleport_to(world, entity, &position.into());
    }
}

/// Returns who entered
fn update_occupants(world: &mut World, entity: Entity) -> Vec<Entity> {
    let Some(shape) = get_zone_shape(world, entity) else {
        return Vec::new();
    };
    let inside = systems::geometry::entities_in_shape(
        world,
        shape.shape.as_ref(),
        &shape.transform,
        &[EntityFilter::Creatures],
        None,
    );

    let occupants = systems::helpers::get_component_mut::<ZoneOccupants>(world, entity);
    let entered = inside
        .iter()
        .copied()
        .filter(|creature| !occupants.contains(creature))
        .collect();
    occupants.0 = inside.into_iter().collect();
    entered
}

/// Compares who should have the zone's effects with who does, rather than only looking at
/// who enters and leaves, since whether it affects someone can also change while they're
/// inside, e.g. if they die
fn update_effects(engine_state: &mut EngineState, entity: Entity, zone: &Zone) {
    if zone.effects_while_inside.is_empty() {
        return;
    }

    let world = &engine_state.world;
    let action = systems::helpers::get_component_clone::<Conjured>(world, entity).action;
    let owner = action.actor.id();
    let affected: Vec<Entity> = systems::helpers::get_component::<ZoneOccupants>(world, entity)
        .iter()
        .copied()
        .filter(|creature| zone.affects(world, owner, *creature))
        .collect();
    let lifetime = Lifetime::WhileInside { zone: entity };
    let current = systems::effects::entities_with_effect_lifetime(world, &lifetime);

    for creature in &current {
        if !affected.contains(creature) {
            systems::effects::remove_effects_by_lifetime(engine_state, *creature, &lifetime);
        }
    }
    for creature in affected {
        if current.contains(&creature) {
            continue;
        }
        for effect_id in &zone.effects_while_inside {
            let effect = EffectInstance::new(
                effect_id.clone(),
                ModifierSource::Action(action.action_id.clone()),
                lifetime,
                Some(action.actor),
                ActionConditionResolution::Unconditional,
                None,
            );
            systems::effects::add_and_announce_effect(
                engine_state,
                creature,
                effect,
                Some(&action.context),
            );
        }
    }
}

/// Does nothing if the entity isn't a zone
pub fn remove_effects(engine_state: &mut EngineState, entity: Entity) {
    let lifetime = Lifetime::WhileInside { zone: entity };
    for creature in systems::effects::entities_with_effect_lifetime(&engine_state.world, &lifetime)
    {
        systems::effects::remove_effects_by_lifetime(engine_state, creature, &lifetime);
    }
}

/// Skips the triggers the creature has already set off this turn, and all of them if the
/// zone doesn't affect it
fn queue_triggers(
    world: &mut World,
    entity: Entity,
    zone: &Zone,
    kind: EventKindTag,
    creature: Entity,
) {
    if !zone.affects(world, owner(world, entity), creature) {
        return;
    }

    let identifier = EntityIdentifier::from_world(world, creature);
    let triggers = systems::helpers::get_component_mut::<ZoneTriggers>(world, entity);
    for (index, trigger) in zone.triggers.iter().enumerate() {
        let triggered = (index, identifier);
        if trigger.events.contains(&kind) && !triggers.triggered.contains(&triggered) {
            debug!("{:?} sets off trigger {} of {:?}", creature, index, entity);
            triggers.triggered.push(triggered);
            triggers.queue.push(triggered);
        }
    }
}

/// Affects everyone in the queue at once, unless the zone is still waiting for reactions
fn trigger_queued(engine_state: &mut EngineState, entity: Entity, zone: &Zone) {
    // It might have been waiting for a reaction to one of the other triggers
    systems::actions::run_execution(engine_state, entity);
    // Unlike the execution itself, this is also there while the execution is running
    if engine_state.world.get::<&Executing>(entity).is_ok() {
        return;
    }

    // The zone is gone if one of its own triggers just broke its caster's concentration
    let queue = match engine_state
        .world
        .query_one_mut::<&mut ZoneTriggers>(entity)
    {
        Ok(triggers) if !triggers.queue.is_empty() => mem::take(&mut triggers.queue),
        _ => return,
    };

    let world = &engine_state.world;
    let position = systems::helpers::get_component::<Pose>(world, entity)
        .translation
        .vector
        .into();
    let mut action_data = systems::helpers::get_component_clone::<Conjured>(world, entity).action;
    // The zone is the only target, so each trigger is a single phase with everyone in it
    action_data.targets = vec![TargetInstance::Point(position)];

    let mut phases = Vec::new();
    for (index, trigger) in zone.triggers.iter().enumerate() {
        let creatures: Vec<Entity> = queue
            .iter()
            .filter(|(triggered, _)| *triggered == index)
            .filter_map(|(_, creature)| creature.live_entity(world))
            .collect();
        if !creatures.is_empty() {
            phases.extend(PhaseState::from_specs(
                &action_data,
                &[&trigger.phase],
                |_, _| creatures.clone(),
            ));
        }
    }
    if phases.is_empty() {
        return;
    }

    systems::actions::start_execution(engine_state, entity, action_data, phases);
    systems::actions::run_execution(engine_state, entity);
}

/// Creates a zone as part of an action
#[derive(Debug, Clone, Serialize, Deserialize, JsonSchema)]
#[serde(deny_unknown_fields)]
pub struct ZonePayload {
    pub zone_id: ZoneId,
    /// Ends at the start of the caster's turn
    pub duration: TimeDuration,
}

pub struct ZoneTemplate {
    pub payload: ZonePayload,
    pub action: ActionData,
    pub anchor: TargetInstance,
}

impl EntityTemplate for ZoneTemplate {
    type TemplateError = Infallible;

    fn spawn(
        &self,
        engine_state: &mut EngineState,
        id: Option<Entity>,
    ) -> Result<Entity, Self::TemplateError> {
        let pose = self
            .anchor
            .position(&engine_state.world)
            .map_or_else(Pose::default, Pose::from);
        let follows = match &self.anchor {
            TargetInstance::Entity { entity, .. } => Some(entity.clone()),
            TargetInstance::Point(_) => None,
        };
        let conjured = Conjured::new(&engine_state.world, &self.action, self.payload.duration);

        let entity = entities::common::spawn_bundle(
            engine_state,
            ZoneBundle {
                entity_kind: EntityKind::Zone,
                zone: ZoneInstance {
                    id: self.payload.zone_id.clone(),
                    follows,
                },
                conjured,
                pose,
                occupants: ZoneOccupants::default(),
                triggers: ZoneTriggers::default(),
                action_executor: ActionExecutor::default(),
            },
            id,
        );
        register_listener(engine_state, entity);
        Ok(entity)
    }
}

// TODO: No content has a zone with several triggers yet, move this test when that
// is implemented in the content system
#[cfg(test)]
mod tests {
    use serde_json::{Value, json};

    use super::*;
    use crate::{
        components::{
            ability::Ability,
            d20::{D20CheckKind, D20CheckOutcome},
            saving_throw::SavingThrowKind,
        },
        registry::serialize::zone::ZoneDefinition,
        test_utils::{players::HOST, scenario::Scenario},
    };

    fn zone(rules: Value) -> Zone {
        serde_json::from_value::<ZoneDefinition>(json!({
            "id": "nat20_core::zone.test",
            "shape": { "emmanation": { "radius": "15 ft" } },
            "allowed_targets": [],
            "rules": rules
        }))
        .unwrap()
        .into()
    }

    /// Also returns the entity of the zone, which only the cleric is inside
    fn cleric_with_zone() -> (Scenario, Entity) {
        let mut scenario = Scenario::new();
        scenario
            .spawn_hero("cleric", "hero.cleric")
            .level(5)
            .position([0.0, 0.0, 0.0], false)
            .spawn();
        scenario
            .probe("cleric")
            .act("action.spirit_guardians")
            .variant("variant.spirit_guardians.radiant")
            .perform();
        let entity = scenario
            .engine_state
            .world
            .query::<&ZoneInstance>()
            .iter()
            .map(|(entity, _)| entity)
            .next()
            .unwrap();
        (scenario, entity)
    }

    fn trigger(
        engine_state: &mut EngineState,
        entity: Entity,
        zone: &Zone,
        kind: EventKindTag,
        creature: Entity,
    ) {
        queue_triggers(&mut engine_state.world, entity, zone, kind, creature);
        trigger_queued(engine_state, entity, zone);
    }

    #[test]
    fn triggers_are_limited_separately() {
        let zone = zone(json!([
            { "trigger": {
                "events": ["zone_entered"],
                "components": [{ "damage": "1;radiant" }]
            } },
            { "trigger": {
                "events": ["zone_entered", "turn_ended"],
                "components": [{ "damage": "2;radiant" }]
            } },
            { "trigger": {
                "events": ["turn_ended"],
                "components": [{ "damage": "4;radiant" }]
            } }
        ]));
        let (mut scenario, entity) = cleric_with_zone();
        scenario
            .spawn_monster("dummy", "monster.training_dummy")
            .owner(Some(HOST))
            .position([30.0, 0.0, 0.0], false)
            .spawn();
        let dummy = scenario.entity("dummy");
        let max_hp = scenario.probe("dummy").max_hp();

        let mut lost_hp = |kind| {
            trigger(&mut scenario.engine_state, entity, &zone, kind, dummy);
            max_hp - scenario.probe("dummy").hp()
        };
        assert_eq!(lost_hp(EventKindTag::ZoneEntered), 1 + 2);
        assert_eq!(lost_hp(EventKindTag::ZoneEntered), 1 + 2);
        assert_eq!(lost_hp(EventKindTag::TurnEnded), 1 + 2 + 4);
    }

    #[test]
    fn zone_can_end_itself_between_triggers() {
        let zone = zone(json!([
            { "trigger": {
                "events": ["zone_entered"],
                "components": [{ "damage": "1;radiant" }]
            } },
            { "trigger": {
                "events": ["zone_entered"],
                "components": [{ "damage": "2;radiant" }]
            } }
        ]));
        let (mut scenario, entity) = cleric_with_zone();
        scenario.probe("cleric").d20_force_outcome(
            D20CheckKind::SavingThrow(SavingThrowKind::Concentration),
            D20CheckOutcome::Failure,
        );
        let cleric = scenario.entity("cleric");
        let max_hp = scenario.probe("cleric").max_hp();

        trigger(
            &mut scenario.engine_state,
            entity,
            &zone,
            EventKindTag::ZoneEntered,
            cleric,
        );
        assert!(!scenario.engine_state.world.contains(entity));
        assert_eq!(scenario.probe("cleric").hp(), max_hp - 1);
    }

    /// It normally disappears along with the concentration, but not every zone needs that
    #[test]
    fn zone_disappears_without_its_owner() {
        let (mut scenario, entity) = cleric_with_zone();
        let cleric = scenario.entity("cleric");
        systems::spells::release_concentration(&scenario.engine_state.world, cleric, |_| true);
        scenario.despawn("cleric");
        assert!(scenario.engine_state.world.contains(entity));

        scenario.update(0.0);
        assert!(!scenario.engine_state.world.contains(entity));
    }

    #[test]
    fn next_trigger_runs_after_a_reaction_to_the_first() {
        let zone = zone(json!([
            { "trigger": {
                "events": ["zone_entered"],
                "condition": { "saving_throw": "spell_save_dc;wisdom" },
                "components": [{ "damage": "1;radiant" }]
            } },
            { "trigger": {
                "events": ["zone_entered"],
                "components": [{ "damage": "2;radiant" }]
            } }
        ]));
        let (mut scenario, entity) = cleric_with_zone();
        scenario
            .spawn_hero("fighter", "hero.fighter")
            .level(9)
            .position([30.0, 0.0, 0.0], false)
            .spawn();
        scenario.probe("fighter").d20_force_outcome(
            D20CheckKind::SavingThrow(SavingThrowKind::Ability(Ability::Wisdom)),
            D20CheckOutcome::Failure,
        );
        let fighter = scenario.entity("fighter");
        let max_hp = scenario.probe("fighter").max_hp();

        trigger(
            &mut scenario.engine_state,
            entity,
            &zone,
            EventKindTag::ZoneEntered,
            fighter,
        );
        assert_eq!(scenario.probe("fighter").hp(), max_hp);

        scenario.react("fighter").option_none().perform();
        scenario.update(0.0);
        assert_eq!(scenario.probe("fighter").hp(), max_hp - 1 - 2);
        assert!(
            scenario
                .engine_state
                .world
                .get::<&Executing>(entity)
                .is_err()
        );
    }
}
