use hecs::Entity;
use nat20_core::{
    components::{
        id::ItemId,
        items::{equipment::slots::EquipmentSlot, inventory::InventoryItemIdentifier},
    },
    engine::command::{
        ActionCommand, CharacterCommand, Command, CommandError, DebugCommand, DebugCommandError,
        HostCommand, HostCommandError, InventoryCommand, Permission, PlayerId,
    },
    persistence::{
        engine::{SaveFileSource, SaveFileTarget},
        registry::LoadPolicy,
    },
    systems::{self, inventory::ItemLocation},
    test_utils::{players::GUEST, scenario::Scenario},
};

/// The entity can disappear between the client sending the command and the server
/// applying it
#[test]
fn commands_for_a_despawned_entity_are_rejected() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("hero", "hero.fighter").spawn();
    let entity = scenario.entity("hero");
    scenario.despawn("hero");

    let expected = ItemId::new("nat20_core", "item.dagger");
    let commands = [
        Command::Action(ActionCommand::EndTurn { entity }),
        Command::Inventory(InventoryCommand::Equip {
            entity,
            item: InventoryItemIdentifier::Index(0),
            expected: expected.clone(),
        }),
        Command::Inventory(InventoryCommand::Unequip {
            entity,
            slot: EquipmentSlot::MeleeMainHand,
            expected: expected.clone(),
        }),
        Command::Inventory(InventoryCommand::Drop {
            entity,
            item: ItemLocation::Equipped(EquipmentSlot::MeleeMainHand),
            expected,
        }),
        Command::Character(CharacterCommand::TransferControl {
            entity,
            player: GUEST,
        }),
    ];
    for command in commands {
        assert_eq!(command.permissions(), vec![Permission::Control(entity)]);
        assert!(matches!(
            command.apply(&mut scenario.engine_state),
            Err(CommandError::EntityNotFound(missing)) if missing == entity
        ));
    }

    assert!(matches!(
        assign(entity, Some(GUEST)).apply(&mut scenario.engine_state),
        Err(CommandError::Host(HostCommandError::EntityNotFound(missing))) if missing == entity
    ));
}

#[test]
fn assigned_owner_survives_a_save_and_can_be_taken_away() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("hero", "hero.fighter").spawn();
    let entity = scenario.entity("hero");
    let player = GUEST;
    assert_ne!(
        systems::control::owner(&scenario.engine_state.world, entity),
        Some(player)
    );

    let command = assign(entity, Some(player));
    assert_eq!(command.permissions(), vec![Permission::Host]);
    command.apply(&mut scenario.engine_state).unwrap();

    let Ok(SaveFileSource::Struct(save_file)) = scenario.save_to_target(SaveFileTarget::Struct)
    else {
        panic!("Expected save file to be in memory");
    };
    let json = serde_json::to_string(&save_file).unwrap();
    scenario
        .load_from_source(SaveFileSource::String(json), LoadPolicy::Strict, false)
        .unwrap();
    assert_eq!(
        systems::control::owner(&scenario.engine_state.world, entity),
        Some(player)
    );

    assign(entity, None)
        .apply(&mut scenario.engine_state)
        .unwrap();
    assert_eq!(
        systems::control::owner(&scenario.engine_state.world, entity),
        None
    );
}

/// Not just from the world, which would leave the encounter waiting for its turn
#[test]
fn despawn_command_removes_the_creature_from_its_encounter() {
    let mut scenario = Scenario::new();
    scenario.spawn_hero("first", "hero.fighter").spawn();
    scenario.spawn_hero("second", "hero.wizard").spawn();
    scenario
        .encounter()
        .initiative_order(vec!["first", "second"])
        .build();
    let first = scenario.entity("first");
    let despawn = || Command::Debug(DebugCommand::Despawn { entity: first });

    despawn().apply(&mut scenario.engine_state).unwrap();
    // Panics unless it's their turn
    scenario.probe("second").end_turn();

    assert!(matches!(
        despawn().apply(&mut scenario.engine_state),
        Err(CommandError::Debug(DebugCommandError::EntityNotFound(missing))) if missing == first
    ));
}

fn assign(entity: Entity, player: Option<PlayerId>) -> Command {
    Command::Host(HostCommand::AssignOwner { entity, player })
}
