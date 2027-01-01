//! Monsters without the `gear` field have no `Loadout` or `Inventory`, so anything that
//! takes those for granted panics here

use nat20_core::{
    components::{
        ability::AbilityScoreMap,
        d20::{AdvantageType, D20CheckKind, D20CheckOutcome},
        damage::AttackSource,
        id::ItemId,
        items::{
            equipment::{
                armor::UnarmoredArmorClass, loadout::Loadout, slots::EquipmentSlot,
                weapon::WeaponKind,
            },
            inventory::{Inventory, InventoryItemIdentifier},
        },
        modifier::{FlatModifiable, ModifierSource},
    },
    engine::command::{Command, InventoryCommand},
    persistence::{engine::SaveFileTarget, registry::LoadPolicy},
    systems::{self, inventory::ItemLocation},
    test_utils::{
        players::HOST,
        scenario::{Operator, Scenario},
    },
};
use rstest::{fixture, rstest};
use uom::si::{f32::Length, length::meter};

#[fixture]
fn scenario() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .position([0.0, 0.0, 0.0], true)
        .spawn();
    scenario
        .spawn_monster("dummy", "monster.training_dummy")
        .owner(Some(HOST))
        .position([1.0, 0.0, 0.0], true)
        .spawn();
    assert_no_gear(&scenario);
    scenario
}

fn assert_no_gear(scenario: &Scenario) {
    let world = &scenario.engine_state.world;
    let dummy = scenario.entity("dummy");
    assert!(world.get::<&Loadout>(dummy).is_err());
    assert!(world.get::<&Inventory>(dummy).is_err());
}

#[rstest]
fn can_be_attacked(mut scenario: Scenario) {
    let max_hp = scenario.probe("dummy").max_hp();
    scenario
        .probe("fighter")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
            D20CheckOutcome::Success,
        )
        .act("action.melee_attack")
        .target_entity("dummy")
        .perform();
    scenario.probe("dummy").assert_hp(Operator::Less(max_hp));
}

#[rstest]
fn only_has_actions_that_do_not_need_gear(mut scenario: Scenario) {
    scenario
        .probe("fighter")
        .assert_has_action("action.pick_up")
        .assert_has_action("action.unarmed_attack");
    scenario
        .probe("dummy")
        .assert_has_action("action.dash")
        .assert_no_action("action.pick_up")
        .assert_no_action("action.melee_attack")
        .assert_no_action("action.unarmed_attack")
        .assert_no_action("action.opportunity_attack");
}

/// Poisoned affects every kind of attack roll, including those with weapons
#[rstest]
fn effects_on_attack_rolls_skip_weapons(mut scenario: Scenario) {
    let poisoned = "effect.condition.poisoned";
    scenario
        .probe("dummy")
        .apply_effect(poisoned)
        .assert_effect(poisoned)
        .assert_d20_advantage(
            &D20CheckKind::AttackRoll(AttackSource::Spell),
            &ModifierSource::Effect(poisoned.into()),
            AdvantageType::Disadvantage,
        );
}

#[rstest]
fn makes_no_opportunity_attacks(mut scenario: Scenario) {
    let goal = [-6.0, 0.0, 0.0];
    scenario.movement("fighter", goal);
    scenario
        .probe("fighter")
        .assert_position(goal, Length::new::<meter>(0.1));
}

#[rstest]
fn commands_for_its_items_are_rejected(mut scenario: Scenario) {
    let entity = scenario.entity("dummy");
    let expected = ItemId::from("item.dagger");
    for item in [
        ItemLocation::Inventory(InventoryItemIdentifier::Index(0)),
        ItemLocation::Equipped(EquipmentSlot::MeleeMainHand),
    ] {
        let command = Command::Inventory(InventoryCommand::Drop {
            entity,
            item,
            expected: expected.clone(),
        });
        assert!(command.apply(&mut scenario.engine_state).is_err());
    }
}

#[rstest]
fn still_has_no_gear_after_loading(mut scenario: Scenario) {
    let dummy = scenario.entity("dummy");
    let world = &mut scenario.engine_state.world;
    let armor_class = UnarmoredArmorClass::from_total(
        18,
        &systems::helpers::get_component::<AbilityScoreMap>(world, dummy),
    );
    world.insert_one(dummy, armor_class).unwrap();

    let save = scenario.save_to_target(SaveFileTarget::String).unwrap();
    scenario
        .load_from_source(save, LoadPolicy::Strict, false)
        .unwrap();

    assert_no_gear(&scenario);
    assert_eq!(
        systems::loadout::armor_class(&scenario.engine_state, scenario.entity("dummy")).total(),
        18
    );
}
