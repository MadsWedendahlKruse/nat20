extern crate nat20_core;

use nat20_core::{
    components::{
        actions::targeting::TargetInstance,
        d20::{D20CheckKind, D20CheckOutcome},
        damage::AttackSource,
        items::equipment::weapon::WeaponKind,
    },
    engine::command::PlayerId,
    test_utils::scenario::{Operator, Scenario},
};
use rstest::rstest;
use uom::si::{f32::Length, length::meter};

fn redirect_scenario() -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("attacker", "hero.barbarian")
        .level(1)
        .spawn();
    scenario
        .spawn_monster("boss", "monster.goblin_boss")
        .position([1.0, 0.0, 0.0], false)
        // Make the boss player controlled so the test can pick the reaction target
        .owner(Some(PlayerId::HOST))
        .spawn();
    scenario
}

fn attack_boss(scenario: &mut Scenario) {
    scenario
        .probe("attacker")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
            D20CheckOutcome::Success,
        )
        .act("action.melee_attack")
        .target_entity("boss")
        .perform();
}

/// Two eligible allies, so two options; the reaction goes to whichever is picked
#[rstest]
#[case("ally_a", "ally_b")]
#[case("ally_b", "ally_a")]
fn redirect_attack_swaps_places_and_retargets_the_attack(
    #[case] chosen: &str,
    #[case] other: &str,
) {
    let mut scenario = redirect_scenario();
    scenario
        .spawn_monster("ally_a", "monster.goblin_warrior")
        .position([2.0, 0.0, 0.0], false)
        .spawn();
    scenario
        .spawn_monster("ally_b", "monster.goblin_warrior")
        .position([1.0, 0.0, 1.0], false)
        .spawn();

    let boss_position = scenario.probe("boss").position();
    let chosen_position = scenario.probe(chosen).position();
    let boss_hp = scenario.probe("boss").hp();
    let chosen_hp = scenario.probe(chosen).hp();
    let other_hp = scenario.probe(other).hp();
    let chosen_armor_class = scenario.probe(chosen).armor_class();
    assert_ne!(scenario.probe("boss").armor_class(), chosen_armor_class);

    attack_boss(&mut scenario);

    let chosen_entity = scenario.entity(chosen);
    scenario
        .react("boss")
        .option_filter(|option| {
            matches!(
                option.targets.as_slice(),
                [TargetInstance::Entity { entity, .. }] if entity.id() == chosen_entity
            )
        })
        .perform();

    scenario
        .probe("boss")
        .assert_resource("resource.reaction", Operator::Equal(0))
        .assert_position(chosen_position, Length::new::<meter>(0.01))
        .assert_hp(Operator::Equal(boss_hp));
    scenario
        .probe(chosen)
        .assert_position(boss_position, Length::new::<meter>(0.01))
        .assert_hp(Operator::Less(chosen_hp));
    scenario.probe(other).assert_hp(Operator::Equal(other_hp));

    // The roll stands, but it's judged against the chosen ally's AC
    scenario
        .event_filter()
        .actor("attacker")
        .d20_dc(
            D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
            chosen_armor_class,
        )
        .assert_event();
}

#[rstest]
#[case::out_of_range("monster.goblin_warrior", None, [4.0, 0.0, 0.0])]
#[case::hostile("monster.goblin_warrior", Some("faction.players"), [2.0, 0.0, 0.0])]
fn redirect_attack_needs_an_eligible_ally(
    #[case] monster: &str,
    #[case] faction: Option<&str>,
    #[case] position: [f32; 3],
) {
    let mut scenario = redirect_scenario();
    let mut builder = scenario
        .spawn_monster("other", monster)
        .position(position, false);
    if let Some(faction) = faction {
        builder = builder.faction(faction);
    }
    builder.spawn();

    let boss_hp = scenario.probe("boss").hp();
    let other_hp = scenario.probe("other").hp();

    attack_boss(&mut scenario);

    scenario
        .probe("boss")
        .assert_resource("resource.reaction", Operator::Equal(1))
        .assert_position([1.0, 0.0, 0.0], Length::new::<meter>(0.01))
        .assert_hp(Operator::Less(boss_hp));
    scenario.probe("other").assert_hp(Operator::Equal(other_hp));
}
