use nat20_core::{
    components::{
        ability::Ability,
        d20::{AdvantageType, D20CheckKind, D20CheckOutcome},
        damage::{AttackSource, DamageType},
        dice::{DiceSet, DieSize},
        items::equipment::weapon::WeaponKind,
        modifier::{ModifierMap, ModifierSource},
    },
    test_utils::scenario::{Operator, Scenario},
};
use rstest::rstest;

const WISDOM_MODIFIER: i32 = 3;

fn cleric(level: u8) -> Scenario {
    let mut scenario = Scenario::new();
    scenario
        .spawn_hero("cleric", "hero.cleric")
        .level(level)
        .spawn();
    scenario
}

fn spawn_dummy(scenario: &mut Scenario) {
    scenario
        .spawn_monster("dummy", "monster.training_dummy")
        .position([1.0, 0.0, 0.0], false)
        .spawn();
}

#[rstest]
#[case(
    "action.cure_wounds",
    1,
    DiceSet::new(2, DieSize::D8),
    "resource.action"
)]
#[case(
    "action.cure_wounds",
    2,
    DiceSet::new(4, DieSize::D8),
    "resource.action"
)]
#[case(
    "action.healing_word",
    1,
    DiceSet::new(2, DieSize::D4),
    "resource.bonus_action"
)]
#[case(
    "action.healing_word",
    2,
    DiceSet::new(4, DieSize::D4),
    "resource.bonus_action"
)]
fn healing_scales_with_slot_level_and_adds_wisdom(
    #[case] action: &str,
    #[case] slot_level: u8,
    #[case] dice: DiceSet,
    #[case] cost: &str,
) {
    let mut scenario = cleric(3);
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(5)
        .position([1.0, 0.0, 0.0], false)
        .spawn();
    scenario.probe("fighter").damage(10, DamageType::default());
    let hp_before = scenario.probe("fighter").hp();
    let cost_before = scenario.probe("cleric").resource(cost);

    scenario
        .probe("cleric")
        .act(action)
        .context_spell_level(slot_level)
        .target_entity("fighter")
        .perform();

    let mut healing = ModifierMap::from(ModifierSource::Base, dice);
    healing.add_modifier(ModifierSource::Ability(Ability::Wisdom), WISDOM_MODIFIER);
    scenario
        .event_filter()
        .heal_roll("fighter", healing)
        .assert_event_count(1);
    scenario
        .probe("fighter")
        .assert_hp(Operator::Greater(hp_before));
    scenario
        .probe("cleric")
        .assert_resource(cost, Operator::Equal(cost_before - 1));
}

/// Anyone's next attack gets the advantage, but only the first one
#[test]
fn guiding_bolt_gives_the_next_attack_advantage() {
    let mut scenario = cleric(1);
    spawn_dummy(&mut scenario);
    scenario
        .spawn_hero("fighter", "hero.fighter")
        .level(1)
        .position([2.0, 0.0, 0.0], false)
        .spawn();

    scenario
        .probe("cleric")
        .d20_force_outcome(
            D20CheckKind::AttackRoll(AttackSource::Spell),
            D20CheckOutcome::Success,
        )
        .act("action.guiding_bolt")
        .target_entity("dummy")
        .perform();
    scenario
        .probe("dummy")
        .assert_effect("effect.spell.guiding_bolt");

    scenario
        .probe("fighter")
        .act("action.melee_attack")
        .target_entity("dummy")
        .perform();
    scenario
        .event_filter()
        .actor("fighter")
        .d20_advantage(
            D20CheckKind::AttackRoll(AttackSource::Weapon(WeaponKind::Melee)),
            ModifierSource::Effect("effect.spell.guiding_bolt".into()),
            AdvantageType::Advantage,
        )
        .assert_event();
    scenario
        .probe("dummy")
        .assert_no_effect("effect.spell.guiding_bolt");
}
