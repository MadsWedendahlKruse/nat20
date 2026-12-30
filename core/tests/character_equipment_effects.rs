extern crate nat20_core;

mod tests {

    use nat20_core::{
        components::{
            ability::Ability,
            actions::action::{ActionContext, AttackRollProvider},
            d20::RollMode,
            damage::DamageType,
            effects::effect::EffectPhase,
            id::{EffectId, ItemId},
            items::equipment::slots::EquipmentSlot,
            modifier::ModifierSource,
            saving_throw::{SavingThrowKind, SavingThrowSet},
            skill::{Skill, SkillSet},
        },
        entities::{self, creature::Character},
        registry::serialize::effect::EffectModifier,
        systems,
        test_utils::{fixtures, scenario::Scenario},
    };

    #[test]
    fn character_pre_attack_roll_effect() {
        let mut engine_state = fixtures::engine::engine_state();
        let entity = entities::common::spawn_bundle(&mut engine_state, Character::default(), None);

        let _ = systems::loadout::equip(
            &mut engine_state,
            entity,
            &ItemId::new("nat20_core", "item.dagger"),
        );

        // Before equipping the ring
        let context = &ActionContext::melee_weapon(EquipmentSlot::MeleeMainHand);

        let (_, mut roll) = systems::loadout::loadout(&engine_state.world, entity).attack_roll(
            &engine_state.world,
            entity,
            entity,
            context,
        );
        systems::d20::preview_attack_roll(&engine_state, entity, entity, &mut roll);
        assert_eq!(roll.advantage_tracker().roll_mode(), RollMode::Normal);

        // Equip the ring
        let _ = systems::loadout::equip_in_slot(
            &mut engine_state,
            entity,
            &EquipmentSlot::Ring1,
            &ItemId::new("nat20_core", "item.ring_of_attacking"),
        );

        let (_, mut roll) = systems::loadout::loadout(&engine_state.world, entity).attack_roll(
            &engine_state.world,
            entity,
            entity,
            context,
        );
        systems::d20::preview_attack_roll(&engine_state, entity, entity, &mut roll);
        assert_eq!(roll.advantage_tracker().roll_mode(), RollMode::Advantage);

        // Unequip the ring
        systems::loadout::unequip(&mut engine_state, entity, &EquipmentSlot::Ring1);
        let (_, roll) = systems::loadout::loadout(&engine_state.world, entity).attack_roll(
            &engine_state.world,
            entity,
            entity,
            context,
        );
        assert_eq!(roll.advantage_tracker().roll_mode(), RollMode::Normal);
    }

    #[test]
    fn character_skill_bonus_effect() {
        let mut engine_state = fixtures::engine::engine_state();
        let entity = entities::common::spawn_bundle(&mut engine_state, Character::default(), None);

        let _ = systems::loadout::equip(
            &mut engine_state,
            entity,
            &ItemId::new("nat20_core", "item.armor_of_sneaking"),
        );

        let check = systems::helpers::get_component::<SkillSet>(&engine_state.world, entity).check(
            &Skill::Stealth,
            &engine_state,
            entity,
        );
        assert_eq!(check.total_modifier(), 2);

        let _ = systems::loadout::unequip(&mut engine_state, entity, &EquipmentSlot::Armor)
            .expect("Failed to unequip armor");

        let check = systems::helpers::get_component::<SkillSet>(&engine_state.world, entity).check(
            &Skill::Stealth,
            &engine_state,
            entity,
        );
        assert_eq!(check.total_modifier(), 0);
    }

    /// No content changes the Constitution yet, so the modifier is evaluated directly
    #[test]
    fn constitution_effect_changes_hit_points() {
        let mut scenario = Scenario::new();
        scenario.spawn_hero("hero", "hero.fighter").level(3).spawn();
        scenario.probe("hero").damage(5, DamageType::default());
        let hero = scenario.entity("hero");
        let max = scenario.probe("hero").max_hp();
        let modifier: EffectModifier =
            serde_json::from_str(r#"{"ability": "constitution+4"}"#).unwrap();

        // +2 to the modifier for each of the 3 levels
        for (phase, expected_max) in [(EffectPhase::Apply, max + 6), (EffectPhase::Unapply, max)] {
            modifier.evaluate(
                &mut scenario.engine_state,
                hero,
                &ModifierSource::Effect(EffectId::new("nat20_core", "effect.test")),
                phase,
                None,
            );
            let hero = scenario.probe("hero");
            assert_eq!((hero.hp(), hero.max_hp()), (expected_max - 5, expected_max));
        }
    }

    #[test]
    fn character_saving_throw_effect() {
        let mut engine_state = fixtures::engine::engine_state();
        let entity = entities::common::spawn_bundle(&mut engine_state, Character::default(), None);

        let _ = systems::loadout::equip(
            &mut engine_state,
            entity,
            &ItemId::new("nat20_core", "item.armor_of_constitution_saving_throws"),
        );

        let throw = systems::helpers::get_component::<SavingThrowSet>(&engine_state.world, entity)
            .check(
                &SavingThrowKind::Ability(Ability::Constitution),
                &engine_state,
                entity,
            );
        assert_eq!(throw.advantage_tracker().roll_mode(), RollMode::Advantage);

        systems::loadout::unequip(&mut engine_state, entity, &EquipmentSlot::Armor)
            .expect("Failed to unequip armor");

        let throw = systems::helpers::get_component::<SavingThrowSet>(&engine_state.world, entity)
            .check(
                &SavingThrowKind::Ability(Ability::Constitution),
                &engine_state,
                entity,
            );
        assert_eq!(throw.advantage_tracker().roll_mode(), RollMode::Normal);
    }
}
