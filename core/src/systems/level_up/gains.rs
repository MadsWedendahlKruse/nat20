use std::collections::{BTreeMap, BTreeSet};

use hecs::{Entity, World};

use crate::{
    components::{
        actions::action::ActionMap,
        health::hit_points::HitPoints,
        id::{ActionId, EffectId, ResourceId},
        level::CharacterLevels,
        modifier::ModifierSource,
        resource::{ResourceAmount, ResourceMap},
    },
    registry::registry::EffectsRegistry,
    systems,
};

/// What a level can change about a character, as far as the player is concerned.
/// Comparing the summaries from before and after a level gives its `LevelUpGains`,
/// wherever they came from (class, species, feats...).
pub struct LevelSummary {
    max_hit_points: u32,
    actions: BTreeSet<ActionId>,
    effects: BTreeSet<EffectId>,
    /// Max uses, per tier for tiered resources
    resources: BTreeMap<(ResourceId, Option<u8>), u8>,
}

impl LevelSummary {
    pub fn new(world: &World, entity: Entity) -> Self {
        let is_leveled =
            systems::helpers::get_component::<CharacterLevels>(world, entity).total_level() > 0;
        // A character without a class only has placeholder hit points
        let max_hit_points = if is_leveled {
            systems::helpers::get_component::<HitPoints>(world, entity).max()
        } else {
            0
        };

        let actions = systems::helpers::get_component::<ActionMap>(world, entity)
            .keys()
            .cloned()
            .collect();

        // The starting equipment is chosen while leveling up, but what it does isn't
        // something the level granted
        let effects = systems::effects::effects(world, entity)
            .values()
            .filter(|effect| {
                effect.is_parent() && !matches!(effect.source, ModifierSource::Item(_))
            })
            .map(|effect| effect.effect_id.clone())
            .collect();

        let resources = systems::helpers::get_component::<ResourceMap>(world, entity)
            .iter()
            .flat_map(|(id, budget)| {
                budget
                    .max_uses()
                    .into_iter()
                    .map(|max_uses| match max_uses {
                        ResourceAmount::Flat(amount) => ((id.clone(), None), amount),
                        ResourceAmount::Tiered { tier, amount } => {
                            ((id.clone(), Some(tier)), amount)
                        }
                    })
            })
            .collect();

        Self {
            max_hit_points,
            actions,
            effects,
            resources,
        }
    }

    pub fn gains_since(&self, before: &LevelSummary) -> LevelUpGains {
        let effects = self
            .effects
            .difference(&before.effects)
            .map(|effect| GainedEffect {
                effect: effect.clone(),
                replaces: EffectsRegistry::get(effect)
                    .and_then(|effect| effect.replaces.clone())
                    .filter(|replaced| before.effects.contains(replaced)),
            })
            .collect();

        let resources = self
            .resources
            .keys()
            .chain(before.resources.keys())
            .collect::<BTreeSet<_>>()
            .into_iter()
            .filter_map(|key| {
                let max_uses = |summary: &LevelSummary| summary.resources.get(key).copied();
                let max_uses =
                    Change::between(max_uses(before).unwrap_or(0), max_uses(self).unwrap_or(0))?;
                let (resource, tier) = key.clone();
                Some(ResourceChange {
                    resource,
                    tier,
                    max_uses,
                })
            })
            .collect();

        LevelUpGains {
            max_hit_points: Change::between(before.max_hit_points, self.max_hit_points),
            actions: self.actions.difference(&before.actions).cloned().collect(),
            effects,
            resources,
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct LevelUpGains {
    pub max_hit_points: Option<Change<u32>>,
    pub actions: Vec<ActionId>,
    pub effects: Vec<GainedEffect>,
    pub resources: Vec<ResourceChange>,
}

impl LevelUpGains {
    pub fn is_empty(&self) -> bool {
        self.max_hit_points.is_none()
            && self.actions.is_empty()
            && self.effects.is_empty()
            && self.resources.is_empty()
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Change<T> {
    pub before: T,
    pub after: T,
}

impl<T: PartialEq> Change<T> {
    fn between(before: T, after: T) -> Option<Self> {
        (before != after).then_some(Self { before, after })
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct GainedEffect {
    pub effect: EffectId,
    /// The effect the character had before that this one takes the place of
    pub replaces: Option<EffectId>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct ResourceChange {
    pub resource: ResourceId,
    pub tier: Option<u8>,
    pub max_uses: Change<u8>,
}
