// TODO: Consider a different name?

use std::{collections::HashMap, ops::Deref};

use serde::{Deserialize, Serialize};
use tracing::warn;
use uom::si::{
    f32::{Length, Velocity},
    length::meter,
    velocity::meter_per_second,
};

use crate::{
    components::modifier::ModifierSource, registry::registry::rules, systems::geometry::EPSILON,
};

/// Movement speed of an entity, internally stored in meters (per turn).
///
/// This tracks the base speed and multipliers, as well as the movement used this turn.
/// Since some effects can (conditionally) modify the speed, stuff like the total
/// and remaining movement is retrieved from [`EffectiveSpeed`] instead, which is
/// a wrapper where all the effect hooks have been applied. This can be grabbed via
/// [`crate::systems::movement::speed`].
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Speed {
    flat: HashMap<ModifierSource, f32>,
    multipliers: HashMap<ModifierSource, f32>,
    /// Movement on top of the speed, as a fraction of it (e.g. Dash)
    extra_movement: HashMap<ModifierSource, f32>,
    /// Not the distance moved, since that costs more while slowed down, see
    /// [`EffectiveSpeed::movement_cost`]
    movement_used: f32,

    free_movement_multipliers: HashMap<ModifierSource, f32>,
}

impl Speed {
    // Construct a new Speed with a base value from any length unit
    pub fn new(base: Length) -> Self {
        let mut flat = HashMap::new();
        flat.insert(ModifierSource::Base, base.get::<meter>());
        Self {
            flat,
            multipliers: HashMap::new(),
            extra_movement: HashMap::new(),
            movement_used: 0.0,
            free_movement_multipliers: HashMap::new(),
        }
    }

    pub fn add_flat_modifier<T>(&mut self, source: ModifierSource, value: T)
    where
        T: Into<f32>,
    {
        self.flat.insert(source, value.into());
    }

    pub fn remove_flat_modifier(&mut self, source: &ModifierSource) {
        self.flat.remove(source);
    }

    pub fn add_multiplier<T>(&mut self, source: ModifierSource, value: T)
    where
        T: Into<f32>,
    {
        self.multipliers.insert(source, value.into());
    }

    pub fn remove_multiplier(&mut self, source: &ModifierSource) {
        self.multipliers.remove(source);
    }

    pub fn add_extra_movement(&mut self, source: ModifierSource, fraction: f32) {
        self.extra_movement.insert(source, fraction);
    }

    pub fn remove_extra_movement(&mut self, source: &ModifierSource) {
        self.extra_movement.remove(source);
    }

    pub fn movement_used(&self) -> Length {
        Length::new::<meter>(self.movement_used)
    }

    /// Takes the [`EffectiveSpeed::movement_cost`] of the distance moved
    pub fn use_movement(&mut self, cost: Length) {
        self.movement_used += cost.get::<meter>();
    }

    /// Should be called at the start of each turn
    pub fn reset(&mut self) {
        self.movement_used = 0.0;
    }

    pub fn add_free_movement_multiplier<T>(&mut self, source: ModifierSource, value: T)
    where
        T: Into<f32>,
    {
        let value = value.into();

        if value <= 0.0 || value > 1.0 {
            warn!(
                "Free movement multipliers should be between 0 and 1. Value of {} from source {:?} is invalid and will be ignored.",
                value, source
            );
            return;
        }
        self.free_movement_multipliers.insert(source, value);
    }

    pub fn remove_free_movement_multiplier(&mut self, source: &ModifierSource) {
        self.free_movement_multipliers.remove(source);
    }

    pub fn flat_bonuses(&self) -> &HashMap<ModifierSource, f32> {
        &self.flat
    }

    pub fn multipliers(&self) -> &HashMap<ModifierSource, f32> {
        &self.multipliers
    }

    pub fn extra_movement(&self) -> &HashMap<ModifierSource, f32> {
        &self.extra_movement
    }

    pub fn free_movement_multipliers(&self) -> &HashMap<ModifierSource, f32> {
        &self.free_movement_multipliers
    }
}

impl Default for Speed {
    fn default() -> Self {
        Self::new(Length::new::<meter>(10.0))
    }
}

/// A [`Speed`] with every effect hook applied. It owns all the derived values,
/// so reading one is proof that the hooks ran.
/// The only way to get one is [`crate::systems::movement::speed`].
///
/// TODO: Not sure if I'm sold on the name
#[derive(Debug, Clone)]
pub struct EffectiveSpeed(Speed);

impl EffectiveSpeed {
    pub(crate) fn new(speed: Speed) -> Self {
        Self(speed)
    }

    pub fn total_speed(&self) -> Length {
        let base_speed: f32 = self.0.flat.values().sum();

        let total_multiplier: f32 = if self.0.multipliers.is_empty() {
            1.0
        } else {
            self.0.multipliers.values().product()
        };

        Length::new::<meter>(base_speed * total_multiplier)
    }

    /// How far the entity can move in a turn, including any extra movement
    pub fn total_movement(&self) -> Length {
        let total_movement =
            self.total_speed() * (1.0 + self.0.extra_movement.values().sum::<f32>());
        // Flat penalties can be larger than the speed
        total_movement.max(Length::new::<meter>(0.0))
    }

    /// How fast the entity walks. Being slowed down is proportional (half the movement is
    /// half the pace), while bonuses are toned down by the rules.
    pub fn walking_speed(&self) -> Velocity {
        let bonuses: f32 = self.0.flat.values().filter(|bonus| **bonus > 0.0).sum();
        let multiplier: f32 = self.0.multipliers.values().map(|m| m.max(1.0)).product();
        let extra_movement: f32 = self.0.extra_movement.values().sum();
        let without_penalties = Length::new::<meter>(bonuses * multiplier * (1.0 + extra_movement));
        if without_penalties.value <= 0.0 {
            return Velocity::new::<meter_per_second>(0.0);
        }

        rules().walking_speed.with_movement(without_penalties)
            * (self.total_movement() / without_penalties)
    }

    pub fn remaining_movement(&self) -> Length {
        self.remaining_of(self.total_movement())
    }

    pub fn can_move(&self) -> bool {
        self.remaining_movement().get::<meter>() > EPSILON
    }

    /// Moving costs more while slowed down, e.g. twice as much at half speed. That way
    /// the remaining movement is what scales when the slowdown starts or ends.
    pub fn movement_cost(&self, distance: Length) -> Length {
        let slowdown = self.slowdown();
        if slowdown > 0.0 {
            distance / slowdown
        } else {
            distance
        }
    }

    pub fn free_movement_remaining(&self) -> Length {
        self.remaining_of(Length::new::<meter>(self.max_free_movement()))
    }

    /// Only the multipliers that slow the entity down. The ones that speed it up give it
    /// more movement to use instead, so they still help after it has all been used.
    fn slowdown(&self) -> f32 {
        self.0
            .multipliers
            .values()
            .filter(|multiplier| **multiplier < 1.0)
            .product()
    }

    fn remaining_of(&self, total: Length) -> Length {
        (total - self.0.movement_used() * self.slowdown()).max(Length::new::<meter>(0.0))
    }

    fn max_free_movement(&self) -> f32 {
        if self.0.free_movement_multipliers.is_empty() {
            0.0
        } else {
            let free_movement_multiplier = self
                .0
                .free_movement_multipliers
                .values()
                .sum::<f32>()
                .min(1.0);
            free_movement_multiplier * self.total_movement().get::<meter>()
        }
    }
}

/// Convenience implementation to acces the underlying [`Speed`] as read-only.
impl Deref for EffectiveSpeed {
    type Target = Speed;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

#[cfg(test)]
mod tests {
    use rstest::rstest;
    use uuid::Uuid;

    use crate::components::id::{EffectId, ItemId};

    use super::*;

    // Stands in for `systems::movement::speed` when there are no hooks to run
    fn effective(speed: &Speed) -> EffectiveSpeed {
        EffectiveSpeed::new(speed.clone())
    }

    fn walk(speed: &mut Speed, distance: f32) {
        let cost = effective(speed).movement_cost(Length::new::<meter>(distance));
        speed.use_movement(cost);
    }

    fn dash(speed: &mut Speed) {
        let effect_id = EffectId::new("nat20_core", "Dash!");
        speed.add_extra_movement(
            ModifierSource::EffectInstance(effect_id, Uuid::new_v4()),
            1.0,
        );
    }

    fn slowed() -> ModifierSource {
        ModifierSource::Effect(EffectId::new("nat20_core", "Slowed!"))
    }

    #[test]
    fn new_speed() {
        let speed = Speed::default();
        assert_eq!(effective(&speed).total_speed().get::<meter>(), 10.0);
        assert_eq!(speed.movement_used().get::<meter>(), 0.0);
    }

    #[test]
    fn add_flat_modifier() {
        let mut speed = Speed::default();
        speed.add_flat_modifier(
            ModifierSource::Item(ItemId::new("nat20_core", "Boots of Speed!")),
            5.0,
        );
        assert_eq!(effective(&speed).total_speed().get::<meter>(), 15.0);
    }

    #[test]
    fn remove_flat_modifier() {
        let mut speed = Speed::default();
        speed.add_flat_modifier(
            ModifierSource::Item(ItemId::new("nat20_core", "Boots of Speed!")),
            5.0,
        );
        speed.remove_flat_modifier(&ModifierSource::Item(ItemId::new(
            "nat20_core",
            "Boots of Speed!",
        )));
        assert_eq!(effective(&speed).total_speed().get::<meter>(), 10.0);
    }

    #[test]
    fn add_multiplier() {
        let mut speed = Speed::default();
        speed.add_multiplier(
            ModifierSource::Effect(EffectId::new("nat20_core", "Expeditious Retreat!")),
            2.0,
        );
        assert_eq!(effective(&speed).total_speed().get::<meter>(), 20.0);
    }

    #[test]
    fn remove_multiplier() {
        let mut speed = Speed::default();
        speed.add_multiplier(
            ModifierSource::Effect(EffectId::new("nat20_core", "Expeditious Retreat!")),
            2.0,
        );
        speed.remove_multiplier(&ModifierSource::Effect(EffectId::new(
            "nat20_core",
            "Expeditious Retreat!",
        )));
        assert_eq!(effective(&speed).total_speed().get::<meter>(), 10.0);
    }

    #[test]
    fn use_movement_and_remaining() {
        let mut speed = Speed::default();
        walk(&mut speed, 3.0);
        assert_eq!(speed.movement_used().get::<meter>(), 3.0);
        assert_eq!(effective(&speed).remaining_movement().get::<meter>(), 7.0);
    }

    #[test]
    fn remaining_movement_never_goes_negative() {
        let mut speed = Speed::default();
        walk(&mut speed, 15.0);
        assert_eq!(effective(&speed).remaining_movement().get::<meter>(), 0.0);
    }

    #[test]
    fn reset() {
        let mut speed = Speed::default();
        walk(&mut speed, 5.0);
        speed.reset();
        assert_eq!(speed.movement_used().get::<meter>(), 0.0);
    }

    /// Slowed down to half speed after `before` meters, and back up after another `slowed_for`
    #[rstest]
    #[case::never_moved(0.0, 0.0, 5.0, 10.0)]
    #[case::before(6.0, 0.0, 2.0, 4.0)]
    #[case::during(0.0, 3.0, 2.0, 4.0)]
    #[case::before_and_during(6.0, 1.0, 1.0, 2.0)]
    #[case::used_up(10.0, 0.0, 0.0, 0.0)]
    fn slowing_down_scales_the_remaining_movement(
        #[case] before: f32,
        #[case] slowed_for: f32,
        #[case] remaining_slowed: f32,
        #[case] remaining_after: f32,
    ) {
        let mut speed = Speed::default();
        walk(&mut speed, before);

        speed.add_multiplier(slowed(), 0.5);
        walk(&mut speed, slowed_for);
        assert_eq!(
            effective(&speed).remaining_movement().get::<meter>(),
            remaining_slowed
        );

        speed.remove_multiplier(&slowed());
        assert_eq!(
            effective(&speed).remaining_movement().get::<meter>(),
            remaining_after
        );
    }

    #[test]
    fn dashing_after_using_all_movement() {
        let mut speed = Speed::default();
        walk(&mut speed, 10.0);

        for total in [20.0, 30.0] {
            dash(&mut speed);
            let speed = effective(&speed);
            assert_eq!(speed.total_speed().get::<meter>(), 10.0);
            assert_eq!(speed.total_movement().get::<meter>(), total);
            assert_eq!(speed.remaining_movement().get::<meter>(), total - 10.0);
        }
    }

    #[test]
    fn dashing_while_slowed_down() {
        let mut speed = Speed::default();
        speed.add_multiplier(slowed(), 0.5);
        walk(&mut speed, 5.0);
        assert!(!effective(&speed).can_move());

        dash(&mut speed);
        assert_eq!(effective(&speed).total_movement().get::<meter>(), 10.0);
        assert_eq!(effective(&speed).remaining_movement().get::<meter>(), 5.0);
    }

    #[test]
    fn can_move() {
        let mut speed = Speed::default();
        assert!(effective(&speed).can_move());
        walk(&mut speed, 10.0);
        assert!(!effective(&speed).can_move());
    }

    #[test]
    fn total_speed_with_zero_multiplier() {
        let mut speed = Speed::default();
        speed.add_multiplier(
            ModifierSource::Effect(EffectId::new("nat20_core", "Fear!")),
            0.0,
        );
        assert_eq!(effective(&speed).total_speed().get::<meter>(), 0.0);
    }

    #[test]
    fn free_movement_follows_the_current_total() {
        let mut speed = Speed::default();
        speed.add_free_movement_multiplier(
            ModifierSource::Effect(EffectId::new("nat20_core", "Tactical Shift!")),
            0.5,
        );
        assert_eq!(
            effective(&speed).free_movement_remaining().get::<meter>(),
            5.0
        );

        // A speed bump after the fact rescales the free movement too
        speed.add_flat_modifier(
            ModifierSource::Item(ItemId::new("nat20_core", "Boots of Speed!")),
            10.0,
        );
        assert_eq!(
            effective(&speed).free_movement_remaining().get::<meter>(),
            10.0
        );

        walk(&mut speed, 4.0);
        assert_eq!(
            effective(&speed).free_movement_remaining().get::<meter>(),
            6.0
        );
    }

    #[test]
    fn flat_and_multiplier_combination() {
        let mut speed = Speed::default();
        speed.add_flat_modifier(
            ModifierSource::Item(ItemId::new("nat20_core", "Boots of Speed!")),
            5.0,
        );
        speed.add_multiplier(
            ModifierSource::Effect(EffectId::new("nat20_core", "Expeditious Retreat!")),
            2.0,
        );
        assert_eq!(effective(&speed).total_speed().get::<meter>(), 30.0);
    }
}
