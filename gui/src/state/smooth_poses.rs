use std::collections::{HashMap, hash_map::Entry};

use hecs::{Entity, World};
use nat20_core::{
    entities::projectile::ProjectileData,
    systems::{
        self,
        entities::EntityKind,
        geometry::{Pose, ShapeTransform},
    },
};
use nat20_net::server::UPDATE_PERIOD;

/// How long it takes to catch up with a new pose, in seconds. A bit longer than it
/// takes for the next one to arrive, so we keep moving if it's late.
const CATCH_UP_TIME: f32 = 1.5 * UPDATE_PERIOD.as_secs_f32();

/// How far ahead of the server we dare to draw a projectile, in seconds. It may have
/// stopped, e.g. because the game is paused.
const MAX_PREDICTION: f32 = 1.5 * UPDATE_PERIOD.as_secs_f32();

/// Moving further than this between two updates is a teleport, in meters
const TELEPORT_DISTANCE: f32 = 2.0;

/// The server only tells us where everything is a few times a second, so drawing it
/// right there looks choppy. Only meant for drawing, the rules don't know about this.
#[derive(Default)]
pub struct SmoothPoses {
    entities: HashMap<Entity, Motion>,
}

/// Projectiles can't change course, so we know where they are between updates.
/// Creatures can be stopped at any moment, so those are drawn slightly behind instead
/// of having to be pulled back.
enum Motion {
    Creature(SmoothPose),
    Projectile(Flight),
}

impl Motion {
    fn current(&self) -> Pose {
        match self {
            Motion::Creature(pose) => pose.current(),
            Motion::Projectile(flight) => flight.pose,
        }
    }
}

impl SmoothPoses {
    /// Should be called once per frame
    pub fn update(&mut self, world: &World, delta_time: f32) {
        self.entities.retain(|entity, _| world.contains(*entity));

        for (entity, _) in world.query::<&EntityKind>().iter() {
            if let Ok(projectile) = world.get::<&ProjectileData>(entity) {
                match self.entities.entry(entity) {
                    Entry::Occupied(mut entry) => {
                        if let Motion::Projectile(flight) = entry.get_mut() {
                            flight.update(&projectile, delta_time);
                        }
                    }
                    Entry::Vacant(entry) => {
                        entry.insert(Motion::Projectile(Flight::new(&projectile)));
                    }
                }
            } else if let Some(shape) = systems::geometry::get_shape(world, entity) {
                match self.entities.entry(entity) {
                    Entry::Occupied(mut entry) => {
                        if let Motion::Creature(pose) = entry.get_mut() {
                            pose.update(shape.transform, delta_time);
                        }
                    }
                    Entry::Vacant(entry) => {
                        entry.insert(Motion::Creature(SmoothPose::new(shape.transform)));
                    }
                }
            }
        }
    }

    /// Same as `systems::geometry::get_shape`, except for where it is
    pub fn get_shape(&self, world: &World, entity: Entity) -> Option<ShapeTransform> {
        let shape = systems::geometry::get_shape(world, entity)?;
        Some(match self.entities.get(&entity) {
            Some(motion) => shape.with_transform(motion.current()),
            None => shape,
        })
    }

    pub fn clear(&mut self) {
        self.entities.clear();
    }
}

struct Flight {
    /// The last flight time we got from the server
    known: f32,
    since_known: f32,
    /// The flight time that's drawn
    drawn: f32,
    pose: Pose,
}

impl Flight {
    fn new(projectile: &ProjectileData) -> Self {
        Self {
            known: projectile.flight_time,
            since_known: 0.0,
            drawn: projectile.flight_time,
            pose: projectile.trajectory.pose_at_time(projectile.flight_time),
        }
    }

    fn update(&mut self, projectile: &ProjectileData, delta_time: f32) {
        if projectile.flight_time != self.known {
            self.known = projectile.flight_time;
            self.since_known = 0.0;
        } else {
            self.since_known += delta_time;
        }
        let now = self.known + self.since_known.min(MAX_PREDICTION);
        // Never fly backwards if we turn out to be slightly ahead
        self.drawn = self.drawn.max(now).min(projectile.time_of_impact);
        self.pose = projectile.trajectory.pose_at_time(self.drawn);
    }
}

struct SmoothPose {
    from: Pose,
    to: Pose,
    elapsed: f32,
}

impl SmoothPose {
    fn new(pose: Pose) -> Self {
        Self {
            from: pose,
            to: pose,
            elapsed: 0.0,
        }
    }

    fn update(&mut self, target: Pose, delta_time: f32) {
        let distance = (target.translation.vector - self.to.translation.vector).norm();
        if distance > TELEPORT_DISTANCE {
            *self = Self::new(target);
            return;
        }
        if target != self.to {
            self.from = self.current();
            self.to = target;
            self.elapsed = 0.0;
        }
        self.elapsed += delta_time;
    }

    fn current(&self) -> Pose {
        let progress = (self.elapsed / CATCH_UP_TIME).min(1.0);
        // There's no single way to turn exactly half a circle, so then we just don't
        self.from
            .try_lerp_slerp(&self.to, progress, 1e-6)
            .unwrap_or(self.to)
    }
}

#[cfg(test)]
mod tests {
    use nat20_core::systems::geometry::RaycastMode;
    use parry3d::{
        na::{Point3, Vector3},
        query::Ray,
    };

    use super::*;

    const FRAME: f32 = 1.0 / 60.0;
    const SPEED: f32 = 5.0;

    /// Walks at a constant speed, with the given number of frames between updates.
    /// Returns how far it moved in each frame, leaving out the start.
    fn steps(frames_between_updates: &[usize]) -> Vec<f32> {
        let mut pose = SmoothPose::new(Pose::identity());
        let mut positions = Vec::new();
        let mut server_time = 0.0;
        for frames in frames_between_updates.iter().cycle().take(40) {
            server_time += UPDATE_PERIOD.as_secs_f32();
            for _ in 0..*frames {
                pose.update(Pose::translation(SPEED * server_time, 0.0, 0.0), FRAME);
                positions.push(pose.current().translation.x);
            }
        }
        positions
            .windows(2)
            .map(|pair| pair[1] - pair[0])
            .skip(30)
            .collect()
    }

    #[test]
    fn regular_updates_give_a_constant_speed() {
        for step in steps(&[3]) {
            assert!((step - SPEED * FRAME).abs() < 1e-3, "{step}");
        }
    }

    /// Without smoothing it would stand still in most frames
    #[test]
    fn irregular_updates_never_make_it_stop() {
        for step in steps(&[2, 4, 3, 4, 2, 3]) {
            assert!(step > 0.5 * SPEED * FRAME, "{step}");
            assert!(step < 1.5 * SPEED * FRAME, "{step}");
        }
    }

    #[test]
    fn ends_up_exactly_where_it_should() {
        let mut pose = SmoothPose::new(Pose::identity());
        let target = Pose::translation(1.0, 0.5, -1.0);
        for _ in 0..10 {
            pose.update(target, FRAME);
        }
        assert!((pose.current().translation.vector - target.translation.vector).norm() < 1e-5);
    }

    #[test]
    fn teleporting_is_instant() {
        let mut pose = SmoothPose::new(Pose::identity());
        let target = Pose::translation(10.0, 0.0, 0.0);
        pose.update(target, FRAME);
        assert_eq!(pose.current(), target);
    }

    fn arrow(flight_time: f32, time_of_impact: f32) -> ProjectileData {
        let trajectory = RaycastMode::Ray(Ray::new(Point3::origin(), Vector3::new(40.0, 0.0, 0.0)));
        ProjectileData {
            pose: trajectory.pose_at_time(flight_time),
            trajectory,
            flight_time,
            time_of_impact,
            owner: Entity::DANGLING,
        }
    }

    /// The server removes it in the first update after the impact, so by then we should
    /// have drawn it all the way there
    #[test]
    fn projectiles_reach_their_target_before_they_are_removed() {
        let period = UPDATE_PERIOD.as_secs_f32();
        for time_of_impact in [2.1 * period, 2.5 * period, 2.95 * period] {
            let mut flight = Flight::new(&arrow(0.0, time_of_impact));
            let mut previous = 0.0;
            for frame in 1..9 {
                let known = (frame / 3) as f32 * period;
                flight.update(&arrow(known, time_of_impact), FRAME);
                let x = flight.pose.translation.x;
                assert!(x > previous || flight.drawn == time_of_impact, "{x}");
                previous = x;
            }
            // At most one frame away from the target
            assert!(time_of_impact - flight.drawn < FRAME, "{}", flight.drawn);
        }
    }

    #[test]
    fn projectiles_stop_when_the_game_is_paused() {
        let mut flight = Flight::new(&arrow(0.1, 10.0));
        for _ in 0..100 {
            flight.update(&arrow(0.1, 10.0), FRAME);
        }
        assert!((flight.drawn - (0.1 + MAX_PREDICTION)).abs() < 1e-5);
    }
}
