use std::{
    collections::{HashMap, HashSet},
    sync::LazyLock,
};

use glam::Vec2;
use hecs::{Entity, World};
use parry3d::{
    na::{Isometry3, Point3, Translation3, UnitQuaternion, Vector3},
    query::{Ray, RayCast},
    shape::{Ball, Capsule, Shape},
};
use polyanya::Coords;
use serde::{Deserialize, Serialize};
use tracing::trace;
use uom::si::{
    f32::{Length, Velocity},
    length::meter,
    velocity::meter_per_second,
};

use crate::{
    components::{
        actions::targeting::{
            EntityFilter, LineOfSight, LineOfSightExtent, LineOfSightTrajectory, TargetInstance,
        },
        id::EntityIdentifier,
        species::CreatureSize,
    },
    engine::{
        action_prompt::ActionData,
        engine_state::EngineState,
        geometry::{WorldGeometry, WorldPath},
    },
    entities::projectile::ProjectileData,
    systems::{self, entities::EntityKind},
};

pub const EPSILON: f32 = 1e-4;
pub const EPSILON_LOS: f32 = 1e-2;
pub const DEFAULT_MAX_TOI: f32 = 10000.0;
pub const DEFAULT_TIME_STEP: f32 = 0.02;
pub const DEFAULT_GRAVITY: Vector3<f32> = Vector3::new(0.0, -9.81, 0.0);

pub type Pose = Isometry3<f32>;

pub static CREATURE_HEIGHTS: LazyLock<HashMap<CreatureSize, f32>> = LazyLock::new(|| {
    HashMap::from([
        (CreatureSize::Tiny, 0.6),
        (CreatureSize::Small, 1.2),
        (CreatureSize::Medium, 1.8),
        (CreatureSize::Large, 2.5),
        (CreatureSize::Huge, 4.0),
        (CreatureSize::Gargantuan, 6.0),
    ])
});

pub fn get_height(world: &World, entity: Entity) -> Option<f32> {
    if let Ok(size) = world.get::<&CreatureSize>(entity) {
        CREATURE_HEIGHTS.get(&size).copied()
    } else {
        None
    }
}

pub fn get_foot_position(world: &World, entity: Entity) -> Option<Point3<f32>> {
    let pose = world.get::<&Pose>(entity).ok()?;
    Some(Point3::from(pose.translation.vector))
}

pub fn get_eye_height(world: &World, entity: Entity) -> Option<f32> {
    get_height(world, entity).map(|h| h * 0.9)
}

pub fn get_eye_position(world: &World, entity: Entity) -> Option<Point3<f32>> {
    let pose = world.get::<&Pose>(entity).ok()?;
    let eye_height = get_eye_height(world, entity)?;
    Some((pose.translation.vector + Vector3::y() * eye_height).into())
}

pub fn get_eye_position_at_point(
    world: &World,
    entity: Entity,
    point: &Point3<f32>,
) -> Option<Point3<f32>> {
    let eye_height = get_eye_height(world, entity)?;
    Some(Point3::new(point.x, point.y + eye_height, point.z))
}

pub fn get_entity_at_point(world: &World, point: Point3<f32>) -> Option<Entity> {
    for (entity, _) in world.query::<&Pose>().iter() {
        if let Some(shape) = get_shape(world, entity)
            && shape.contains_point(&point)
        {
            return Some(entity);
        }
    }
    None
}

// TODO: Could also be a component directly on the entity?
pub struct ShapeTransform {
    pub shape: Box<dyn Shape>,
    pub transform: Isometry3<f32>,
}

impl ShapeTransform {
    pub fn new<T>(shape: T, transform: Isometry3<f32>) -> Self
    where
        T: Shape + 'static,
    {
        Self {
            shape: Box::new(shape),
            transform,
        }
    }

    pub fn translation(&self) -> Vector3<f32> {
        self.transform.translation.vector
    }

    pub fn position(&self) -> Point3<f32> {
        Point3::from(self.translation())
    }

    pub fn with_transform(&self, transform: Isometry3<f32>) -> Self {
        Self {
            shape: self.shape.clone_dyn(),
            transform,
        }
    }

    pub fn contains_point(&self, point: &Point3<f32>) -> bool {
        self.shape.contains_point(&self.transform, point)
    }

    pub fn cast_ray(&self, ray: &Ray, max_time_of_impact: f32) -> Option<f32> {
        self.shape
            .cast_ray(&self.transform, ray, max_time_of_impact, true)
    }

    pub fn distance_to_point(&self, point: &Point3<f32>) -> f32 {
        self.shape.distance_to_point(&self.transform, point, true)
    }
}

// TODO: Should this really return a *new* shape each time? I guess that makes it
// work nicely if the creature changes size, e.g. Enlarge/Reduce spells.

/// Get the collision shape for an entity and the pose of the shape.
/// The pose is the center of the shape.
pub fn get_shape(world: &World, entity: Entity) -> Option<ShapeTransform> {
    match &*world.get::<&EntityKind>(entity).ok()? {
        // TODO: Not 100% sure what to do here
        EntityKind::Projectile => {
            let projectile = world.get::<&ProjectileData>(entity).ok()?;
            let shape = Ball::new(0.15);
            Some(ShapeTransform::new(shape, projectile.pose))
        }

        EntityKind::WorldItem => {
            let pose = world.get::<&Pose>(entity).ok()?;

            let shape = Ball::new(0.1);
            let shape_pose = *pose * Translation3::new(0.0, 0.05, 0.0);
            Some(ShapeTransform::new(shape, shape_pose))
        }

        EntityKind::Character | EntityKind::Monster => {
            let pose = world.get::<&Pose>(entity).ok()?;
            let height = get_height(world, entity)?;
            // Approximate radius as 1/4 of height
            let radius = height / 4.0;
            // Height is supposed to be the entire capsule height, so the half cylinder
            // height is really just a quarter of the total height.
            let shape = Capsule::new_y(height / 4.0, radius);
            // Creature pose is at the feet, so move shape up by half height
            let shape_pose = *pose * Translation3::new(0.0, height / 2.0, 0.0);
            Some(ShapeTransform {
                shape: Box::new(shape),
                transform: shape_pose,
            })
        }

        // Zones shouldn't e.g. block line of sight, so they don't have a collision shape
        EntityKind::Zone => None,
    }
}

pub fn get_shape_at_point(
    world: &World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    point: &Point3<f32>,
) -> Option<ShapeTransform> {
    if let Some(shape) = get_shape(world, entity)
        && let Some(foot_pos) = get_foot_position(world, entity)
    {
        let ground_pos = ground_position(world_geometry, point)?;
        let offset = ground_pos - foot_pos;
        let new_shape_pose = shape.transform * Translation3::from(offset);
        Some(shape.with_transform(new_shape_pose))
    } else {
        None
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub struct Parabola {
    pub origin: Point3<f32>,
    pub initial_velocity: Vector3<f32>,
    pub gravity: Vector3<f32>,
    pub time_step: f32,
    pub max_time: f32,
}

impl Parabola {
    pub fn position_at_time(&self, t: f32) -> Point3<f32> {
        self.origin + self.initial_velocity * t + 0.5 * self.gravity * t * t
    }

    pub fn velocity_at_time(&self, t: f32) -> Vector3<f32> {
        self.initial_velocity + self.gravity * t
    }

    pub fn solve_initial_velocity(
        origin: &Point3<f32>,
        target: &Point3<f32>,
        gravity: &Vector3<f32>,
        launch_speed: &Velocity,
    ) -> Option<(Vector3<f32>, f32)> {
        let to_target = target - origin;
        let to_target_flat = Vec2::new(to_target.x, to_target.z);
        let distance = to_target_flat.length();
        let height_diff = to_target.y;

        let g = gravity.y.abs();
        let v = launch_speed.get::<meter_per_second>();

        // Solve for the angle using the projectile motion formula
        let under_sqrt = v * v * v * v - g * (g * distance * distance + 2.0 * height_diff * v * v);
        if under_sqrt < 0.0 {
            return None; // No solution, target is out of range
        }

        let sqrt_val = under_sqrt.sqrt();
        let angle1 = (v * v + sqrt_val).atan2(g * distance);
        let angle2 = (v * v - sqrt_val).atan2(g * distance);

        // Choose the lower angle for a more direct shot
        let angle = angle1.min(angle2);

        // Convert angle back to velocity vector
        let vxz = Vec2::new(angle.cos(), angle.sin()) * v;

        let initial_velocity = Vector3::new(
            vxz.x * to_target_flat.x / distance,
            vxz.y,
            vxz.x * to_target_flat.y / distance,
        );

        // Time of flight based on vertical motion
        let time_of_flight = distance / vxz.x;

        Some((initial_velocity, time_of_flight))
    }

    pub fn from_launch_velocity(
        origin: &Point3<f32>,
        target: &Point3<f32>,
        gravity: &Vector3<f32>,
        launch_velocity: &Velocity,
    ) -> Option<Self> {
        let (initial_velocity, time_of_flight) =
            Self::solve_initial_velocity(origin, target, gravity, launch_velocity)?;
        Some(Self {
            origin: *origin,
            initial_velocity,
            gravity: *gravity,
            time_step: DEFAULT_TIME_STEP,
            max_time: time_of_flight,
        })
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum RaycastMode {
    Ray(Ray),
    Parabola(Parabola),
}

impl RaycastMode {
    pub fn position_at_time(&self, time: f32) -> Point3<f32> {
        match self {
            RaycastMode::Ray(ray) => ray.point_at(time),
            RaycastMode::Parabola(parabola) => parabola.position_at_time(time),
        }
    }

    pub fn velocity_at_time(&self, time: f32) -> Vector3<f32> {
        match self {
            RaycastMode::Ray(ray) => ray.dir,
            RaycastMode::Parabola(parabola) => parabola.velocity_at_time(time),
        }
    }

    pub fn orientation_at_time(&self, time: f32) -> Option<UnitQuaternion<f32>> {
        let velocity = self.velocity_at_time(time);
        if velocity.magnitude_squared() > 0.0 {
            Some(UnitQuaternion::face_towards(
                &velocity.normalize(),
                &Vector3::y_axis(),
            ))
        } else {
            None
        }
    }

    pub fn pose_at_time(&self, time: f32) -> Pose {
        let position = self.position_at_time(time);
        let rotation = self
            .orientation_at_time(time)
            .unwrap_or_else(UnitQuaternion::identity);
        Pose::from_parts(position.into(), rotation)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum RaycastHitKind {
    World,
    Entity { entity: Entity, kind: EntityKind },
}

impl RaycastHitKind {
    pub fn hit_entity(&self, entity: Entity) -> bool {
        matches!(self, RaycastHitKind::Entity { entity: e, .. } if *e == entity)
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct RaycastHit {
    pub kind: RaycastHitKind,
    /// Time of impact along the ray (distance from ray origin)
    pub toi: f32,
    /// Point of impact in world space
    pub poi: Point3<f32>,
}

impl RaycastHit {
    pub fn target_instance(&self, world: &World) -> TargetInstance {
        match self.kind {
            RaycastHitKind::World => TargetInstance::Point(self.poi),
            RaycastHitKind::Entity { entity, .. } => TargetInstance::Entity {
                entity: EntityIdentifier::from_world(world, entity),
                point_on_entity: Some(self.poi),
            },
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum RaycastFilter {
    All,
    World,
    Entities(EntityFilter),
    Composite(Vec<RaycastFilter>),
}

impl RaycastFilter {
    pub fn hits(
        &self,
        world: &World,
        world_geometry: &WorldGeometry,
        ray: &Ray,
        max_time_of_impact: f32,
    ) -> Vec<RaycastHit> {
        match self {
            RaycastFilter::All => {
                let mut hits = Vec::new();

                hits.extend(RaycastFilter::World.hits(
                    world,
                    world_geometry,
                    ray,
                    max_time_of_impact,
                ));

                hits.extend(RaycastFilter::Entities(EntityFilter::All).hits(
                    world,
                    world_geometry,
                    ray,
                    max_time_of_impact,
                ));

                return hits;
            }

            RaycastFilter::World => {
                if let Some(toi) =
                    world_geometry
                        .trimesh
                        .cast_local_ray(ray, max_time_of_impact, true)
                {
                    return vec![RaycastHit {
                        kind: RaycastHitKind::World,
                        toi,
                        poi: ray.origin + ray.dir * toi,
                    }];
                }
            }

            RaycastFilter::Entities(filter) => {
                return world
                    .query::<&EntityKind>()
                    .iter()
                    .filter_map(|(entity, kind)| {
                        if filter.matches(world, entity, None)
                            && let Some(shape) = get_shape(world, entity)
                        {
                            let toi = shape.cast_ray(ray, max_time_of_impact);
                            toi.map(|toi| RaycastHit {
                                kind: RaycastHitKind::Entity {
                                    entity,
                                    kind: *kind,
                                },
                                toi,
                                poi: ray.origin + ray.dir * toi,
                            })
                        } else {
                            None
                        }
                    })
                    .collect::<Vec<_>>();
            }

            RaycastFilter::Composite(filters) => {
                let mut all_hits = vec![];

                let sorted_filters = {
                    let mut filters = filters.clone();
                    filters.sort_by_key(|f| f.order());
                    filters
                };

                for filter in sorted_filters {
                    all_hits.extend(filter.hits(world, world_geometry, ray, max_time_of_impact));

                    // Entity filter is currently the only filter that is subtractive
                    if let RaycastFilter::Entities(entity_filter) = &filter {
                        all_hits.retain(|hit| {
                            if let RaycastHitKind::Entity { entity, .. } = hit.kind {
                                entity_filter.matches(world, entity, None)
                            } else {
                                true
                            }
                        });
                    }
                }

                // // Run exclude filters last
                // let mut exclude_filters = vec![];

                // for filter in filters {
                //     if let RaycastFilter::Entities(entitiy_filter) = filter
                //         && matches!(entitiy_filter, EntityFilter::NotSpecific(_))
                //     {
                //         exclude_filters.push(filter);
                //         continue;
                //     }
                //     all_hits.extend(filter.hits(world, world_geometry, ray, max_time_of_impact));
                // }

                // for filter in exclude_filters {
                //     all_hits = all_hits
                //         .into_iter()
                //         .filter(|hit| {
                //             if let RaycastHitKind::Entity { entity, .. } = hit.kind
                //                 && let RaycastFilter::Entities(entitiy_filter) = filter
                //                 && let EntityFilter::NotSpecific(excluded) = entitiy_filter
                //             {
                //                 return !excluded.contains(&entity);
                //             }
                //             true
                //         })
                //         .collect();
                // }

                return all_hits;
            }
        }

        Vec::new()
    }

    pub fn order(&self) -> u8 {
        match self {
            RaycastFilter::All => 0,
            RaycastFilter::World => 1,
            RaycastFilter::Entities(_) => 2,
            RaycastFilter::Composite(_) => 3,
        }
    }

    pub fn all_except(entites: &[Entity]) -> Self {
        RaycastFilter::Composite(vec![
            RaycastFilter::All,
            RaycastFilter::Entities(EntityFilter::NotSpecific(HashSet::from_iter(
                entites.iter().cloned(),
            ))),
        ])
    }
}

#[derive(Debug, Clone)]
pub struct RaycastResult {
    pub mode: RaycastMode,
    pub hits: Vec<RaycastHit>,
    pub closest_index: Option<usize>,
    pub filter: RaycastFilter,
}

impl RaycastResult {
    pub fn closest(&self) -> Option<&RaycastHit> {
        self.closest_index.and_then(|i| self.hits.get(i))
    }

    pub fn world_hit(&self) -> Option<&RaycastHit> {
        self.hits
            .iter()
            .find(|o| matches!(o.kind, RaycastHitKind::World))
    }

    pub fn creature_hit(&self) -> Option<&RaycastHit> {
        self.hits.iter().find(|o| {
            let RaycastHitKind::Entity { kind, .. } = &o.kind else {
                return false;
            };
            kind.is_creature()
        })
    }
}

pub fn raycast(
    world: &World,
    world_geometry: &WorldGeometry,
    mode: &RaycastMode,
    filter: &RaycastFilter,
) -> Option<RaycastResult> {
    match mode {
        RaycastMode::Ray(ray) => {
            raycast_with_toi(world, world_geometry, ray, DEFAULT_MAX_TOI, filter)
        }
        RaycastMode::Parabola(parabola) => {
            raycast_parabola(world, world_geometry, parabola, filter)
        }
    }
}

pub fn raycast_with_toi(
    world: &World,
    world_geometry: &WorldGeometry,
    ray: &Ray,
    max_time_of_impact: f32,
    filter: &RaycastFilter,
) -> Option<RaycastResult> {
    let outcomes = filter.hits(world, world_geometry, ray, max_time_of_impact);

    if outcomes.is_empty() {
        return None;
    }

    let closest_index = outcomes
        .iter()
        .enumerate()
        .min_by(|(_, a), (_, b)| a.toi.partial_cmp(&b.toi).unwrap())
        .map(|(i, _)| i);

    Some(RaycastResult {
        mode: RaycastMode::Ray(*ray),
        hits: outcomes,
        closest_index,
        filter: filter.clone(),
    })
}

pub fn raycast_parabola(
    world: &World,
    world_geometry: &WorldGeometry,
    parabola: &Parabola,
    filter: &RaycastFilter,
) -> Option<RaycastResult> {
    let mut outcomes = vec![];
    let mut time = 0.0;
    let mut previous_position = parabola.position_at_time(0.0);

    while time <= parabola.max_time {
        time += parabola.time_step;
        let position = parabola.position_at_time(time);
        let translation = position - previous_position;
        let segment_length = translation.magnitude();
        let ray = Ray::new(previous_position, translation.normalize());
        if let Some(mut result) =
            raycast_with_toi(world, world_geometry, &ray, segment_length, filter)
        {
            // Adjust the time of impact to account for the time along the parabola
            let prev_time = time - parabola.time_step;
            result.hits.iter_mut().for_each(|hit| {
                let fraction = if segment_length > 0.0 {
                    hit.toi / segment_length
                } else {
                    0.0
                };
                hit.toi = prev_time + fraction * parabola.time_step;
            });
            outcomes.extend(result.hits);
        }
        previous_position = position;
    }

    if outcomes.is_empty() {
        return None;
    }

    let closest_index = outcomes
        .iter()
        .enumerate()
        .min_by(|(_, a), (_, b)| a.toi.partial_cmp(&b.toi).unwrap())
        .map(|(i, _)| i);

    let mut parabola = parabola.clone();
    parabola.max_time = outcomes[outcomes.len() - 1].toi;

    Some(RaycastResult {
        mode: RaycastMode::Parabola(parabola),
        hits: outcomes,
        closest_index,
        filter: filter.clone(),
    })
}

pub fn raycast_entity_point(
    world: &World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    point: &Point3<f32>,
    filter: &RaycastFilter,
) -> Option<RaycastResult> {
    let start = get_eye_position(world, entity)?;
    raycast_point_point(world, world_geometry, &start, point, filter)
}

pub fn raycast_entity_direction(
    world: &World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    direction: Vector3<f32>,
    filter: &RaycastFilter,
) -> Option<RaycastResult> {
    let start = get_eye_position(world, entity)?;
    raycast_point_direction(world, world_geometry, start, direction, filter)
}

pub fn raycast_point_point(
    world: &World,
    world_geometry: &WorldGeometry,
    start: &Point3<f32>,
    end: &Point3<f32>,
    filter: &RaycastFilter,
) -> Option<RaycastResult> {
    let dir = Vector3::normalize(&(end - start));
    let ray = Ray::new(*start, dir);
    raycast(world, world_geometry, &RaycastMode::Ray(ray), filter)
}

pub fn raycast_point_direction(
    world: &World,
    world_geometry: &WorldGeometry,
    start: Point3<f32>,
    direction: Vector3<f32>,
    filter: &RaycastFilter,
) -> Option<RaycastResult> {
    let dir = Vector3::normalize(&direction);
    let ray = Ray::new(start, dir);
    raycast(world, world_geometry, &RaycastMode::Ray(ray), filter)
}

#[derive(Debug, Clone)]
pub struct LineOfSightResult {
    pub has_line_of_sight: bool,
    pub raycast_result: Option<RaycastResult>,
}

impl LineOfSightResult {
    pub fn check_entity_hit(&mut self, entity: Entity) {
        // If we didn't have line of sight to the point on the entity,
        // check if we had line of sight to any other part of the entity
        if !self.has_line_of_sight
            && let Some(raycast) = &self.raycast_result
            && let Some(closest) = raycast.closest()
            && closest.kind.hit_entity(entity)
        {
            self.has_line_of_sight = true;
        }
    }
}

pub fn line_of_sight_point_point(
    world: &World,
    world_geometry: &WorldGeometry,
    from: &Point3<f32>,
    to: &Point3<f32>,
    trajectory: &LineOfSightTrajectory,
    filter: &RaycastFilter,
) -> LineOfSightResult {
    let raycast_result = match trajectory {
        LineOfSightTrajectory::Ignore => {
            return LineOfSightResult {
                has_line_of_sight: true,
                raycast_result: None,
            };
        }

        LineOfSightTrajectory::Ray => raycast_point_point(world, world_geometry, from, to, filter),

        LineOfSightTrajectory::Parabola { launch_velocity } => {
            if let Some(parabola) =
                Parabola::from_launch_velocity(from, to, &DEFAULT_GRAVITY, launch_velocity)
            {
                trace!(
                    "Performing parabola raycast with initial velocity {:?} and time of flight {}",
                    parabola.initial_velocity, parabola.max_time
                );
                raycast_parabola(world, world_geometry, &parabola, filter)
            } else {
                None
            }
        }
    };

    if let Some(result) = raycast_result
        && let Some(closest) = result.closest()
    {
        // Check if we hit the target (close enough)
        let close_enough = (to - closest.poi).magnitude() < EPSILON_LOS;

        // Check if the hit is beyond the target
        let from_to_target = to - from;
        let from_to_closest = closest.poi - from;
        let beyond_target = from_to_closest.dot(&from_to_target).signum() > 0.0
            && from_to_closest.magnitude() > from_to_target.magnitude() + EPSILON_LOS;

        LineOfSightResult {
            has_line_of_sight: close_enough || beyond_target,
            raycast_result: Some(result),
        }
    } else {
        // No hits, so line of sight is clear
        trace!("Line of sight raycast had no hits, so line of sight is clear");
        LineOfSightResult {
            has_line_of_sight: true,
            raycast_result: None,
        }
    }
}

pub fn line_of_sight_point_shape(
    world: &World,
    world_geometry: &WorldGeometry,
    from: &Point3<f32>,
    shape: &dyn Shape,
    shape_pose: &Pose,
    trajectory: &LineOfSightTrajectory,
    filter: &RaycastFilter,
) -> LineOfSightResult {
    // Point is inside the shape, so line of sight is clear
    let proj = shape.project_point(shape_pose, from, true);
    if proj.is_inside {
        return LineOfSightResult {
            has_line_of_sight: true,
            raycast_result: None,
        };
    }

    let center = shape_pose.translation.vector.into();
    let view = center - *from;
    let (u, v) = orthonormal_basis(view);

    // Candidates: closest point (best), 4 silhouette extremes, center as fallback.
    let candidates = [
        proj.point,
        shape
            .as_support_map()
            .unwrap()
            .support_point(shape_pose, &u),
        shape
            .as_support_map()
            .unwrap()
            .support_point(shape_pose, &-u),
        shape
            .as_support_map()
            .unwrap()
            .support_point(shape_pose, &v),
        shape
            .as_support_map()
            .unwrap()
            .support_point(shape_pose, &-v),
        center,
    ];

    let mut last_point = None;
    for point in candidates {
        let los_result =
            line_of_sight_point_point(world, world_geometry, from, &point, trajectory, filter);
        if los_result.has_line_of_sight {
            return los_result; // any part visible ⇒ LOS
        }
        last_point = Some(los_result);
    }
    last_point.unwrap()
}

fn orthonormal_basis(view: Vector3<f32>) -> (Vector3<f32>, Vector3<f32>) {
    let view = view.normalize();
    let up = if view.y.abs() < 0.99 {
        Vector3::y()
    } else {
        Vector3::x()
    };
    let u = view.cross(&up).normalize();
    let v = view.cross(&u).normalize();
    (u, v)
}

pub fn line_of_sight_entity_point(
    world: &World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    point: &Point3<f32>,
    trajectory: &LineOfSightTrajectory,
) -> LineOfSightResult {
    line_of_sight_entity_point_filter(
        world,
        world_geometry,
        entity,
        point,
        trajectory,
        &RaycastFilter::all_except(&[entity]),
    )
}

pub fn line_of_sight_entity_point_filter(
    world: &World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    point: &Point3<f32>,
    trajectory: &LineOfSightTrajectory,
    filter: &RaycastFilter,
) -> LineOfSightResult {
    if let Some(eye_pos) = get_eye_position(world, entity) {
        line_of_sight_point_point(world, world_geometry, &eye_pos, point, trajectory, filter)
    } else {
        LineOfSightResult {
            has_line_of_sight: false,
            raycast_result: None,
        }
    }
}

pub fn line_of_sight_entity_entity(
    world: &World,
    world_geometry: &WorldGeometry,
    from_entity: Entity,
    to_entity: Entity,
    trajectory: &LineOfSightTrajectory,
) -> LineOfSightResult {
    if from_entity == to_entity || matches!(trajectory, LineOfSightTrajectory::Ignore) {
        return LineOfSightResult {
            has_line_of_sight: true,
            raycast_result: None,
        };
    }

    if let Some(from_eye_pos) = get_eye_position(world, from_entity)
        && let Some(to_shape) = get_shape(world, to_entity)
        && let Some(result) = line_of_sight_point_shape(
            world,
            world_geometry,
            &from_eye_pos,
            to_shape.shape.as_ref(),
            &to_shape.transform,
            trajectory,
            &RaycastFilter::all_except(&[from_entity]),
        )
        .raycast_result
        && let Some(closest) = result.closest()
    {
        let mut result = LineOfSightResult {
            has_line_of_sight: closest.kind.hit_entity(to_entity),
            raycast_result: Some(result),
        };
        result.check_entity_hit(to_entity);
        result
    } else {
        LineOfSightResult {
            has_line_of_sight: false,
            raycast_result: None,
        }
    }
}

pub fn line_of_sight_entity_target(
    world: &World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    target_instance: &TargetInstance,
    line_of_sight: &LineOfSight,
) -> LineOfSightResult {
    let extent =
        line_of_sight
            .extent
            .instantiate(world, entity, &target_instance.position(world).unwrap());

    match extent {
        LineOfSightExtent::Point => match target_instance {
            TargetInstance::Entity {
                entity: target_entity,
                point_on_entity,
            } => {
                if let Some(point) = point_on_entity {
                    let mut line_of_sight_result = line_of_sight_entity_point(
                        world,
                        world_geometry,
                        entity,
                        point,
                        &line_of_sight.trajectory,
                    );
                    line_of_sight_result.check_entity_hit(target_entity.id());
                    return line_of_sight_result;
                }
                line_of_sight_entity_entity(
                    world,
                    world_geometry,
                    entity,
                    target_entity.id(),
                    &line_of_sight.trajectory,
                )
            }
            TargetInstance::Point(point) => line_of_sight_entity_point(
                world,
                world_geometry,
                entity,
                point,
                &line_of_sight.trajectory,
            ),
        },

        LineOfSightExtent::Shape(shape_transform) => line_of_sight_point_shape(
            world,
            world_geometry,
            &get_eye_position(world, entity).unwrap(),
            shape_transform.shape.as_ref(),
            &shape_transform.transform,
            &line_of_sight.trajectory,
            &RaycastFilter::all_except(&[entity]),
        ),
    }
}

pub fn line_of_sight_entity_first_target(
    world: &World,
    world_geometry: &WorldGeometry,
    action: &ActionData,
) -> LineOfSightResult {
    let targeting_context = systems::actions::targeting_context_data(world, action);
    if let Some(first_target) = action.targets.first() {
        line_of_sight_entity_target(
            world,
            world_geometry,
            action.actor.id(),
            first_target,
            &targeting_context.line_of_sight,
        )
    } else {
        LineOfSightResult {
            has_line_of_sight: false,
            raycast_result: None,
        }
    }
}

pub fn ground_position(
    world_geometry: &WorldGeometry,
    position: &Point3<f32>,
) -> Option<Point3<f32>> {
    // Raycast straight down to find the ground
    let down_ray = Ray::new(
        Point3::new(position.x, position.y + 1.0, position.z),
        Vector3::new(0.0, -1.0, 0.0),
    );

    if let Some(toi) = world_geometry.trimesh.cast_local_ray(&down_ray, 10.0, true) {
        let ground_y = down_ray.origin.y + down_ray.dir.y * toi;
        Some(Point3::new(position.x, ground_y, position.z))
    } else {
        None
    }
}

pub fn distance_between_entities(
    world: &World,
    entity_a: Entity,
    entity_b: Entity,
) -> Option<Length> {
    let shape_a = get_shape(world, entity_a)?;
    let shape_b = get_shape(world, entity_b)?;
    let distance = parry3d::query::distance(
        &shape_a.transform,
        shape_a.shape.as_ref(),
        &shape_b.transform,
        shape_b.shape.as_ref(),
    )
    .ok()?;
    Some(Length::new::<meter>(distance))
}

pub fn distance_entity_point(world: &World, entity: Entity, point: Point3<f32>) -> Option<Length> {
    let pos = get_foot_position(world, entity)?;
    let distance = (point - pos).magnitude();
    Some(Length::new::<meter>(distance))
}

pub fn teleport_to(world: &mut World, entity: Entity, new_position: &Point3<f32>) {
    if let Ok(mut pose) = world.get::<&mut Pose>(entity) {
        pose.translation = (*new_position).into();
    }
}

pub fn swap_positions(world: &mut World, a: Entity, b: Entity) {
    let (Some(position_a), Some(position_b)) =
        (get_foot_position(world, a), get_foot_position(world, b))
    else {
        return;
    };
    teleport_to(world, a, &position_b);
    teleport_to(world, b, &position_a);
}

pub fn teleport_to_ground(
    world: &mut World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    new_position: &Point3<f32>,
) {
    // TODO: Can't seem to find an easy way to check for intersection between
    // the creature and the world geometry?

    let mut target = *new_position;

    let ground_position = ground_position(world_geometry, new_position);
    if let Some(ground_pos) = ground_position {
        target.y = ground_pos.y;
    }

    teleport_to(world, entity, &target);
}

pub fn navmesh_nearest_point(
    world_geometry: &WorldGeometry,
    point: Point3<f32>,
) -> Option<Point3<f32>> {
    let closest_coord = world_geometry
        .polyanya_mesh
        .get_closest_point_at_height(Coords::on_mesh(Vec2::new(point.x, point.z)), point.y)?;

    let coord_3d = closest_coord.position_with_height(&world_geometry.polyanya_mesh);
    Some(Point3::new(coord_3d.x, coord_3d.y, coord_3d.z))
}

pub fn path_point_point(
    world_geometry: &WorldGeometry,
    start: Point3<f32>,
    goal: Point3<f32>,
) -> Option<WorldPath> {
    // I feel like we're also doing this exact check inside WorldGeometry::path,
    // but if I remove it from here we get some really weird path that just
    // vertically no-clip through the geometry
    let start = navmesh_nearest_point(world_geometry, start)?;
    let goal = navmesh_nearest_point(world_geometry, goal)?;

    let mut path = world_geometry.path(start, goal)?;

    // Snap path points to geometry
    for point in &mut path.points {
        if let Some(ground_pos) = ground_position(world_geometry, point) {
            *point = ground_pos;
        }
    }

    Some(path)
}

pub fn path(
    world: &World,
    world_geometry: &WorldGeometry,
    entity: Entity,
    goal: Point3<f32>,
) -> Option<WorldPath> {
    path_point_point(world_geometry, get_foot_position(world, entity)?, goal)
}

pub fn entities_in_shape(
    world: &World,
    shape: &dyn Shape,
    shape_pose: &Isometry3<f32>,
    filters: &[EntityFilter],
    actor: Option<Entity>,
) -> Vec<Entity> {
    let mut entities = vec![];

    for (entity, _) in world.query::<&Pose>().iter() {
        if let Some(entity_shape) = get_shape(world, entity) {
            let intersects = parry3d::query::intersection_test(
                shape_pose,
                shape,
                &entity_shape.transform,
                entity_shape.shape.as_ref(),
            )
            .is_ok_and(|result| result);

            if intersects
                && filters
                    .iter()
                    .all(|filter| filter.matches(world, entity, actor))
            {
                entities.push(entity);
            }
        }
    }

    entities
}

pub fn entities_in_range_of_entity(
    world: &World,
    entity: Entity,
    range: &Length,
    filters: &[EntityFilter],
) -> Vec<Entity> {
    if let Some(shape) = get_shape(world, entity) {
        entities_in_shape(
            world,
            &Ball {
                radius: range.get::<meter>(),
            },
            &shape.transform,
            filters,
            Some(entity),
        )
    } else {
        Vec::new()
    }
}

pub fn line_sphere_intersections(
    line_start: &Point3<f32>,
    line_end: &Point3<f32>,
    sphere_center: &Point3<f32>,
    sphere_radius: f32,
) -> Vec<Point3<f32>> {
    let mut intersections = vec![];

    let line_dir = line_end - line_start;
    let line_length = line_dir.magnitude();
    let line_dir = line_dir.normalize();

    let a = line_dir.dot(&line_dir);
    let oc = line_start - sphere_center;
    let b = 2.0 * oc.dot(&line_dir);
    let c = oc.dot(&oc) - sphere_radius * sphere_radius;

    let discriminant = b * b - 4.0 * a * c;

    // A negative discriminant corresponds to no intersection
    if discriminant < 0.0 {
        return intersections;
    }

    if discriminant.abs() == 0.0 {
        // One intersection (tangent)
        let t = -b / (2.0 * a);
        if t >= 0.0 && t <= line_length {
            intersections.push(line_start + line_dir * t);
        }
    } else {
        // Two possible intersections
        let sqrt_disc = discriminant.sqrt();
        let t1 = (-b - sqrt_disc) / (2.0 * a);
        if t1 >= 0.0 && t1 <= line_length {
            intersections.push(line_start + line_dir * t1);
        }
        let t2 = (-b + sqrt_disc) / (2.0 * a);
        if t2 >= 0.0 && t2 <= line_length {
            intersections.push(line_start + line_dir * t2);
        }
    }

    intersections
}

pub fn path_intersections_within_radius(
    path: &WorldPath,
    point: Point3<f32>,
    radius: Length,
) -> Vec<Point3<f32>> {
    let mut intersections = vec![];

    for (start, end) in path.points.windows(2).map(|window| (window[0], window[1])) {
        intersections.extend(line_sphere_intersections(
            &start,
            &end,
            &point,
            radius.get::<meter>(),
        ));
    }

    intersections
}

// TODO: Not sure where to put this
#[derive(Debug, Clone, PartialEq)]
pub enum DisplacementTemplate {
    Teleport,
    Push { distance: Length },
    Pull { distance: Length },
}

impl DisplacementTemplate {
    pub fn instantiate(
        &self,
        engine_state: &EngineState,
        action: &ActionData,
        target: Entity,
    ) -> Option<Displacement> {
        match self {
            DisplacementTemplate::Teleport => Some(Displacement::Teleport),

            DisplacementTemplate::Push { distance } => Some(Displacement::Push {
                trajectory: Self::get_trajectory(engine_state, action, target, distance, true)?,
            }),

            DisplacementTemplate::Pull { distance } => Some(Displacement::Pull {
                trajectory: Self::get_trajectory(engine_state, action, target, distance, false)?,
            }),
        }
    }

    fn get_trajectory(
        engine_state: &EngineState,
        action: &ActionData,
        target: Entity,
        distance: &Length,
        push: bool,
    ) -> Option<Parabola> {
        let actor_position =
            systems::geometry::get_foot_position(&engine_state.world, action.actor.id())?;
        let target_start_position =
            systems::geometry::get_foot_position(&engine_state.world, target)?;

        let distance = distance.get::<meter>();

        let direction = if push {
            (target_start_position - actor_position).normalize()
        } else {
            (actor_position - target_start_position).normalize()
        };

        let target_position = target_start_position + direction * distance;

        let launch_speed = (2.0 * distance * DEFAULT_GRAVITY.y.abs()).sqrt(); // v = sqrt(2 * d * g)

        let mut trajectory = Parabola::from_launch_velocity(
            // Slightly above the ground to avoid immediate collision
            &(target_start_position + Vector3::y() * EPSILON),
            &target_position,
            &DEFAULT_GRAVITY,
            &Velocity::new::<meter_per_second>(launch_speed),
        )?;

        // Arbitrary max time to prevent infinite trajectories, but also
        // allow for long pushes, e.g. off a cliff
        trajectory.max_time = 30.0;

        if let Some(raycast_result) = systems::geometry::raycast_parabola(
            &engine_state.world,
            &engine_state.geometry,
            &trajectory,
            &RaycastFilter::World,
        ) && let Some(closest) = raycast_result.closest()
        {
            trajectory.max_time = closest.toi;
        }

        Some(trajectory)
    }
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
pub enum Displacement {
    Teleport,
    Push { trajectory: Parabola },
    Pull { trajectory: Parabola },
}
