use hecs::{Entity, World};
use nat20_core::{
    components::{
        actions::{
            action::{
                ActionCondition, ActionConditionResolution, ActionContext, ActionKind,
                ActionPayloadComponent, ActionResultComponent, DamageResult, EffectResultKind,
            },
            reaction::ReactionResult,
            targeting::{AreaShape, TargetingKind, TargetingRange},
        },
        d20::D20CheckDC,
        id::{ActionId, ActionVariantId, EntityIdentifier, MonsterId, SpellId},
        items::equipment::weapon::MELEE_RANGE_DEFAULT,
        modifier::FlatModifiable,
        resource::{RechargeRule, ResourceAmountMap},
        spells::concentration::ConcentrationError,
    },
    engine::engine_state::EngineState,
    registry::registry::{ActionVariantsRegistry, MonstersRegistry, SpellsRegistry},
    systems,
    systems::{actions::ActionUsabilityError, geometry::Displacement, time::RestKind},
};
use uom::si::{angle::degree, length::meter};

use crate::render::ui::{
    engine::render_event_description,
    modifier::{ModifierRenderMode, modifiers_to_string},
    text::{TextKind, TextSegment, TextSegments},
    utils::{ImguiRenderable, ImguiRenderableWithContext},
};

// TODO: Pretty janky 'type' here
impl
    ImguiRenderableWithContext<(
        &World,
        Entity,
        Option<&ActionUsabilityError>,
        Option<&ActionVariantId>,
    )> for (&ActionId, &ActionContext, &ResourceAmountMap)
{
    fn render_with_context(
        &self,
        ui: &imgui::Ui,
        (world, entity, usability_error, variant): (
            &World,
            Entity,
            Option<&ActionUsabilityError>,
            Option<&ActionVariantId>,
        ),
    ) {
        let (action_id, context, cost) = self;
        let action = systems::actions::get_action(action_id).unwrap();

        ui.child_window("Action Tooltip")
            .size([400.0, 0.0])
            .child_flags(imgui::ChildFlags::ALWAYS_AUTO_RESIZE | imgui::ChildFlags::AUTO_RESIZE_Y)
            .build(|| {
                ui.separator_with_text(action_id.to_string());

                if let Some(usability_error) = usability_error {
                    usability_error.render(ui);
                }

                let spell_id: SpellId = action.id.clone().into();
                let spell = SpellsRegistry::get(&spell_id);
                if let Some(spell) = spell {
                    if spell.base_level() > 0 {
                        TextSegment::new(
                            format!("Level {} {} Spell", spell.base_level(), spell.school()),
                            TextKind::Details,
                        )
                        .render(ui);
                    } else {
                        TextSegment::new(format!("{} Cantrip", spell.school()), TextKind::Details)
                            .render(ui);
                    }
                }

                action
                    .kind
                    .render_with_context(ui, (world, entity, context, variant));

                ui.separator();

                let targeting = (action.targeting)(world, entity, context);
                targeting.range.render(ui);
                targeting.kind.render(ui);

                for phase in action.kind().phases(variant) {
                    match &phase.condition {
                        ActionCondition::AttackRoll(_) => {
                            TextSegment::new("Attack Roll", TextKind::Details).render(ui);
                        }
                        ActionCondition::SavingThrow(saving_throw) => {
                            let saving_throw = saving_throw(world, entity, context);
                            let saving_throw_kind = match saving_throw {
                                D20CheckDC::SavingThrow { saving_throw, .. } => saving_throw,
                                _ => {
                                    unreachable!("Expected SavingThrow DC, got {:?}", saving_throw)
                                }
                            };
                            TextSegments::new(vec![
                                (saving_throw_kind.to_string(), TextKind::Ability),
                                ("Saving Throw".to_string(), TextKind::Details),
                            ])
                            .render(ui);
                        }
                        _ => {}
                    }
                }

                if let Some(spell) = spell {
                    ui.separator();
                    for flag in spell.flags() {
                        TextSegment::new(format!("{:?}", flag), TextKind::Details).render(ui);
                    }
                }

                ui.separator();

                cost.render(ui);

                ui.separator();

                TextSegment::new(action.description.as_str(), TextKind::Details)
                    .wrap_text(true)
                    .render(ui);

                if let ActionKind::Variant { variants, .. } = action.kind() {
                    let variants = if let Some(chosen_variant) = variant {
                        &vec![chosen_variant.clone()]
                    } else {
                        variants
                    };

                    let variants = variants
                        .iter()
                        .filter_map(|variant| ActionVariantsRegistry::get(variant))
                        .collect::<Vec<_>>();

                    if variant.is_none() && !variants.is_empty() {
                        ui.separator_with_text("Variants");
                    }

                    for (i, variant) in variants.iter().enumerate() {
                        TextSegment::new(variant.id.to_string(), TextKind::Normal).render(ui);
                        TextSegment::new(variant.description.to_string(), TextKind::Details)
                            .wrap_text(true)
                            .render(ui);

                        if i < variants.len() - 1 {
                            ui.separator();
                        }
                    }
                }
            });
    }
}

impl ImguiRenderableWithContext<(&World, Entity, &ActionContext, Option<&ActionVariantId>)>
    for ActionKind
{
    fn render_with_context(
        &self,
        ui: &imgui::Ui,
        (world, entity, action_context, variant): (
            &World,
            Entity,
            &ActionContext,
            Option<&ActionVariantId>,
        ),
    ) {
        for phase in self.phases(variant) {
            for component in phase.payload.components() {
                match component {
                    ActionPayloadComponent::Damage { damage, .. } => {
                        let damage_roll = damage(world, entity, action_context);
                        // TODO: Apply pre-damage roll effects? (e.g. Barbarian Rage)
                        damage_roll.render(ui);
                    }
                    ActionPayloadComponent::Effect(effect) => {
                        TextSegment::new(format!("{}", effect.effect_id), TextKind::Effect)
                            .render(ui)
                    }
                    ActionPayloadComponent::Healing(healing) => {
                        // TODO: More info? Modifiers?
                        let healing = healing(world, entity, action_context);
                        TextSegment::new(
                            format!("{}-{} Healing", healing.min(), healing.max()),
                            TextKind::Healing,
                        )
                        .render(ui);
                        healing.render_with_context(ui, ModifierRenderMode::List(true));
                    }
                    ActionPayloadComponent::Revive(hit_points) => {
                        let hit_points = hit_points(world, entity, action_context);
                        let (min, max) = (hit_points.min(), hit_points.max());
                        let amount = if min == max {
                            format!("{min} HP")
                        } else {
                            format!("{min}-{max} HP")
                        };
                        TextSegments::new(vec![
                            ("Revives with".to_string(), TextKind::Normal),
                            (amount, TextKind::Healing),
                        ])
                        .render(ui);
                    }
                    ActionPayloadComponent::Reaction(_) => { /* Not sure what (if anything) to render here */
                    }
                    ActionPayloadComponent::Displacement(displacement) => {
                        displacement(world, entity, action_context).render(ui);
                    }
                    ActionPayloadComponent::Script(_) => {
                        /* The script doesn't have an obvious description to render */
                    }
                    ActionPayloadComponent::Zone(zone) => {
                        // TODO: Render what the ZONE does
                    }
                    ActionPayloadComponent::Summon(summon) => {
                        TextSegments::new(vec![
                            ("Summons".to_string(), TextKind::Normal),
                            (monster_name(&summon.monster), TextKind::Actor),
                        ])
                        .render(ui);
                    }
                }
            }
        }
    }
}

impl ImguiRenderable for TargetingRange {
    fn render(&self, ui: &imgui::Ui) {
        let range_text = if self.max().get::<meter>() == 0.0 {
            return;
        } else if *self == *MELEE_RANGE_DEFAULT {
            "Melee".to_string()
        } else if self.max() == self.normal() {
            format!("{:.1} meters", self.max().get::<meter>())
        } else {
            format!(
                "{:.1} ({:.1}) meters",
                self.normal().get::<meter>(),
                self.max().get::<meter>()
            )
        };
        TextSegments::new(vec![
            ("Range:".to_string(), TextKind::Details),
            (range_text, TextKind::Details),
        ])
        .render(ui);
    }
}

impl ImguiRenderable for TargetingKind {
    fn render(&self, ui: &imgui::Ui) {
        let text = match self {
            TargetingKind::SelfTarget => "Self Target".to_string(),
            TargetingKind::Single => "Single Target".to_string(),
            TargetingKind::Multiple {
                max_targets,
                allow_duplicates,
            } => {
                if *allow_duplicates {
                    format!("{} Targets", max_targets)
                } else {
                    format!("{} Targets (Unique)", max_targets)
                }
            }
            TargetingKind::Area { shape, .. } => match shape {
                AreaShape::Cone { angle, length } => {
                    format!(
                        "AoE: Arc\n\tAngle: {:.0}°, Length: {:.1} meters",
                        angle.get::<degree>(),
                        length.get::<meter>()
                    )
                }
                AreaShape::Sphere { radius } => {
                    format!("AoE: Sphere\n\tRadius: {:.1} meters", radius.get::<meter>())
                }
                AreaShape::Cube { side_length } => {
                    format!(
                        "AoE: Cube\n\tSide Length: {:.1} meters",
                        side_length.get::<meter>()
                    )
                }
                AreaShape::Cylinder { radius, height } => {
                    format!(
                        "AoE: Cylinder\n\tRadius: {:.1} meters, Height: {:.1} meters",
                        radius.get::<meter>(),
                        height.get::<meter>()
                    )
                }
                AreaShape::Line { length, width } => {
                    format!(
                        "AoE: Line\n\tLength: {:.1} meters, Width: {:.1} meters",
                        length.get::<meter>(),
                        width.get::<meter>()
                    )
                }
                AreaShape::Capsule {
                    half_height,
                    radius,
                } => {
                    format!(
                        "AoE: Capsule\n\tRadius: {:.1} meters, Half Height: {:.1} meters",
                        radius.get::<meter>(),
                        half_height.get::<meter>()
                    )
                }
                AreaShape::Emmanation { radius } => {
                    format!(
                        "AoE: Emmanation\n\tRadius: {:.1} meters",
                        radius.get::<meter>()
                    )
                }
            },
        };
        TextSegment::new(text, TextKind::Details).render(ui);
    }
}

impl ImguiRenderable for ActionUsabilityError {
    fn render(&self, ui: &imgui::Ui) {
        match self {
            ActionUsabilityError::ActionDoesNotExist(action_id) => {
                TextSegment::new(
                    format!("Action {} does not exist", action_id),
                    TextKind::Red,
                )
                .render(ui);
            }

            ActionUsabilityError::ActorNotAlive(_) => {
                TextSegment::new("Must be alive to use", TextKind::Red).render(ui);
            }

            ActionUsabilityError::OnCooldown(recharge_rule) => {
                let text = match recharge_rule {
                    RechargeRule::Turn => "Action can only be used once per turn",
                    RechargeRule::Rest(rest_kind) => match rest_kind {
                        RestKind::Short => "Action can only be used once per short rest",
                        RestKind::Long => "Action can only be used once per long rest",
                    },
                    RechargeRule::Daily => "Action can only be used once per day",
                    RechargeRule::Never => "Action can only be used once",
                };
                TextSegment::new(text, TextKind::Red).render(ui);
            }

            ActionUsabilityError::NotEnoughResources(resource_ids) => {
                if resource_ids.len() == 1 {
                    TextSegment::new(
                        format!("Not enough resource: {}", resource_ids[0]),
                        TextKind::Red,
                    )
                    .render(ui);
                } else {
                    let mut segments = vec![("Not enough resources:".to_string(), TextKind::Red)];
                    resource_ids.iter().for_each(|resource_id| {
                        segments.push((format!("- {}", resource_id), TextKind::Red));
                    });
                    TextSegments::new(segments).render(ui);
                }
            }

            ActionUsabilityError::ResourceNotFound(resource_id) => {
                TextSegment::new(
                    format!("Resource not found: {}", resource_id),
                    TextKind::Red,
                )
                .render(ui);
            }

            ActionUsabilityError::InvalidContext(action_context) => {
                TextSegment::new(
                    format!("Invalid context: {:?}", action_context),
                    TextKind::Red,
                )
                .wrap_text(true)
                .render(ui);
            }

            ActionUsabilityError::TargetingError(targeting_error) => {
                TextSegment::new(
                    format!("Invalid target: {:?}", targeting_error),
                    TextKind::Red,
                )
                .render(ui);
            }

            ActionUsabilityError::ConcentrationError(concentration_error) => {
                match concentration_error {
                    ConcentrationError::ConcentrationBlocked(sources) => {
                        if sources.len() == 1 {
                            TextSegment::new(
                                format!("Concentration is blocked by {}", sources[0]),
                                TextKind::Red,
                            )
                            .wrap_text(true)
                            .render(ui);
                        } else {
                            let mut segments =
                                vec![("Concentration is blocked by:".to_string(), TextKind::Red)];
                            sources.iter().for_each(|source| {
                                segments.push((format!("- {}", source), TextKind::Red));
                            });
                            TextSegments::new(segments).render(ui);
                        }
                    }
                }
            }

            ActionUsabilityError::UsabilityFunctionError(error) => {
                TextSegment::new(error.to_string(), TextKind::Red)
                    .wrap_text(true)
                    .render(ui);
            }

            // TODO: Not sure if you can realistically hit any of these errors in the UI
            ActionUsabilityError::ActionNotKnown { .. }
            | ActionUsabilityError::ReactionError(_)
            | ActionUsabilityError::VariantError(_) => {
                TextSegment::new(format!("{:#?}", self), TextKind::Red)
                    .wrap_text(true)
                    .render(ui);
            }
        }
    }
}

impl ImguiRenderableWithContext<(&EngineState, Option<&EntityIdentifier>, &str)>
    for ActionResultComponent
{
    fn render_with_context(
        &self,
        ui: &imgui::Ui,
        (engine_state, actor, target_name): (&EngineState, Option<&EntityIdentifier>, &str),
    ) {
        match self {
            ActionResultComponent::Damage(damage) => {
                let no_damage_text = if damage.resolution.is_attack_roll() {
                    "was not hit"
                } else {
                    "took no damage"
                };

                ui.group(|| {
                    damage
                        .damage_taken
                        .render_with_context(ui, (target_name, no_damage_text, None));
                });

                if ui.is_item_hovered() {
                    ui.tooltip(|| {
                        render_damage_resolution(ui, target_name, damage);
                    });
                }
            }
            ActionResultComponent::Effect(effect) => {
                let verb = match effect.result {
                    EffectResultKind::Applied => "gained effect",
                    EffectResultKind::Removed => "lost effect",
                    EffectResultKind::None => "was unaffected by",
                    EffectResultKind::RefreshedDuration => "refreshed duration of",
                };

                TextSegments::new(vec![
                    (target_name, TextKind::Target),
                    (verb, TextKind::Normal),
                    (&effect.root().to_string(), TextKind::Effect),
                ])
                .render(ui);
            }
            ActionResultComponent::Healing(healing) => {
                ui.group(|| {
                    TextSegments::new(vec![
                        (target_name, TextKind::Target),
                        ("was healed for", TextKind::Normal),
                        (
                            &format!("{} HP", healing.healing.total()),
                            TextKind::Healing,
                        ),
                    ])
                    .render(ui);
                });

                if ui.is_item_hovered() {
                    ui.tooltip(|| {
                        ui.text("Healing:");
                        ui.same_line();
                        TextSegment::new(
                            format!("{} HP", modifiers_to_string(&healing.healing)),
                            TextKind::Healing,
                        )
                        .render(ui);
                    });
                }
            }
            ActionResultComponent::Revive(revive) => {
                TextSegments::new(vec![
                    (target_name, TextKind::Target),
                    ("was revived with", TextKind::Normal),
                    (&format!("{} HP", revive.healing.total()), TextKind::Healing),
                ])
                .render(ui);
            }
            ActionResultComponent::Reaction(reaction) => {
                let Some(actor) = actor else {
                    TextSegment::new("Reaction result without actor", TextKind::Red).render(ui);
                    return;
                };

                match reaction {
                    ReactionResult::ModifyEvent { before, after: _ } => {
                        TextSegments::new(vec![
                            (
                                format!("{}'s", engine_state.entity_name(&actor).as_str()).as_str(),
                                TextKind::Actor,
                            ),
                            ("reaction modified", TextKind::Normal),
                        ])
                        .render(ui);
                        ui.same_line();
                        render_event_description(ui, engine_state, before);

                        if ui.is_item_hovered() {
                            ui.tooltip(|| {
                                ui.separator_with_text("Before");
                                ui.text("TODO");
                                ui.separator_with_text("After");
                                ui.text("TODO");
                            });
                        }
                    }

                    ReactionResult::CancelEvent {
                        event,
                        resources_refunded: _,
                    } => {
                        TextSegments::new(vec![
                            (
                                format!("{}'s", engine_state.entity_name(&actor).as_str()).as_str(),
                                TextKind::Actor,
                            ),
                            ("reaction canceled", TextKind::Normal),
                        ])
                        .render(ui);
                        ui.same_line();
                        render_event_description(ui, engine_state, event);
                    }

                    ReactionResult::NoEffect => {
                        TextSegments::new(vec![
                            (
                                format!("{}'s", engine_state.entity_name(&actor).as_str()).as_str(),
                                TextKind::Actor,
                            ),
                            ("reaction had no effect on", TextKind::Normal),
                            (target_name, TextKind::Target),
                        ])
                        .render(ui);
                    }
                }
            }
            // TODO: Consider changing the "*verb*-ing *target*" wording here
            ActionResultComponent::Displacement(displacement) => {
                let verb = match displacement {
                    Some(Displacement::Teleport) => "teleporting",
                    Some(Displacement::Push { .. }) => "pushing",
                    Some(Displacement::Pull { .. }) => "pulling",
                    None => "failing to displace",
                };
                TextSegment::new(verb, TextKind::Normal).render(ui);
                ui.same_line();
                TextSegment::new(target_name, TextKind::Target).render(ui);
            }
            ActionResultComponent::Script(_) => {
                // The script should be responsible for affecting the game state
                // or entities involved in such a way that the outcome is reflected
                // in the other events that are triggered as a result.
            }
            ActionResultComponent::Zone(zone) => {
                // The zone should do something, which then triggers other events.
            }
            ActionResultComponent::Summon(monster) => {
                if let Some(monster) = monster {
                    if let Some(actor) = actor {
                        TextSegment::new(engine_state.entity_name(actor).as_str(), TextKind::Actor)
                            .render(ui);
                        ui.same_line();
                    }
                    TextSegments::new(vec![
                        ("summoned".to_string(), TextKind::Normal),
                        (monster_name(monster), TextKind::Actor),
                    ])
                    .render(ui);
                }
            }
        }
    }
}

/// The event log can mention monsters that are no longer in the registry
fn monster_name(id: &MonsterId) -> String {
    MonstersRegistry::get(id).map_or_else(|| id.to_string(), |monster| monster.name.to_string())
}

fn render_damage_resolution(ui: &imgui::Ui, target_name: &str, damage: &DamageResult) {
    match &damage.resolution {
        ActionConditionResolution::Unconditional => {
            (&damage.damage_roll, &damage.damage_taken).render(ui);
        }

        ActionConditionResolution::Conditional {
            dc: D20CheckDC::AttackRoll { armor_class, .. },
            result,
        } => {
            TextSegment::new(format!("{}'s", target_name), TextKind::Target).render(ui);
            ui.same_line();
            ui.text("Armor Class:");
            ui.same_line();
            armor_class.render(ui);

            ui.text("");
            ui.text("Attack Roll:");
            ui.same_line();
            result.render(ui);

            if let Some(damage_taken) = &damage.damage_taken {
                ui.text("");
                ui.text("Damage Roll:");
                ui.same_line();
                damage.damage_roll.as_ref().unwrap().render(ui);

                ui.text("");
                ui.text("Damage Taken:");
                ui.same_line();
                damage_taken.render(ui);
            } else {
                ui.text(format!(
                    "Attack did not hit. Attack roll ({}) was less than Armor Class ({})",
                    result.total(),
                    armor_class.total()
                ));
            }
        }

        ActionConditionResolution::Conditional {
            dc: dc @ D20CheckDC::SavingThrow { .. },
            result,
        } => {
            ui.text("Saving Throw DC:");
            ui.same_line();
            dc.render(ui);

            ui.text("");
            ui.text("Saving Throw:");
            ui.same_line();
            result.render(ui);

            ui.same_line();
            let (label, kind) = if result.is_success(dc) {
                ("Success", TextKind::Green)
            } else {
                ("Failure", TextKind::Red)
            };
            TextSegment::new(label, kind).render(ui);

            ui.text("");
            (&damage.damage_roll, &damage.damage_taken).render(ui);
        }

        ActionConditionResolution::Conditional { dc, result } => {
            dc.render(ui);
            result.render(ui);
            (&damage.damage_roll, &damage.damage_taken).render(ui);
        }
    }
}
