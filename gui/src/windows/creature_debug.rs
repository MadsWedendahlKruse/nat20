use std::{collections::BTreeMap, iter, u32};

use hecs::Entity;
use nat20_core::{
    components::{
        d20::D20CheckDC,
        damage::DamageRollResult,
        modifier::{ModifierKindResult, ModifierResult, ModifierSource},
        resource::RechargeRule,
        saving_throw::SavingThrowKind,
        skill::Skill,
        time::{EntityClock, TimeStep, TurnBoundary},
    },
    engine::{
        command::{Command, DebugCommand, HostCommand, PlayerId},
        engine_state::EngineState,
    },
    systems::{self, geometry::Pose, time::RestKind},
};
use parry3d::na::UnitQuaternion;
use strum::IntoEnumIterator;

use crate::{
    render::ui::utils::{ImguiRenderableMutWithContext, render_uniform_buttons_with_padding},
    windows::multiplayer::player_label,
};

pub enum CreatureDebugState {
    MainMenu,
    Health {
        healing_amount: u32,
        damage_amount: i32,
    },
    Check {
        kind: CheckKind,
        dc_value: i32,
    },
    Clock,
    AssignOwner,
    MoveTo {
        starting_pose: Pose,
        target_pose: Pose,
    },
    Experience {
        amount: u32,
    },
}

pub enum CheckKind {
    SavingThrow,
    SkillCheck,
}

pub struct CreatureDebugWindow {
    pub state: CreatureDebugState,
    pub creature: Entity,
}

impl CreatureDebugWindow {
    pub fn new(creature: Entity) -> Self {
        Self {
            state: CreatureDebugState::MainMenu,
            creature,
        }
    }
}

impl ImguiRenderableMutWithContext<(&EngineState, &mut Vec<Command>, &BTreeMap<PlayerId, String>)>
    for CreatureDebugWindow
{
    fn render_mut_with_context(
        &mut self,
        ui: &imgui::Ui,
        (engine_state, commands, players): (
            &EngineState,
            &mut Vec<Command>,
            &BTreeMap<PlayerId, String>,
        ),
    ) {
        match &mut self.state {
            CreatureDebugState::MainMenu => {
                if let Some(index) = render_uniform_buttons_with_padding(
                    ui,
                    [
                        "Despawn",
                        "Health",
                        "Restore All Resources",
                        "Clock (Advance Time)",
                        "Change Owner",
                        "Saving Throw",
                        "Skill Check",
                        "Move To",
                        "Experience",
                    ],
                    [20.0, 5.0],
                ) {
                    match index {
                        0 => {
                            commands.push(Command::Debug(DebugCommand::Despawn {
                                entity: self.creature,
                            }));
                            ui.close_current_popup();
                        }
                        1 => {
                            self.state = CreatureDebugState::Health {
                                healing_amount: 0,
                                damage_amount: 0,
                            };
                        }
                        2 => {
                            commands.push(Command::Debug(DebugCommand::RechargeResources {
                                entity: self.creature,
                                rule: RechargeRule::Daily,
                            }));
                            ui.close_current_popup();
                        }
                        3 => {
                            self.state = CreatureDebugState::Clock;
                        }
                        4 => {
                            self.state = CreatureDebugState::AssignOwner;
                        }
                        5 => {
                            self.state = CreatureDebugState::Check {
                                kind: CheckKind::SavingThrow,
                                dc_value: 10,
                            };
                        }
                        6 => {
                            self.state = CreatureDebugState::Check {
                                kind: CheckKind::SkillCheck,
                                dc_value: 10,
                            };
                        }
                        7 => {
                            let starting_pose = engine_state
                                .world
                                .get::<&Pose>(self.creature)
                                .map(|p| *p)
                                .unwrap_or_else(|_| Pose::identity());
                            self.state = CreatureDebugState::MoveTo {
                                starting_pose,
                                target_pose: starting_pose,
                            };
                        }
                        8 => {
                            self.state = CreatureDebugState::Experience { amount: 0 };
                        }
                        _ => unreachable!(),
                    }
                }
            }

            CreatureDebugState::Health {
                healing_amount,
                damage_amount,
            } => {
                let width_token = ui.push_item_width(35.0);

                ui.input_scalar("Healing Amount", healing_amount)
                    .auto_select_all(true)
                    .enter_returns_true(true)
                    .build();
                ui.same_line();
                if ui.button("Heal") {
                    commands.push(Command::Debug(DebugCommand::Heal {
                        entity: self.creature,
                        amount: *healing_amount,
                    }));
                }

                ui.input_int("Damage Amount", damage_amount)
                    .auto_select_all(true)
                    .enter_returns_true(true)
                    .build();
                ui.same_line();
                if ui.button("Damage") {
                    let mut damage_roll_result = DamageRollResult::default();
                    damage_roll_result.components[0].result.add_modifier_result(
                        ModifierSource::Custom("Debug Damage".to_string()),
                        ModifierKindResult::Flat(*damage_amount),
                    );
                    damage_roll_result.recalculate_total();
                    commands.push(Command::Debug(DebugCommand::Damage {
                        entity: self.creature,
                        damage: damage_roll_result,
                        action: None,
                        resolution: None,
                    }));
                }

                width_token.end();
            }

            CreatureDebugState::Check { kind, dc_value } => match kind {
                CheckKind::SavingThrow => {
                    ui.separator_with_text("Saving Throw");

                    let width_token = ui.push_item_width(50.0);
                    ui.input_int("DC", dc_value)
                        .auto_select_all(true)
                        .enter_returns_true(true)
                        .build();
                    width_token.end();
                    ui.separator();
                    let choice = render_uniform_buttons_with_padding(
                        ui,
                        SavingThrowKind::iter().map(|ability| ability.to_string()),
                        [20.0, 5.0],
                    );

                    if let Some(index) = choice {
                        let kind = SavingThrowKind::iter()
                            .nth(index)
                            .expect("Invalid ability index");
                        let dc = D20CheckDC::SavingThrow {
                            saving_throw: kind,
                            dc: ModifierResult::from_iter([(
                                ModifierSource::Custom("Debug Saving Throw DC".to_string()),
                                ModifierKindResult::Flat(*dc_value),
                            )]),
                        };
                        commands.push(Command::Debug(DebugCommand::D20Check {
                            entity: self.creature,
                            dc,
                        }));
                        ui.close_current_popup();
                    }
                }

                CheckKind::SkillCheck => {
                    ui.separator_with_text("Skill Check");

                    let width_token = ui.push_item_width(50.0);
                    ui.input_int("DC", dc_value)
                        .auto_select_all(true)
                        .enter_returns_true(true)
                        .build();
                    width_token.end();
                    ui.separator();
                    let choice = render_uniform_buttons_with_padding(
                        ui,
                        Skill::iter().map(|skill| skill.to_string()),
                        [20.0, 5.0],
                    );

                    if let Some(index) = choice {
                        let skill = Skill::iter().nth(index).expect("Invalid skill index");
                        let dc = D20CheckDC::Skill {
                            skill,
                            dc: ModifierResult::from_iter([(
                                ModifierSource::Custom("Debug Skill Check DC".to_string()),
                                ModifierKindResult::Flat(*dc_value),
                            )]),
                        };
                        commands.push(Command::Debug(DebugCommand::D20Check {
                            entity: self.creature,
                            dc,
                        }));
                        ui.close_current_popup();
                    }
                }
            },

            CreatureDebugState::Clock => {
                {
                    let clock = systems::helpers::get_component::<EntityClock>(
                        &engine_state.world,
                        self.creature,
                    );
                    ui.separator_with_text("Creature Clock");
                    ui.text(format!("Mode: {:?}", clock.mode()));
                    for boundary in [TurnBoundary::Start, TurnBoundary::End] {
                        ui.text(format!(
                            "Turn {:?}: {:.2} seconds",
                            boundary,
                            clock.time(boundary).as_secs_f32()
                        ));
                    }
                    ui.separator();
                }

                if let Some(index) = render_uniform_buttons_with_padding(
                    ui,
                    ["New Turn", "Short Rest", "Long Rest"],
                    [20.0, 5.0],
                ) {
                    match index {
                        0 => {
                            commands.push(Command::Debug(DebugCommand::TimeStep {
                                entity: self.creature,
                                time_step: TimeStep::TurnBoundary(TurnBoundary::Start),
                            }));
                        }
                        1 | 2 => {
                            let rest_kind = match index {
                                1 => RestKind::Short,
                                2 => RestKind::Long,
                                _ => unreachable!(),
                            };
                            commands.push(Command::Debug(DebugCommand::Rest {
                                entities: vec![self.creature],
                                rest_kind,
                            }));
                        }
                        _ => unreachable!(),
                    };

                    ui.close_current_popup();
                }
            }

            CreatureDebugState::AssignOwner => {
                let labels: Vec<_> = players
                    .iter()
                    .map(|(id, name)| player_label(*id, name))
                    .chain(iter::once("The AI".to_string()))
                    .collect();
                if let Some(index) = render_uniform_buttons_with_padding(ui, &labels, [20.0, 5.0]) {
                    commands.push(Command::Host(HostCommand::AssignOwner {
                        entity: self.creature,
                        // The AI comes after the players
                        player: players.keys().nth(index).copied(),
                    }));

                    ui.close_current_popup();
                }
            }

            CreatureDebugState::MoveTo {
                starting_pose,
                target_pose,
            } => {
                ui.separator_with_text("Current Position");
                ui.text(format!(
                    "X: {:.2}, Y: {:.2}, Z: {:.2}",
                    starting_pose.translation.x,
                    starting_pose.translation.y,
                    starting_pose.translation.z
                ));

                ui.separator_with_text("Move To");

                let width_token = ui.push_item_width(200.0);
                let mut pos = [
                    target_pose.translation.x,
                    target_pose.translation.y,
                    target_pose.translation.z,
                ];
                if ui.input_float3("Position", &mut pos).build() {
                    target_pose.translation.x = pos[0];
                    target_pose.translation.y = pos[1];
                    target_pose.translation.z = pos[2];
                }
                let mut rot = [
                    target_pose.rotation.euler_angles().0,
                    target_pose.rotation.euler_angles().1,
                    target_pose.rotation.euler_angles().2,
                ];
                if ui.input_float3("Rotation (radians)", &mut rot).build() {
                    target_pose.rotation =
                        UnitQuaternion::from_euler_angles(rot[0], rot[1], rot[2]);
                }
                width_token.end();

                ui.separator();
                if ui.button("Set Position") {
                    commands.push(Command::Debug(DebugCommand::SetPosition {
                        entity: self.creature,
                        pose: *target_pose,
                    }));
                }
                ui.same_line();
                if ui.button("Reset Position") {
                    // Revert to starting pose
                    commands.push(Command::Debug(DebugCommand::SetPosition {
                        entity: self.creature,
                        pose: *starting_pose,
                    }));
                    ui.close_current_popup();
                }
            }

            // TODO: Replace with a character specific UI
            CreatureDebugState::Experience { amount } => {
                ui.separator_with_text("Experience");

                let width_token = ui.push_item_width(70.0);
                ui.input_scalar("Amount", amount)
                    .auto_select_all(true)
                    .enter_returns_true(true)
                    .build();

                width_token.end();

                ui.separator();
                if ui.button("Add Experience") {
                    commands.push(Command::Debug(DebugCommand::AddExperience {
                        entity: self.creature,
                        amount: *amount,
                    }));
                    ui.close_current_popup();
                }
            }
        }
    }
}
