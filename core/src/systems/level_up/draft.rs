use hecs::{BuiltEntityClone, Entity};
use tracing::warn;

use crate::{
    components::{id::Name, level::CharacterLevels, level_up::LevelUpDecision},
    engine::engine_state::EngineState,
    entities::{
        self,
        creature::{Character, CharacterTemplate},
    },
    persistence::world::snapshot,
    systems::{
        self,
        level_up::{
            gains::{LevelUpGains, level_up_gains},
            progress::{DecisionEdit, PromptProgress},
            session::LevelUpSession,
        },
    },
};

/// Drafts a character level by level in its own `EngineState`, so nothing touches
/// the real world until the result is sent as a command. Every change to a
/// decision reverts the character to the start of the level and replays the
/// decisions, since a decision can change which prompts come after it.
pub struct CharacterDraft {
    engine_state: EngineState,
    character: Entity,
    /// The character as it was at the start of the level being drafted
    level_start: BuiltEntityClone,
    session: LevelUpSession,
    prompts: Vec<PromptProgress>,
    /// Decisions of the levels already committed, in order
    committed_decisions: Vec<LevelUpDecision>,
    committed_levels: u8,
}

impl CharacterDraft {
    pub fn new_character(mut engine_state: EngineState, name: Name) -> Self {
        let character =
            entities::common::spawn_bundle(&mut engine_state, Character::new(name), None);
        let level_start = snapshot(&engine_state.world, character);
        let session = LevelUpSession::new(&engine_state.world, character);

        let mut draft = Self {
            engine_state,
            character,
            level_start,
            session,
            prompts: Vec::new(),
            committed_decisions: Vec::new(),
            committed_levels: 0,
        };
        draft.sync();
        draft
    }

    pub fn engine_state(&self) -> &EngineState {
        &self.engine_state
    }

    pub fn character(&self) -> Entity {
        self.character
    }

    pub fn name(&self) -> Name {
        systems::helpers::get_component_clone::<Name>(&self.engine_state.world, self.character)
    }

    pub fn set_name(&mut self, name: Name) {
        systems::helpers::set_component(&mut self.engine_state.world, self.character, name);
    }

    pub fn prompts(&self) -> &[PromptProgress] {
        &self.prompts
    }

    /// Returns whether the edit changed anything
    pub fn edit(&mut self, index: usize, edit: DecisionEdit) -> bool {
        let Some(prompt) = self.prompts.get_mut(index) else {
            return false;
        };

        let before = prompt.decision();
        if !prompt.apply(&edit) {
            return false;
        }

        if prompt.decision() != before {
            self.sync();
        }
        true
    }

    pub fn is_level_complete(&self) -> bool {
        self.session.is_complete()
    }

    /// What the class chosen for this level grants
    pub fn gains(&self) -> Option<LevelUpGains> {
        let class = self.session.chosen_class()?;
        let level = systems::helpers::get_component::<CharacterLevels>(
            &self.engine_state.world,
            self.character,
        )
        .class_level(&class)?
        .level();
        Some(level_up_gains(
            &self.engine_state.world,
            self.character,
            &class,
            level,
        ))
    }

    /// Locks in the current level and starts drafting the next one. Returns
    /// false if the level isn't complete.
    pub fn commit_level(&mut self) -> bool {
        if !self.is_level_complete() {
            return false;
        }

        self.committed_decisions
            .extend(self.session.decisions().iter().cloned());
        self.committed_levels += 1;
        self.level_start = snapshot(&self.engine_state.world, self.character);
        self.prompts.clear();
        self.sync();
        true
    }

    /// Everything decided so far, including the current level, as the template
    /// the real character is built from. `None` while the level isn't complete.
    pub fn template(&self) -> Option<CharacterTemplate> {
        if !self.is_level_complete() {
            return None;
        }

        Some(CharacterTemplate {
            name: self.name(),
            levels: self.committed_levels + 1,
            level_up_decisions: [
                self.committed_decisions.clone(),
                self.session.decisions().clone(),
            ]
            .concat(),
        })
    }

    /// Reverts the character to the start of the level and replays it prompt by
    /// prompt, in the order the session offers them. Progress made on a prompt is
    /// kept only while the replay offers that exact prompt again, so a decision
    /// is never applied to a prompt it wasn't made for (skills picked from the
    /// old class's list). Untouched prompts are rebuilt from the character as it
    /// is now, so defaults follow the decisions before them (a new class's
    /// recommended ability scores).
    fn sync(&mut self) {
        let name = self.name();
        let world = &mut self.engine_state.world;
        world.despawn(self.character).unwrap();
        world.spawn_at(self.character, &self.level_start);
        self.set_name(name);

        self.session = LevelUpSession::new(&self.engine_state.world, self.character);

        let mut touched: Vec<_> = std::mem::take(&mut self.prompts)
            .into_iter()
            .filter(|progress| !progress.is_untouched())
            .collect();

        let mut prompts: Vec<PromptProgress> = Vec::new();
        while let Some(prompt) = self
            .session
            .pending_prompts()
            .iter()
            .find(|pending| prompts.iter().all(|progress| progress.prompt() != *pending))
            .cloned()
        {
            let kept = touched
                .iter()
                .position(|progress| progress.prompt() == &prompt)
                .map(|index| touched.swap_remove(index));

            let progress = match kept {
                Some(kept) if self.advance(&kept) => kept,
                _ => {
                    let fresh =
                        PromptProgress::new(prompt, &self.engine_state.world, self.character);
                    self.advance(&fresh);
                    fresh
                }
            };
            prompts.push(progress);
        }

        self.prompts = prompts;
    }

    /// Applies the prompt's decision if it has one. False if it was rejected.
    fn advance(&mut self, progress: &PromptProgress) -> bool {
        let Some(decision) = progress.decision() else {
            return true;
        };
        match self
            .session
            .advance_prompt(&mut self.engine_state, progress.prompt(), &decision)
        {
            Ok(()) => true,
            Err(error) => {
                warn!("Rejected decision {:?}: {:?}", decision, error);
                false
            }
        }
    }
}
