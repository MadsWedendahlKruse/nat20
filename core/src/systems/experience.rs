use hecs::{Entity, World};

use crate::{
    components::{
        actions::targeting::EntityFilter,
        ai::PlayerControlledTag,
        faction::Attitude,
        id::EntityIdentifier,
        level::{ChallengeRating, CharacterLevels, ExperienceAwarded},
    },
    engine::{
        engine_state::EngineState,
        event::{Event, EventId, EventKind},
    },
    registry::{
        registry::rules,
        rules::{ExperienceRecipients, ExperienceSplit},
    },
    systems,
};

// TODO: Need a more robust way to determine which entities should award experience.
// Maybe a marker of some kind?
/// Awards the experience for defeating `defeated`, at most once per creature
pub fn award_for_defeat(engine_state: &mut EngineState, defeated: Entity, parent: &EventId) {
    let Some(challenge_rating) = engine_state
        .world
        .get::<&ChallengeRating>(defeated)
        .ok()
        .map(|challenge_rating| (*challenge_rating).clone())
    else {
        return;
    };

    if engine_state
        .world
        .get::<&ExperienceAwarded>(defeated)
        .is_ok()
    {
        return;
    }

    systems::helpers::set_component(&mut engine_state.world, defeated, ExperienceAwarded);

    let candidates = match rules().experience_distribution.recipients {
        ExperienceRecipients::Party => party(&engine_state.world),

        ExperienceRecipients::EncounterParticipants => {
            match engine_state.encounter_for_entity(defeated) {
                Some(encounter) => encounter
                    .participants(&engine_state.world, &[EntityFilter::All])
                    .into_iter()
                    .filter(|&entity| is_party_member(&engine_state.world, entity))
                    .collect(),

                None => party(&engine_state.world),
            }
        }
    };

    let recipients: Vec<Entity> = candidates
        .into_iter()
        .filter(|&recipient| {
            systems::factions::perceived_threat(&engine_state.world, recipient, defeated)
                == Attitude::Hostile
        })
        .collect();

    // Every monster's challenge rating is checked against the table at registry load
    let total = rules().experience_by_challenge_rating[&challenge_rating];
    let amount = split_amount(
        total,
        recipients.len(),
        rules().experience_distribution.split,
    );
    if amount == 0 {
        return;
    }

    for recipient in recipients {
        systems::helpers::get_component_mut::<CharacterLevels>(&mut engine_state.world, recipient)
            .add_experience(amount);
        engine_state.process_event(
            Event::new(EventKind::ExperienceGained {
                entity: EntityIdentifier::from_world(&engine_state.world, recipient),
                amount,
            })
            .with_parent(Some(parent)),
        );
    }
}

// TODO: This is a heuristic. A PC who is temporarily charmed won't get experience
// when their allies defeat a creature. We need a definitive notion of which player
// a creature *belongs to*, as opposed to what they're temporarily controlling (or
// have lost control of), which also ties into multiplayer.
fn is_party_member(world: &World, entity: Entity) -> bool {
    systems::ai::is_player_controlled(world, entity)
        && world.get::<&CharacterLevels>(entity).is_ok()
}

fn party(world: &World) -> Vec<Entity> {
    world
        .query::<(&PlayerControlledTag, &CharacterLevels)>()
        .iter()
        .map(|(entity, _)| entity)
        .collect()
}

fn split_amount(total: u32, recipients: usize, split: ExperienceSplit) -> u32 {
    if recipients == 0 {
        return 0;
    }
    match split {
        ExperienceSplit::Divided => total / recipients as u32,
        ExperienceSplit::Full => total,
    }
}

#[cfg(test)]
mod tests {
    use rstest::rstest;

    use super::*;

    #[rstest]
    #[case(ExperienceSplit::Divided, 3, 16)]
    #[case(ExperienceSplit::Divided, 1, 50)]
    #[case(ExperienceSplit::Full, 3, 50)]
    #[case(ExperienceSplit::Divided, 0, 0)]
    #[case(ExperienceSplit::Full, 0, 0)]
    fn split_amount_between_recipients(
        #[case] split: ExperienceSplit,
        #[case] recipients: usize,
        #[case] expected: u32,
    ) {
        assert_eq!(split_amount(50, recipients, split), expected);
    }
}
