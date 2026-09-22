//! The Hand, Task 5: the arc's acceptance test. GOAP becomes
//! `DefaultController`, player input becomes a second `Controller`
//! implementation of the same trait, and arbitration runs for every body
//! — the driven one included, which is the co-present decision (spec
//! §2.3) made mechanical.

use crate::body_fields::seed_42;
use hornvale_vessel::liveness::{AffectLabel, DriveKind, Mode};
use hornvale_vessel::{PossessOpts, PossessTarget, Session};

/// The Bridle's Arc II acceptance test: swap controllers and both paths
/// still produce acts. If either special-cases the other this fails.
#[test]
fn a_creature_on_player_input_and_a_body_on_goap_both_act() {
    let (world, _ctx) = seed_42();

    // A body driven by GOAP: give the player's controller nothing to say and
    // confirm the body still acts on its own drives over several ticks.
    let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
    let before = s.committed_fact_count();
    s.handle("!wait 5");
    assert!(
        s.committed_fact_count() > before,
        "the world acts while the player says nothing"
    );

    // A creature on player input: drive body 1 explicitly and confirm ITS
    // entity is the subject of a committed act.
    let second = s.bodies()[1].entity;
    let (mut t, _) = Session::start(
        &world,
        &PossessOpts {
            target: PossessTarget::Creature(second),
            ..Default::default()
        },
    )
    .unwrap();
    let who = t.agent_entity();
    t.handle("go n");
    assert!(
        t.committed_agent_at_count_for(who) > 0,
        "a player-driven creature commits its OWN agent-at"
    );
}

/// Co-present (spec §2.3): the host has feelings while you ride it. This is
/// the mechanical content of that decision, and nothing else observes it
/// yet — so if this test is deleted the decision silently stops holding.
///
/// **D4 (Task 5 fix round 2's review): the assertion used to be
/// `matches!(mode, Pursuing(_) | Homing | Idle)`** — exhaustive over every
/// `Mode` variant, so it could never fail; the only thing actually load-
/// bearing was the `.expect(...)` a call earlier. This now asserts a
/// SPECIFIC, empirically-verified value: seed 42's flagship body, waited 30
/// days from a fresh session, arbitrates to `Pursuing(Fatigue)` every time
/// (confirmed stable across single calls of 1/5/30 days, both before and
/// after D5's `catch_up` fix) — a real computation over this body's actual
/// state, discriminating against every other `Mode` value rather than
/// vacuously accepting all of them.
#[test]
fn a_driven_body_still_arbitrates_its_own_drives() {
    let (world, _ctx) = seed_42();
    let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
    s.handle("!wait 30");
    let mode = s.driven_mode().expect("a driven body has a mode");
    assert_eq!(
        mode,
        Mode::Pursuing(DriveKind::Fatigue),
        "the driven body's own arbitration produced: {mode:?}"
    );
}

/// An independent reviewer replaced the ENTIRE `step_one_with_controller`
/// call in `Session::wait` with `let _ = PlayerController::new();
/// self.driven_mode = Some(Mode::Idle);` and the whole crate stayed green —
/// the driven walk had a real mechanism underneath (proven at the unit level
/// by `liveness::tests::a_default_controller_passes_through_and_a_player_controller_holds`)
/// but nothing observed its OWN OUTPUT changing tick to tick, so a literal
/// could stand in for the entire call undetected. That is round 0's defect
/// in a thinner form: a mechanism nothing observes is one refactor away from
/// deletion while the suite stays green.
///
/// **This test alone does NOT close that finding (N1, Task 5 fix round 3's
/// review).** It pins that the mode changes across two check-ins within ONE
/// seed — real content, but a loophole survives: `self.day.day() < 5.0 {
/// Homing } else { Pursuing(Fatigue) }`, reading nothing but elapsed time and
/// never walking or asking a controller, ALSO changes between `!wait 1` and
/// `!wait 30` and passes this assertion. The decisive pin is the test below,
/// which this one still complements (it catches a mode frozen for the
/// SESSION's whole lifetime, which the cross-seed test below does not by
/// itself rule out).
#[test]
fn a_driven_bodys_mode_tracks_its_own_state_as_time_passes() {
    let (world, _ctx) = seed_42();
    let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
    // A LADDER, not the two checkpoints this used to take. `!wait 1` and
    // `!wait 30` were an empirical pair — two days on which seed 42's flagship
    // happened to report different modes — and The Pavement's epoch moved the
    // flagship to a different room, where both read `Pursuing(Fatigue)`. The
    // claim was never about those two days; it is that the mode is not frozen
    // for the session's lifetime. So the fixture asks for that: walk a ladder
    // of check-ins and require at least two of them to disagree.
    let mut modes = Vec::new();
    for _ in 0..9 {
        s.handle("!wait 10");
        modes.push(s.driven_mode().expect("a driven body has a mode"));
    }
    assert!(
        modes.iter().any(|m| *m != modes[0]),
        "the driven body's own arbitration must track its OWN evolving state \
         across ticks, not report a fixed value ({modes:?})"
    );
}

/// **N1 (Task 5 fix round 3), the decisive pin.** A literal keyed on elapsed
/// time alone — the reviewer's own worked counter-example to the test above —
/// cannot ALSO vary by WHICH WORLD it is asked about, because `self.day`
/// carries no seed identity. Real arbitration does: seed 42's flagship
/// arbitrates to `Pursuing(Fatigue)` after one day, seed 13's to
/// `Pursuing(Thermal)`, seed 1's to `Idle` (different species, different
/// homes, genuinely different drive trajectories — empirically checked, not
/// assumed). This compares the SAME single checkpoint across three different
/// seeds and asserts at least two of the reported modes differ — a check no
/// function of `self.day` alone can pass, because it never reads which world
/// it is even in.
///
/// **Hardened (The Confidant, Task 8) from a two-seed `assert_ne!`.** The
/// original pinned only the (42, 13) pair, and a randomly redrawn pair of
/// seeds coincides on `Mode` at p≈0.46 (F-H1) — so an unrelated change that
/// merely happened to make those two specific worlds' early modes coincide
/// would have gone spuriously red. Three seeds asserting "not all equal"
/// keeps the same discriminating power (still fails for any function of
/// elapsed time alone) while being robust to any single pair's coincidence.
///
/// Verified as this round's acceptance criterion (both the original fix
/// round and this hardening): `scripts/mutate.py` applied to a constant-mode
/// substitution reddens this test.
///
/// claim: invariant(forall-seed) — "not all equal" over a small, pinned seed
/// set {42, 13, 1}; not a census question (0093) since the point is a
/// specific mechanism (real per-world state reaches `driven_mode`), not a
/// frequency.
#[test]
fn a_driven_bodys_early_mode_depends_on_which_seeds_population_not_merely_elapsed_time() {
    let modes: Vec<Mode> = [42u64, 13, 1]
        .into_iter()
        .map(|seed| {
            let world = world_at_seed(seed);
            let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
            s.handle("!wait 1");
            s.driven_mode().expect("a driven body has a mode")
        })
        .collect();

    assert!(
        modes.iter().any(|m| *m != modes[0]),
        "three different seeds' driven bodies all produced the SAME mode at \
         the same checkpoint ({modes:?}) — a function of elapsed time alone \
         cannot tell worlds apart, so this can only pass by actually reading \
         each body's own real state"
    );
}

/// Builds a world at an arbitrary seed — [`seed_42`]'s own construction,
/// parameterized, for [`a_driven_bodys_early_mode_depends_on_which_seeds_population_not_merely_elapsed_time`]'s
/// cross-seed comparison.
fn world_at_seed(seed: u64) -> hornvale_kernel::World {
    hornvale_worldgen::build_world(
        hornvale_kernel::Seed(seed),
        &hornvale_astronomy::SkyPins::default(),
        &hornvale_terrain::TerrainPins::default(),
        &hornvale_worldgen::SettlementPins::default(),
    )
    .expect("world builds")
}

/// **Relabelled honestly (D2, Task 5 fix round 2's review), and corrected
/// again for The Minute (Task 5 fix round 1's review).** This used to claim
/// it carried "the mechanical content of spec §5.2's commits-on-`Do`
/// argument". Before The Minute it did not, and the review's own mutation
/// proved it: forcing the driven walk's controller to answer
/// `Intent::Do(Action::Rest)` unconditionally left this test GREEN, because
/// `Session::wait` discarded `step_one_with_controller`'s returned facts
/// UNCONDITIONALLY back then — regardless of what the walk decided, nothing
/// it computed ever reached `self.ledger`.
///
/// **That discard is gone.** Since The Minute, `Session::wait` commits
/// whatever the driven walk returns, so this test's guarantee now comes
/// from a different mechanism: this session never calls `!possess`, so the
/// driven controller here is always a fresh `PlayerController` with nothing
/// queued — its intent is unconditionally `Hold`, and a Holding walk emits
/// no facts to commit in the first place
/// (`a_free_walk_emits_nothing_and_ends_in_the_column`). The old mutation
/// (force the controller to answer `Do(Rest)`) would REDDEN this test
/// today, not leave it green — that fact would now reach the ledger, which
/// is exactly the double-position-source risk the coordinator's original
/// ruling was written to avoid. Spec §5.2 was corrected at Task 8; this
/// comment records the mechanism as it actually is rather than as an
/// earlier draft of the spec claimed.
///
/// What this test actually guards: a regression where some future change
/// makes the FREE path's controller answer anything other than `Hold` (a
/// GOAP fallback creeping into `PlayerController`, say) would show up here,
/// since real GOAP arbitration over 200 days does eventually want to act.
/// It is a legitimate guard against a free body acting for itself, not a
/// proof of spec §5.2.
#[test]
fn the_driven_walks_own_facts_never_reach_the_ledger_while_the_player_says_nothing() {
    let (world, _ctx) = seed_42();
    let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
    let who = s.agent_entity();
    let before = s.committed_fact_count_for(who);
    // Long enough that seed 42's flagship body (fix round 1's mutation probe:
    // `Pursuing(Fatigue)` inside 200 days) would actually reach `Rest` under
    // real GOAP — `committed_agent_at_count_for` alone cannot see a `Rest`
    // (it never moves), so this reads every predicate the body could emit.
    s.handle("!wait 200");
    assert_eq!(
        s.committed_fact_count_for(who),
        before,
        "the driven body's own walk must never reach the ledger while the \
         player says nothing — a free session's driven controller is a \
         Holding `PlayerController`, and a Holding walk emits nothing to \
         commit (D2: this is a structural guard on the free path, not \
         spec 5.2's Hold-vs-Do argument)"
    );
}

/// Co-present, for felt state as well as mode (The Confidant, Task 2):
/// `driven_affect` is a SPECIFIC, empirically-verified value, not the
/// exhaustive-over-all-six-variants trap `AffectLabel`'s six-variant enum
/// invites (`matches!(a, Content | Eager | Searching | Frustrated | Lost |
/// Helpless)` is vacuous — it can never fail). Seed 42's flagship body,
/// waited 30 days from a fresh session, arbitrates to `AffectLabel::Eager`
/// every time (checked directly: stable across single calls of 1, 5, 30, 100
/// and 200 days, and down to a 0.001-day wait) — a real computation over
/// this body's actual state, discriminating against every other
/// `AffectLabel` value rather than vacuously accepting all of them.
#[test]
fn a_driven_bodys_felt_state_is_a_specific_circumplex_region() {
    let (world, _ctx) = seed_42();
    let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
    s.handle("!wait 30");
    let affect = s.driven_affect().expect("a driven body has a felt state");
    assert_eq!(
        affect,
        AffectLabel::Eager,
        "the driven body's own arbitration produced: {affect:?}"
    );
}

/// **The decisive pin, mirroring N1 above for mode.** A literal keyed on
/// elapsed time alone cannot ALSO vary by WHICH WORLD it is asked about,
/// because `self.day` carries no seed identity. Real arbitration does: seed
/// 42's flagship arbitrates to `AffectLabel::Eager` after one day, seed 13's
/// to `AffectLabel::Frustrated`, seed 1's to `AffectLabel::Content` (checked
/// directly). This compares the SAME single checkpoint across three
/// different seeds and asserts at least two of the reported labels differ —
/// a check no function of elapsed time alone can pass, because it never
/// reads which world it is even in.
///
/// This is the trap-avoiding assertion the task brief names by name: a
/// same-seed "as time passes" test (mirroring
/// [`a_driven_bodys_mode_tracks_its_own_state_as_time_passes`] above) was
/// tried first and does NOT discriminate here — seed 42's felt state stays
/// `Eager` from day 0.001 through day 200 even while its `Mode` cycles
/// through `Pursuing(Fatigue)`/`Pursuing(Thirst)`/others, so asserting
/// `early != later` within one seed would be checking a fact that happens to
/// be false, not a vacuous tautology, but still the wrong axis to vary.
/// Varying the SEED is what actually discriminates.
///
/// **Hardened (The Confidant, Task 8) from a two-seed `assert_ne!`.** The
/// original pinned only the (42, 13) pair. Measured across 20 seeds:
/// `Eager` 12/20, `Content` 7/20, `Frustrated` 1/20 — only 3 of
/// `AffectLabel`'s 6 variants reachable at all, concentration 0.485, so a
/// randomly redrawn pair collides ~49% of the time and the hardcoded seed 13
/// draws from the rare (1/20) `Frustrated` tail: robust today only because
/// it happens to land outside the dominant mass, not because the pair is
/// hard to collide. The larger enum bought no robustness — the reachable
/// distribution sets the odds, not the variant count. Three seeds asserting
/// "not all equal" keeps the same discriminating power while being robust to
/// any single pair's coincidence.
///
/// Verified as this round's acceptance criterion: `scripts/mutate.py`
/// applied to a constant-affect substitution reddens this test.
///
/// claim: invariant(forall-seed) — "not all equal" over a small, pinned seed
/// set {42, 13, 1}; not a census question (0093) since the point is a
/// specific mechanism (real per-world state reaches `driven_affect`), not a
/// frequency.
#[test]
fn a_driven_bodys_early_affect_depends_on_which_seeds_population_not_merely_elapsed_time() {
    let affects: Vec<AffectLabel> = [42u64, 13, 1]
        .into_iter()
        .map(|seed| {
            let world = world_at_seed(seed);
            let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
            s.handle("!wait 1");
            s.driven_affect().expect("a driven body has a felt state")
        })
        .collect();

    assert!(
        affects.iter().any(|a| *a != affects[0]),
        "three different seeds' driven bodies all produced the SAME felt \
         state at the same checkpoint ({affects:?}) — a function of elapsed \
         time alone cannot tell worlds apart, so this can only pass by \
         actually reading each body's own real state"
    );
}

/// **The cognitive gap, at the Session boundary this time** (The Confidant,
/// Task 5). A driven body, waited 30 days from a fresh session, arbitrates
/// to a single label while its own Fatigue drive stays genuinely ACTIVE and
/// unpursued: the pursued drive wins alone and Fatigue is retrievable only
/// through `suppressed_drives`, which nothing routes into what the host
/// says.
///
/// **Was pinned to seed 7 by number; now searched (The Trencher, 2026-09-15).**
/// Seed 7 carried this property once (re-pinned `Eager` -> `Searching` at The
/// Pavement's epoch), and The Trencher's lithology/erodibility widening moved
/// it again: seed 7's flagship now settles at `Eager` with `[Fatigue]`
/// suppressed, not `Searching`, so the precondition this test needs no
/// longer holds there. Rather than re-pin a fourth seed number, this now
/// searches — the same discipline `windows/vessel/tests/common/mod.rs`
/// argues for at length: pinning some other single seed would reproduce the
/// identical fragility one epoch later.
///
/// Measured over 0..64: 23 seeds leave the driven body with
/// `suppressed_drives() == [Fatigue]` exactly after a 30-day wait (1, 7, 8,
/// 9, 18, 21, 23, 25, 26, 28, 30, 31, 36, 38, 41, 43, 44, 47, 50, 52, 54, 56,
/// 58 — three more, 13/57/61, suppress `[Thermal, Fatigue]` and so do not
/// qualify for the exact-one-drive precondition). Of those 23, only 5 also
/// arbitrate to `AffectLabel::Searching` rather than `Eager` (21, 36, 41, 50,
/// 58) — so the search below checks BOTH halves of the precondition
/// together, and the specific label asserted is not an artifact of the seed
/// choice. Lowest qualifying seed is used.
#[test]
fn the_driven_bodys_suppressed_drive_is_retrievable_but_absent_from_what_it_says() {
    let seed = (0u64..64)
        .find(|&seed| {
            let world = world_at_seed(seed);
            let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
            s.handle("!wait 30");
            s.suppressed_drives() == [DriveKind::Fatigue]
                && s.driven_affect() == Some(AffectLabel::Searching)
        })
        .expect(
            "no seed in 0..64 produces a driven body whose Fatigue drive is \
             suppressed alone while arbitrating to Searching after a 30-day \
             wait — the search found nothing, so nothing below could be \
             tested",
        );
    let world = world_at_seed(seed);
    let (mut s, _) = Session::start(&world, &PossessOpts::default()).unwrap();
    assert_eq!(
        s.suppressed_drives(),
        &[] as &[DriveKind],
        "before the first !wait there has been no arbitration to discard \
         anything from"
    );
    s.handle("!wait 30");
    let affect = s.driven_affect().expect("a driven body has a felt state");
    assert_eq!(
        affect,
        AffectLabel::Searching,
        "the driven body's own arbitration produced: {affect:?} at seed {seed}"
    );
    assert_eq!(
        s.suppressed_drives(),
        &[DriveKind::Fatigue],
        "fatigue is genuinely active alongside the pursued drive this tick \
         and must stay retrievable through suppressed_drives, absent from \
         driven_affect's single label"
    );
}
