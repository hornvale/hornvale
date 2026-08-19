//! THE PLANES, TASK 1 — is there a population at all?
//!
//! **A measurement. Nothing here is built until it reports.** The Planes
//! proposes a mechanism where a dormant pre-human "gate-scar"
//! (`GeneratedTerrain::prehuman_scar_at`) can end a declining settlement
//! sitting above it. Before any of that is designed, this probe asks the
//! prior question: do occupations ever actually sit on scar cells at all,
//! at what volume, and with what character? If the population is absent or
//! vanishingly rare, the campaign's trigger is wrong and must change before
//! a single line of production code is written (spec-level decision, not
//! this probe's).
//!
//! Panel: `SEEDS` below, per task-1 correction C3 — the same three-seed
//! panel `delver_depth_probe.rs` uses throughout The Underworld. One world
//! is an anecdote, and seed 42 alone has produced four wrong readings in
//! this project's history; a scalar read of one seed is banned here.
//!
//! The join is over `occupations_by_cell`'s own keys (task-1 correction C8):
//! that map is already keyed by `CellId`, so testing
//! `terrain.prehuman_scar_at(cell)` on each key **is** "an occupation whose
//! site is a scar cell" — reading `Occupation::site` back out would be a
//! redundant second decode of the same fact the map's key already carries.
//!
//! Item 4 of the brief (how many scar occupations held vassals) is **not
//! reachable from committed records alone** (task-1 correction C7): the
//! patron/vassal tribute graph lives in `history_bake`'s build-local state,
//! not in `OccupationRecord`, which carries no relation data at all. This
//! probe reports that plainly, once per seed, and defers the question to
//! Task 7 rather than reaching for anything that would fabricate an answer.
//!
//! ## Measured, 2026-08-18, seeds 42 / 7 / 1234
//!
//! ```text
//!   seed    land cells   scar cells        total occs   occs over scars
//!   42          11283       0   (0.000%)        625       0   (0.000%)
//!   7           19332       0   (0.000%)        801       0   (0.000%)
//!   1234        11684      36   (0.308%)       1084       0   (0.000%)
//! ```
//!
//! **Zero on all three seeds — the trigger is wrong.** Not just the
//! co-located-occupation count: `prehuman_scar_at` itself is already
//! vanishingly rare over raw geography (0 of 11283–19332 land cells on two
//! of three seeds, 36 of 11684 — 0.308% — on the third), so the joint
//! event this campaign wants to trigger on essentially never occurs. This
//! lands in brief Step 3's first branch ("0 on a majority of seeds -> THE
//! TRIGGER IS WRONG. STOP.") and per that branch this probe does not widen
//! the predicate, lower a bar, or otherwise engineer a nonzero reading —
//! that choice belongs to the controller. Full detail, the Step 4 mutation
//! control that rules out a blind instrument, and the report to the
//! controller are in `task-1-report.md`, not duplicated here so this doc
//! comment cannot drift out of step with it.

#![allow(clippy::disallowed_methods)]

use hornvale_history::record::{Function, Notability};
use hornvale_worldgen::{SettlementPins, SkyChoice, build_world, occupations_by_cell, terrain_of};
use std::collections::BTreeMap;

/// Seeds the campaign states its preregistrations on (task-1 correction C3,
/// `delver_depth_probe.rs:92`).
const SEEDS: [u64; 3] = [42, 7, 1234];

/// Name a [`Function`] variant for the printed table.
fn function_name(f: Function) -> &'static str {
    match f {
        Function::Agrarian => "Agrarian",
        Function::Mine => "Mine",
        Function::Trade => "Trade",
        Function::Cult => "Cult",
        Function::Fort => "Fort",
    }
}

/// Name a [`Notability`] variant for the printed table.
fn notability_name(n: Notability) -> &'static str {
    match n {
        Notability::Backwater => "Backwater",
        Notability::Common => "Common",
        Notability::Seat => "Seat",
    }
}

/// One seed's readout: everything Step 1 of the brief asks for.
struct SeedReadout {
    seed: u64,
    land_cells: usize,
    scar_cells: usize,
    total_occupations: usize,
    scar_occupations: usize,
    by_function: BTreeMap<&'static str, usize>,
    by_notability: BTreeMap<&'static str, usize>,
}

/// Build one seed and count everything the brief's Step 1 asks for. Pure
/// measurement — no draws beyond what `build_world` already performs, no
/// facts committed, no epoch touched.
fn measure(seed_value: u64) -> SeedReadout {
    let seed = hornvale_kernel::Seed(seed_value);
    let world = build_world(
        seed,
        &hornvale_astronomy::SkyPins::default(),
        SkyChoice::Generated,
        &hornvale_terrain::TerrainPins::default(),
        &SettlementPins::default(),
    )
    .expect("probe seed builds");
    let terrain = terrain_of(&world).expect("terrain");
    let geo = terrain.geosphere();

    // Item 1: total land cells, total scar cells.
    let mut land_cells = 0usize;
    let mut scar_cells = 0usize;
    for cell in geo.cells() {
        if terrain.is_ocean(cell) {
            continue;
        }
        land_cells += 1;
        if terrain.prehuman_scar_at(cell) {
            scar_cells += 1;
        }
    }

    // Item 2: total occupations, occupations over scar cells. The join is
    // over `occupations_by_cell`'s own keys (correction C8) — no need to
    // read `Occupation::site` separately, since the map key already is it.
    let by_cell = occupations_by_cell(&world);
    let total_occupations: usize = by_cell.values().map(|v| v.len()).sum();

    let mut scar_occupations = 0usize;
    let mut by_function: BTreeMap<&'static str, usize> = BTreeMap::new();
    let mut by_notability: BTreeMap<&'static str, usize> = BTreeMap::new();
    for (&cell, occs) in &by_cell {
        if !terrain.prehuman_scar_at(cell) {
            continue;
        }
        // Item 3: breakdown by Function and by Notability, of the scar
        // occupations only.
        for occ in occs {
            scar_occupations += 1;
            *by_function
                .entry(function_name(occ.core.function))
                .or_insert(0) += 1;
            *by_notability
                .entry(notability_name(occ.core.notability))
                .or_insert(0) += 1;
        }
    }

    SeedReadout {
        seed: seed_value,
        land_cells,
        scar_cells,
        total_occupations,
        scar_occupations,
        by_function,
        by_notability,
    }
}

fn print_readout(r: &SeedReadout) {
    println!("\n== seed {} ==", r.seed);
    println!(
        "  land cells {}   scar cells {}   ({:.3}% of land)",
        r.land_cells,
        r.scar_cells,
        r.scar_cells as f64 / r.land_cells.max(1) as f64 * 100.0
    );
    println!(
        "  total occupations {}   occupations over scars {}   ({:.3}% of occupations)",
        r.total_occupations,
        r.scar_occupations,
        r.scar_occupations as f64 / r.total_occupations.max(1) as f64 * 100.0
    );
    println!("  scar occupations by Function:   {:?}", r.by_function);
    println!("  scar occupations by Notability: {:?}", r.by_notability);
    println!(
        "  vassals held by scar occupations: NOT REACHABLE from committed records alone \
         (task-1 correction C7) — the patron/vassal tribute graph lives in history_bake's \
         build-local state, not in OccupationRecord. Deferred to Task 7."
    );
}

/// claim: readout(off-gate, heavy:, asserts only the branch table) — for
/// each of `SEEDS`, prints total land/scar cells, total/scar-sited
/// occupations, the scar occupations' `Function`/`Notability` breakdown, and
/// a plain statement that vassal counts are unreachable here (deferred to
/// Task 7). This test does NOT assert vassal reachability, does NOT assert
/// exact per-seed counts (a calibration finding for the controller, not a
/// floor to gate on), and does NOT assert anything about scar-cell geography
/// beyond what `prehuman_scar_at` itself already promises. What it DOES
/// assert is brief Step 3's branch table: which population bucket the
/// pooled panel lands in, so a later change to the scar predicate or the
/// occupation siting rule reddens this test instead of silently moving the
/// campaign's premise out from under it.
#[test]
#[ignore = "heavy: live-worldgen battery; deferred from the commit gate to the heavy set (decision 0132)"]
fn scar_occupation_probe() {
    let mut readouts = Vec::new();
    for seed_value in SEEDS {
        let r = measure(seed_value);
        print_readout(&r);
        readouts.push(r);
    }

    println!("\n== pooled across the panel ==");
    for r in &readouts {
        println!(
            "  seed {}: {} occupations over scars",
            r.seed, r.scar_occupations
        );
    }

    // Step 3 — the branch table is a decision rule over the panel, not a
    // prediction, and the panel's actual state lands in the FIRST branch:
    // "0 on a majority of seeds -> THE TRIGGER IS WRONG. STOP." That is a
    // genuine finding (Step 4, below, rules out a blind/broken instrument),
    // not a bug in this probe — and per brief Step 3 the fix (widen the
    // predicate, choose a different trigger, or abandon it) is the
    // controller's call, never this probe's, so this test does not attempt
    // one.
    //
    // The assertion pins the finding itself: it passes today because the
    // finding is real, and it reddens the moment a later change to the scar
    // predicate or the occupation-siting rule moves the panel out of the
    // zero-majority bucket — which is exactly the signal that this
    // decision is due for review. Step 4 mutates `prehuman_scar_at` to a
    // constant and reruns this same test to prove that redden path is live
    // (see task-1-report.md): forcing the predicate to always fire moves
    // every seed's count from 0 to its full occupation total, which flips
    // this assertion to failing, on the nose.
    let zero_seeds = readouts.iter().filter(|r| r.scar_occupations == 0).count();
    assert!(
        zero_seeds * 2 > readouts.len(),
        "the zero-majority finding this test pins no longer holds: only {zero_seeds}/{} seeds \
         have zero occupations over a pre-human scar. Per brief Step 3 this is the controller's \
         call (widen the predicate, choose a different trigger, or reopen Task 2), not this \
         probe's — report it rather than patching around it. Per-seed counts: {:?}",
        readouts.len(),
        readouts
            .iter()
            .map(|r| (r.seed, r.scar_occupations))
            .collect::<Vec<_>>()
    );
}
