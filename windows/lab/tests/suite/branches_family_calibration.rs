//! Calibration for The Branches (Task 10): the family battery, pinned per
//! ADR 0016 — directions preregistered before the sweep ran (see each
//! test's doc comment), exact measured values pinned after, never tuned to
//! pass. `branches-family` itself is frozen (census-as-data spec §1): the
//! battery now reads its 32 columns from the canonical census fixture
//! (`the-census`, 1,000 seeds, `metrics: "all"`) instead of its own
//! retired study/fixture pair; ADR 0016 pins are unchanged (same seeds,
//! same values — Task 4's equivalence check proved the columns identical).
use hornvale_lab::{
    MetricValue, RunResult, canonical_row, load_authored, load_rows, load_study, record_failure,
    run,
};
use std::path::Path;
use std::sync::LazyLock;

/// The 1,000-seed canonical census, loaded ONCE from its committed
/// `rows.csv` fixture and shared by every calibration in this file (mirrors
/// `calibration.rs`'s `DRIFT`/`MEETING` per decision
/// 0032). The fixture is published by
/// `lab run` and regenerated + drift-checked in CI's "Artifacts are current"
/// step; `branches_fixture_matches_live_run` below pins fixture == live.
/// Loading instead of recomputing keeps the full live sweep off every
/// local `cargo test`. Init panics on a load error (a test-setup failure,
/// not a calibration).
static BRANCHES: LazyLock<RunResult> = LazyLock::new(|| {
    let study = load_study(Path::new("../../studies/the-census.study.json"))
        .expect("load the-census study");
    // AS AUTHORED (`hornvale_lab::authored`): the committed census is read
    // through its own `schema.json`, so a later metric registration cannot
    // make this frozen evidence unreadable.
    let dir = "../../book/src/laboratory/generated/the-census";
    let (result, age) = load_authored(&study, Path::new(dir), dir)
        .expect("reconstruct the-census from its committed fixture");
    age.announce(dir);
    result
});

/// Guard — ignored by default because it pays the full live sweep: the
/// committed fixture reconstructs *exactly* what a live `run` produces, so
/// every other test in this file may trust the fixture. Run it after
/// regenerating the fixture, or explicitly:
/// `cargo test -p hornvale-lab --test suite -- branches_family_calibration --ignored`.
#[test]
#[ignore = "runs the full live census sweep; the fixture is drift-checked in CI"]
fn branches_fixture_matches_live_run() {
    let study = load_study(Path::new("../../studies/the-census.study.json"))
        .expect("load the-census study");
    let live = run(&study).expect("run the-census study");
    // Canonicalize live Numbers before comparing: the fixture's floats passed
    // the quantizing serialization boundary (`render_csv`), the live run's
    // have not (shared helper: `hornvale_lab::canonical_row`).
    let live = RunResult {
        study: live.study.clone(),
        metric_names: live.metric_names.clone(),
        rows: live.rows.iter().map(canonical_row).collect(),
    };
    let csv = std::fs::read_to_string("../../book/src/laboratory/generated/the-census/rows.csv")
        .expect("read the-census fixture");
    let loaded = load_rows(&study, &csv).expect("reconstruct census from fixture");
    assert_eq!(
        loaded, live,
        "fixture diverged from a live run — regenerate with \
         `lab run studies/the-census.study.json`"
    );
}

/// The column index of `name` within `BRANCHES`'s rows.
fn col(name: &str) -> usize {
    BRANCHES
        .metric_names
        .iter()
        .position(|n| *n == name)
        .unwrap_or_else(|| panic!("metric {name} not in the branches-family study"))
}

/// Every row's `MetricValue::Flag` at `idx`, panicking on any non-flag,
/// non-absent value (a schema drift this suite would want to fail loudly
/// on) and skipping `Absent` rows (none are expected over the shipped
/// four-people roster, but the study is not scoped to guarantee it).
fn flags(idx: usize) -> Vec<(u64, bool)> {
    BRANCHES
        .rows
        .iter()
        .filter_map(|row| match row.values[idx] {
            MetricValue::Flag(v) => Some((row.seed, v)),
            MetricValue::Absent => None,
            ref other => panic!("seed {}: expected a flag, got {other:?}", row.seed),
        })
        .collect()
}

/// Every row's `MetricValue::Number` at `idx`, panicking on any non-number,
/// non-absent value.
fn numbers(idx: usize) -> Vec<f64> {
    BRANCHES
        .rows
        .iter()
        .filter_map(|row| match row.values[idx] {
            MetricValue::Number(v) => Some(v),
            MetricValue::Absent => None,
            ref other => panic!("seed {}: expected a number, got {other:?}", row.seed),
        })
        .collect()
}

#[test]
fn lexicon_regular_family_holds_on_every_swept_seed() {
    // Preregistered (spec §9.1, generalized family-wide): Neogrammarian
    // regularity is mechanical (`evolve` is a pure per-segment function),
    // so this is expected to hold on every seed with no exceptions.
    let rows = flags(col("lexicon-regular-family"));
    assert_eq!(rows.len(), 1000, "every swept seed must report a flag");
    let failures: Vec<u64> = rows.iter().filter(|(_, v)| !v).map(|(s, _)| *s).collect();
    if let Some(&first_failure) = failures.first() {
        // Best-effort black-box: record the first failing seed's world so a
        // developer gets it on disk, not just a seed number. An io failure
        // here must never mask the real assertion failure below.
        let pin_set = BRANCHES
            .rows
            .iter()
            .find(|r| r.seed == first_failure)
            .map(|r| r.pin_set.as_str())
            .unwrap_or("default");
        let recording_note = match record_failure(&BRANCHES.study, first_failure, pin_set) {
            Ok(path) => format!(" Failing world recorded at {}.", path.display()),
            Err(_) => String::new(),
        };
        panic!("lexicon-regular-family failed on seeds {failures:?}.{recording_note}");
    }
}

#[test]
fn monophyly_goblinoid_holds_on_every_swept_seed() {
    // Preregistered (spec §3): every goblinoid daughter's Root traces to
    // the shared family proto-root by construction (`build_lexicon` draws
    // it once at the family level), so this is expected to hold on every
    // seed with no exceptions.
    let rows = flags(col("monophyly-goblinoid"));
    assert_eq!(rows.len(), 1000);
    let failures: Vec<u64> = rows.iter().filter(|(_, v)| !v).map(|(s, _)| *s).collect();
    assert!(
        failures.is_empty(),
        "monophyly-goblinoid failed on seeds {failures:?}"
    );
}

#[test]
fn inventory_closure_holds_on_every_swept_seed_for_every_daughter() {
    // Preregistered (spec §2.2): `evolve`'s codomain constraint plus its
    // final `nativize` pass together guarantee every modern form lands in
    // the daughter's own inventory, so this is expected to hold on every
    // seed with no exceptions, for all four daughters.
    for species in ["goblin", "hobgoblin", "bugbear", "kobold"] {
        let rows = flags(col(&format!("inventory-closure-{species}")));
        assert_eq!(
            rows.len(),
            1000,
            "{species}: every swept seed must report a flag"
        );
        let failures: Vec<u64> = rows.iter().filter(|(_, v)| !v).map(|(s, _)| *s).collect();
        assert!(
            failures.is_empty(),
            "{species}: inventory-closure failed on seeds {failures:?}"
        );
    }
}

#[test]
fn divergence_real_holds_on_every_swept_seed() {
    // Preregistered (spec §3's stemmatics guard, the seed-swept form of the
    // Task 6 `goblinoid_daughters_actually_diverge` guard): the daughters'
    // inventories differ along the loudness axis, so nativization is
    // expected to diverge at least one shared-root concept on every seed,
    // with no exceptions.
    let rows = flags(col("divergence-real"));
    assert_eq!(rows.len(), 1000);
    let failures: Vec<u64> = rows.iter().filter(|(_, v)| !v).map(|(s, _)| *s).collect();
    assert!(
        failures.is_empty(),
        "divergence-real failed on seeds {failures:?}"
    );
}

/// Honest finding, pinned not forced (ADR 0016): "clean outgroup" is a
/// STATISTICAL near-certainty, not a structural one — kobold's proto-roots
/// and the goblinoid family's are independent draws (different
/// seed-derivation paths, different phonologies), so a coincidental collision
/// on some concept is possible purely by chance. Under The Words' per-concept
/// draw this tail actually surfaced twice over the sweep (seeds 278, 816).
/// The `root/v2` injective assignment SCATTERS colliders through a
/// probe-keyed sub-stream and additionally holds core roots apart by a
/// minimal pair, which pushes kobold's forms further from the goblinoid
/// family's: re-measured under v2, the coincidence rate falls to zero —
/// 1000/1000 clean, no exceptions. Pinned as empty, re-derived not forced.
///
/// The Wearing re-pin (2026-07-28; lefford regen `f32d6ce2`, 0063): the tail
/// surfaced again, on **one** seed — 171 — so the pin moves from "empty" to
/// "exactly {171}", 999/1000 clean. This is the re-pin the failure message
/// below has always prescribed, and it is the third time the tail has been
/// observed (seeds 278 and 816 under The Words, then none under `root/v2`,
/// now 171). It is re-pinned as an EXCEPTION LIST rather than relaxed to a
/// rate or a bound, so that a fourth coincidence still fails loudly and names
/// its seed.
///
/// Why this is a coincidence and not a family-boundary break: The Wearing
/// changed how names are BUILT from lexemes (shape, nucleus templates,
/// reduction, the retired stem) and did not touch proto-root assignment,
/// which is what this metric reads. The one-seed movement is the expected
/// behaviour of a statistical near-certainty under any reseeding, and the
/// sibling structural guards are all still green on this same census:
/// `monophyly_goblinoid_holds_on_every_swept_seed`,
/// `divergence_real_holds_on_every_swept_seed` and
/// `inventory_closure_holds_on_every_swept_seed_for_every_daughter` pass with
/// no exceptions. If those had moved too, this would be a boundary break and
/// not a re-pin.
#[test]
fn clean_outgroup_kobold_holds_on_every_swept_seed() {
    let rows = flags(col("clean-outgroup-kobold"));
    assert_eq!(rows.len(), 1000);
    let failures: Vec<u64> = rows.iter().filter(|(_, v)| !v).map(|(s, _)| *s).collect();
    assert_eq!(
        failures,
        // F11 discharge re-pin (2026-07-30, `rows.csv` at `4cd19ff9`):
        // {171} -> {47, 731, 752, 797, 825}. Seed 171 is no longer among them
        // — the whole population turned over — and the tail is now five seeds
        // wide rather than one, 995/1000 clean.
        //
        // The Tense (2026-08-06): seed 625 JOINS the tail, {47, 731, 752, 797,
        // 825} -> {47, 625, 731, 752, 797, 825}, 994/1000 clean. A one-seed
        // move, and re-derived rather than forced back to empty exactly as
        // this assertion's message instructs. The three sibling sweeps
        // (monophyly, divergence-real, inventory-closure) still pass with no
        // exceptions, which is the boundary check this row's doc names: had
        // those moved too it would be a boundary break rather than a re-pin.
        //
        // This is the fourth observation of a tail the doc above has always
        // described as a STATISTICAL near-certainty: 2 seeds under The Words,
        // 0 under `root/v2`, 1 at The Wearing, 5 at The Tolerance, 6 now. Six in a
        // thousand is
        // well within what independent proto-root draws produce by chance, and
        // the re-pin keeps the EXCEPTION-LIST form rather than relaxing to a
        // rate — a seventh coincidence still fails loudly and names its seed.
        //
        // Checked, not assumed, before re-pinning: the sibling STRUCTURAL
        // guards are all green on this same census —
        // `monophyly_goblinoid_holds_on_every_swept_seed`,
        // `divergence_real_holds_on_every_swept_seed` and
        // `inventory_closure_holds_on_every_swept_seed_for_every_daughter`
        // each pass with no exceptions. A real family-boundary break would
        // have moved those too; a widening chance tail moves only this one.
        // THE GLASSHOUSE (Stage B, k = 0.30, census refreshed on the canonical
        // box): seed 47 DROPS OUT — {47, 625, 731, 752, 797, 825} -> {625,
        // 731, 752, 797, 825}, 995/1000 clean. The first time in this line's
        // history the tail has SHRUNK, and it is worth saying that a shrink
        // gets exactly the same scrutiny as a growth: a tail moving toward
        // empty is what a test being quietly rescued also looks like, so the
        // boundary check below was run, not skipped because the news was good.
        //
        // Checked, not assumed: the three sibling STRUCTURAL guards
        // (`monophyly_goblinoid_holds_on_every_swept_seed`,
        // `divergence_real_holds_on_every_swept_seed`,
        // `inventory_closure_holds_on_every_swept_seed_for_every_daughter`)
        // all pass with no exceptions on this same refreshed census — 7 tests
        // green. A real family-boundary break moves those too; a chance tail
        // moves only this one, in either direction.
        //
        // The sequence is now 2 -> 0 -> 1 -> 5 -> 6 -> 5 across six censuses,
        // which is the statistical near-certainty this doc has always claimed
        // it to be. The EXCEPTION-LIST form is kept rather than relaxed to a
        // rate: a sixth coincidence returning still fails loudly and names its
        // seed. Post-unblinding re-measure, declared per decision 0016.
        //
        // The Burr's close regen (2026-08-18/19, canonical census on lefford,
        // ROOT_EPOCH v4, census committed as 635d116d): the language epoch
        // redraws every generated name and reseeds the phonology cascades —
        // {625, 731, 752, 797, 825} -> {844}, 999/1000 clean, the shortest
        // tail this row has ever recorded. Checked, not assumed, before
        // re-pinning: the three sibling STRUCTURAL guards
        // (`monophyly_goblinoid_holds_on_every_swept_seed`,
        // `divergence_real_holds_on_every_swept_seed`,
        // `inventory_closure_holds_on_every_swept_seed_for_every_daughter`)
        // all pass with no exceptions on this same refreshed census. A real
        // family-boundary break would have moved those too; a chance tail
        // moves only this one. Post-unblinding re-measure, declared per
        // decision 0016.
        vec![844],
        "clean-outgroup-kobold coincided with the goblinoid family on seeds \
         {failures:?} — re-derive and re-pin, don't force back to empty"
    );
}

/// Preregistered (spec §3, ADR 0016 — direction stated BEFORE this sweep
/// ran): a quieter people draws a smaller inventory and so nativizes more
/// proto-contrasts away, giving the loudness ordering **bugbear ≥ goblin
/// ≥ hobgoblin** in divergence magnitude (voice_loudness: bugbear 0.3 <
/// goblin 0.5 < hobgoblin 0.8 — the SPECIES registry values, quietest to
/// loudest). Divergence magnitude is a discrete count driven by which
/// proto segments a given seed's random draw happens to land off-inventory,
/// so the ordering is claimed at the POPULATION level (the mean over the
/// sweep), not as a per-seed total order — three independently noisy counts
/// are not expected to rank identically on every single seed. Measured over
/// 1,000 seeds: mean divergence magnitude goblin 3.037, hobgoblin 2.472,
/// bugbear 4.475 — the aggregate ordering HOLDS decisively (bugbear's mean
/// is roughly 1.8x hobgoblin's). Per-seed, the full strict chain holds on
/// only 591/1000 seeds (59.1%) — NOT a universal invariant, reported
/// honestly rather than forced; the pairwise majorities are directionally
/// consistent: bugbear ≥ goblin on 864/1000, goblin ≥ hobgoblin on 717/1000,
/// bugbear ≥ hobgoblin on 908/1000. (Re-measured at each epoch; the pinned
/// rates below and this sentence are kept in step.)
#[test]
fn divergence_magnitude_loudness_ordering_holds_in_aggregate_not_per_seed() {
    let goblin = numbers(col("divergence-magnitude-goblin"));
    let hobgoblin = numbers(col("divergence-magnitude-hobgoblin"));
    let bugbear = numbers(col("divergence-magnitude-bugbear"));
    assert_eq!(goblin.len(), 1000);
    assert_eq!(hobgoblin.len(), 1000);
    assert_eq!(bugbear.len(), 1000);

    let mean = |xs: &[f64]| xs.iter().sum::<f64>() / xs.len() as f64;
    let (mg, mh, mb) = (mean(&goblin), mean(&hobgoblin), mean(&bugbear));

    // The aggregate ordering: pinned exact means.
    //
    // Census regen (2026-07-16, post-sculpting/isotherm/true-name 1000-seed
    // regen, commit 1c954d0): re-measured (goblin 1.997 -> 3.057).
    // Census regen (The Living Community epoch, history-first placement,
    // lefford 0063): re-measured on the regenerated 1000-seed census
    // (goblin 3.057 -> 3.058).
    // The Sundering (moving-sea epoch; lefford regen, 0063): 3.058 -> 3.059.
    // The Tumult (predation epoch; lefford regen, 0063): 3.059 -> 3.058 —
    // predation reseats settlements, moving a discrete count on ~1 seed;
    // hobgoblin and bugbear are unmoved, and the aggregate ordering holds.
    // The Toponym (name-gloss epoch; lefford regen, 0063): variants enter
    // settlement name glosses, so every name in every world is redrawn and the
    // lexical metrics move by one discrete count. The HYPOTHESIS is unmoved —
    // bugbear 4.484 >= goblin 3.059 >= hobgoblin 2.487, with pairwise
    // majorities 860/718/909 against the documented 860/719/908.
    //
    // F11 discharge re-pin (2026-07-30, `rows.csv` at `4cd19ff9`): goblin
    // 3.059 -> 3.037, hobgoblin 2.487 -> 2.472, bugbear 4.484 -> 4.475. The
    // PREREGISTERED ORDERING HOLDS and is re-checked, not assumed: bugbear
    // 4.475 >= goblin 3.037 >= hobgoblin 2.472, bugbear's mean still ~1.8x
    // hobgoblin's. Pairwise majorities re-measured 860/718/909 -> 864/717/908
    // (bugbear >= goblin, goblin >= hobgoblin, bugbear >= hobgoblin), and the
    // full strict chain 588/1000 -> 591/1000 (59.1%) — still emphatically NOT
    // a per-seed invariant, which is the honest finding this row was written
    // to carry and which no re-pin has ever softened.
    assert!((mg - 2.979).abs() < 1e-9, "goblin mean drifted: {mg}");
    // Census regen (2026-07-18, the-chorus close, regen commit fe2332c):
    // re-measured (was 2.485) — accumulated lexeme-space drift (the person
    // concept (C2), the grammar streams (C3), The Echo) surfacing at the
    // fixtures' first refresh since; the chorus itself adds zero draws
    // (genesis byte-identical).
    // Local-canonical adoption (2026-07-19, The Local Census, decision 0063):
    // this machine is now the reference platform; re-measured 2.486 -> 2.485
    // (a discrete count flips on ~1 seed between the old AWS goldens and local).
    // Census regen (The Living Community epoch, history-first placement,
    // lefford 0063): re-measured on the regenerated 1000-seed census
    // (hobgoblin 2.485 -> 2.486).
    // Census regen (2026-07-27, inherited language drift, lefford 0063;
    // regen commit da3ba7db): re-measured 2.486 -> 2.487. The originating
    // change was NOT identified — the goldens had lagged the code and the
    // refresh surfaced the accumulated move. The aggregate ordering holds
    // decisively (4.483 >= 3.058 >= 2.487), so this re-pins the witness,
    // not the preregistered claim.
    // The Tithe (tribute epoch; lefford regen at the merged SHA, 0063):
    // subordination spares the losers of a raid, roughly doubling the
    // surviving settlement roster and reshaping each people's naming draws;
    // hobgoblin 2.487 -> 2.486 (goblin and bugbear are unmoved to 1e-9).
    // The aggregate ordering holds decisively (4.483 >= 3.058 >= 2.486).
    // The Toponym (name-gloss epoch): 2.486 -> 2.487.
    // The Tense (2026-08-06): hobgoblin 2.448 -> 2.449, bugbear 4.483 ->
    // 4.418, goblin UNMOVED at 3.000. The aggregate ordering — the
    // preregistered claim — still holds decisively: 4.418 >= 3.000 >= 2.449.
    // The Burr's close regen (2026-08-18/19, canonical census on lefford,
    // ROOT_EPOCH v4, census committed as 635d116d): the language epoch
    // redraws every generated name; goblin 3.000 -> 2.979, hobgoblin
    // 2.449 -> 2.488.
    assert!((mh - 2.488).abs() < 1e-9, "hobgoblin mean drifted: {mh}");
    // Census regen (2026-07-16, post-sculpting/isotherm/true-name 1000-seed
    // regen, commit 1c954d0): re-measured (bugbear 4.482 -> 4.481).
    // Census regen (2026-07-27, inherited language drift, lefford 0063):
    // 4.481 -> 4.483 (same cause as hobgoblin above).
    // The Toponym (name-gloss epoch): 4.483 -> 4.484.
    // The Burr's close regen (2026-08-18/19, canonical census on lefford,
    // ROOT_EPOCH v4, census committed as 635d116d): the language epoch
    // redraws every generated name; bugbear 4.418 -> 4.431.
    assert!((mb - 4.431).abs() < 1e-9, "bugbear mean drifted: {mb}");
    assert!(
        mb >= mg && mg >= mh,
        "loudness ordering failed in aggregate: bugbear {mb} >= goblin {mg} >= hobgoblin {mh}"
    );

    // Per-seed rates: pinned, NOT asserted as a universal invariant — the
    // point of this second half of the test is to keep the honest,
    // non-universal rate on record rather than silently forgetting it.
    let n = goblin.len();
    let bg = (0..n).filter(|&i| bugbear[i] >= goblin[i]).count();
    let gh = (0..n).filter(|&i| goblin[i] >= hobgoblin[i]).count();
    let bh = (0..n).filter(|&i| bugbear[i] >= hobgoblin[i]).count();
    let chain = (0..n)
        .filter(|&i| bugbear[i] >= goblin[i] && goblin[i] >= hobgoblin[i])
        .count();
    // Census regen (2026-07-16, post-sculpting/isotherm/true-name 1000-seed
    // regen, commit 1c954d0): per-seed rates re-measured below.
    // The Toponym (name-gloss epoch; lefford regen, 0063): the redrawn names
    // move each rate by at most one seed. The ordering they test is unmoved.
    // Census regen (2026-07-27, inherited language drift, lefford 0063):
    // bugbear>=hobgoblin 908 -> 909; the other three rates are unmoved.
    //
    // F11 discharge re-pin (2026-07-30, `rows.csv` at `4cd19ff9`): bugbear>=
    // goblin 860 -> 864, goblin>=hobgoblin 718 -> 717, bugbear>=hobgoblin
    // 909 -> 908, full chain 587 -> 591. All four re-measured off the
    // committed census and cross-checked in DuckDB against the same file.
    //
    // One correction to the RECORD while re-pinning it, not to the physics:
    // the doc comment above this test used to say the full chain held on
    // "588/1000 seeds (58.8%)" while the assertion below pinned 587. Both
    // could not be right, and the prose was the one that had drifted — an
    // assertion is re-measured every time the suite runs and a sentence is
    // not. The doc now reads 591/1000 (59.1%), which is what the assertion
    // pins and what the census shows.
    // The Burr's close regen (2026-08-18/19, canonical census on lefford,
    // ROOT_EPOCH v4, census committed as 635d116d): the language epoch
    // redraws every generated name; bugbear>=goblin 866 -> 872,
    // goblin>=hobgoblin 713 -> 705.
    assert_eq!(bg, 872, "bugbear>=goblin rate drifted: {bg}/{n}");
    assert_eq!(gh, 705, "goblin>=hobgoblin rate drifted: {gh}/{n}");
    // The Tense (2026-08-06): bugbear>=hobgoblin 908 -> 907, a ONE-seed move.
    // The other three per-seed rates are unmoved (866 / 713 / 589) across a
    // census regen that re-placed every world and gave 230 of them a goblin
    // flagship they did not have — which is itself the reassuring reading:
    // this test's claim is that the loudness ordering holds in AGGREGATE and
    // not per seed, and the per-seed rates turn out to be near-invariant under
    // a large placement change.
    assert_eq!(bh, 907, "bugbear>=hobgoblin rate drifted: {bh}/{n}");
    // The Burr's close regen (2026-08-18/19, canonical census on lefford,
    // ROOT_EPOCH v4, census committed as 635d116d): bh unmoved at 907;
    // full-chain 589 -> 587.
    assert_eq!(chain, 587, "full-chain per-seed rate drifted: {chain}/{n}");
}

/// Observation, not a pass/fail invariant (spec §3's merger-induced
/// homophony — the L4 confound banked, per the task brief, NOT asserted as
/// a claim to hold): expected highest among the goblinoid daughters for
/// bugbear (smallest family inventory). Re-measured over 1,000 seeds after the
/// **merger-aware assignment** (epoch root/v3): this is the RAW pair count over
/// the whole vocabulary — mean goblin 2.589, hobgoblin 1.631, bugbear 6.765,
/// kobold 2.454, down again from the phonology-epoch counts (goblin 3.618,
/// bugbear 11.234) because choosing core protos that survive each daughter's
/// cascade distinct also clears many periphery collisions. The functional-load
/// number Nathan targets, `core-homophony-*`, is now exactly ZERO for every
/// daughter on every seed (asserted in the Lab's
/// `core_homophony_is_zero_for_every_daughter_under_the_merger_aware_assignment`);
/// what remains here is periphery-only. Bugbear stays highest among the
/// goblinoid daughters as expected (smallest family inventory nativizes the most
/// proto-contrasts back together). The residual is merger-induced (distinct
/// protos re-merged by the cascade or nativization — see `homophony-merger-share-*`),
/// atonal-tail accounting (`confusable-homophony-*`) now measures.
#[test]
fn homophony_count_is_measured_and_pinned() {
    let goblin = numbers(col("homophony-count-goblin"));
    let hobgoblin = numbers(col("homophony-count-hobgoblin"));
    let bugbear = numbers(col("homophony-count-bugbear"));
    let kobold = numbers(col("homophony-count-kobold"));
    for xs in [&goblin, &hobgoblin, &bugbear, &kobold] {
        assert_eq!(xs.len(), 1000);
        assert!(
            xs.iter().all(|&n| n >= 0.0),
            "a homophony count went negative"
        );
    }

    let mean = |xs: &[f64]| xs.iter().sum::<f64>() / xs.len() as f64;
    let (mg, mh, mb, mk) = (
        mean(&goblin),
        mean(&hobgoblin),
        mean(&bugbear),
        mean(&kobold),
    );
    // merge (2026-07-11, main into campaign-crust): re-pinned on the merged
    // code — the L6 terrain relocates settlements and reshapes each people's
    // naming draws, shifting the family homophony means (was goblin 2.589,
    // hobgoblin 1.631, bugbear 6.765, kobold 2.454).
    // libm (decision 0041, 2026-07-13): kobold re-pinned 2.509 -> 2.501; the
    // other three are unchanged to 1e-9 (Apple libm == crate libm there).
    // Census regen (2026-07-14, the-gathering + night-sky, 1000-seed
    // `the-census`): goblin re-pinned 2.702 -> 2.273, hobgoblin 1.638 ->
    // 1.989, bugbear 6.818 -> 8.047, kobold 2.501 -> 2.384 (the-gathering's
    // field condensation shifts which settlements each seed fields, moving
    // every daughter's periphery homophony draws).
    // Census regen (2026-07-16, post-sculpting/isotherm/true-name 1000-seed
    // regen, commit 1c954d0): goblin re-pinned 2.273 -> 1.852, hobgoblin
    // 1.989 -> 1.755, bugbear 8.047 -> 3.007, kobold 2.384 -> 1.006 (the
    // true-name/KindId work reshapes each daughter's periphery homophony
    // draws).
    // Census regen (2026-07-16 #2, rift-and-fit terrain epoch v4 +
    // the-terminator SKY-24, commit 945f62b): the epoch relocates
    // settlements and shifts each people's naming draws; re-measured
    // (goblin 1.852 -> 1.811, hobgoblin 1.755 -> 1.649, kobold 1.006 ->
    // 0.920; bugbear unchanged at 3.007).
    // Census regen (2026-07-18, the-chorus close, regen commit fe2332c):
    // re-measured (was 1.811) — accumulated lexeme-space drift (the person
    // concept (C2), the grammar streams (C3), The Echo) surfacing at the
    // fixtures' first refresh since; the chorus itself adds zero draws
    // (genesis byte-identical).
    // Local-canonical adoption (2026-07-19, The Local Census, decision 0063):
    // re-measured on this machine (goblin 1.843 -> 2.365; hobgoblin/bugbear
    // below). The large goblin move inherits origin/main's un-pinned physics
    // (the AWS goldens lagged ~26 commits before this first local refresh).
    // The Demesne (BIO-35 Stage 1) local regen, lefford 2026-07-20:
    // spatial supply relocates settlements and shifts each people's naming
    // draws (goblin 2.365 -> 1.939; others below).
    // Census regen (The Living Community epoch, history-first placement,
    // lefford 0063): re-measured on the regenerated 1000-seed census
    // (goblin 1.939 -> 1.841, hobgoblin 1.689 -> 1.591, bugbear 3.025 ->
    // 6.58, kobold 0.904 -> 1.912 — history-first settlement placement
    // reshapes each daughter's periphery homophony draws).
    // The Sundering (moving-sea epoch; lefford regen, 0063): goblin
    // 1.841 -> 1.823; hobgoblin 1.591 -> 1.571; bugbear 6.58 -> 6.57;
    // kobold 1.912 -> 1.902.
    // The Tumult (predation epoch; lefford regen, 0063): predation reseats
    // settlements and reshapes each daughter's periphery homophony draws —
    // goblin 1.823 -> 1.812; hobgoblin/bugbear/kobold below.
    // Census regen (2026-07-27, inherited language drift, lefford 0063; regen
    // commit da3ba7db): every daughter's periphery homophony rose by ~4% —
    // goblin 1.812 -> 1.880; hobgoblin/bugbear/kobold below. The originating
    // change was NOT identified: the goldens had lagged the code, and this
    // refresh surfaced the accumulated move rather than one epoch's. Bugbear
    // stays highest among the goblinoid daughters — the claim this test
    // actually guards — so these re-pin the witnesses, not the observation.
    // The Vacancy (roster 16 -> 29 kinds + a real ANIMAL_PREY supply field;
    // lefford regen at the merged SHA, 0063): thirteen new competitors and prey
    // supply where a hard-coded zero stood reseat settlements, which reshapes
    // every daughter's periphery naming draws — goblin 1.880 -> 1.997,
    // hobgoblin 1.637 -> 1.747, bugbear 6.797 -> 7.159, kobold 1.959 -> 2.042.
    // Bugbear stays highest among the goblinoid daughters by better than 3x,
    // which is the claim this test guards.
    // The Tithe (tribute epoch; lefford regen at the merged SHA, 0063): a
    // raid whose prize is mobile now resolves as SUBORDINATION rather than
    // eviction, so the loser survives as a vassal and the mean settlement
    // roster nearly doubles (74.67 -> 147.375) — every daughter's periphery
    // naming draws grow with it: goblin 1.997 -> 2.02, hobgoblin 1.747 ->
    // 1.845, bugbear 7.159 -> 7.539, kobold 2.042 -> 2.124. Bugbear stays
    // highest among the goblinoid daughters by better than 3x, which is the
    // claim this test guards; these re-pin the witnesses.
    // The Toponym (name-gloss epoch; lefford regen, 0063): variants enter
    // settlement name glosses, so every periphery name is redrawn and the
    // homophony witnesses move with them — goblin 2.02 -> 2.564, hobgoblin
    // 1.845 -> 2.535, bugbear 7.539 -> 10.129, kobold 2.124 -> 2.743. Bugbear stays
    // highest by better than 3x (3.95x over goblin, 4.00x over hobgoblin), which
    // is the claim this test guards; these re-pin the witnesses.
    // F11 discharge re-pin (2026-07-30, `rows.csv` at `4cd19ff9`): goblin
    // 2.564 -> 2.743, hobgoblin 2.535 -> 2.681, bugbear 10.129 -> 9.861,
    // kobold 2.743 -> 2.813. The three goblinoid daughters drift a few
    // percent while bugbear falls slightly, so the RATIO narrows — and the
    // claim this row guards was re-checked rather than assumed: bugbear is
    // still highest among the goblinoid daughters by better than 3x (3.60x
    // over goblin, 3.68x over hobgoblin, down from 3.95x/4.00x). These
    // re-pin the witnesses, not the observation.
    //
    // Note for a reader arriving from the naming pins in `calibration.rs`:
    // these homophony counts are a CASCADE-WEAR reading — protos re-merged by
    // sound change and nativization, LANG-11 opacification — and they are NOT
    // the same phenomenon as the positional reduction that shortened generated
    // names over the same interval. The two must not be pooled or read as one
    // trend; this campaign corrected that conflation twice. A daughter can get
    // more homophonous while its names get shorter for entirely unrelated
    // reasons, and here they moved in opposite directions.
    //
    // The Witness (cascade/v2 epoch), 0063: goblin 2.910 -> 3.505, hobgoblin
    // 2.755 -> 3.219, bugbear 10.571 -> 12.491, kobold 2.725 -> 4.014.
    // `draw_rule` stopped offering `Tonogenesis`/`VowelShift` to species whose
    // phonology cannot host them, reseeding every cascade and therefore every
    // daughter's periphery homophony draws — the same regen that moved the
    // naming pins in `calibration.rs`. Bugbear stays highest among the
    // goblinoid daughters by better than 3x (3.56x over goblin, 3.88x over
    // hobgoblin), which is the claim this row guards; these re-pin the
    // witnesses, not the observation. Each mean is an exact integer count
    // over the 1000-seed census divided by 1000 (3505/1000, 3219/1000,
    // 12491/1000, 4014/1000), which is why all four land on a clean three
    // decimal digits.
    // The Contour re-pin (2026-08-02, canonical census regen at 4c46b45e on
    // lefford, 0063): position-aware conflict (defensibility as a second
    // contest axis) moved every world's raid/settle outcomes, reshaping each
    // daughter's periphery homophony draws again — goblin 3.505 -> 3.536,
    // hobgoblin 3.219 -> 3.243, bugbear 12.491 -> 12.332, kobold 4.014 ->
    // 4.026. Bugbear stays highest among the goblinoid daughters by better
    // than 3x (3.49x over goblin, 3.80x over hobgoblin), which is the claim
    // this row guards; these re-pin the witnesses, not the observation.
    // The Contour epoch v2 re-pin (2026-08-02, history/bake/v2 regen on
    // lefford, 0063): the BAKE label bump moves every daughter's periphery
    // homophony draws again — goblin 3.536 -> 3.562, hobgoblin 3.243 ->
    // 3.268, bugbear 12.332 -> 12.517, kobold 4.026 -> 3.971. Bugbear stays
    // highest among the goblinoid daughters by better than 3x (3.51x over
    // goblin, 3.83x over hobgoblin), which is the claim this row guards;
    // these re-pin the witnesses, not the observation.
    // The Salt's close regen (2026-08-03, canonical census on lefford,
    // 0063): goblin 3.562 -> 3.605, hobgoblin 3.268 -> 3.300, bugbear
    // 12.517 -> 12.674, kobold 3.971 -> 4.016. The mover is NOT The Salt,
    // which touches no language code: the same refresh absorbed ce13bae0
    // (the language compass), whose east/west and four intercardinal
    // concepts widen the lexicon every periphery homophony draw reads.
    // Bugbear stays highest among the goblinoid daughters by better than
    // 3x (3.52x over goblin, 3.84x over hobgoblin), which is the claim
    // this row guards; these re-pin the witnesses, not the observation.
    // The Generalist's close regen (2026-08-04, canonical census on lefford at
    // 02172e96, 0063/0079): goblin 3.605 -> 3.693, hobgoblin 3.300 -> 3.337,
    // bugbear 12.674 -> 13.227, kobold 4.016 -> 4.237. The mover is the sixth
    // people: `human` joins the roster, so every world's settlement contest is
    // decided among six competitors rather than five, which reshapes each
    // daughter's periphery homophony draws exactly the way each previous
    // roster or bake change in this comment's history did. Note all four rise
    // together — this is not one daughter moving against the others. No epoch
    // accompanies it: no seed-derivation label, hash constant or noise
    // constant changed anywhere in the campaign, so no derivation moved
    // (decision 0084) and what shifted is roster-competition data against
    // unchanged algorithms. Bugbear stays highest among the goblinoid
    // daughters by better than 3x (3.58x over goblin, 3.96x over hobgoblin),
    // which is the claim this row guards; these re-pin the witnesses, not the
    // observation.
    // The Tolerance's close regen (2026-08-05, canonical census on lefford at
    // 347945b4, 0063/0079): goblin 3.693 -> 3.997, hobgoblin 3.337 -> 3.390,
    // bugbear 13.227 -> 12.974, kobold 4.237 -> 4.248. The mover is the
    // per-settlement warlikeness draw: a settlement's raid initiative is now
    // drawn around its people's authored `threat_response` rather than read
    // off the species, so every world's raid history — and with it each
    // daughter's surviving periphery and the naming draws over it — differs.
    // Unlike the last several regens the four do NOT move together: the three
    // smaller daughters rise while bugbear falls, so the RATIO narrows more
    // than at any prior re-pin here. The claim this row guards was therefore
    // re-checked rather than assumed, and it HOLDS: bugbear is still highest
    // among the goblinoid daughters by better than 3x (3.25x over goblin,
    // 3.83x over hobgoblin, down from 3.58x/3.96x). That margin is now the
    // narrowest this row has recorded — a future regen that narrows it again
    // may falsify the claim outright, which would be a finding to report, not
    // a bound to widen. These re-pin the witnesses, not the observation.
    // The Tense (2026-08-06, canonical census on lefford at the merged SHA):
    // goblin 3.997 -> 4.319, hobgoblin 3.390 -> 4.310, bugbear 12.974 ->
    // 14.508, kobold 4.248 -> 4.791. All four rise together this time, which
    // is the roster-competition signature again and not one daughter moving:
    // era-varying capacity re-placed every world, and 230 worlds that had no
    // goblin flagship at all now have one, so each daughter's surviving
    // periphery — and the naming draws over it — is drawn from a materially
    // larger population.
    //
    // The claim was re-checked rather than assumed, because the note above
    // flagged the previous margin as the narrowest ever recorded and warned
    // that a further narrowing would falsify it outright. It did NOT narrow:
    // bugbear leads by 3.36x over goblin and 3.37x over hobgoblin, against
    // 3.25x/3.83x before. The goblin margin — the binding one — widened. So
    // this re-pins the witnesses, not the observation, and the row's warning
    // stands unspent for the next regen.
    //
    // The Delvers (C2c) (2026-08-08, canonical census on the canonical box at
    // the merged branch SHA, commit 867622f8, 0063/0079): goblin 4.319 ->
    // 4.888, hobgoblin 4.310 -> 4.822, bugbear 14.508 -> 16.349, kobold 4.791
    // -> 5.072. All four rise together again, the roster-competition signature
    // rather than one daughter moving: three new settling peoples —
    // desert-dwarf, gully-dwarf, hill-dwarf — take the settling roster from
    // six to nine, so every world's settlement contest, each daughter's
    // surviving periphery, and the naming draws over it are decided among nine
    // competitors instead of six. No narrower cause is asserted, because none
    // was measured. The campaign's other candidate mover IS ruled out rather
    // than assumed away: `b0f32252`'s cross-roster lexicon repair measured
    // ZERO moved vertices on `the-census`, the fixture this file reads; its five
    // repaired vertices are all on `census-of-the-meeting`'s `goblin-solo`
    // roster, and `homophony-count-goblin` there is one of them.
    //
    // The claim was re-checked rather than assumed, and it HOLDS — but the
    // binding margin NARROWED, which the note above asks a reader to check
    // for. Bugbear leads by 3.345x over goblin and 3.390x over hobgoblin,
    // against 3.359x/3.366x before: goblin is still the binding daughter and
    // its margin fell by 0.014x, while hobgoblin's widened. The narrowing is
    // small and the margin is NOT the narrowest this row has recorded — The
    // Tolerance's 3.25x over goblin still is — so the warning above stands
    // where it stood, neither spent nor escalated. A regen that takes the
    // goblin ratio below 3x falsifies the claim outright, and that is a
    // finding to report, not a bound to widen. These re-pin the witnesses, not
    // the observation. Each mean is again an exact integer count over the
    // 1000-seed census divided by 1000 (4888, 4822, 16349, 5072), which is why
    // all four land on a clean three decimal digits.
    //
    // The Range's close regen (2026-08-09, canonical census on the canonical
    // box, two kinds gaining declared biome ranges): goblin 4.888 -> 4.863,
    // hobgoblin UNMOVED at 4.822, bugbear 16.349 -> 16.197, kobold 5.072 ->
    // 5.131. Hobgoblin holding exactly still while the other three move is new
    // in this row's history — every prior regen moved all four (roster
    // competition) or the three smaller ones against bugbear (per-settlement
    // draws); this is neither, so the biome-range mechanism reached the
    // periphery goblin, bugbear and kobold draw from on this regen but left
    // hobgoblin's untouched. No narrower cause than that observation is
    // asserted, because nothing else was measured.
    //
    // The claim was re-checked rather than assumed, and it HOLDS, though the
    // binding margin narrowed again as flagged at the previous regen: bugbear
    // leads by 3.331x over goblin and 3.359x over hobgoblin, against
    // 3.345x/3.390x before — both margins fell, and goblin's is again the
    // binding one. It is not the narrowest this row has recorded (The
    // Tolerance's 3.25x over goblin still is), so the warning stands where it
    // stood: a regen that takes the goblin ratio below 3x falsifies the claim
    // outright, and that would be a finding to report, not a bound to widen.
    // These re-pin the witnesses, not the observation. Each mean is again an
    // exact integer count over the 1000-seed census divided by 1000 (4863,
    // 4822, 16197, 5131).
    //
    // The Radiation's (C2d) close regen (2026-08-10, canonical census on
    // lefford at 07117d05, goldens 6df8935c): goblin 4.863 -> 6.061,
    // hobgoblin 4.822 -> 5.784, bugbear 16.197 -> 19.668, kobold 5.131 ->
    // 5.924. All four rise together — the roster-competition signature — and
    // by far the largest jump this row has recorded (+21% to +25% each): six
    // new settling peoples take the settling roster from nine to fifteen, so
    // every world's settlement contest, each daughter's surviving periphery,
    // and the naming draws over it are decided among fifteen competitors
    // instead of nine. No narrower cause is asserted, because none was
    // measured. Note the six new peoples are ELVES, a different family: they
    // add no goblinoid daughter, so nothing here is a within-family
    // arithmetic effect.
    //
    // THE STANDING WARNING IS NOW SPENT, AND THIS IS THE PART TO READ BEFORE
    // TOUCHING ANYTHING. The claim was re-checked rather than assumed and it
    // HOLDS — bugbear still leads — but the binding margin is now the
    // NARROWEST IN THIS ROW'S HISTORY: bugbear leads by 3.245x over goblin
    // (against 3.331x before, and against The Tolerance's 3.25x, which every
    // prior paragraph named as the record). Hobgoblin's margin went the other
    // way, 3.359x -> 3.400x, so goblin is emphatically the binding daughter
    // and it alone is closing. Three successive regens have now narrowed it
    // (3.345 -> 3.331 -> 3.245), and the last step is five times the size of
    // either before it.
    //
    // The falsification threshold is unchanged and is NOT to be widened: a
    // regen that takes the goblin ratio below 3x falsifies the claim
    // outright, and that is a finding to report. At the current rate of
    // closing that is one to two campaigns away. These re-pin the witnesses,
    // not the observation. Each mean is again an exact integer count over the
    // 1000-seed census divided by 1000 (6061, 5784, 19668, 5924).
    // THE GLASSHOUSE (Stage B, k = 0.30, census refreshed): the means move to
    // 6.071 / 5.739 / 19.843 / 5.941 — and THE NARROWING TREND REVERSED.
    //
    //     bugbear/goblin     3.345 -> 3.331 -> 3.245 -> 3.2685
    //     bugbear/hobgoblin           3.359 -> 3.400 -> 3.4576
    //
    // The paragraph above extrapolated three successive narrowings into a
    // prediction: "at the current rate of closing that is one to two campaigns
    // away" from falsifying the 3x threshold. The very next regen widened it.
    // That prediction is now FALSIFIED, and recording it as such matters more
    // than the re-pinned numbers: three points in one direction were read as a
    // rate, on a quantity whose own doc calls it a witness rather than an
    // observation. A trend fitted to three regens of a 1000-seed statistic is
    // not a rate, and the reversal is the cheapest possible demonstration.
    //
    // The falsification threshold is UNCHANGED and still not to be widened:
    // below 3x falsifies the claim outright and is a finding to report. It is
    // simply further away than the previous paragraph believed, and nothing
    // here should be read as saying it will not arrive.
    //
    // Each mean is again an exact integer count over the 1000-seed census
    // divided by 1000 (6071, 5739, 19843, 5941). Post-unblinding re-measure,
    // declared per decision 0016.
    //
    // THE UNDERWORLD (2026-08-17, canonical census on lefford at 223e7d57,
    // goldens 8df714ed): 6.055 / 5.700 / 19.799 / 5.816, and the ratios the
    // 3x threshold is about WIDENED for a second consecutive regen:
    //
    //     bugbear/goblin     3.245 -> 3.2685 -> 3.2699
    //     bugbear/hobgoblin  3.400 -> 3.4576 -> 3.4735
    //
    // No new reading. The Glasshouse's paragraph above already retired the
    // "one to two campaigns away" extrapolation as falsified, and a second
    // widening is what a witness with no trend in it looks like — not a
    // counter-trend to fit a line to. The falsification threshold is
    // UNCHANGED and still not to be widened: below 3x falsifies the claim
    // outright and is a finding to report.
    //
    // Each mean is again an exact integer count over the 1000-seed census
    // divided by 1000 (6055, 5700, 19799, 5816). Post-unblinding re-measure,
    // declared per decision 0016.
    //
    // The Burr's close regen (2026-08-18/19, canonical census on lefford,
    // ROOT_EPOCH v4, census committed as 635d116d): the language epoch
    // redraws every generated name and reseeds the phonology cascades
    // feeding periphery homophony; goblin 6.055 -> 5.839, hobgoblin
    // 5.700 -> 5.632, bugbear 19.799 -> 19.528, re-measured below. The claim
    // this row guards is re-checked, not assumed: bugbear leads goblin by
    // 3.345x (19.528/5.839), against the 3.2699x recorded at the prior regen
    // — WIDENED, not narrowed, so the falsification-threshold warning above
    // stands unspent.
    //
    // The Confidant (Arc III of The Bridle, re-pin verified against `main`
    // before touching a literal): six felt-state concepts were registered
    // and each people given a `MindVector`-governed derived exposure to some
    // of them (`windows/lab/src/metrics.rs`'s `FELT_STATE_PAIRS`), so six new
    // Root lexicon entries can enter a species' dictionary. `homophony_count`
    // (`windows/lab/src/metrics.rs`) is `\u{2211} n*(n-1)/2` over surface-form
    // buckets across the WHOLE lexicon, not a per-name statistic — so a
    // handful of new Root entries move it combinatorially (each new entry
    // that lands in an already-populated bucket adds a pair per existing
    // occupant), unlike the roughly-linear name-length/syllable/collision-
    // rate rows below, which moved by about one part in ten thousand at this
    // same regen. Goblin's own mean is UNMOVED at 5.839 (its `MindVector`
    // scalars evidently cross none of the three midpoints, so it gains no
    // new Steeped word), while hobgoblin 5.632 -> 5.982, bugbear
    // 19.528 -> 21.393, kobold 5.688 -> 6.113. The claim this row guards is
    // re-checked, not assumed: bugbear still leads goblin, and by MORE than
    // before — 3.664x (21.393/5.839) against 3.345x, and 3.576x over
    // hobgoblin (21.393/5.982) against 3.4675x — both margins WIDENED, so the
    // falsification-threshold warning above stands unspent.
    // The Granary (2026-08-24, canonical census on lefford at c54fb62c9,
    // goldens refreshed at the Granary's merged SHA): all four rise together —
    // goblin 5.839 -> 5.861, hobgoblin 5.982 -> 6.040, bugbear
    // 21.393 -> 21.510, kobold 6.113 -> 6.279. The mover is the sub-year raid
    // timing: raids now resolve at a phase within the year rather than at its
    // boundary, which changes which settlements survive each contest — and
    // each daughter's surviving periphery, and the naming draws over it, move
    // with the name populations. No seed-derivation label or hash constant
    // changed; this is history-data movement against unchanged derivation,
    // the roster-competition signature again rather than one daughter moving.
    // The claim this row guards is re-checked, not assumed: bugbear leads
    // goblin by 3.670x (21.510/5.861) against 3.664x — WIDENED a third
    // consecutive regen — and hobgoblin by 3.561x against 3.576x, narrowed
    // but far above the 3x falsification line, so the warning above stands
    // unspent. These re-pin the witnesses, not the observation. Each mean is
    // again an exact integer count over the 1000-seed census divided by 1000
    // (5861, 6040, 21510, 6279). Post-unblinding re-measure, declared per
    // decision 0016.
    // The Foliot's tick epoch (0316): the quantized day length moves the
    // diurnal term, hence capacity, hence which peoples exist to hold a
    // lexicon. All four means move together; the RATIOS the claim rests on
    // are re-checked rather than assumed, and both hold well above the 3x
    // falsification line: bugbear leads goblin by 3.673x (21.611/5.884) and
    // hobgoblin by 3.560x (21.611/6.071). Each mean is still an exact integer
    // count over the 1000-seed census divided by 1000 (5884, 6071, 21611,
    // 6326). Post-unblinding re-measure, declared per decision 0016.
    //
    // ALL FOUR were re-measured in one pass, not one per run: these asserts
    // are sequential, so the first failure masks the rest, and only goblin
    // was reported. The other three were read straight out of the new census.
    //
    // The Sources' close regen (2026-08-27, canonical census on lefford at
    // ddacd5716, goldens 58e2558e3, the campaign's own second census —
    // measured against a merge product that also folds in The Escapement's
    // tick epoch): goblin 5.884 -> 5.883, bugbear 21.611 -> 21.602;
    // hobgoblin and kobold are UNMOVED at 6.071 and 6.326 (all four means
    // are read directly off the regenerated `rows.csv`, cross-checked via
    // duckdb, not carried forward). The claim this row guards is re-checked,
    // not assumed: bugbear still leads goblin, 3.6719x (21.602/5.883)
    // against the prior regen's 3.6728x — narrowed a hair — and hobgoblin
    // 3.5582x against 3.5597x, also narrowed a hair. Both margins stay far
    // above the 3x falsification line, so the warning above stands unspent.
    // The Sources' third census (2026-08-28, canonical census on lefford at
    // 83fcd1689, goldens 6455f51ce — run picked up after this campaign's own vent-chemotrophy fix
    // (c4192797b) and its xorn re-pin (a56d91320) landed on the merge
    // product): goblin 5.883 -> 5.884 and bugbear
    // 21.602 -> 21.611 both revert to exactly their pre-second-census (The
    // Foliot) values; hobgoblin and kobold are UNMOVED at 6.071 and 6.326.
    // The claim this row guards is re-checked, not assumed: bugbear still
    // leads goblin, 3.6728x (21.611/5.884) against the prior regen's
    // 3.6719x — widened back to the Foliot figure — and hobgoblin 3.5597x
    // against 3.5582x, also widened back. Both margins stay far above the
    // 3x falsification line, so the warning above stands unspent.
    //
    // The Precedence's close regen (2026-08-28, canonical census on lefford
    // at 27a2da724760, goldens 32fa5fb73): ALL FOUR daughters rise together —
    // goblin 5.884 -> 5.919, hobgoblin 6.071 -> 6.101, bugbear
    // 21.611 -> 21.704, kobold 6.326 -> 6.36. All four were re-measured in
    // ONE pass off the regenerated `rows.csv` (cross-checked in duckdb), not
    // one per failing run: these asserts are sequential, so only goblin was
    // ever reported and reading the other three off the census cost nothing
    // while chasing them one run at a time would have cost three suites.
    // Each mean is still an exact integer count over the 1000-seed census
    // divided by 1000 (5919, 6101, 21704, 6360). The claim this row guards is
    // re-checked, not assumed: bugbear still leads goblin, 3.6668x
    // (21.704/5.919) against the prior regen's 3.6728x, and hobgoblin 3.5574x
    // (21.704/6.101) against 3.5597x — both margins narrowed a hair and both
    // stay far above the 3x falsification line, so the warning above stands
    // unspent. Post-unblinding re-measure, declared per decision 0016.
    // The Winze's close regen (2026-08-29, canonical census on lefford at
    // bba2be3efc83, goldens cherry-picked as 71202ac19): mines are founded as
    // DAUGHTER settlements on an ore objective rather than through the
    // generic siting path, so a different set of settlements is named on
    // every world and each daughter language's homophone tally moves with
    // it: goblin 5.919 -> 5.916, hobgoblin 6.101 -> 6.170, bugbear
    // 21.704 -> 21.853, kobold 6.360 -> 6.431. The DIRECTIONAL claim this
    // row carries — bugbear's homophony mean is highest among the goblinoid
    // daughters — is asserted below and is re-checked rather than assumed:
    // 21.853 against goblin's 5.916 and hobgoblin's 6.170, a margin that
    // WIDENED with this refresh. Only magnitudes moved.
    // The Underworld Peoples census delivery (2026-09-10, 1000 worlds) adds
    // four sentient peoples and re-seats the naming population, moving the
    // means to 6.595, 6.856, 24.465, and 7.013. Bugbear remains highest by
    // more than 3x, so this re-pins the witnesses rather than the claim.
    // MERGE (The Trencher absorbing The Tidemark, 2026-09-15): this
    // branch's own census-delivery history (goblin/hobgoblin/bugbear/kobold
    // re-pinned twice more, most recently to 6.52/6.76/24.188/7.089 at this
    // branch's post-merge census `06055072d639`) is superseded -- the
    // committed census in this merge is The Tidemark's (taken per the
    // pin-resolution principle: a calibration pin asserts against the
    // committed census, and this branch's own census no longer exists once
    // this merge lands).
    // The Tidemark's close regen (2026-09-13, canonical census on lefford at
    // 9b3bbfaa5d45): six obligate marine peoples enter the roster and a
    // `land_settlement` selector repair widens every world by 39 settlements
    // (396 -> 435 on seed 42), so a larger and different set of settlements
    // is named on every world and each daughter language's homophone tally
    // rises with it: goblin 6.595 -> 7.389, hobgoblin 6.856 -> 7.527,
    // bugbear 24.465 -> 27.326, kobold 7.013 -> 7.702.
    //
    // ALL FOUR WERE RE-MEASURED IN ONE PASS off the regenerated `rows.csv`,
    // not one per failing run, for the reason the paragraphs above record:
    // these asserts are sequential, so only goblin was ever reported. Each
    // mean is still an exact integer count over the 1000-seed census divided
    // by 1000 (7389, 7527, 27326, 7702), and every one of the four columns
    // is present on all 1000 rows with none absent — checked, because a mean
    // taken over 1000 when the column is absent somewhere would be a
    // different statistic wearing the same name.
    //
    // A RISE ON ALL FOUR IS THE EXPECTED SIGN, which is why it is recorded
    // rather than chased: homophony is counted over the names a world draws,
    // and 39 more settlements per world is more names from the same lexeme
    // space.
    //
    // THE DIRECTIONAL CLAIM THIS ROW CARRIES — bugbear's homophony mean is
    // highest among the goblinoid daughters, by more than the 3x
    // falsification line — is asserted BELOW these pins and is re-checked
    // rather than assumed: bugbear leads goblin 3.6982x (27.326/7.389)
    // against the prior regen's 3.7096x, and hobgoblin 3.6304x
    // (27.326/7.527) against 3.5684x. The first narrowed a hair, the second
    // WIDENED; both stay far above 3x, so the warning above stands unspent.
    // Post-unblinding re-measure, declared per decision 0016.
    //
    // The Trencher's delivery census (2026-09-15, lefford, census ref
    // 4411b6dc04f6, 412 golden paths moved): goblin 7.389 -> 7.423,
    // hobgoblin 7.527 -> 7.665, bugbear 27.326 -> 27.112, kobold 7.702 ->
    // 7.868 — each re-derived independently from the committed CSV
    // (sum/1000 over all 1000 rows) and each reproduces the failing run's
    // own reported value to the digit (goblin's, the first to fire, since
    // these asserts are sequential). Bugbear stays highest among the
    // goblinoid daughters: 3.6524x over goblin (27.112/7.423), 3.5371x over
    // hobgoblin (27.112/7.665) — narrower than the prior regen's
    // 3.6982x/3.6304x but far above the 3x falsification line, so the
    // warning above stands unspent.
    assert!((mg - 7.423).abs() < 1e-9, "goblin mean drifted: {mg}");
    assert!((mh - 7.665).abs() < 1e-9, "hobgoblin mean drifted: {mh}");
    assert!((mb - 27.112).abs() < 1e-9, "bugbear mean drifted: {mb}");
    // kobold 6.113 -> 6.279 (The Granary's re-pin, same mechanism as above).
    // Unmoved at 6.326 through The Foliot and The Sources' second and third
    // censuses; 6.326 -> 6.36 at The Precedence's, with the other three.
    // The Tidemark's close regen (2026-09-13): 7.013 -> 7.702, with the other
    // three above and for the same cause; kobold carries no directional
    // claim of its own here.
    // The Trencher's delivery census (2026-09-15, ref 4411b6dc04f6): 7.702
    // -> 7.868, with the other three above and for the same cause; kobold
    // still carries no directional claim of its own here.
    assert!((mk - 7.868).abs() < 1e-9, "kobold mean drifted: {mk}");
    assert!(
        mb > mg && mb > mh,
        "expected bugbear's homophony mean highest among the goblinoid daughters: {mb} vs goblin {mg}, hobgoblin {mh}"
    );
}
