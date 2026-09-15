-- The pin-provenance report (spec §3): every SQL-expressible pinned
-- calibration constant, recomputed from the committed fixture and compared
-- to the value pinned in windows/lab/tests/suite/calibration.rs. Duplication is
-- deliberate — an independent second path from fixture to pin, written
-- against the raw CSV-backed views rather than the Rust MetricValue model.
-- When a pin re-pins in Rust (a re-baseline), update the literal here IN THE
-- SAME COMMIT — the golden-pins mismatch is the tripwire that catches a
-- forgotten half of a re-pin. (Catch-up 2026-07-16, regen 945f62b: this file
-- had silently missed every calibration.rs re-pin since its creation —
-- census-check was not being run at re-pin time. All literals below were
-- resynced to calibration.rs in the epoch-v4 re-pin commit.)
-- (Resync 2026-07-20, The Demesne / BIO-35 Stage 1 local regen on lefford:
-- the genesis-changing per-axis supply moved the census; all 16 drifted
-- literals below were re-synced to calibration.rs in this same commit.)
-- (Resync 2026-07-21, The Living Community epoch (history-first placement)
-- regen on lefford (0063): history-first placement re-placed every world,
-- moving the census again; all drifted literals below were re-synced to
-- calibration.rs in this same commit. Two notable movements: kobold
-- present-rows RISE sharply (123 -> 772 — history-first placement seats
-- kobolds in far MORE worlds, opposite the Demesne trend) and the mean
-- name-collision-rate RISES (0.064 -> 0.179 — reversing the prior regen's
-- name-dedup improvement). Two structural null-control invariants that used
-- to be exact zero (cult-form TVD, pantheon-size mean-diff) are now tiny
-- nonzero measurements: history-first placement is path-dependent, so the
-- goblin-solo/goblin-twin-solo builds are no longer perfect clones on every
-- seed — still well inside the directional sampling bound, so this is a
-- re-pinned measurement, not a broken invariant.)
-- (Resync 2026-07-22, The Sundering (moving-sea epoch) regen on lefford
-- (0063): the moving-sea epoch re-placed every world again; all drifted
-- literals below were re-synced to calibration.rs in this same commit.)
-- (Resync 2026-07-27, The Vacancy regen on lefford at the merged SHA (0063):
-- the roster grew 16 -> 29 kinds and ANIMAL_PREY gained a real supply field.
-- Measured identically before and after main's x86-64-v2 codegen bump, so the
-- roster is the sole cause of every move below. Re-synced FROM calibration.rs,
-- which stays primary.)
-- (Resync 2026-07-26, The Tumult (predation epoch) regen on lefford (0063):
-- the deep-history bake now resolves conflict as predation — a community
-- covets a richer neighbour's site, wins the fight and seizes it — so the
-- surviving settlement roster differs on many seeds; all 13 drifted literals
-- below were re-synced to calibration.rs in this same commit. Two notable
-- movements: the mean name-collision-rate FALLS (0.183 -> 0.172, reversing
-- the last two regens' rise — predation prunes the roster rather than
-- displacing it, so fewer names are drawn per world), and the kobold mean
-- name length jumps far more than goblin's (12.69 -> 13.09 vs 13.38 ->
-- 13.41), the same reseating that INVERTED the directional claim in
-- kobold_flagships_are_less_coastal_than_goblin_flagships — a falsified
-- preregistered hypothesis, deliberately left failing for owner review
-- rather than flipped to match the data. RESOLVED 2026-07-26: that test is
-- RETIRED, not flipped — the shipped model predicts a ZERO difference on
-- that axis, since the bake is niche-blind end to end; the replacement
-- preregisters the re-selection rate itself against `threat_response` in
-- windows/lab/tests/suite/disposition_calibration.rs, which is a live-worldgen
-- battery with no census column and so has no second path here either.)
-- (Resync 2026-07-27, The Tithe (tribute epoch) regen on lefford at the
-- merged SHA (0063): a raid whose prize is MOBILE now resolves as
-- subordination rather than eviction, so the loser survives as a tribute-
-- paying vassal instead of being displaced. The mean surviving roster nearly
-- doubles (settlement-count 74.67 -> 147.375; seed 42, 203 -> 329 live), and
-- settlement placement is what most of these values measure; all 13 drifted
-- literals below were re-synced to calibration.rs in this same commit. One
-- movement runs against intuition and is recorded, not explained: the roster
-- nearly doubles while the mean name-collision-rate FALLS 0.1858 -> 0.1383,
-- reversing the "more names drawn, more reuse" expectation — while the
-- zero/nonzero split moves the other way (six more worlds show SOME
-- collision). No guarded claim moved: blind attribution still clears its 0.75
-- floor at 0.9142, and the mooned+spinning perfect-attribution invariant
-- never fired.)
-- (Resync 2026-08-02, The Contour (position-aware conflict, decision 0096):
-- census regen on lefford at the canonical commit 4c46b45e. Defensibility as
-- a second contest axis reshapes raid/settle outcomes on nearly every world,
-- reseating flagships and shifting which worlds hold a pantheon at all; 19
-- literals below were re-synced to calibration.rs's own re-pin in this same
-- commit. This file had also drifted from calibration.rs independently of
-- the census move (`make census-check` was not run at the prior re-pin), so
-- this resync also restores the tripwire's own invariant: the two paths must
-- move together.)
-- (Resync 2026-08-02, The Contour epoch v2: the `history/bake` stream label
-- was bumped to `history/bake/v2` (decision 0006 — an epoch suffix, never a
-- rename), which re-mints every draw the deep-history bake takes on top of
-- whatever position-aware conflict itself changed, so every world moves a
-- second time. Census regen on lefford at commit c55005ed/488de111, 0063.
-- Every literal below that changed with this regen is re-synced to
-- calibration.rs's own re-pin in the same commit. The two null-control TVD/
-- SMD structural rows (cult-form, pantheon-size, name-length) that stopped
-- being exact zeroes under The Living Community remain tiny nonzero
-- measurements, still comfortably inside the sampling bound.)
-- (Resync 2026-08-04, The Generalist: human joins the roster as a sixth
-- settlement competitor (census regen on lefford at 02172e96, 0063/0079), so
-- every world's settlement contest is decided among six competitors rather
-- than five. All drifted literals below were re-synced to calibration.rs's
-- own re-pin in the same commit — see
-- .superpowers/sdd/2026-08-03-the-generalist/task-7b-report.md for the full
-- table and the claim-by-claim verification. No guarded claim moved.)
-- (Resync 2026-08-09, The Range: two kinds gained declared biome ranges
-- (census regen on the canonical box, 0063/0079), so a settling people's
-- range now constrains which sites it may found a settlement on. The
-- clearest signature: goblin's flagship, present on every one of the 1000
-- census seeds since The Delvers, now fails to place at all on TWO of them.
-- All drifted literals below were re-synced to calibration.rs's own re-pin in
-- the same commit. No guarded claim moved.)
-- (Resync 2026-08-10, The Radiation (C2d): six new settling peoples — the six
-- elves — take the settling roster from nine to fifteen (census regen on
-- lefford at 07117d05, goldens 6df8935c, 0063/0079). EIGHTEEN literals below
-- drifted, the most this file has ever resynced in one pass, and every one of
-- them is downstream of where peoples settle: the 194 shared columns split
-- 114 unmoved / 80 moved, and the unmoved 114 are exactly the substrate
-- upstream of the settlement contest (all astronomy, all tectonics, all
-- per-kind biology). The clearest signature: The Range's TWO worlds where no
-- goblin flagship placed at all now place one again, so four separate
-- present-row counts here return to 1000. All re-synced to calibration.rs's
-- own re-pin in the same commit; calibration.rs stays primary.
--
-- ONE GUARDED CLAIM MOVED IN A WAY WORTH READING, and this file is where a
-- reader is most likely to meet it as a bare number: `transparency_max` comes
-- off 1.0 for the FIRST time (-> 0.97906977) while `transparency_min` RISES
-- (0.165 -> 0.301). Both tails moved inward, so the span narrows 19%. That is
-- an averaging artifact of a 30% larger settlement count, not the uniformity
-- defect the row guards returning — observed per-world stdev ratio 0.880
-- against the predicted sqrt(186.7/243.6) = 0.875, and sub-0.60 MASS grew
-- 126 -> 190 worlds while the high tail collapsed 139 -> 29. The full
-- diagnosis lives at calibration.rs::name_transparency_is_measured_and_pinned;
-- do not re-read the risen floor here without it.)
-- (Resync 2026-08-17, The Underworld (chamber epoch): the census refresh at
-- 223e7d57 (goldens committed on lefford as 8df714ed, 0063/0079) moved 76 of
-- 224 metric x pin-set distributions with the SCHEMA UNCHANGED — a pure value
-- refresh, so every moved column is directly comparable to its predecessor.
-- FOURTEEN literals below drifted, all re-synced to calibration.rs's own
-- re-pin in the same commit; calibration.rs stays primary. Every movement is
-- downstream of RE-PLACEMENT — the same settlement mechanisms running over a
-- world whose water table and chamber conditions moved under them — which is
-- why naming and religion literals with no causal link to the underworld move
-- alongside the flagship counts: the path runs through *which settlements
-- survive to be named*. No guarded claim moved. Two watched conditionals were
-- re-read and NEITHER fired: `transparency_min` fell rather than climbing
-- toward the mean (0.3 -> 0.29714286) while `transparency_max` rose
-- (0.97790055 -> 0.98360656), so both tails moved OUTWARD and The Radiation's
-- inward-narrowing note does not extend; and the pop-weighted-abs-latitude
-- margin widened rather than narrowing a fifth time (see
-- gathering_calibration.rs).
-- (Resync 2026-08-19, The Burr: a language epoch (`ROOT_EPOCH v4`, census
-- committed as 635d116d) redraws every generated name and reseeds the
-- phonology cascades that feed it. EIGHT literals below drifted — the
-- language/naming pins (name-collision-rate, name-length, name-syllables,
-- name-transparency's mean/floor/ceiling, and the census-of-the-meeting
-- name-length SMD) — all re-synced to calibration.rs's own re-pin in the
-- same commit; calibration.rs stays primary. No non-language pin moved and
-- no guarded claim moved: `transparency_min` RISES (0.29714286 -> 0.3) while
-- `transparency_max` FALLS further off 1.0 (0.98360656 -> 0.97120419), so
-- both tails moved inward this time, the opposite pairing from The
-- Radiation's and The Underworld's; the diagnosis at
-- calibration.rs::name_transparency_is_measured_and_pinned covers it.)
-- (Resync 2026-09-13, The Trencher: the post-merge census at 06055072d639
-- (goldens committed on lefford as 0865b31bb, 0063/0079) rewrote all 1,000
-- census rows and re-authored all eight Gnomon injection arms at the same
-- ref. NINETEEN rows below drifted — 38 literals, since each row writes its
-- pinned integer twice (once for the report column, once for the `ok`
-- verdict) — and all were re-synced to calibration.rs's own re-pin in the
-- same commit; calibration.rs stays primary. The moved rows are: the
-- frozen-sky triple (locked-eternal 151 -> 153, locked-ambient 41 -> 39,
-- spinning-eternal 14 -> 12), the flagship split (coastal 182 -> 194, inland
-- 817 -> 805, still summing to 999), blind attribution (correct 871 -> 872,
-- total 982 -> 983), the collision mean, both name-length arms (goblin mean,
-- kobold mean AND kobold present 982 -> 983), both name-syllable arms (same
-- shape), the kobold epithet split (false 982 -> 983, absent 18 -> 17), and
-- all four transparency rows (mean, min 0.23809524 -> 0.34065934, max
-- 0.96061269 -> 0.96949891).
--
-- SUPERSEDED 2026-09-15, and the resync above is kept as history rather than
-- rewritten. campaign/the-tidemark landed its own census delivery on main,
-- which moved these rows BACK: total 983 -> 982, kobold absent 17 -> 18, and
-- the three sibling present-row counts with them. The Trencher's absorb of
-- that main took calibration.rs's values (main's, matching main's committed
-- census) and initially left this file on the branch's own 2026-09-13
-- numbers, so the two sides of the tripwire disagreed and `make census-check`
-- refused the merge commit. Exactly what it is for.
--
-- Only the SQL LITERALS were moved. The prose above still says "982 -> 983"
-- because that is what happened in September 13's resync and is true of it;
-- rewriting a historical description to match today's number would destroy
-- the record the comment exists to keep. When reading this file, take the
-- LITERALS as current and the COMMENTS as dated.

-- THE BOTH-COPIES HAZARD WAS ASSERTED, NOT HOPED FOR. A row that moved only
-- its `ok` half would print the OLD number and still verdict green, which is
-- the failure this file's shape invites. The resync required exactly two
-- occurrences of each old literal on its line and refused otherwise, so a
-- half-moved row could not have been written.
--
-- AND THIS FILE EARNED ITS KEEP AGAIN, differently from The Precedence: it
-- was run BEFORE the edit as an independent second opinion on a softened
-- sweep taken through the Rust model. All 19 rows it reddened, and every
-- value it computed, matched the sweep exactly — two paths from the same CSV,
-- one through DuckDB over the raw text and one through `MetricValue`,
-- agreeing to ~1e-15. A green census-check remains NECESSARY AND NOT
-- SUFFICIENT: four of this refresh's twelve reddened batteries are invisible
-- here, exactly as the note below says — homophony over `branches-family`,
-- pop-weighted-abs-latitude, the anomaly-injection recall witness, and the
-- `evaluable_columns` surface count.)
--
-- (Resync 2026-08-28, The Precedence: the census refresh at 27a2da724760
-- (goldens committed on lefford as 32fa5fb73, 0063/0079) moved LANGUAGE AND
-- NAMING columns only — nothing the campaign itself touched. FIVE literals
-- below drifted: the mean name-collision-rate, both name-length means, the
-- name-transparency mean, and the census-of-the-meeting name-length SMD; all
-- re-synced to calibration.rs's own re-pin in the same commit, and
-- calibration.rs stays primary. No count pin moved — zero/nonzero/absent
-- stays 0/1000/0, present stays 999/980/1000 — and no guarded claim moved:
-- `transparency_min` and `transparency_max` are BOTH unmoved at 0.28464419
-- and 0.98653199, so neither the risen-floor nor the ceiling-toward-1.0
-- watch fires, and the SMD keeps its sign at ~8x inside the ±0.2 bound.
-- THIS FILE EARNED ITS KEEP ON `kobold_len_mean`: the Rust name-length pin is
-- a two-arm loop with goblin first, so the failing run named goblin ONLY, and
-- the kobold half would have cost a second full suite to discover. Reading
-- both off the fixture in one duckdb pass cost nothing. Three more masked
-- pins — hobgoblin, bugbear and kobold homophony — sit in
-- branches_family_calibration.rs, which this file does not translate at all;
-- a green census-check is still NECESSARY AND NOT SUFFICIENT.)
--
-- ONE THING THIS FILE CANNOT SEE, worth stating where a reader meets these
-- pins: `census-check` covers only SQL-expressible pins over `the-census`. At
-- this refresh it caught 6 of the 10 reddened batteries; the other four
-- (homophony over `branches-family`, pop-weighted-abs-latitude, the
-- spinning-eternal half of the frozen-sky row, and the anomaly-injection
-- recall witness) are invisible to it. A green `census-check` is NECESSARY
-- AND NOT SUFFICIENT after a refresh — run the workspace suite too.)
--
-- Counts and exact structural zeroes compare with `computed = pinned`;
-- quantized means/SMDs compare with `abs(computed - pinned) < 1e-6` (the
-- fixture's floats passed `quantize`, 8 significant digits, at the
-- ledger-commit boundary — see CLAUDE.md's Determinism section).
--
-- NOT translated here (Rust-only; the source test is still the first path,
-- this file just doesn't add a second one for these):
--   * band_count_matches_the_known_function_of_rotation,
--     flagship_subsistence_matches_biome_and_coastal_columns,
--     pantheon_verticality_matches_stratification,
--     head_deity_is_eternal_exactly_when_tidally_locked,
--     kobold_structures_never_enslave_and_top_out_with_elders,
--     the_slave_rung_is_an_exact_function_of_rank_surplus_and_scale
--     — per-row structural invariants (day-length thresholds, the
--     biome+coastal -> subsistence mapping, a role-string top-rung check)
--     with no single re-pinned literal to duplicate; SQL would just restate
--     the same predicate the Rust loop already checks every commit, not add
--     an independent path to a MEASURED value.
--   * obliquity_range_is_wider_on_moonless_worlds
--     — a directional-only claim (a strict inequality between two computed
--     means), no exact literal pinned.
--     (kobold_flagships_are_less_coastal_than_goblin_flagships stood here
--     too until it was retired on 2026-07-26 — see the header note above.)
--   * phonotactic_validity_is_true_for_every_generated_name,
--     name_gloss_true_is_100_percent_row_by_row
--     — boolean invariants that hold 100% by construction (grammar,
--     name-gloss truthfulness); no drifting literal, and re-deriving "is
--     this name valid" needs the phonotactic machinery itself, not just the
--     fixture.
--     (epithet_honorific_is_true_for_goblin_and_false_for_kobold and
--     lexicon_is_regular_and_exposure_sound_for_both_species — since the F11
--     discharge split into lexicon_is_regular_for_both_species and
--     lexicon_is_exposure_sound_for_both_species — stood in this
--     list until 2026-07-28 on the stated ground that they "hold 100%/0% by
--     construction". That ground was FALSE, and this file's silence is how
--     it stayed false: the epithet column read 452 false and both
--     exposure-sound columns read 748 false on the first Wearing regen, and
--     nothing here could notice, because a pin nobody wrote is a pin nobody
--     can break. Both are now translated below as ordinary counted
--     literals, false counts included, and the epithet one additionally
--     pins the exact seeds of its two known exceptions. This is the
--     campaign's signature defect — a comment asserting a property the code
--     lacks — found in this very file.)
--   * census_fixture_matches_live_run — the `#[ignore]`d heavy live-rerun
--     guard, not a calibration constant.
--   * null_control_blind_attribution_is_at_chance's `picks_twin` — no longer
--     implied by `decided = 0` (The Living Community epoch re-pin made
--     `decided` a nonzero 64; see below). Still not translated here: the
--     tiered `pick_second` preference (lunar, then cyclic-share, then size)
--     that decides WHICH side a decided pair picks isn't reimplemented in
--     SQL, only the equality test that determines indistinguishable-vs-
--     decided; `picks_twin` stays a Rust-only pin.
--   * null_control_distributions_are_within_the_sampling_bound's directional
--     bounds (TVD < 0.15, |SMD| < 0.2) — sampling-theory margins, not
--     re-pinned measurements; only the file's exact STRUCTURAL zero pins are
--     translated below.

WITH agg AS (
  -- Single-pass conditional aggregation over "the-census" (1000 seeds).
  SELECT
    -- a_frozen_sky_never_heads_a_cyclic_pantheon.
    -- PER-PEOPLE readings (The Presiding, SKY-25): the world-level
    -- "belief-kind" column is retired — it recorded whichever people the
    -- component registry iterated first, which is a fact about a loop, not
    -- about a world. These count one reading per (seed, people) and are NOT
    -- comparable to the pre-2026-07-17 world-level literals.
    (count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-bugbear" = 'eternal')
     + count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-goblin" = 'eternal')
     + count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-hobgoblin" = 'eternal')
     + count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-kobold" = 'eternal'))
      AS locked_eternal,
    (count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-bugbear" = 'ambient')
     + count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-goblin" = 'ambient')
     + count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-hobgoblin" = 'ambient')
     + count(*) FILTER (WHERE "tidally-locked" = true AND "belief-kind-kobold" = 'ambient'))
      AS locked_ambient,
    (count(*) FILTER (WHERE "tidally-locked" = false AND "belief-kind-bugbear" = 'eternal')
     + count(*) FILTER (WHERE "tidally-locked" = false AND "belief-kind-goblin" = 'eternal')
     + count(*) FILTER (WHERE "tidally-locked" = false AND "belief-kind-hobgoblin" = 'eternal')
     + count(*) FILTER (WHERE "tidally-locked" = false AND "belief-kind-kobold" = 'eternal'))
      AS spinning_eternal_exceptions,
    -- goblin_flagship_coastal_split_is_pinned
    count(*) FILTER (WHERE "flagship-coastal" = true) AS flagship_coastal,
    count(*) FILTER (WHERE "flagship-coastal" = false) AS flagship_inland,
    -- goblin_heads_are_always_solar_and_mooned_kobold_heads_always_lunar
    -- (the moonless-split calibration row; the "always solar/lunar"
    -- invariants above it have no separate literal to duplicate)
    count(*) FILTER (
      WHERE refusal IS NULL AND "head-deity-domain-kobold" IS NOT NULL
        AND "tidally-locked" = false AND "moons-admitted" = '0'
        AND "head-deity-domain-kobold" = 'solar'
    ) AS moonless_solar,
    count(*) FILTER (
      WHERE refusal IS NULL AND "head-deity-domain-kobold" IS NOT NULL
        AND "tidally-locked" = false AND "moons-admitted" = '0'
        AND "head-deity-domain-kobold" = 'lunar'
    ) AS moonless_lunar,
    -- blind_attribution_beats_chance_decisively
    count(*) FILTER (WHERE "blind-attribution-correct" = true) AS blind_correct,
    count(*) FILTER (WHERE "blind-attribution-correct" IS NOT NULL) AS blind_total,
    -- the mooned+spinning "correct_mooned == total_mooned" perfect-
    -- attribution claim, recast as a mismatch count (pinned 0): among mooned,
    -- spinning pairs, no incorrect attribution.
    count(*) FILTER (
      WHERE "blind-attribution-correct" = false AND "moons-admitted" <> '0'
        AND "tidally-locked" = false
    ) AS mooned_spinning_mismatches,
    -- name_collision_rate_is_measured_and_pinned
    count(*) FILTER (WHERE "name-collision-rate" = 0.0) AS collision_zero,
    count(*) FILTER (WHERE "name-collision-rate" > 0.0) AS collision_nonzero,
    count(*) FILTER (WHERE "name-collision-rate" IS NULL) AS collision_absent,
    avg("name-collision-rate") AS collision_mean,
    -- name_length_distributions_are_measured_and_pinned
    count(*) FILTER (WHERE "name-length-goblin" IS NOT NULL) AS goblin_len_present,
    avg("name-length-goblin") AS goblin_len_mean,
    count(*) FILTER (WHERE "name-length-kobold" IS NOT NULL) AS kobold_len_present,
    avg("name-length-kobold") AS kobold_len_mean,
    -- RESTORED at the F11 discharge, 2026-07-30. These eight aggregates were
    -- commented out at The Wearing's close because the columns did not exist
    -- in the census committed at that merge — DuckDB failed to bind them and
    -- took the whole pin file down with it. The columns exist now (the regen
    -- landed separately, at 9855048d and then 4cd19ff9), so they bind, and
    -- their matching `checks` rows are restored in the same commit. That
    -- pairing is not optional: an aggregate nothing reads computes a value
    -- nobody checks, which is how they came to be deleted from `checks` in
    -- the first place.
    -- name_syllable_distributions_are_measured_and_pinned (The Wearing, new)
    count(*) FILTER (WHERE "name-syllables-goblin" IS NOT NULL) AS goblin_syl_present,
    avg("name-syllables-goblin") AS goblin_syl_mean,
    count(*) FILTER (WHERE "name-syllables-kobold" IS NOT NULL) AS kobold_syl_present,
    avg("name-syllables-kobold") AS kobold_syl_mean,
    -- name_transparency_is_measured_and_pinned (The Wearing, new). The min and
    -- max are pinned ALONGSIDE the mean, exactly as the deferred note asked:
    -- the SPREAD is the finding. A mean of 0.816 with every world reading
    -- 0.816 would be the same uniformity defect the campaign removed, wearing
    -- a different number, and only the min/max can tell the two apart.
    count(*) FILTER (WHERE "name-transparency" IS NOT NULL) AS transparency_present,
    avg("name-transparency") AS transparency_mean,
    min("name-transparency") AS transparency_min,
    max("name-transparency") AS transparency_max,
    -- goblin_hue_depth_exceeds_kobold_hue_depth (a structural constant, so
    -- its mean over present rows equals the per-row pinned value exactly)
    avg("hue-depth-goblin") FILTER (
      WHERE "hue-depth-goblin" IS NOT NULL AND "hue-depth-kobold" IS NOT NULL
    ) AS goblin_hue_mean,
    avg("hue-depth-kobold") FILTER (
      WHERE "hue-depth-goblin" IS NOT NULL AND "hue-depth-kobold" IS NOT NULL
    ) AS kobold_hue_mean,
    -- epithet_honorific_is_true_for_goblin_and_false_for_kobold (The
    -- Wearing Task 11d, newly translated — see the header note: these
    -- columns are no longer the 100%/0%-by-construction booleans this file
    -- previously declined to duplicate).
    count(*) FILTER (WHERE "epithet-honorific-goblin" = true) AS epithet_goblin_true,
    count(*) FILTER (WHERE "epithet-honorific-goblin" = false) AS epithet_goblin_false,
    count(*) FILTER (WHERE "epithet-honorific-goblin" IS NULL) AS epithet_goblin_absent,
    -- The two detector-blind seeds, pinned by their min and max: with the
    -- false COUNT pinned at 2, min and max together identify the set
    -- exactly, so a different pair of worlds cannot pass by arithmetic.
    min(seed) FILTER (WHERE "epithet-honorific-goblin" = false) AS epithet_goblin_false_lo,
    max(seed) FILTER (WHERE "epithet-honorific-goblin" = false) AS epithet_goblin_false_hi,
    count(*) FILTER (WHERE "epithet-honorific-kobold" = false) AS epithet_kobold_false,
    count(*) FILTER (WHERE "epithet-honorific-kobold" = true) AS epithet_kobold_true,
    count(*) FILTER (WHERE "epithet-honorific-kobold" IS NULL) AS epithet_kobold_absent,
    -- lexicon_is_exposure_sound_for_both_species (The Wearing Task 11d,
    -- newly translated for the same reason; the Rust row was split in two at
    -- the F11 discharge and this is the half that owns the soundness claim).
    -- The false counts are pinned alongside the true counts deliberately: the
    -- first regen read 748 false on both species for eleven days with nothing
    -- in this file able to notice — and the F11 discharge found them false
    -- again, from a different cause, which is exactly the recurrence this
    -- pin exists to make loud. See the note on the check rows below.
    count(*) FILTER (WHERE "exposure-sound-goblin" = true) AS exposure_goblin_true,
    count(*) FILTER (WHERE "exposure-sound-goblin" = false) AS exposure_goblin_false,
    count(*) FILTER (WHERE "exposure-sound-kobold" = true) AS exposure_kobold_true,
    count(*) FILTER (WHERE "exposure-sound-kobold" = false) AS exposure_kobold_false,
    -- fixture size sanity (implicit in several "present + absent == 1000"
    -- row-count assertions across this file)
    count(*) AS row_count
  FROM "the-census"
),
meeting_pairs AS (
  -- Per-seed (goblin-solo, goblin-twin-solo) signature pairs from
  -- "census-of-the-meeting" — the same three columns
  -- `collect_sig`/`pick_second` compare in null_control_blind_attribution_
  -- is_at_chance, joined on seed instead of a Rust BTreeMap.
  SELECT
    (gs.domain = 'lunar') AS gs_lunar, (ts.domain = 'lunar') AS ts_lunar,
    gs.cyclic AS gs_cyclic, ts.cyclic AS ts_cyclic,
    gs.size AS gs_size, ts.size AS ts_size
  FROM (
    SELECT seed, "head-deity-domain-goblin" AS domain,
           "pantheon-cyclic-share-goblin" AS cyclic,
           "pantheon-size-goblin" AS size
    FROM "census-of-the-meeting"
    WHERE pin_set = 'goblin-solo'
      AND "head-deity-domain-goblin" IS NOT NULL
      AND "pantheon-cyclic-share-goblin" IS NOT NULL
      AND "pantheon-size-goblin" IS NOT NULL
  ) AS gs
  JOIN (
    SELECT seed, "head-deity-domain-goblin-twin" AS domain,
           "pantheon-cyclic-share-goblin-twin" AS cyclic,
           "pantheon-size-goblin-twin" AS size
    FROM "census-of-the-meeting"
    WHERE pin_set = 'goblin-twin-solo'
      AND "head-deity-domain-goblin-twin" IS NOT NULL
      AND "pantheon-cyclic-share-goblin-twin" IS NOT NULL
      AND "pantheon-size-goblin-twin" IS NOT NULL
  ) AS ts USING (seed)
),
meeting_agg AS (
  -- A pair is "indistinguishable" (pick_second returns None) exactly when
  -- its lunar-domain status, cyclic-share, and size all agree — the same
  -- condition the three `if`/`match` tiers in `pick_second` fall through on.
  SELECT
    count(*) AS total_pairs,
    count(*) FILTER (
      WHERE gs_lunar = ts_lunar AND gs_cyclic = ts_cyclic AND gs_size = ts_size
    ) AS indistinguishable
  FROM meeting_pairs
),
head_domain_diff AS (
  -- null_control_distributions_are_within_the_sampling_bound's exact
  -- head-domain TVD = 0 pin, recast as a per-category count-diff sum (0 iff
  -- TVD = 0, since both pin sets have equal size).
  SELECT coalesce(sum(abs(coalesce(a.n, 0) - coalesce(b.n, 0))), 0) AS diff
  FROM (
    SELECT "head-deity-domain-goblin" AS cat, count(*) AS n
    FROM "census-of-the-meeting"
    WHERE pin_set = 'goblin-solo' AND "head-deity-domain-goblin" IS NOT NULL
    GROUP BY 1
  ) a
  FULL OUTER JOIN (
    SELECT "head-deity-domain-goblin-twin" AS cat, count(*) AS n
    FROM "census-of-the-meeting"
    WHERE pin_set = 'goblin-twin-solo' AND "head-deity-domain-goblin-twin" IS NOT NULL
    GROUP BY 1
  ) b ON a.cat = b.cat
),
cult_form_diff AS (
  -- Same treatment for the exact cult-form TVD = 0 pin.
  SELECT coalesce(sum(abs(coalesce(a.n, 0) - coalesce(b.n, 0))), 0) AS diff
  FROM (
    SELECT "cult-form-goblin" AS cat, count(*) AS n
    FROM "census-of-the-meeting"
    WHERE pin_set = 'goblin-solo' AND "cult-form-goblin" IS NOT NULL
    GROUP BY 1
  ) a
  FULL OUTER JOIN (
    SELECT "cult-form-goblin-twin" AS cat, count(*) AS n
    FROM "census-of-the-meeting"
    WHERE pin_set = 'goblin-twin-solo' AND "cult-form-goblin-twin" IS NOT NULL
    GROUP BY 1
  ) b ON a.cat = b.cat
),
pantheon_size_stats AS (
  -- The exact pantheon-size SMD = 0 pin, recast as a mean-difference proxy:
  -- SMD's numerator is the mean gap, and a nonzero pooled SD (true here,
  -- pantheon size varies) makes mean-diff = 0 iff SMD = 0.
  SELECT
    (SELECT avg("pantheon-size-goblin") FROM "census-of-the-meeting"
       WHERE pin_set = 'goblin-solo') AS mean_a,
    (SELECT avg("pantheon-size-goblin-twin") FROM "census-of-the-meeting"
       WHERE pin_set = 'goblin-twin-solo') AS mean_b
),
namelen_stats AS (
  -- null_control_name_length_smd_is_pinned's full standardized-mean-
  -- difference recomputation (the one MEETING pin that is a genuine
  -- nonzero measurement, not a structural zero): pooled population SD
  -- across both solo builds, matching `std_mean_diff`'s `/n` (not
  -- Bessel-corrected) variance.
  SELECT
    (SELECT avg("name-length-goblin") FROM "census-of-the-meeting"
       WHERE pin_set = 'goblin-solo') AS mean_a,
    (SELECT avg("name-length-goblin-twin") FROM "census-of-the-meeting"
       WHERE pin_set = 'goblin-twin-solo') AS mean_b,
    (SELECT var_pop("name-length-goblin") FROM "census-of-the-meeting"
       WHERE pin_set = 'goblin-solo') AS var_a,
    (SELECT var_pop("name-length-goblin-twin") FROM "census-of-the-meeting"
       WHERE pin_set = 'goblin-twin-solo') AS var_b
),
checks AS (
  -- The Generalist resync, 0063/0079: 150 -> 148.
  -- The Tolerance resync, 0063/0079: 148 -> 151.
  -- The Delvers resync (C2c), 0063/0079: 151 -> 152.
  -- The Range resync, 0063/0079: 152 -> 151.
  SELECT 'locked-eternal per-people head count (calibration.rs::a_frozen_sky_never_heads_a_cyclic_pantheon)' AS pin,
  -- The Underworld resync, 0063/0079: 151 -> 152.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 149 -> 150.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 147 -> 145.
         CAST(locked_eternal AS DOUBLE) AS computed, 145.0 AS pinned, locked_eternal = 145 AS ok FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 41 -> 40.
  -- The Contour epoch v2 resync, 0063: 39 -> 40.
  -- The Tolerance resync, 0063/0079: 40 -> 41.
  -- The Delvers resync (C2c), 0063/0079: 41 -> 40.
  -- The Range resync, 0063/0079: 40 -> 41.
  SELECT 'locked-ambient per-people head count (calibration.rs::a_frozen_sky_never_heads_a_cyclic_pantheon)',
  -- The Underworld resync, 0063/0079: 41 -> 40.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 43 -> 42.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 45 -> 47.
         CAST(locked_ambient AS DOUBLE), 47.0, locked_ambient = 47 FROM agg
  UNION ALL
  -- The Generalist resync, 0063/0079: 11 -> 9.
  -- The Tolerance's and the Delvers' resyncs together, 0063/0079: 9 -> 10.
  -- The Range resync, 0063/0079: 10 -> 9.
  SELECT 'spinning-yet-eternal per-people head count (calibration.rs::a_frozen_sky_never_heads_a_cyclic_pantheon)',
  -- The Underworld resync, 0063/0079: 12 -> 10.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 12 -> 10.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 18 -> 20.
         CAST(spinning_eternal_exceptions AS DOUBLE), 20.0, spinning_eternal_exceptions = 20 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 536 -> 535.
  -- The Tumult (predation) re-pin, 0063: 535 -> 531.
  -- The Tithe (tribute) re-pin, 0063: 552 -> 556.
  -- The Contour epoch v2 resync, 0063: 548 -> 554.
  -- The Generalist resync, 0063/0079: 554 -> 559.
  -- The Tolerance resync, 0063/0079: 559 -> 565 (565 + 204 = 769, goblin's
  -- re-pinned present-row count).
  -- The Delvers resync (C2c), 0063/0079: 217 -> 208 (208 + 792 = 1000; the
  -- one world that reported neither flag now reports one).
  -- The Range resync, 0063/0079: 208 -> 217 (217 + 781 + 2 absent = 1000; a
  -- declared biome range now blocks a goblin flagship from placing on two
  -- worlds — see calibration.rs's own re-pin comment for the derivation).
  SELECT 'goblin flagship coastal count (calibration.rs::goblin_flagship_coastal_split_is_pinned)',
  -- The Underworld resync, 0063/0079: 189 -> 181.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): 190 -> 189.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): 189 -> 190, reverting exactly
  -- to the prior regen's figure.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 190 -> 183.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 189 -> 166.
         CAST(flagship_coastal AS DOUBLE), 166.0, flagship_coastal = 166 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 235 -> 234.
  -- The Tumult (predation) re-pin, 0063: 234 -> 238.
  -- The Tithe (tribute) re-pin, 0063: 214 -> 211.
  -- The Contour epoch v2 resync, 0063: 218 -> 214.
  -- The Generalist resync, 0063/0079: 214 -> 207.
  -- The Tolerance resync, 0063/0079: 207 -> 204.
  -- The Delvers resync (C2c), 0063/0079: 782 -> 792.
  -- The Range resync, 0063/0079: 792 -> 781.
  SELECT 'goblin flagship inland count (calibration.rs::goblin_flagship_coastal_split_is_pinned)',
  -- The Underworld resync, 0063/0079: 811 -> 819.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): 809 -> 810.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): 810 -> 809, reverting exactly
  -- to the prior regen's figure.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 809 -> 817; coastal+inland
  -- sums to 1000 again, the absent world having recovered.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 810 -> 833.
         CAST(flagship_inland AS DOUBLE), 833.0, flagship_inland = 833 FROM agg
  UNION ALL
  -- The Tithe (tribute) re-pin, 0063: 33 -> 34.
  -- The Contour epoch v2 resync, 0063: 34 -> 33.
  -- The Generalist resync, 0063/0079: unchanged at 33.
  -- The Tolerance resync, 0063/0079: 33 -> 32.
  -- An undocumented movement between the Tolerance resync (32) and the
  -- Delvers resync (recovered here as 55, matching the pin this replaces)
  -- is not re-derived; the Delvers resync itself left solar unmoved (see
  -- the moonless-lunar row below).
  -- The Range resync, 0063/0079: 55 -> 56.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 73 -> 75.
  SELECT 'moonless-solar kobold head count (calibration.rs::goblin_heads_are_always_solar_and_mooned_kobold_heads_always_lunar)',
         CAST(moonless_solar AS DOUBLE), 75.0, moonless_solar = 75 FROM agg
  UNION ALL
  -- The Tithe (tribute) re-pin, 0063: 61 -> 59.
  -- The Contour epoch v2 resync, 0063: 60 -> 62.
  -- The Generalist resync, 0063/0079: 62 -> 61.
  -- The Tolerance resync, 0063/0079: 61 -> 64.
  -- The Delvers resync (C2c), 0063/0079: 85 -> 83; solar unmoved at 55.
  -- The Range resync, 0063/0079: unmoved at 83; solar moves 55 -> 56.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 71 -> 69.
  SELECT 'moonless-lunar kobold head count (calibration.rs::goblin_heads_are_always_solar_and_mooned_kobold_heads_always_lunar)',
         CAST(moonless_lunar AS DOUBLE), 69.0, moonless_lunar = 69 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 703 -> 700.
  -- The Tumult (predation) re-pin, 0063: 700 -> 702 (the 768-row pool is
  -- unchanged, so accuracy rises 0.911 -> 0.914).
  -- The Tithe (tribute) re-pin, 0063: 695 -> 693 (accuracy 0.9157 -> 0.9142).
  -- The Contour epoch v2 resync, 0063: 694 -> 697.
  -- The Generalist resync, 0063/0079: 697 -> 693 (accuracy 0.9135 ->
  -- 0.9130434782608696, still decisively above the 0.75 floor).
  -- The Tolerance resync, 0063/0079: 693 -> 701 (accuracy 0.9130434782608696
  -- -> 0.9127604166666666, still decisively above the 0.75 floor).
  -- The Delvers resync (C2c), 0063/0079: 881 -> 883 (accuracy 0.9063786008230452
  -- -> 0.9121900826446281, still decisively above the 0.75 floor).
  -- The Range resync, 0063/0079: 883 -> 879 (accuracy 0.9121900826446281 ->
  -- 0.9071207430340558, still decisively above the 0.75 floor).
  SELECT 'blind-attribution correct count (calibration.rs::blind_attribution_beats_chance_decisively)',
  -- The Underworld resync, 0063/0079: 890 -> 888 (total unmoved at 982).
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 889 -> 888.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 872 -> 873 (total 982 -> 984).
         CAST(blind_correct AS DOUBLE), 873.0, blind_correct = 873 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 771 -> 768.
  -- The Tithe (tribute) re-pin, 0063: 759 -> 758.
  -- The Contour epoch v2 resync, 0063: 761 -> 763.
  -- The Generalist resync, 0063/0079: 763 -> 759.
  -- The Tolerance resync, 0063/0079: 759 -> 768.
  -- The Delvers resync (C2c), 0063/0079: 972 -> 968.
  -- The Range resync, 0063/0079: 968 -> 969.
  SELECT 'blind-attribution total count (calibration.rs::blind_attribution_beats_chance_decisively)',
         CAST(blind_total AS DOUBLE), 984.0, blind_total = 984 FROM agg
  UNION ALL
  SELECT 'mooned+spinning blind-attribution mismatches (calibration.rs::blind_attribution_beats_chance_decisively, correct_mooned == total_mooned)',
         CAST(mooned_spinning_mismatches AS DOUBLE), 0.0, mooned_spinning_mismatches = 0 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 50 -> 48.
  -- The Tumult (predation) re-pin, 0063: 48 -> 43.
  -- The Tithe (tribute) re-pin, 0063: 39 -> 33.
  -- The Toponym (name-gloss epoch), 0063: 33 -> 43.
  -- F11 discharge re-pin, 2026-07-30 (rows.csv at 4cd19ff9): 43 -> 1. See the
  -- decision-0024 note at calibration.rs::name_collision_rate_is_measured_and_
  -- pinned: this rise is SANCTIONED and is not to be bought back with entropy.
  -- The Witness (cascade/v2 epoch), 0063: 2 -> 3. Every cascade in every
  -- world reseeded when `draw_rule` stopped offering rules the phonology
  -- cannot host, so every generated name moved; one more world lands on a
  -- zero collision rate and one fewer on a nonzero one. The absent count is
  -- unmoved, and 2+768 = 3+767, so the partition is intact.
  -- The Contour epoch v2 resync, 0063: 3 -> 4.
  -- The Generalist resync, 0063/0079: 4 -> 3.
  -- The Tolerance resync, 0063/0079: 3 -> 1.
  -- The Delvers resync (C2c), 0063/0079: 1 -> 0. The column is now EMPTY --
  -- every censused world draws at least one duplicate name. Sanctioned, not a
  -- defect: see the decision-0024 note above before touching a template weight.
  -- The Range resync, 0063/0079: 0 -> 1. Reopens by exactly one world, not a
  -- reversal of the Delvers reading.
  SELECT 'zero-collision world count (calibration.rs::name_collision_rate_is_measured_and_pinned)',
         CAST(collision_zero AS DOUBLE), 0.0, collision_zero = 0 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 723 -> 722.
  -- The Tumult (predation) re-pin, 0063: 722 -> 727.
  -- The Tithe (tribute) re-pin, 0063: 731 -> 737.
  -- The Toponym (name-gloss epoch), 0063: 737 -> 727.
  -- F11 discharge re-pin, 2026-07-30: 727 -> 769; the absent set is unmoved.
  -- The Witness (cascade/v2 epoch), 0063: 768 -> 767. The paired half of the
  -- zero-collision row above; the absent set is unmoved.
  -- The Contour epoch v2 resync, 0063: 767 -> 766.
  -- The Generalist resync, 0063/0079: 766 -> 767.
  -- The Tolerance resync, 0063/0079: 767 -> 769; the absent set is unmoved at
  -- 230 (1 + 769 + 230 = 1000).
  -- The Delvers resync (C2c), 0063/0079: 999 -> 1000; absent unmoved at 0
  -- (0 + 1000 + 0 = 1000).
  -- The Range resync, 0063/0079: 1000 -> 999; absent unmoved at 0
  -- (1 + 999 + 0 = 1000).
  SELECT 'nonzero-collision world count (calibration.rs::name_collision_rate_is_measured_and_pinned)',
         CAST(collision_nonzero AS DOUBLE), 1000.0, collision_nonzero = 1000 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 227 -> 230.
  SELECT 'absent name-collision-rate count (calibration.rs::name_collision_rate_is_measured_and_pinned)',
         CAST(collision_absent AS DOUBLE), 0.0, collision_absent = 0 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 0.178_726_790_236_740_12 ->
  -- 0.183_235_100_516_883.
  -- The Tumult (predation) re-pin, 0063: 0.183_235_100_516_883 ->
  -- 0.185_804_141_557_143 (predation prunes the roster, so fewer names
  -- are drawn per world and the rate FALLS).
  -- The Tithe (tribute) re-pin, 0063: 0.185_804_141_557_143 ->
  -- 0.126_857_511_090_779 — the roster nearly doubles yet the rate FALLS,
  -- recorded as measured, not explained (see the header note).
  -- F11 discharge re-pin, 2026-07-30: 0.126_857_511_090_779 ->
  -- 0.564_509_597_998_702. Two forces, neither a defect: the name space
  -- narrowed (mean name length fell sharply, below) while the roster of things
  -- to name kept growing. Sanctioned by decision 0024 — read it before
  -- treating this as something to fix.
  -- The Witness (cascade/v2 epoch), 0063: 0.564_509_597_998_702 ->
  -- 0.567_057_788_528_571. Same cascade reseed as the zero/nonzero pins
  -- above.
  -- The Contour epoch v2 resync, 0063: 0.559_547_123_829_870 ->
  -- 0.560_567_825_485_714_4.
  -- The Tolerance resync, 0063/0079: 0.528_593_255_324_676 ->
  -- 0.535_421_983_528_571_5.
  -- The Delvers resync (C2c), 0063/0079: 0.520_350_036_836_000_2 ->
  -- 0.506_829_661_678_999_5.
  -- The Range resync, 0063/0079: 0.506_829_661_678_999_5 ->
  -- 0.510_906_343_952.
  SELECT 'mean name-collision-rate (calibration.rs::name_collision_rate_is_measured_and_pinned)',
  -- The Salt's close regen, 0063 (the mover is ce13bae0's compass concepts,
  -- not The Salt, which touches no language code): 0.560_567_825_485_714_4 ->
  -- 0.560_572_844_615_584_4.
  -- The Generalist resync, 0063/0079: 0.560_572_844_615_584_4 ->
  -- 0.528_593_255_324_676.
  -- The Underworld resync, 0063/0079: 0.50869314782 -> 0.507408222281.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d):
  -- 0.507408222281 -> 0.5081441944999995.
  -- The Escapement's re-pin ON THE MERGE PRODUCT (2026-08-25), discharging
  -- the pending re-pin above: chamber census against the merge of main into
  -- campaign/the-escapement (request req-7d4732b89de9, goldens on
  -- census/7d4732b89de9-20260825T143401Z). Mover is 3bc4fd871's
  -- Calendar::local_day day-fraction fix (NOT the WorldTime representation
  -- flip); see docs/audits/the-escapement-census-attribution.md. Against a
  -- newer main it moves the same three census table entries the campaign's
  -- earlier census moved. zero/nonzero/absent unmoved at 0/1000/0.
  -- 0.5081441944999995 -> 0.5081323953399994. Tolerance unchanged at 1e-6.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): zero/nonzero/absent unmoved at 0/1000/0.
  -- 0.5190331163569993 -> 0.5190630355569993. Resynced FROM calibration.rs,
  -- which stays primary.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): zero/nonzero/absent unmoved at
  -- 0/1000/0. 0.5190630355569993 -> 0.5190331163569993, reverting exactly
  -- to the prior regen's figure. Resynced FROM calibration.rs, which stays
  -- primary.
  -- The Precedence resync (2026-08-28, canonical census on lefford at
  -- 27a2da724760, goldens 32fa5fb73): zero/nonzero/absent unmoved at
  -- 0/1000/0. 0.5190331163569993 -> 0.5190307067169994. Resynced FROM
  -- calibration.rs, which stays primary.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 0.5190307067169994 ->
  -- 0.5181628625670006.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 0.5212664459200005 -> 0.5289878727599993. Resynced FROM
  -- calibration.rs, which stays primary.
         collision_mean, 0.5289878727599993, abs(collision_mean - 0.5289878727599993) < 1e-6 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 771 -> 769.
  -- The Tithe (tribute) re-pin, 0063: 766 -> 767.
  -- The Contour epoch v2 resync, 0063: 766 -> 768.
  -- The Generalist resync, 0063/0079: 768 -> 766.
  -- The Tolerance resync, 0063/0079: 766 -> 769.
  -- The Delvers resync (C2c), 0063/0079: 999 -> 1000; every world in the
  -- census now seats a goblin flagship.
  -- The Range resync, 0063/0079: 1000 -> 998; a declared biome range now
  -- blocks a goblin flagship from placing at all on two worlds.
  SELECT 'goblin name-length present-row count (calibration.rs::name_length_distributions_are_measured_and_pinned)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 999 -> 1000.
         CAST(goblin_len_present AS DOUBLE), 999.0, goblin_len_present = 999 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 13.461_308_710_376_134 ->
  -- 13.382_874_198_569_583.
  -- The Tumult (predation) re-pin, 0063: 13.382_874_198_569_583 ->
  -- 13.397_077_864_229_757.
  -- The Tithe (tribute) re-pin, 0063: 13.397_077_864_229_757 ->
  -- 13.665_297_457_235_99.
  -- F11 discharge re-pin, 2026-07-30: 13.665_297_457_235_99 ->
  -- 8.784_123_816_558_01. The present count holds at 767.
  -- The Witness (cascade/v2 epoch), 0063: 8.784_123_816_558_01 ->
  -- 8.639_595_029_986_95. Present count holds at 767.
  -- The Contour epoch v2 resync, 0063: 8.660_349_090_208_882 ->
  -- 8.688_230_827_083_34. Present count moves 766 -> 768.
  -- The Tolerance resync, 0063/0079: 8.657_123_104_960_824 ->
  -- 8.787_985_079_973_994. Still below the campaign's own <10-character claim
  -- (spec 7).
  -- The Delvers resync (C2c), 0063/0079: 8.541_942_812_712_72 ->
  -- 8.562_788_425_799_996. Still below the campaign's own <10-character claim
  -- (spec 7), by 1.44 characters.
  -- The Range resync, 0063/0079: 8.562_788_425_799_996 ->
  -- 8.494_760_944_989_975. Still below the campaign's own <10-character claim
  -- (spec 7), by 1.51 characters.
  SELECT 'mean goblin name length (calibration.rs::name_length_distributions_are_measured_and_pinned)',
  -- The Salt's close regen, 0063 (the mover is ce13bae0's compass concepts,
  -- not The Salt, which touches no language code): 8.688_230_827_083_34 ->
  -- 8.687_525_197_786_464.
  -- The Generalist resync, 0063/0079: 8.687_525_197_786_464 ->
  -- 8.657_123_104_960_824. Present count 768 -> 766.
  -- The Underworld resync, 0063/0079: 8.506600585 -> 8.515439092299996.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d):
  -- 8.515439092299996 -> 8.546439147599997.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): 8.522649181881878 -> 8.520497665465461.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): 8.520497665465461 ->
  -- 8.522649181881878, reverting exactly to the prior regen's figure.
  -- The Precedence resync (2026-08-28, canonical census on lefford at
  -- 27a2da724760, goldens 32fa5fb73): present unmoved at 999;
  -- 8.522649181881878 -> 8.522193159259256.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 8.522193159259256 ->
  -- 8.545224123300008.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 8.487414956156156 -> 8.506549823023025. Present unmoved
  -- at 999.
         goblin_len_mean, 8.506549823023025, abs(goblin_len_mean - 8.506549823023025) < 1e-6 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 772 -> 769.
  -- The Tithe (tribute) re-pin, 0063: 762 -> 760.
  -- The Contour epoch v2 resync, 0063: 763 -> 765.
  -- The Generalist resync, 0063/0079: 765 -> 762.
  -- The Tolerance resync, 0063/0079: 762 -> 769.
  -- The Delvers resync (C2c), 0063/0079: 972 -> 968.
  -- The Range resync, 0063/0079: 968 -> 969; a declared biome range now
  -- reaches one more world where kobold could not previously seat a
  -- flagship.
  SELECT 'kobold name-length present-row count (calibration.rs::name_length_distributions_are_measured_and_pinned)',
  -- Hygiene fix (2026-08-28, The Sources' third-census resync): the display
  -- literal here had drifted to a stale 982.0 while the boolean check beside
  -- it correctly compared against 980 (matching calibration.rs) — the
  -- comparison was never wrong, only the printed "pinned" value was. Both
  -- now read 980, which is unmoved by this regen.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 982 -> 984.
         CAST(kobold_len_present AS DOUBLE), 984.0, kobold_len_present = 984 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 12.748_786_009_455_962 ->
  -- 12.690_321_674_122_243.
  -- The Tumult (predation) re-pin, 0063: 12.690_321_674_122_243 ->
  -- 13.211_758_902_624_661 (kobold moves far more than goblin — the same
  -- reseating that inverts the coastal-rate ordering).
  -- The Tithe (tribute) re-pin, 0063: 13.211_758_902_624_661 ->
  -- 15.548_879_020_789_471 (kobold again moves far more than goblin).
  -- F11 discharge re-pin, 2026-07-30: 15.548_879_020_789_471 ->
  -- 7.403_195_966_315_787. Kobold moves nearly twice as far as goblin again.
  -- The Witness (cascade/v2 epoch), 0063: 7.403_195_966_315_787 ->
  -- 7.228_477_004_342_105. Present count holds at 760.
  -- The Contour epoch v2 resync, 0063: 7.219_848_265_006_563 ->
  -- 7.188_685_503_790_846. Present count moves 763 -> 765.
  -- The Tolerance resync, 0063/0079: 7.189_805_441_863_518 ->
  -- 7.236_424_583_355_002. Still below the campaign's own <10-character claim
  -- (spec 7).
  -- The Delvers resync (C2c), 0063/0079: 6.885_304_561_419_753 ->
  -- 6.869_846_921_177_682_5. Still below the campaign's own <10-character
  -- claim (spec 7), by 3.13 characters.
  -- The Range resync, 0063/0079: 6.869_846_921_177_682_5 ->
  -- 6.848_307_837_667_7. Still below the campaign's own <10-character claim
  -- (spec 7), by 3.15 characters.
  SELECT 'mean kobold name length (calibration.rs::name_length_distributions_are_measured_and_pinned)',
  -- The Salt's close regen, 0063 (the mover is ce13bae0's compass concepts,
  -- not The Salt, which touches no language code): 7.188_685_503_790_846 ->
  -- 7.188_604_358_823_526.
  -- The Generalist resync, 0063/0079: 7.188_604_358_823_526 ->
  -- 7.189_805_441_863_518 (essentially unmoved). Present count 765 -> 762.
  -- The Underworld resync, 0063/0079: 6.858963629124241 -> 6.854391970773933.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d):
  -- 6.854391970773933 -> 6.818936120061097.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): 6.864935456632652 -> 6.866580815408162.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): 6.866580815408162 ->
  -- 6.864935456632652, reverting exactly to the prior regen's figure.
  -- The Precedence resync (2026-08-28, canonical census on lefford at
  -- 27a2da724760, goldens 32fa5fb73): present unmoved at 980;
  -- 6.864935456632652 -> 6.864892034999999. This is the half of the
  -- name-length re-pin the Rust loop MASKS — goblin is its first arm — so it
  -- is exactly the kind of pin this second path exists to keep honest.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 6.864892034999999 ->
  -- 6.88983727642857.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 6.902671292464358 -> 6.913807049999993. Present 982 ->
  -- 984.
         kobold_len_mean, 6.913807049999993, abs(kobold_len_mean - 6.913807049999993) < 1e-6 FROM agg
  UNION ALL
  SELECT 'mean goblin hue-depth (calibration.rs::goblin_hue_depth_exceeds_kobold_hue_depth)',
         goblin_hue_mean, 4.0, abs(goblin_hue_mean - 4.0) < 1e-6 FROM agg
  UNION ALL
  SELECT 'mean kobold hue-depth (calibration.rs::goblin_hue_depth_exceeds_kobold_hue_depth)',
         kobold_hue_mean, 2.0, abs(kobold_hue_mean - 2.0) < 1e-6 FROM agg
  UNION ALL
  SELECT '"the-census" fixture row count (calibration.rs — implicit in several present+absent==1000 row-count assertions)',
         CAST(row_count AS DOUBLE), 1000.0, row_count = 1000 FROM agg
  UNION ALL
  -- RESTORED at the F11 discharge, 2026-07-30, re-derived through DuckDB
  -- against the committed rows.csv (4cd19ff9) and landed in the SAME commit as
  -- their Rust counterpart's re-pin. That pairing is the whole point of this
  -- tripwire: if the SQL and calibration.rs are re-pinned in separate commits,
  -- the one thing `make census-check` exists to catch — the two disagreeing —
  -- is exactly what slips through the gap.
  --
  -- The Wearing deferred these with literals (764/2/234 goblin, 762/0/238
  -- kobold, false seeds 386 and 976) measured against a census its close merge
  -- superseded, and explicitly declined to re-pin them to main's numbers on
  -- the grounds that a different wrong answer is not the answer. That call was
  -- right and is now discharged the way it asked to be: from the census that
  -- IS committed, not from either prior set.
  --
  -- The measured population turned over completely. Goblin reads 766 true / 1
  -- false / 233 absent; kobold 760 false / 0 true / 240 absent. Seeds 386 and
  -- 976 are no longer detector-blind at all — every belief of both worlds now
  -- detects its affix unaided — and the sole remaining false is seed 400,
  -- chased to a named cause before it was written down (see
  -- calibration.rs::HONORIFIC_DETECTOR_BLIND_SEEDS for the derivation).
  --
  -- With the false COUNT pinned at 1, min and max necessarily agree, and both
  -- are pinned anyway: the pair identifies the set exactly, so a different
  -- world cannot pass by arithmetic, and if the count ever rises the two pins
  -- diverge and say so.
  -- The Contour epoch v2 resync, 0063: 766 -> 768.
  -- The Generalist resync, 0063/0079: 768 -> 766.
  -- The Tolerance resync, 0063/0079: 766 -> 769.
  -- The Delvers resync (C2c), 0063/0079: 999 -> 1000; the false count stays
  -- 0, so the detector now reads true on every world in the census.
  -- The Range resync, 0063/0079: 1000 -> 998; the false count stays 0 (the
  -- two now-absent worlds hold no goblin pantheon to read a honorific from
  -- at all — see the epithet-honorific absent count row below).
  SELECT 'goblin epithet-honorific true count (calibration.rs::epithet_honorific_is_true_for_goblin_and_false_for_kobold)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 999 -> 1000. NOTE that
  -- this row's DISPLAY literal already read 1000.0 while its CONDITION read
  -- 999 — a half-resync from an earlier campaign that this refresh happens to
  -- reconcile rather than paper over. Both halves now read 1000.
         CAST(epithet_goblin_true AS DOUBLE), 998.0, epithet_goblin_true = 998 FROM agg
  UNION ALL
  SELECT 'goblin epithet-honorific false count — the diagnosed detector-blind world (calibration.rs::epithet_honorific_is_true_for_goblin_and_false_for_kobold)',
         CAST(epithet_goblin_false AS DOUBLE), 1.0, epithet_goblin_false = 1 FROM agg
  UNION ALL
  -- The Contour epoch v2 resync, 0063: 234 -> 232.
  -- The Generalist resync, 0063/0079: 232 -> 234.
  -- The Tolerance resync, 0063/0079: 234 -> 231.
  -- The Delvers resync (C2c), 0063/0079: 1 -> 0.
  -- The Range resync, 0063/0079: 0 -> 2 (the two worlds where a declared
  -- biome range now blocks a goblin flagship from placing at all).
  SELECT 'goblin epithet-honorific absent count (calibration.rs::epithet_honorific_is_true_for_goblin_and_false_for_kobold)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 1 -> 0; the one world The
  -- Granary left without a goblin flagship seats one again.
         CAST(epithet_goblin_absent AS DOUBLE), 1.0, epithet_goblin_absent = 1 FROM agg
  UNION ALL
  -- The two seed-identity pins that stood here (lowest/highest goblin
  -- epithet-honorific false seed, both 400) are DELETED, not re-pinned. The
  -- Watershed's sonority epoch took the blind-world count to zero, so
  -- `min`/`max` over an empty set return NULL, the comparison returns NULL,
  -- and the checker reports neither pass nor fail. A pin that cannot fail is
  -- worse than no pin: it reads as coverage. Same argument that retired
  -- `STALE_SECOND_OPINION` in the same commit range. The count pins above
  -- (false = 0) carry the claim now, and they CAN fail — if a blind world
  -- returns, that row reddens and the seed identity can be re-established
  -- from the diagnosis kept at HONORIFIC_DETECTOR_BLIND_SEEDS.
  -- Unmoved in KIND by anything since Task 11d, as it must be: the detector
  -- reads a PRESENT affix, and kobold (Knowledge status basis) has none. Only
  -- the counts move, with the worlds that hold a flagship pantheon at all.
  -- The Contour epoch v2 resync, 0063: 763 -> 765.
  -- The Generalist resync, 0063/0079: 765 -> 762.
  -- The Tolerance resync, 0063/0079: 762 -> 769.
  -- The Delvers resync (C2c), 0063/0079: 972 -> 968.
  -- The Range resync, 0063/0079: 968 -> 969.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 982 -> 984.
  SELECT 'kobold epithet-honorific false count (calibration.rs::epithet_honorific_is_true_for_goblin_and_false_for_kobold)',
         CAST(epithet_kobold_false AS DOUBLE), 984.0, epithet_kobold_false = 984 FROM agg
  UNION ALL
  SELECT 'kobold epithet-honorific TRUE count — structurally impossible for a non-Rank people (calibration.rs::epithet_honorific_is_true_for_goblin_and_false_for_kobold)',
         CAST(epithet_kobold_true AS DOUBLE), 0.0, epithet_kobold_true = 0 FROM agg
  UNION ALL
  -- The Contour epoch v2 resync, 0063: 237 -> 235.
  -- The Generalist resync, 0063/0079: 235 -> 238.
  -- The Tolerance resync, 0063/0079: 238 -> 231.
  -- The Delvers resync (C2c), 0063/0079: 28 -> 32.
  -- The Range resync, 0063/0079: 32 -> 31.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 18 -> 16.
  SELECT 'kobold epithet-honorific absent count (calibration.rs::epithet_honorific_is_true_for_goblin_and_false_for_kobold)',
         CAST(epithet_kobold_absent AS DOUBLE), 16.0, epithet_kobold_absent = 16 FROM agg
  UNION ALL
  -- The eight naming aggregates restored at the top of `agg` need their
  -- assertions here, or they compute values nothing reads. Re-derived through
  -- DuckDB against the committed rows.csv, matching
  -- calibration.rs::name_syllable_distributions_are_measured_and_pinned and
  -- ::name_transparency_is_measured_and_pinned exactly.
  -- The Contour epoch v2 resync, 0063: 766 -> 768.
  -- The Generalist resync, 0063/0079: 768 -> 766.
  -- The Tolerance resync, 0063/0079: 766 -> 769, agreeing with the
  -- name-length row above.
  -- The Delvers resync (C2c), 0063/0079: 999 -> 1000, agreeing with the
  -- name-length row above.
  -- The Range resync, 0063/0079: 1000 -> 998, agreeing with the name-length
  -- row above.
  SELECT 'goblin name-syllables present-row count (calibration.rs::name_syllable_distributions_are_measured_and_pinned)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 999 -> 1000.
         CAST(goblin_syl_present AS DOUBLE), 999.0, goblin_syl_present = 999 FROM agg
  UNION ALL
  -- Spec §8 criterion 2 asks for a mean syllable count in the 2-3 range; both
  -- species read inside it, which is the claim the Rust row carries.
  -- The Witness (cascade/v2 epoch), 0063: 2.761_284_613_820_079 ->
  -- 2.767_352_168_839_636. Still inside 2-3.
  -- The Contour epoch v2 resync, 0063: 2.775_172_454_830_285 ->
  -- 2.787_026_517_317_707_3. Present count moves 766 -> 768.
  -- The Tolerance resync, 0063/0079: 2.763_782_961_879_896 ->
  -- 2.813_568_037_061_118, still inside the preregistered 2-3 range.
  -- The Delvers resync (C2c), 0063/0079: 2.720_839_553_653_654 ->
  -- 2.723_388_327_800_003, still inside the preregistered 2-3 range.
  -- The Range resync, 0063/0079: 2.723_388_327_800_003 ->
  -- 2.705_454_691_783_566, still inside the preregistered 2-3 range (0.295
  -- below the ceiling).
  SELECT 'mean goblin name-syllables (calibration.rs::name_syllable_distributions_are_measured_and_pinned)',
  -- The Salt's close regen, 0063 (the mover is ce13bae0's compass concepts,
  -- not The Salt, which touches no language code): 2.787_026_517_317_707_3 ->
  -- 2.787_048_218_749_998_5.
  -- The Generalist resync, 0063/0079: 2.787_048_218_749_998_5 ->
  -- 2.763_782_961_879_896. Still inside 2-3. Present count 768 -> 766.
  -- The Underworld resync, 0063/0079: 2.7043333613 -> 2.7095434288.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d):
  -- 2.7095434288 -> 2.7241874023999957.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): 2.716477110510509 -> 2.715722780480479.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): 2.715722780480479 ->
  -- 2.716477110510509, reverting exactly to the prior regen's figure.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 2.716477110510509 ->
  -- 2.720362562599999. Still inside 2-3.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 2.7086215189189176 -> 2.7100140557557566. Still inside
  -- 2-3. Present unmoved at 999.
         goblin_syl_mean, 2.7100140557557566, abs(goblin_syl_mean - 2.7100140557557566) < 1e-6 FROM agg
  UNION ALL
  -- The Contour epoch v2 resync, 0063: 763 -> 765.
  -- The Generalist resync, 0063/0079: 765 -> 762.
  -- The Tolerance resync, 0063/0079: 762 -> 769, agreeing with the
  -- name-length row above.
  -- The Delvers resync (C2c), 0063/0079: 972 -> 968, agreeing with the
  -- name-length row above.
  -- The Range resync, 0063/0079: 968 -> 969, agreeing with the name-length
  -- row above.
  SELECT 'kobold name-syllables present-row count (calibration.rs::name_syllable_distributions_are_measured_and_pinned)',
  -- Hygiene fix (2026-08-28, The Sources' third-census resync): same stale
  -- display-literal bug as the kobold name-length present-row pin above —
  -- the boolean check already compared against 980 (matching
  -- calibration.rs); only the printed "pinned" value had drifted to 982.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 982 -> 984, agreeing with the name-length row above.
         CAST(kobold_syl_present AS DOUBLE), 984.0, kobold_syl_present = 984 FROM agg
  UNION ALL
  -- The Witness (cascade/v2 epoch), 0063: 2.316_698_345_263_158 ->
  -- 2.318_080_226_315_786_7. Still inside 2-3.
  -- The Contour epoch v2 resync, 0063: 2.313_806_532_765_403 ->
  -- 2.306_935_878_954_248_7. Present count moves 763 -> 765.
  -- The Generalist resync, 0063/0079: 2.306_935_878_954_248_7 ->
  -- 2.305_631_764_829_393. Still inside 2-3. Present count 765 -> 762.
  -- The Tolerance resync, 0063/0079: 2.305_631_764_829_393 ->
  -- 2.319_622_207_412_223_2, still inside the preregistered 2-3 range.
  -- The Delvers resync (C2c), 0063/0079: 2.192_605_995_679_012 ->
  -- 2.184_114_303_822_312_3, still inside the preregistered 2-3 range.
  -- The Range resync, 0063/0079: 2.184_114_303_822_312_3 ->
  -- 2.176_904_839_215_685, still inside the preregistered 2-3 range (0.177
  -- above the floor — the narrowest margin either species has recorded at
  -- this row).
  SELECT 'mean kobold name-syllables (calibration.rs::name_syllable_distributions_are_measured_and_pinned)',
  -- The Underworld resync, 0063/0079: 2.1867263862525483 -> 2.179334351323829.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d):
  -- 2.179334351323829 -> 2.2007268159183666.
  -- The Confidant resync: 2.2007268159183666. Six felt-state concepts enter
  -- every tongue's dictionary, so the per-name statistics shift by fractions of
  -- a thousandth while homophony (a quadratic pair-count) moves 6-10 percent.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): 2.2007268159183666 -> 2.201225966020408.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): 2.201225966020408 ->
  -- 2.2007268159183666, reverting exactly to the prior regen's figure.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 2.2007268159183666 ->
  -- 2.2097614432653043. Still inside 2-3.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 2.21398836466395 -> 2.216397289126016. Still inside 2-3.
  -- Present 982 -> 984, agreeing with the name-length row above.
         kobold_syl_mean, 2.216397289126016, abs(kobold_syl_mean - 2.216397289126016) < 1e-6 FROM agg
  UNION ALL
  SELECT 'name-transparency present-row count (calibration.rs::name_transparency_is_measured_and_pinned)',
         CAST(transparency_present AS DOUBLE), 1000.0, transparency_present = 1000 FROM agg
  UNION ALL
  -- The Witness (cascade/v2 epoch), 0063: 0.793_035_961_411_688_4 ->
  -- 0.803_660_578_424_675. Transparency ROSE — the wear cascade now lands
  -- real sound changes instead of spending rule slots on rules a species'
  -- phonology could never fire, so more names still gloss to their source
  -- concept. See the Rust row's own note for the fuller reading.
  -- The Contour epoch v2 resync, 0063: 0.807_392_672_749_351 ->
  -- 0.804_951_365_489_610_2.
  -- The Tolerance resync, 0063/0079: 0.785_500_964_077_923 ->
  -- 0.786_123_665_363_636_2. Still emphatically not 1.0.
  -- The Delvers resync (C2c), 0063/0079: 0.797_838_618_610_000_5 ->
  -- 0.743_291_175_730_000_9. Still emphatically not 1.0, and a FALL is the
  -- safe direction: only a rise back toward 1.0 would mean wear had stopped.
  -- The Range resync, 0063/0079: 0.743_291_175_730_000_9 ->
  -- 0.751_571_090_980_000_1. The mean RISES this time; still emphatically not
  -- 1.0, and not a uniformity relapse — the floor falls further from 1.0 at
  -- the same regen (see the min row below).
  SELECT 'mean name-transparency (calibration.rs::name_transparency_is_measured_and_pinned)',
  -- The Salt's close regen, 0063 (the mover is ce13bae0's compass concepts,
  -- not The Salt, which touches no language code): 0.804_951_365_489_610_2 ->
  -- 0.804_225_380_346_752_7.
  -- The Generalist resync, 0063/0079: 0.804_225_380_346_752_7 ->
  -- 0.785_500_964_077_923. Still emphatically not 1.0.
  -- The Underworld resync, 0063/0079: 0.7039082305 -> 0.70681747181.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d):
  -- 0.70681747181 -> 0.7135540799000004.
  -- The Escapement's re-pin ON THE MERGE PRODUCT (2026-08-25), discharging
  -- the pending re-pin above: same chamber census, same mover and same
  -- disposition as the name-collision-rate pin above (request
  -- req-7d4732b89de9). Only seed 267 moves in this metric; present/absent
  -- unmoved at 1000/0 and the min/max spread pins below are unmoved.
  -- 0.7135540799000004 -> 0.7135625544800003. Still emphatically not 1.0.
  -- Tolerance unchanged at 1e-6.
  -- The Sources resync (2026-08-27, canonical census on lefford at
  -- ddacd5716, goldens 58e2558e3): 0.7140890114700017 -> 0.713871805500002.
  -- The Sources' third census resync (2026-08-28, canonical census on
  -- lefford at 83fcd1689, goldens 6455f51ce): 0.713871805500002 ->
  -- 0.7140890114700017, reverting exactly to the prior regen's figure.
  -- The Precedence resync (2026-08-28, canonical census on lefford at
  -- 27a2da724760, goldens 32fa5fb73): present/absent unmoved at 1000/0 and
  -- the min/max spread pins below are unmoved.
  -- 0.7140890114700017 -> 0.7138510124600014. Still emphatically not 1.0.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 0.7138510124600014 ->
  -- 0.7156340701599997. A RISE, and this row's Rust sibling explains why that
  -- direction is stated rather than absorbed; still far from the degenerate
  -- 1.0.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 0.6937108467900004 -> 0.6880855490099993. Present/absent
  -- unmoved at 1000/0.
         transparency_mean, 0.6880855490099993, abs(transparency_mean - 0.6880855490099993) < 1e-6 FROM agg
  UNION ALL
  -- The min and max are the SPREAD pins the deferred note asked for. A floor
  -- of 0.154 against a ceiling of 1.0 is what proves the 0.816 mean describes
  -- a distribution over worlds rather than a constant every world reads.
  -- The Generalist resync, 0063/0079: 0.076_923_077 -> 0.142_857_14. The
  -- spread narrows a little but is still a real distribution, not the
  -- uniformity defect (ceiling unmoved at 1.0, asserted below).
  -- The Tolerance resync, 0063/0079: 0.142_857_14 -> 0.15; the ceiling is
  -- unmoved at 1.0, so this is still a real distribution over worlds.
  -- The Delvers resync (C2c), 0063/0079: 0.072_538_86 -> 0.257_575_76, the
  -- highest floor this row has recorded; the ceiling is unmoved at 1.0
  -- (asserted below), so a 0.258-to-1.0 span around a 0.743 mean is still a
  -- real distribution over worlds. Flagged for the next regen: a floor that
  -- kept climbing toward the mean is how the uniformity defect would return.
  -- The Range resync, 0063/0079: 0.257_575_76 -> 0.165_354_33. The floor
  -- DROPS sharply even as the mean rises — the span widens from below, the
  -- opposite-signed pair the previous regen's warning was watching for.
  SELECT 'min name-transparency — the spread floor (calibration.rs::name_transparency_is_measured_and_pinned)',
  -- The Underworld resync, 0063/0079: the floor edges DOWN 0.3 -> 0.29714286
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d): the floor
  -- RISES 0.29714286 -> 0.3.
  -- while the ceiling edges UP (below) — both tails outward, a widening
  -- spread, away from the uniformity defect these two rows guard.
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): the floor RISES
  -- 0.28464419 -> 0.29818182; the ceiling (below) does not move.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): the floor RISES 0.27403846 -> 0.34980989; the ceiling
  -- (below) FALLS in the same regen.
         transparency_min, 0.34980989, abs(transparency_min - 0.34980989) < 1e-6 FROM agg
  UNION ALL
  SELECT 'max name-transparency — the spread ceiling (calibration.rs::name_transparency_is_measured_and_pinned)',
  -- The Underworld resync, 0063/0079: 0.97790055 -> 0.98360656. Walks back
  -- up but does not reach 1.0; see the min row above and calibration.rs.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d): the
  -- ceiling falls FURTHER off 1.0, 0.98360656 -> 0.97120419.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): the ceiling falls FURTHER off 1.0, 0.96666667 ->
  -- 0.92473118; the floor (above) rose in the same regen.
         transparency_max, 0.92473118, abs(transparency_max - 0.92473118) < 1e-6 FROM agg
  UNION ALL
  -- The Wearing Task 11d re-pin, 0063: 252 -> 1000 true, 748 -> 0 false on
  -- both species, the stale second opinion repaired.
  --
  -- F11 discharge, 2026-07-30. The stale second opinion is BACK, from a new
  -- direction, and these four pins are re-pinned to what it actually reads
  -- rather than to what it ought to read. Goblin 1000 -> 233 true, 0 -> 767
  -- false; kobold 1000 -> 241 true, 0 -> 759 false.
  --
  -- Read them as a DEFECT WITNESS, not as a calibration of the worlds. The
  -- correlation is exact and is the diagnosis: exposure-sound is true on
  -- precisely the worlds where that species is UNPLACED and there is nothing
  -- to check, and false on every world where it holds a lexicon. The cause is
  -- named and narrow — windows/lab/src/metrics.rs::independently_steeped_
  -- concepts is a hand-maintained duplicate of hornvale_worldgen::exposure_of's
  -- Steeped rules, and it has not learned The Watershed's staple rules, so the
  -- six staple concepts (barley, millet, rice, tuber, vine, wheat) back Roots
  -- the duplicate does not steep. Nothing else appears in the tally.
  --
  -- This is the THIRD time the two copies have drifted apart (Task 4's
  -- toponymic rules were the first, repaired in Task 11c; this is the second
  -- rule set to be missed). Repairing it changes these two census columns and
  -- therefore owes a full regeneration, which is a campaign and not a
  -- followup, so the value is recorded rather than the row deleted — a pinned
  -- wrong number that says why it is wrong outlives a deleted one.
  --
  -- The Rust counterpart is calibration.rs::lexicon_is_exposure_sound_for_
  -- both_species, which is #[ignore]d under a `stale-second-opinion:` token
  -- (cli/tests/suite/heavy_tier.rs). When the duplicate is repaired and the census
  -- regenerated, these four go back to 1000/0 and that row comes back with
  -- them.
  SELECT 'goblin exposure-sound true count (calibration.rs::lexicon_is_exposure_sound_for_both_species)',
         CAST(exposure_goblin_true AS DOUBLE), 1000.0, exposure_goblin_true = 1000 FROM agg
  UNION ALL
  SELECT 'goblin exposure-sound false count (calibration.rs::lexicon_is_exposure_sound_for_both_species)',
         CAST(exposure_goblin_false AS DOUBLE), 0.0, exposure_goblin_false = 0 FROM agg
  UNION ALL
  SELECT 'kobold exposure-sound true count (calibration.rs::lexicon_is_exposure_sound_for_both_species)',
         CAST(exposure_kobold_true AS DOUBLE), 1000.0, exposure_kobold_true = 1000 FROM agg
  UNION ALL
  SELECT 'kobold exposure-sound false count (calibration.rs::lexicon_is_exposure_sound_for_both_species)',
         CAST(exposure_kobold_false AS DOUBLE), 0.0, exposure_kobold_false = 0 FROM agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 325 -> 324.
  -- The Tumult (predation) re-pin, 0063: 324 -> 323.
  -- The Contour epoch v2 resync, 0063: 323 -> 322.
  -- The Tolerance resync, 0063/0079: 322 -> 326 (326/387 = 0.842, still
  -- mostly indistinguishable).
  SELECT 'indistinguishable solo-pair count (calibration.rs::null_control_blind_attribution_is_at_chance)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 459 -> 457.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 454 -> 451.
         CAST(indistinguishable AS DOUBLE), 451.0, indistinguishable = 451 FROM meeting_agg
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): 64 -> 63.
  -- The Tumult (predation) re-pin, 0063: 63 -> 64.
  -- The Contour epoch v2 resync, 0063: 64 -> 65.
  -- The Tolerance resync, 0063/0079: 65 -> 61 (31 of 61 pick the twin, a
  -- 0.508 split).
  SELECT 'decided solo-pair count (calibration.rs::null_control_blind_attribution_is_at_chance)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): 41 -> 43.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 46 -> 49.
         CAST(total_pairs - indistinguishable AS DOUBLE), 49.0, total_pairs - indistinguishable = 49 FROM meeting_agg
  UNION ALL
  SELECT 'head-domain distribution diff (calibration.rs::null_control_distributions_are_within_the_sampling_bound, head TVD == 1)',
         CAST(diff AS DOUBLE), 0.0, diff = 0 FROM head_domain_diff
  UNION ALL
  -- cult-form TVD is no longer exactly zero under history-first placement
  -- (path-dependent condensation order breaks the perfect solo/twin-solo
  -- clone on a couple of seeds); pinned to the measured count-diff.
  -- The Sundering (moving-sea epoch, 0063): 2 -> 4.
  -- The Tumult (predation) re-pin, 0063: 4 -> 6.
  -- The Contour epoch v2 resync, 0063: 6 -> 8 (TVD 0.007_751_937_984_496_131
  -- -> 0.010_335_917_312_661_49 in calibration.rs; pool still 387).
  -- The Tolerance resync, 0063/0079: 8 -> 12 diverging categories;
  -- calibration.rs's paired TVD moves 0.010_335_917_312_661_49 ->
  -- 0.015_503_875_968_992_262, still an order of magnitude inside the +/-0.15
  -- bound.
  SELECT 'cult-form distribution diff (calibration.rs::null_control_distributions_are_within_the_sampling_bound, cult-form TVD re-pinned nonzero)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): the cult-form category-count
  -- difference falls to ZERO, 4 -> 0. The Rust sibling pins the same movement
  -- as a TVD (0.004 -> 0.0); this row counts categories, so the two literals
  -- differ in scale by construction and both move together.
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): 8 -> 6. The Rust sibling's TVD falls the same way,
  -- 0.008_000_000_000_000_004 -> 0.006_000_000_000_000_002.
         CAST(diff AS DOUBLE), 6.0, diff = 6 FROM cult_form_diff
  UNION ALL
  -- Same movement as cult-form above: pantheon-size mean-diff, formerly an
  -- exact-zero structural pin, is now a tiny measured nonzero value. NOTE:
  -- this row pins the RAW mean difference as a zero/nonzero proxy, not the
  -- standardized SMD calibration.rs pins (-0.003_295_124_196_027_554_4) — the
  -- two are different quantities that move together, not the same number.
  -- The Sundering (moving-sea epoch, 0063): -0.010_282_776_349_614_053 ->
  -- -0.012_919_896_640_825_712.
  -- The Tumult (predation) re-pin, 0063: -0.012_919_896_640_825_712 ->
  -- -0.015_503_875_968_992_276.
  -- The Contour epoch v2 resync, 0063: -0.015_503_875_968_992_276 ->
  -- -0.012_919_896_640_825_712.
  -- The Tolerance resync, 0063/0079: -0.012_919_896_640_825_712 ->
  -- -0.020_671_834_625_321_85 (the RAW mean difference; calibration.rs's
  -- standardized SMD moves -0.003_295_124_196_027_554_4 ->
  -- -0.005_276_769_343_453_631).
  SELECT 'pantheon-size mean diff (calibration.rs::null_control_distributions_are_within_the_sampling_bound, SMD re-pinned nonzero)',
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): -0.016000000000000014 ->
  -- -0.014000000000001123 (a RAW mean difference; the Rust sibling pins the
  -- standardized form, -0.004020397467157860 -> -0.003519541289031220, so the
  -- two literals differ by construction and move together).
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): -0.006000000000000227 -> 0.014000000000000234 (a RAW
  -- mean difference; SIGN FLIPS, same as the Rust sibling's standardized
  -- form, -0.001_544_491_751_049_839 -> 0.003_621_256_597_369_336_5 — the
  -- two literals differ by construction and move together).
         mean_a - mean_b, 0.014000000000000234, abs(mean_a - mean_b - 0.014_000_000_000_000_234) < 1e-6 FROM pantheon_size_stats
  UNION ALL
  -- The Sundering (moving-sea epoch, 0063): -0.057_530_513_798_514_59 ->
  -- -0.065_161_843_432_313_42.
  -- The Tumult (predation) re-pin, 0063: -0.065_161_843_432_313_42 ->
  -- -0.065_714_087_428_851_79.
  -- Merge reconciliation (The Wearing x The Toponym, 2026-07-29): The
  -- Toponym's value is kept, because the census it was measured against is
  -- the rows.csv committed here; this branch's own (0.026_557_760_190_573_92)
  -- was measured against a census the merge replaced. Both predate the
  -- merged physics — F11's single regen re-measures.
  -- F11 discharge re-pin, 2026-07-30: -0.065_714_087_428_851_79 ->
  -- +-0.025_217_538_228_395_456. The sign flip is not a regression: this is a
  -- standardized mean difference against a deliberately-identical twin, so
  -- closer to zero is BETTER, and 0.005 is an order of magnitude closer than
  -- -0.066 was. (DuckDB's summation lands one ULP from the Rust row's
  -- -0.025_217_538_228_395_456; the 1e-6 tolerance is what makes the two
  -- independent computations comparable at all, and is unchanged.)
  -- The Witness (cascade/v2 epoch), 0063: -0.025_217_538_228_395_456 ->
  -- -0.012_055_568_856_886_177. The cascade reseed touches both the goblin
  -- and its deliberately-identical twin alike; the residual moved roughly
  -- HALFWAY toward zero, not away from it, so the null control reads more
  -- true after this re-pin than before. No sign flip.
  -- The Contour epoch v2 resync, 0063: -0.012_055_568_856_886_177 ->
  -- -0.017_848_707_186_831_292.
  -- The Tolerance resync, 0063/0079: -0.017_807_448_465_414_44 ->
  -- +0.009_246_730_125_111_655. The sign flips while the magnitude roughly
  -- HALVES toward zero, so the null hypothesis this row witnesses
  -- (indistinguishable from zero) reads more true, not less.
  SELECT 'name-length SMD (calibration.rs::null_control_name_length_smd_is_pinned)',
  -- The Salt's close regen, 0063 (the mover is ce13bae0's compass concepts,
  -- not The Salt, which touches no language code): -0.017_848_707_186_831_292 ->
  -- -0.018_069_698_979_322_31.
  -- The Generalist resync, 0063/0079: -0.018_069_698_979_322_31 ->
  -- -0.017_807_448_465_414_44 (human is not present in either solo build;
  -- recorded as measured, not explained). Moves toward zero, still ~11x
  -- inside the ±0.2 sampling-theory bound.
  -- The Burr resync (ROOT_EPOCH v4, census committed as 635d116d):
  -- -0.004779612149911376 -> -0.016164814210766883 (both solo builds' names
  -- redrawn alike in structure; still ~12x inside the ±0.2 sampling-theory
  -- bound).
  -- The Precedence resync (2026-08-28, canonical census on lefford at
  -- 27a2da724760, goldens 32fa5fb73): -0.025108472368594453 ->
  -- -0.025280277786945245 (no sign flip; still ~8x inside the ±0.2
  -- sampling-theory bound).
  -- The Winze resync (2026-08-29, canonical census on lefford at
  -- bba2be3efc83, goldens cherry-picked as 71202ac19): -0.025280277786945245 ->
  -- -0.026539960262133278 (no sign flip; still ~7.5x inside the +/-0.2
  -- sampling-theory bound. DuckDB's summation lands a few ULP from the Rust
  -- row's -0.026539960262133250, which is what the 1e-6 tolerance is for).
  -- The Trencher's delivery census resync (2026-09-15, census ref
  -- 4411b6dc04f6): -0.033196682211244985 -> 0.013122020814800421 — SIGN
  -- FLIPS and the magnitude shrinks sharply, matching the Rust sibling's
  -- own re-pin (-0.033_196_682_211_244_985 -> 0.013_122_020_814_800_84);
  -- still comfortably inside the +/-0.2 sampling-theory bound. DuckDB's
  -- summation lands a few ULP from the Rust row's value, which is what the
  -- 1e-6 tolerance is for.
         (mean_a - mean_b) / sqrt((var_a + var_b) / 2.0), 0.013122020814800421,
         abs((mean_a - mean_b) / sqrt((var_a + var_b) / 2.0) - 0.013_122_020_814_800_421) < 1e-6
    FROM namelen_stats
)
SELECT pin, computed, pinned, ok FROM checks ORDER BY pin;
