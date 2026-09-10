# The Staple Multi-Window — decision ledger

## #1 [G1] — isolate age from mechanism changes

**Question:** Should the next probe change population/sugar dynamics immediately,
or first test whether D5 is simply observing settlements too soon?

**Decision:** First add same-bake, multi-window observation with no dynamics
change. Population scale and authored sugars remain follow-up experiments.

**Why:** D5B found 87 incomplete live settlements, all with no observed phase,
not partial production/exchange/shortfall debt. Changing dynamics before giving
those settlements an observation opportunity would confound settlement age with
mechanism sufficiency.

**Alternatives discarded:** Immediate population scaling; adding exchange or
production sugars before an age-only result; rebuilding separate worlds at
different terminal years as the primary instrument.

**Ideonomy passes / overturns:** One pass using combination,
organon-construction, and negation over materiality, cyclicity, connectivity,
decomposability, and reversibility. It reinforced the recommendation and
surfaced the key distinction between repeated snapshots of one bake and
independent rebuilt worlds.

**Capture actions:** The multi-window design and plan make that distinction
load-bearing; any population/sugar intervention must be a separate experiment.

## Follow-ups

- If late windows remain underpowered, design a population-scale experiment with
  one intervention varied at a time.
- Do not claim a city verdict or refresh census goldens from this instrument.

## #3 [G5] — opportunity evidence

**Question:** Are the incomplete window observations caused by missing
prerequisites, or did settlements have a real chance to enter the phase?

**Decision:** In the fixed-roster eight-seed readout, every no-observed-phase
case was too young to have a completed prior epoch opportunity. No case was
classified as zero productive capacity or as having a completed prior epoch
opportunity with no phase. Keep population scale as the next experiment; do
not add sugars yet.

**Why:** The new window witness records population, productive capacity,
completed prior epoch opportunities, and traversable neighboring communities.
The result narrows the current failure from “unknown mechanism failure” to
“the observed incomplete cases had not yet had an epoch to produce evidence.”
This does not prove that larger populations will produce cities; it only says
the present D5 incompletes do not falsify the mechanism.

**Alternatives discarded:** Treating every no-observed-phase row as a
mechanism refusal; using exchange-partner absence as a phase prerequisite;
changing population and sugars in the same follow-up.

**Capture actions:** Preserve opportunity fields as diagnostic sidecar data;
keep them out of save formats and census goldens. The next controlled probe
may vary population scale, one intervention at a time.

**Observed command:**

```text
cargo test -p hornvale-worldgen --test suite staple_d5_fixed_roster_readout -- --ignored --nocapture
```

**Observed result:** All 32 window rows remained `MixedOrUnderpowered`; all
reported `orphan=0`, `site_mismatch=0`, and zero mechanism debt. Across the
eight seeds, every no-observed-phase count was assigned wholly to
`too_young`; `no_productive_capacity=0` and `had_phase_opportunity=0` in every
row.

## #4 [G5] — two-millennium prehistory readout

**Question:** Does adding roughly 2,000 years before Year 0 let the original
settlements mature enough to expose a mechanism failure?

**Decision:** Runway was not the whole problem. The prehistory build ends at
Year 0 as intended, and older settlements receive many prior epoch
opportunities, but the fixed eight-seed readout still remains
`MixedOrUnderpowered`. The remaining no-phase rows are still the young tail of
settlements founded late in the history. Do not add sugars yet; population
scale remains the next controlled intervention.

**Observed command:**

```text
cargo test -p hornvale-worldgen --test suite staple_d5_prehistory_readout -- --ignored --nocapture
```

**Observed result:** Seeds 1–8 reported no-observed-phase totals of
`85, 22, 33, 3, 131, 28, 42, 6` respectively. In every seed, those rows were
classified as `too_young`; `no_productive_capacity=0` and
`had_phase_opportunity=0`. Every seed remained `MixedOrUnderpowered`.

## #5 [G5] — population-scale readout

**Question:** Does increasing the initial genesis population turn the mature
prehistory readout into a city-capable result?

**Decision:** Not yet. Population scale removes much of the young-tail symptom
but does not produce a qualified apex. Stop scaling blindly and inspect the
remaining adequacy/underpowered branches before choosing another intervention.

**Why:** The controlled ladder varied only the genesis population multiplier
over the same `-2000..0` span and seeds 1–8. At `8x`, six seeds had zero
no-observed-phase cases, but all eight seeds remained `MixedOrUnderpowered`.
The larger arm also reduced joined/complete observations in several seeds,
showing that more initial population changes the world trajectory rather than
simply supplying more evidence.

**Alternatives discarded:** Treating zero no-phase rows as a city result;
adding sugars before explaining why the mature high-population arm remains
underpowered; immediately escalating to still larger multipliers.

**Capture actions:** Preserve the scale seam as a diagnostic control. Follow
the D5 evidence with exchange-census tracing so the accepted/refused/impossible
split is explained at the gate that creates typed peer flow.

**Observed command:**

```text
cargo test -p hornvale-worldgen --test suite staple_d5_population_scale_readout -- --ignored --nocapture
```

**Observed result:** The `8x` arm had no productive-capacity refusals and no
completed-opportunity-without-phase cases in any seed. Seeds 1, 2, 4, 5, 6,
and 8 had zero no-observed-phase rows; seeds 3 and 7 had 9 and 8 respectively,
all classified `too_young`. The branch readout found zero adequate evidence
rows: every across-window identity was `Isolated`,
`InsufficientSourceDiversity`, and `InsufficientTypeDiversity`; there was no
control collapse, and all twelve phase regimes were present. Neighbor
opportunity counts were usually nonzero, so exchange acceptance is the sharper
lead. Every seed remained `MixedOrUnderpowered`.

## #6 [G5] — exchange-gate trace

**Question:** Why do neighbor-connected communities produce no adequate typed
peer flow even after runway and population are sufficient?

**Decision:** Trace the exchange gate's `impossible` and `refused` paths before
changing population or adding sugars. The current evidence locates the failure
between candidate adjacency and accepted exchange, not in settlement age,
productive capacity, or D5 regime plurality.

**Why:** The population ladder supplies twelve regimes and mature windows, but
the D5 evidence remains entirely non-adequate. `zero_exchange_partners` is
usually zero while exchange acceptance is also zero, which separates spatial
neighbor availability from actual typed-flow realization.

**Alternatives discarded:** Treating the D5 `Isolated` label as proof of no
neighboring sites; increasing genesis population again; adding authored sugars
before the exchange refusal gate is understood.

**Capture actions:** Preserve the population ladder and opportunity fields;
add only the smallest exchange-gate status trace needed to explain candidate
eligibility, capacity/funding refusal, and direct-route impossibility.

**Observed command:**

```text
cargo test -p hornvale-worldgen --test suite staple_d5_population_scale_readout -- --ignored --nocapture
```

**Observed result:** Across every scale/seed arm, `regimes=12`,
`adequate=0`, and `control_collapse=0`. At `8x`, seeds 1, 2, 4, 5, 6, 7,
and 8 had `exchange_accepted=0`; seed 3 had `exchange_accepted=4`.
Attempts were overwhelmingly `impossible` or `refused`, while neighboring
opportunity counts remained nonzero.

## #2 [G5] — live multi-window readout and next decision

**Question:** Did the fixed-roster, same-bake late windows turn the D5 age-only
probe into adequate comparative evidence?

**Decision:** No. All eight seeds and all four production windows remained
`MixedOrUnderpowered`. Keep this as a measurement-only result; a population-
scale experiment, if pursued, is a separate decision and must vary one
intervention at a time.

**Why:** The readout ran one deterministic build per seed and used the four
windows emitted by the production builder. A review caught and corrected the
capture-boundary predicate: windows are captured before their epoch runs, so a
record ending at the observation time is still live for that window. The
corrected readout has zero orphan refusals, but still reports
incomplete/no-observed-phase evidence in every seed's four-window result. No
production, exchange, shortfall, population, sugar, save, or census path was
changed.

**Alternatives discarded:** Treating complete rows from different windows as a
single pooled identity; calling the complete-row counts a city verdict; adding
a dynamics intervention before measuring the age-only result.

**Ideonomy passes / overturns:** Not applicable; this is a readout result, not
a new approach selection.

**Capture actions:** Preserve the old single-window tests and readout surface;
retain the multi-window report as the D5 measurement boundary. Any
population-scale follow-up remains in the earlier Follow-ups section.

**Observed command:**

```text
timeout 3600s cargo nextest run -p hornvale-worldgen --test suite -E 'test(staple_d5_fixed_roster_readout)' --run-ignored only --no-capture
```

**Observed readout:**

The initial captured block below predates the boundary correction and is
superseded by the corrected run: all 32 per-window rows now report
`orphan=0`, while every seed and window remains `MixedOrUnderpowered`.
The corrected run also reports `duplicate_observations=0` across every seed;
the remaining incompletes are `no_observed_phase`, with all debt counters at
zero. The full corrected command output was rerun after the fix and is the
authoritative measurement.

```text
D5 seed=1 window=0 alive_denominator=229 joined=210 complete=209 incomplete=1 no_observed_phase=1 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=15 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=1 window=1 alive_denominator=233 joined=225 complete=202 incomplete=23 no_observed_phase=23 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=4 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=1 window=2 alive_denominator=238 joined=229 complete=223 incomplete=6 no_observed_phase=6 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=4 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=1 window=3 alive_denominator=238 joined=238 complete=225 incomplete=13 no_observed_phase=13 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=1 across_windows=4 duplicate_observations=0 recurrence_identities=252 verdict=MixedOrUnderpowered
D5 seed=2 window=0 alive_denominator=405 joined=379 complete=366 incomplete=13 no_observed_phase=13 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=17 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=2 window=1 alive_denominator=411 joined=390 complete=370 incomplete=20 no_observed_phase=20 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=15 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=2 window=2 alive_denominator=414 joined=397 complete=377 incomplete=20 no_observed_phase=20 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=14 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=2 window=3 alive_denominator=411 joined=411 complete=390 incomplete=21 no_observed_phase=21 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=2 across_windows=4 duplicate_observations=0 recurrence_identities=440 verdict=MixedOrUnderpowered
D5 seed=3 window=0 alive_denominator=125 joined=125 complete=124 incomplete=1 no_observed_phase=1 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=3 window=1 alive_denominator=126 joined=123 complete=123 incomplete=0 no_observed_phase=0 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=2 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=3 window=2 alive_denominator=127 joined=126 complete=123 incomplete=3 no_observed_phase=3 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=3 window=3 alive_denominator=127 joined=127 complete=126 incomplete=1 no_observed_phase=1 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=3 across_windows=4 duplicate_observations=0 recurrence_identities=129 verdict=MixedOrUnderpowered
D5 seed=4 window=0 alive_denominator=107 joined=106 complete=106 incomplete=0 no_observed_phase=0 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=4 window=1 alive_denominator=107 joined=107 complete=106 incomplete=1 no_observed_phase=1 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=4 window=2 alive_denominator=109 joined=107 complete=107 incomplete=0 no_observed_phase=0 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=4 window=3 alive_denominator=109 joined=109 complete=107 incomplete=2 no_observed_phase=2 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=4 across_windows=4 duplicate_observations=0 recurrence_identities=109 verdict=MixedOrUnderpowered
D5 seed=5 window=0 alive_denominator=440 joined=416 complete=396 incomplete=20 no_observed_phase=20 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=16 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=5 window=1 alive_denominator=448 joined=421 complete=403 incomplete=18 no_observed_phase=18 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=19 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=5 window=2 alive_denominator=456 joined=432 complete=410 incomplete=22 no_observed_phase=22 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=16 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=5 window=3 alive_denominator=456 joined=456 complete=432 incomplete=24 no_observed_phase=24 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=5 across_windows=4 duplicate_observations=0 recurrence_identities=480 verdict=MixedOrUnderpowered
D5 seed=6 window=0 alive_denominator=246 joined=241 complete=236 incomplete=5 no_observed_phase=5 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=4 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=6 window=1 alive_denominator=249 joined=240 complete=237 incomplete=3 no_observed_phase=3 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=6 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=6 window=2 alive_denominator=255 joined=246 complete=238 incomplete=8 no_observed_phase=8 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=3 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=6 window=3 alive_denominator=255 joined=255 complete=246 incomplete=9 no_observed_phase=9 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=6 across_windows=4 duplicate_observations=0 recurrence_identities=261 verdict=MixedOrUnderpowered
D5 seed=7 window=0 alive_denominator=206 joined=196 complete=192 incomplete=4 no_observed_phase=4 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=7 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=7 window=1 alive_denominator=207 joined=203 complete=196 incomplete=7 no_observed_phase=7 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=3 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=7 window=2 alive_denominator=211 joined=199 complete=197 incomplete=2 no_observed_phase=2 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=8 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=7 window=3 alive_denominator=210 joined=210 complete=198 incomplete=12 no_observed_phase=12 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=7 across_windows=4 duplicate_observations=0 recurrence_identities=217 verdict=MixedOrUnderpowered
D5 seed=8 window=0 alive_denominator=203 joined=198 complete=193 incomplete=5 no_observed_phase=5 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=5 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=8 window=1 alive_denominator=211 joined=197 complete=193 incomplete=4 no_observed_phase=4 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=6 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=8 window=2 alive_denominator=211 joined=206 complete=195 incomplete=11 no_observed_phase=11 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=5 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=8 window=3 alive_denominator=211 joined=211 complete=206 incomplete=5 no_observed_phase=5 debt_phases=0 missing_production=0 missing_exchange=0 missing_shortfall=0 duplicate=0 orphan=0 site_mismatch=0 verdict=MixedOrUnderpowered
D5 seed=8 across_windows=4 duplicate_observations=0 recurrence_identities=218 verdict=MixedOrUnderpowered

Corrected authoritative summary: all 32 per-window rows report orphan=0 and
site_mismatch=0, all debt counters are zero, recurrence identities are
271/477/129/109/514/268/229/227 for seeds 1 through 8 respectively, and
every window and across-window result remains MixedOrUnderpowered.

## #7 [G5] — exchange root-cause diagnosis

**Question:** Is the zero-acceptance result caused by routing, the exchange
funding algorithm, or the live world's resource mix?

**Decision:** The live failure is a missing complementary-source condition,
not a routing or clearing defect. A focused 8x population / seed-1 build
recorded 5,196 phase attempts and zero attempts with a selected counterparty;
the bilateral exchange unit fixture still settles both typed legs. The live
survivors were mostly Forest/Grassland (36 and 4 settlements), with 6 Arid
settlements; the current biome-derived split makes the common fertile classes
A-heavy, while the B-heavy Arid settlements do not form mutual local pairs.

**Alternatives discarded:** Changing route traversal or funding first; adding
population again; treating spatial neighbor opportunity as proof of typed
exchange opportunity. Those would address the wrong layer: the proposal
generator never receives a mutual opposite-type surplus to fund.

**Ideonomy passes / overturns:** Not applicable; this is an evidence-backed
diagnosis of the already selected trace approach.

**Capture actions:** Remove the temporary diagnostic test after extracting its
measurement. Keep the D5B intervention decision open: any production/source
diversity change must be explicitly designed and regression-tested before it
is introduced, because the existing D2 contract deliberately avoids a hidden
specialization state.

**Observed command:**

```text
cargo test -p hornvale-worldgen --test suite debug_live_exchange_supply_shape -- --nocapture
```

**Observed output:**

```text
live supply shape: biomes={"Arid": 6, "Forest": 36, "Grassland": 4} phases=36564 output_a=753785.3816482119 output_b=673627.5388564257 with_counterparty=0 without_counterparty=5196

## #8 [G4] — D5B complementary-source treatment

**Question:** What is the smallest model-consistent intervention that can test
whether missing complementary local sources, rather than missing raw stock,
blocks exchange?

**Decision:** Adopt Astra's opt-in terrain-derived composition treatment. Keep
the legacy amplitude split as `lambda = 0`; blend it with `1 - river_proximity`
at `lambda = 0.5` and use the terrain-only value at `lambda = 1`. Preserve the
default path and measure the treatment across the fixed D5B roster.

**Why:** The raw-resource and bilateral-clearing surfaces already work. A
separate terrain axis tests source composition without adding a city label,
persistent specialization state, or new random stream. A permanent production
change would be premature and would overfit the observed survivor mix.

**Alternatives discarded:** A permanent biome table (uniform within the same
biome and likely overfit); more population or prehistory (already tested and
does not create complementary pairs); opening-stock gifts (temporary aid, not
renewable local sources); and route/funding changes (the unit clearing already
settles valid reciprocal bundles).

**Ideonomy passes / overturns:** Astra ran one architecture-level comparison;
the recommendation did not overturn the initial terrain-derived treatment
direction. It added the required positive-delivery attribution correction and
the explicit `lambda = 0` identity branch.

**Capture actions:** The approved design is in
`docs/superpowers/specs/2026-09-10-the-staple-d5b-design.md`; the execution
plan is in `docs/superpowers/plans/2026-09-10-the-staple-d5b.md`; temporary
diagnostic code remains removed. Permanent adoption remains a later dynamics
decision with epoch and census obligations.
```
test staple_d5_probe::staple_d5_fixed_roster_readout ... ok

test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 669 filtered out; finished in 23.85s
```
