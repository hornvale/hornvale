# The Planes Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A dimensional wound is the lower terminus of a small, world-relative fraction of cave systems — addressed, committed as a dated fact, and naming nothing about what lies beyond it.

**Architecture:** A wound is not a feature stamped onto the deep. It is the place where void closure fails and does not resume — the deepest tail of a distribution the world already computes. `Cave { kind, deepest_band, depth_reach_m }` ships today, derived from void closure under lithostatic load, with `deepest_band == band_at_depth(column, depth_reach_m)` enforced by construction. Selection is by **rank within a world**, never by an absolute threshold. The wound gets a `ChamberAddr` — somewhere a delver can arrive — and its existence is committed as a fact so any future domain can consume it without importing terrain or history.

**Tech Stack:** Rust 2024, `serde`/`serde_json`/`libm` only. `cargo nextest`. No new crates.

**Spec:** `docs/superpowers/specs/2026-08-18-the-planes-design.md` — **read §A (the amendment) first.** §4.2 onward is superseded and kept visible; §A.1–A.6 is the live design.

**Supersedes:** the first version of this plan, whose Tasks 2–8 assumed a cell-flag mechanism that Task 1 falsified. That Task 1 is complete and committed (`windows/worldgen/tests/suite/scar_occupation_probe.rs`); its finding — zero occupations over a gate-scar on every panel seed — now stands as a **committed witness**, not a gate. Do not re-run it as though it were pending.

## Global Constraints

Copied from the spec. Every task's requirements implicitly include this section.

- **Nothing is named.** A wound is a *classification of a terminus*. The model has exactly one reason a cave stops (pressure closed it); a wound is a second reason. What lies beyond it is not modelled, not named, not hinted at in a field name.
- **`thaumic` stays 0.0. UNI-2 stays unratified.** If a task needs a thaumic value, stop and report.
- **Selection is by RANK, never by an absolute threshold.** If you find yourself adding a constant of the form `if x > SOME_METRES`, stop — that is the exact defect this campaign exists to correct.
- **No new geography, no new field on `Cave`.** `Cave` is `#[non_exhaustive]`; outside `hornvale-terrain` the compiler refuses any struct expression for it (`E0639`). If the design seems to need a new field, stop and report.
- **Deterministic ordering.** Float sorting uses `total_cmp` with an explicit, deterministic tie-break. No `HashMap`/`HashSet` — `BTreeMap`/`BTreeSet`/`Vec` only (`clippy.toml` enforces).
- **No wall-clock time.** `Instant` is banned in tests too.
- **`cargo fmt` is the final step before every commit.**
- Capture long output to a file and grep the file; a repo guard refuses a command containing two test invocations. Whole-workspace invocations need `HV_TEST_OK=1` and are measurements, never gates.
- Integration tests live behind one `tests/suite.rs` binary per crate. A new test file goes in `tests/suite/` and gets a `#[path = "suite/<stem>.rs"] mod <stem>;` line. **A top-level `tests/*.rs` is a new compilation unit and costs ~0.6 s of kernel time on every gate** — see `PROC-gate-commit-is-not-its-tests`.

### Ruling 1 — carried into every task

**Every `#[test]` this plan sketches must be implemented with real assertions expressing what its comment describes. A test that compiles with no assertion is a task failure.** If a test as specified cannot assert what it claims, say so and propose one that can.

### Ruling 2 — mutations

Prove a check can fail with `python3 scripts/mutate.py <file> <old> <new>`, never `sed`. It refuses unless the target is found **and unique**. **This plan never prescribes which expression to mutate** — it names the property the mutation must demonstrate. You are reading the code; the plan author was not.

### Ruling 3 — heavy-tier tests are `#[ignore]`d

A live-worldgen probe carries `#[ignore = "heavy: …"]`. The plain `--test suite` invocation then **selects it and runs nothing**, printing `0 tests run` — which reads as success. Use `--run-ignored all` and **assert the count is what you expect, not zero.**

---

## File map

| File | Responsibility | Task |
|---|---|---|
| `windows/worldgen/tests/suite/cave_reach_distribution.rs` | **new.** Task 1's measurement — can refute the design | 1 |
| `windows/worldgen/src/wound.rs` | **new.** the rank selection + the addressed terminus | 2, 3 |
| `windows/worldgen/src/lib.rs` | module + re-export | 2 |
| `windows/worldgen/src/history_emit.rs` | predicate registration + fact commit | 4 |
| `windows/almanac/src/history.rs` | narration | 5 |
| `windows/lab/src/metrics.rs` | census column | 5 |
| `windows/worldgen/tests/suite/wound_reach_probe.rs` | **new.** Task 6's reachability readout | 6 |

---

### Task 1: The reach distribution — and whether a tail exists at all

**A measurement that can end the campaign.** Nothing is built until it reports. Changes no production code.

**Files:**
- Create: `windows/worldgen/tests/suite/cave_reach_distribution.rs`
- Modify: `windows/worldgen/tests/suite.rs` (add the `#[path]` module line)

**Interfaces:**
- Consumes: `GeneratedTerrain::cave_at(&self, id: CellId) -> Option<Cave>`; `Cave { kind: CaveKind, deepest_band: BandKind, depth_reach_m: f64 }`; `hornvale_terrain::CAVE_REACH_CEILING_M` (= 3000.0); `geo.cells()` to iterate.
- Produces: the distribution, and the number Task 2's fraction is chosen from. No API.

- [ ] **Step 1: Write the probe**

Over the seed panel `[42, 7, 1234]` — the campaign's standard panel, used by every probe in this crate — for each seed print:

1. total land cells; total caves (`cave_at` returning `Some`)
2. `depth_reach_m` distribution: min, p25, p50, p75, p90, p99, max
3. **how many caves sit at exactly `CAVE_REACH_CEILING_M`** — the clamp
4. the count of *distinct* `depth_reach_m` values in the top decile
5. `deepest_band` histogram at those termini
6. cave kind histogram (`Karst` / `LavaTube` / `Fracture`) overall and in the top decile

Copy the world-building idiom from `windows/worldgen/tests/suite/delver_depth_probe.rs` — `build_world(seed, &SkyPins::default(), SkyChoice::Generated, &TerrainPins::default(), &SettlementPins::default())` then `terrain_of(&world)`. There is **no `BuildDepth::Full`** in this idiom; if you reach for one, stop.

- [ ] **Step 2: Run it once**

```
cargo nextest run -p hornvale-worldgen --test suite --run-ignored all \
    -- cave_reach_distribution --no-capture > /tmp/hv-t1.log 2>&1; echo "exit=$?"
```

Confirm it reports **1 test run, not 0** (Ruling 3), then grep the file freely.

- [ ] **Step 3: Apply the branch table — a decision rule, not a prediction**

```
CEILING PILE-UP (item 3) is the first question, and it can refute the design:

  >20% of caves sit at exactly CAVE_REACH_CEILING_M
      -> THE TOP OF THE DISTRIBUTION IS A TIE. A rank selection over a
         clamped quantity is undefined exactly where it must discriminate.
         STOP and report. Do NOT break the tie arbitrarily and do NOT rank
         on the clamped value. Candidate remedies (the controller's call,
         not yours): rank on the pre-clamp reach, or on a composite that
         still varies at the ceiling.
  5-20% at the ceiling
      -> report the number prominently and proceed, recording that the top
         of the distribution is partly degenerate.
  <5% at the ceiling
      -> proceed.

TAIL SHAPE (item 2), only if the ceiling question passed:

  p99 ~= p50 (no spread)
      -> rank selection buys nothing; "the deepest 2%" is indistinguishable
         from anywhere. STOP and report. The two-ended model is REFUTED and
         that is a finding, not a failure.
  a spread exists
      -> proceed, and report p90/p99/max so Task 2 can choose a fraction.

DISTINCT VALUES IN THE TOP DECILE (item 4)
  fewer than ~10 distinct values
      -> the tail is quantised and a fraction will select ties. Report
         before proceeding; The Underworld shipped a null for exactly this
         (284-879 cells tied at a quartile boundary).
```

Assert the branch you landed in so the probe reddens if a later change moves it.

- [ ] **Step 4: Prove the probe can report zero**

Per Ruling 2, demonstrate the cave-side filter actually filters — find a mutation that forces `cave_at` to a constant and show the counts collapse. **A probe that cannot report zero proves nothing while producing evidence.** Choose the mutation yourself and say which you chose.

- [ ] **Step 5: fmt, gate, commit**

```
cargo fmt
make gate-commit
git add windows/worldgen/tests/suite/cave_reach_distribution.rs windows/worldgen/tests/suite.rs
git commit -m "test(planes): the cave-reach distribution, and whether it has a tail"
```

---

### Task 2: The rank selection

**Do not start until Task 1 has reported and the controller has confirmed the branch.**

**Files:**
- Create: `windows/worldgen/src/wound.rs`
- Modify: `windows/worldgen/src/lib.rs` (`pub mod wound;` + re-export)

**Interfaces:**
- Consumes: Task 1's measured distribution and the fraction the controller chose from it.
- Produces:
  - `pub const WOUND_FRACTION: f64` — doc-commented with the count it selects **and the counts at one value either side** (a fraction whose neighbours select wildly different counts sits on a cliff).
  - `pub fn wounded_caves(terrain: &GeneratedTerrain) -> Vec<(CellId, Cave)>` — the selected termini, in deterministic order.

- [ ] **Step 1: Write the failing tests**

Real assertions, per Ruling 1. At minimum:

```rust
#[test]
fn selection_is_world_relative_not_absolute() {
    // The whole point of rank over threshold: two worlds with very
    // different reach distributions must BOTH yield a non-empty,
    // proportionate selection. Build two seeds and assert both are
    // non-empty and neither is the whole population.
}

#[test]
fn the_order_is_deterministic_under_ties() {
    // depth_reach_m is clamped, so ties are possible and MUST NOT be
    // broken by iteration order. Assert two calls on the same terrain
    // return the identical Vec, and that the tie-break is a documented
    // total order (total_cmp on reach, then CellId).
}

#[test]
fn no_wound_is_selected_from_an_empty_cave_population() {
    // A world (or a fabricated terrain) with no caves yields an empty
    // selection rather than panicking on an empty percentile.
}
```

- [ ] **Step 2: Run, verify the red is behavioural**

Compile errors first; then, once the function exists but is unimplemented, capture a **behavioural** red. A red from a compile error proves nothing about an assertion.

- [ ] **Step 3: Implement**

A pure function over `terrain`. Sort by `depth_reach_m` with `total_cmp`, tie-break by `CellId`, take the deepest `WOUND_FRACTION`. **Guard the empty and single-element cases explicitly** — a percentile over an empty slice must not panic or index out of bounds.

- [ ] **Step 4: Run, verify pass**

- [ ] **Step 5: Prove the rank is a rank**

Demonstrate the property that distinguishes this design from the one it replaces: **feed it two terrains whose reach distributions differ by a large multiplicative factor and show the selected COUNT stays proportionate** while an absolute threshold would select all of one and none of the other. This is the campaign's central claim; it needs a test, not a sentence.

- [ ] **Step 6: fmt, gate, commit**

---

### Task 3: The wound gets an address

**Files:**
- Modify: `windows/worldgen/src/wound.rs`

**Interfaces:**
- Consumes: `wounded_caves` (Task 2); `ChamberAddr { cell: CellId, entrance: u8, band: u8, slot: u8 }`; `SLOTS_PER_BAND` (= 4).
- Produces: `pub fn wound_addr(cell: CellId, cave: &Cave) -> ChamberAddr` — the bottom chamber of that cave.

- [ ] **Step 1: Read the chamber lattice before choosing an address**

`ChamberAddr.band` indexes the delve ladder; `entrance` is a `u8` whose every caller passes `0` because terrain reports one cave per cell with no aperture count. **Confirm both against `windows/worldgen/src/chamber.rs` yourself** before writing anything — these are the plan author's readings.

- [ ] **Step 2: Write the failing test**

Assert the address names a chamber that **exists** (`chamber_exists`) and that its band is the deepest the cave reaches. If a wound's terminus turns out to address a chamber that does not exist, **that is a finding, not a bug to paper over** — report it.

- [ ] **Step 3: Run, verify it fails. Step 4: Implement. Step 5: Run, verify pass.**

- [ ] **Step 6: fmt, gate, commit**

---

### Task 4: The wound is a committed fact

**Files:**
- Modify: `windows/worldgen/src/history_emit.rs`

**Interfaces:**
- Consumes: `ConceptRegistry::register_predicate(&mut self, name: &str, functional: bool, doc: &str) -> Result<(), RegistryError>`; `Ledger::commit(&mut self, fact: Fact, registry: &ConceptRegistry) -> Result<bool, LedgerError>`; the local `fn fact(subject: EntityId, predicate: &str, object: Value, day: f64) -> Fact` helper.
- Produces: a registered predicate and committed facts. **This is the campaign's save-format change** (Nathan's ruling, ledger #10).

- [ ] **Step 1: Write the failing test**

Assert a built seed-42 world's ledger contains a wound fact and the registry defines the predicate. **Read `history_emit.rs` for the naming convention** rather than inventing one (decision 0025: one concept, one owner).

- [ ] **Step 2: Run, verify it fails. Step 3: Register and commit the fact.**

**Nothing is named.** The object records the terminus, never an entity or a kind of entity. If the object seems to need more, report what and why before adding it.

- [ ] **Step 4: Run, verify pass**

- [ ] **Step 5: Prove source-blindness structurally**

Spec §A.6 / §4.4's surviving claim: a future domain could consume this fact **without importing terrain or history**. Write a test that reads it using only `hornvale_kernel` types. **If that test needs a `hornvale_terrain` or `hornvale_history` import to compile, the claim is false and you must report that** — do not add the import and move on.

- [ ] **Step 6: Re-pin every golden this moved, IN THIS COMMIT**

```
make rebaseline
make rebaseline-goldens
git diff --stat -- $(grep -v '^#' docs/generated-paths.txt | grep -v '^$')
```

```
world.json / gallery / census moved -> EXPECTED. Re-pin HERE, never deferred.
NOTHING moved at all                -> SUSPICIOUS. The fact committed in a
                                       test but changed no committed world.
                                       Investigate before committing.
```

---

### Task 5: Narration

**Files:** `windows/almanac/src/history.rs`, `windows/lab/src/metrics.rs`

- [ ] **Step 1: Read `windows/lab/CLAUDE.md` before registering a metric** — it carries the registration trap.
- [ ] **Step 2: Write the failing tests.** One asserting the almanac names wounds when a world has them **and says nothing when it has none** — a line that always appears is not narration, it is a template. One asserting the census column exists and is populated.
- [ ] **Step 3: Run, verify red. Step 4: Implement. Step 5: Run, verify pass.**

The line must not name what lies beyond. Match the register of the existing residue lines near the `sealed ward` text in `windows/worldgen/src/lib.rs`.

- [ ] **Step 6: Re-pin, fmt, gate, commit**

---

### Task 6: Can anyone reach one?

**A measurement whose null is publishable.**

**Files:** Create `windows/worldgen/tests/suite/wound_reach_probe.rs`

- [ ] **Step 1: Write the probe.** Pooled across the panel: wounds per world; how many sit under a cell with an occupation; how many sit in a cave that is *enterable* at all; the surface distance from the nearest settlement.

- [ ] **Step 2: Run once, inspect many.**

- [ ] **Step 3: Apply the branch table**

```
0 wounds reachable on a majority of seeds
    -> a FINDING, and the headline. MAP-underworld-reachability already
       measured 7/30 worlds with no reachable cave at all, so this is a
       live possibility. Report it; do NOT widen anything to reach one.
wounds reachable, none under an occupation
    -> a FINDING. The world has wounds and nobody lives over them. Report
       the distinction plainly.
wounds under occupations
    -> report the count and the depth distribution.
```

- [ ] **Step 4: Pin the readout as a witness with a doc comment naming what would change the verdict. fmt, gate, commit.**

---

### Task 7: Definition of Done

**Files:** chronicle, retrospective, decision record, registry flips, metaplan amendment, keystone refreeze.

- [ ] **Step 1: Amend the metaplan's campaign-3 paragraph** — spec §2 is the text. In place, original left visible.
- [ ] **Step 2: Chronicle** (`book/src/chronicle/the-planes.md`, wired into `SUMMARY.md`) **and retrospective** (`docs/retrospectives/the-planes.md` + a line in its README).

The chronicle owes the falsification honestly: the campaign's first mechanism was measured dead, its second came from Nathan reframing the placement, and the transferable finding is **rank over threshold**.

- [ ] **Step 3: Registry flips.** `MAP-irruption`, `MAP-rank-not-threshold`, `MAP-gatescar-is-empty`, `MAP-underneath-is-the-mantle` → `shipped` where shipped, repoint **Where** at the chronicle. Never delete a row.
- [ ] **Step 4: Decision record.** Number contiguously from main's last **at the time you write it**; confirm the next free number at merge. Gaps are legal since `81809fe5`; duplicates are not, and a collision is resolved by renumbering **against the merged tree**.
- [ ] **Step 5: Confidence Gradient.**

```
grep -n -i "scar\|vestige\|underworld\|residue\|wound" book/src/open-questions.md
  a bet moved -> re-score that chapter (decision 0030)
  none moved  -> say so in the retrospective, HAVING ACTUALLY GREPPED
```

- [ ] **Step 6: Keystone refreeze from main's tip**, after the final absorption. `cli/tests/fixtures/world-seed-42.json` and the session snapshots. Distinct from the golden pins re-pinned in Tasks 4–5.
- [ ] **Step 7: Full drift check, fmt, gate, commit.**

---

## Notes for the executor

- **Absorb main at every task boundary.** `make sluice-stage BRANCH=campaign/the-planes REF=<full-sha>`. A clean auto-merge is not evidence a premise survived — this campaign already had a probe merge cleanly into the wrong shape.
- **You may override this plan.** Every defect in this campaign so far originated in the plan text and none in implementers' code. If a step's premise is false, say so and do what is correct.
- **Never tune a probe until it passes.** Investigate instead. The last two times a number here was surprising, the number was the finding.
