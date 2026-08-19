# The Planes Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** A dormant pre-human gate-scar can end a declining settlement above it, as a dated committed fact that names nothing about what came through.

**Architecture:** Three objects, one of them new. The *scar* (`VestigeKind::GateScar`) is permanent geography derived from the seed and is not touched. The *ward* is an occupation over it, derived from history, and is not touched. The *irruption* is new: a committed fact minted inside `history_bake` when a live community over a scar falls into decline. It is derivable from neither geology nor history alone — only from their intersection at a date — which is why it is a ledger fact rather than a derived read. Terrain never imports history and history never imports terrain; the fact is the channel.

**Tech Stack:** Rust 2024, `serde`/`serde_json`/`libm` only. `cargo nextest`. No new crates.

**Spec:** `docs/superpowers/specs/2026-08-18-the-planes-design.md`

## Global Constraints

Copied verbatim from the spec. Every task's requirements implicitly include this section.

- **The scar never changes.** No new state, no lifecycle. If a task finds itself adding state to a scar, the design has drifted — **stop and report**, do not proceed.
- **The trigger is decline, not intrusion.** No pickaxe, no adventurer, no player action.
- **Nothing is named.** The fact records that an occupation ended by irruption. It does not record what came through, because nothing knows.
- **`thaumic` stays 0.0. UNI-2 stays unratified.** No metaphysics. If a task needs a thaumic value, stop and report.
- **The closure rule draws NOTHING.** It is a pure predicate over quantities the bake already holds. A draw perturbs `history_bake`'s stream and rewrites every world's history. **If you find you need a draw, that is a stop-and-report, not a quiet addition.**
- **No `HashMap`/`HashSet`** — `BTreeMap`/`BTreeSet`/`Vec` only (`clippy.toml` enforces).
- **No wall-clock time.** Time is `WorldTime { day: f64 }`. `Instant` is banned in tests too.
- **Every crate sets `#![warn(missing_docs)]`** — every public item, field and variant gets a one-line doc comment.
- **`cargo fmt` is the final step before every commit.** Fmt-gate skips are this project's most common review finding.
- **Additive, never a rename.** Deliberate regeneration uses an epoch suffix (`label/v2`), never a rename.

### Ruling 1 — carried into every task, verbatim

**Every `#[test]` this plan sketches must be implemented with real assertions expressing what its comment describes. A test that compiles with no assertion is a task failure, not a completed step.** If a test as specified cannot assert what it claims, say so in your report and propose one that can — do not implement the empty shell.

### Ruling 2 — mutations

Where a step asks you to prove a check can fail, **apply the mutation with `python3 scripts/mutate.py <file> <old> <new>`**, never with `sed` or a hand edit. It refuses to write unless the target text is found **and unique**, leaving the file byte-unchanged on either refusal. A no-op mutation is worse than no mutation, because it produces evidence. Restore with `git checkout -- <file>` **only after** recording the red.

**This plan never prescribes which specific expression to mutate.** It names the *property* the mutation must demonstrate. You are reading the code; the plan author was not. Find a mutation that discriminates and say which you chose.

### Ruling 3 — one run, many reads

Capture a suite run to a file once and grep the file. Never re-run the suite to ask it a second question. A guard in this repo enforces it and will refuse a command containing two test invocations.

---

## File map

| File | Responsibility | Task |
|---|---|---|
| `domains/climate/src/facets.rs` | doc fix only: `Stratum::Underneath` is the mantle | 0 |
| `windows/worldgen/tests/scar_occupation_probe.rs` | **new.** Task 1's population probe | 1 |
| `windows/worldgen/tests/scar_decline_probe.rs` | **new.** Task 2's decline distribution | 2 |
| `windows/worldgen/src/irruption.rs` | **new.** the pure predicate + threshold constant | 3 |
| `domains/history/src/record.rs` | `CauseOfEnd::Irruption` | 4 |
| `windows/worldgen/src/history_bake.rs` | the closure rule; calls the predicate | 4 |
| `windows/worldgen/src/history_emit.rs` | predicate registration + fact commit | 5 |
| `windows/almanac/src/history.rs` | narration of the new cause | 6 |
| `windows/lab/src/metrics.rs` | census column | 6 |
| `windows/worldgen/tests/irruption_cascade.rs` | **new.** Task 7's cascade readout | 7 |

---

### Task 0: `Stratum::Underneath` is the mantle

A doc-only fix. Its current text ("the primordial substrate / threshold to the not-here") was read as a design affordance during this campaign's brainstorm and cost a candidate design. The band's top is the Moho.

**Files:**
- Modify: `domains/climate/src/facets.rs` (the `Underneath` variant's doc comment)

**Interfaces:**
- Consumes: nothing
- Produces: nothing. No behaviour change; no test.

- [ ] **Step 1: Read the constructor before editing the comment**

Run: `grep -n "BandKind::Underneath" -B4 -A4 domains/terrain/src/strata.rs`

Confirm for yourself that `top_depth_m: moho_m.max(dtb)` where `moho_m = crust_thickness_km * 1000.0`, and `rock: RockClass::Gabbro`. **Do not take this plan's word for it.**

- [ ] **Step 2: Rewrite the doc comment**

Keep every existing sentence that is true (the `rule 1a` justification, the `MAP-cave-depth-weld` note, the `BandKind` mirror). Replace only the register-setting first sentence. The replacement must state: it is the sub-Moho band, its top is the base of the crust, it is solid gabbro, and `0 of 55,947` is structural impossibility rather than scarcity.

- [ ] **Step 3: Verify nothing else asserts the old reading**

Run: `git grep -n "not-here"`

Expected: zero hits outside the file you just edited. **If there are hits elsewhere, fix them in this task** — a correction has a blast radius, and the claim travels further than the file.

- [ ] **Step 4: fmt, gate, commit**

```
cargo fmt
make gate-commit
git add domains/climate/src/facets.rs
git commit -m "docs(climate): Stratum::Underneath is the mantle, not a threshold"
```

---

### Task 1: Is there a population at all?

**A measurement. Nothing is built until it reports.** This task changes no production code.

**Files:**
- Create: `windows/worldgen/tests/scar_occupation_probe.rs`

**Interfaces:**
- Consumes: `hornvale_terrain::GeneratedTerrain::prehuman_scar_at(&self, id: CellId) -> bool`; `hornvale_worldgen::occupations_by_cell(world: &World) -> BTreeMap<CellId, Vec<OccupationRecord>>`
- Produces: a printed table, and the numbers that choose Task 2's threshold. No API.

- [ ] **Step 1: Write the probe**

For each seed in the panel, count and print:

1. total land cells; total cells where `prehuman_scar_at` is true
2. total occupations; occupations whose `site` is a scar cell
3. of those, the breakdown by `Function` and by `Notability`
4. of those, how many held vassals — or report plainly that this is not reachable from committed records alone and defer it to Task 7

Use a **seed panel, not seed 42 alone**: one world is an anecdote, and this project has drawn four wrong readings from seed 42 specifically. Minimum three seeds; state which in your report.

The probe prints. It asserts only the branch it lands in, per Step 3.

- [ ] **Step 2: Run it once and read the numbers**

Run: `cargo nextest run -p hornvale-worldgen --test scar_occupation_probe --no-capture > /tmp/hv-task1.log 2>&1; echo "exit=$?"`

Then grep `/tmp/hv-task1.log` as many times as you like. Per Ruling 3.

- [ ] **Step 3: Apply the branch table — a decision rule, not a prediction**

```
occupations-over-scars, per world, pooled across the panel:

  0 on a majority of seeds  -> THE TRIGGER IS WRONG. STOP. Report to the
                               controller. Do NOT widen the scar predicate,
                               do NOT lower a bar, do NOT proceed to Task 2.
                               Choosing a different trigger is the
                               controller's call, not yours.
  1-5 per world             -> viable but thin. Proceed, and record in your
                               report that ALL later claims must be pooled
                               across the panel; single-seed claims are
                               banned for the rest of the campaign.
  6-25 per world            -> proceed as designed.
  >25 per world             -> TOO COMMON. Report before proceeding: a scar
                               under one occupation in four makes irruption
                               an ordinary way to die, and the rule needs
                               narrowing rather than shipping.
```

Assert the branch you landed in, so the probe reddens if a later change moves it.

- [ ] **Step 4: Prove the probe can report zero**

Demonstrate that the probe's scar-side filter actually filters. Per Ruling 2: find a mutation that forces the scar predicate to a constant, and show the co-location count collapses. **An empty result and a blind instrument are indistinguishable from the outside** — a probe that cannot report zero proves nothing while producing evidence.

- [ ] **Step 5: fmt, gate, commit**

```
cargo fmt
make gate-commit
git add windows/worldgen/tests/scar_occupation_probe.rs
git commit -m "test(planes): probe occupations over pre-human scars"
```

---

### Task 2: Choose the decline threshold from measured data

**The spec deliberately does NOT fix this number.** Freezing a constant before its distribution is known is a constant tuned to nothing. This task measures the distribution and picks. The *shape* (a live community below some function of its own peak, or bled by its patron) is frozen and is not yours to change.

**Files:**
- Create: `windows/worldgen/tests/scar_decline_probe.rs`

**Interfaces:**
- Consumes: Task 1's confirmed seed panel.
- Produces: the chosen threshold value, which Task 3 turns into a named constant. Report the value and its justification.

- [ ] **Step 1: Find where live population is visible**

`Bake::communities[i].population: f64` is the live headcount; `Bake::records[c.record].core.peak_population: u32` is the peak; `VIABLE_MIN: f64 = 2.0` is the existing viability floor; `Community.site: CellId` is the cell.

**Read `windows/worldgen/src/history_bake.rs` and confirm all four before writing anything.** These are the plan author's readings, and the plan author has been wrong twice in this campaign already.

- [ ] **Step 2: Instrument read-only**

The probe needs the ratio `population / peak_population` for communities over scar cells, at each stepped year. If `Bake` is not reachable from an integration test, **say so and propose the smallest seam that makes it reachable** rather than making the field `pub`. A refactor that makes an unreachable seam reachable is the right move; widening visibility to satisfy a test is not.

**The instrumentation must not draw and must not branch production behaviour.** Prove it in Step 4.

- [ ] **Step 3: Histogram, and choose**

Print the distribution of `population / peak_population` for scar-sited communities, pooled across the panel. Choose a threshold such that the rule is neither vacuous nor ordinary, and **state the count it selects at your chosen value and at one value either side** — a threshold whose neighbours select wildly different counts sits on a cliff and is the wrong one.

- [ ] **Step 4: Prove the instrumentation changed nothing**

```
cargo run -p hornvale -- new --seed 42 --out /tmp/after.json
git stash
cargo run -p hornvale -- new --seed 42 --out /tmp/before.json
git stash pop
cmp /tmp/before.json /tmp/after.json && echo "BYTE-IDENTICAL: instrumentation is read-only"
```

Expected: `cmp` reports no difference. **If it differs, the probe is drawing or branching — stop and report.**

- [ ] **Step 5: fmt, gate, commit**

```
cargo fmt
make gate-commit
git add windows/worldgen/tests/scar_decline_probe.rs
git commit -m "test(planes): the decline distribution over scars, and the chosen threshold"
```

---

### Task 3: The predicate

**Files:**
- Create: `windows/worldgen/src/irruption.rs`
- Modify: `windows/worldgen/src/lib.rs` (add the module and its re-export)

**Interfaces:**
- Consumes: Task 2's chosen threshold value.
- Produces:
  - `pub const IRRUPTION_DECLINE_RATIO: f64` — doc-commented with the count it selects and the counts at its neighbours (Task 2 Step 3).
  - `pub fn is_irrupting(scar: bool, population: f64, peak_population: u32) -> bool` — pure, no draws, no world access.

- [ ] **Step 1: Write the failing tests**

Real assertions, per Ruling 1.

```rust
#[test]
fn no_scar_never_irrupts() {
    // A community in freefall over ordinary ground is not an irruption,
    // however far it has fallen.
    assert!(!is_irrupting(false, 0.1, 100));
}

#[test]
fn a_thriving_community_over_a_scar_does_not_irrupt() {
    // The trigger is DECLINE, not proximity. A scar under a healthy
    // settlement does nothing --- the spec's non-negotiable #2.
    assert!(!is_irrupting(true, 100.0, 100));
}

#[test]
fn a_declining_community_over_a_scar_irrupts() {
    // Both halves required. Choose the population value from Task 2's
    // histogram, NOT from this plan --- the plan author does not know
    // your threshold.
    //
    // REPLACE THE 0.0. It is a degenerate value that sits below EVERY
    // positive threshold, so this test will pass without exercising the
    // threshold at all --- a green that means nothing. Use a value just
    // inside your measured threshold, and add a companion asserting the
    // value just OUTSIDE it returns false. A one-sided threshold test
    // cannot tell a threshold from a constant `true`.
    assert!(is_irrupting(true, /* replace with a measured value */ 0.0, 100));
}

#[test]
fn a_zero_peak_community_does_not_panic_or_irrupt() {
    // peak_population is u32 and CAN be 0 --- history_bake's own comment at
    // the VIABLE_MIN return notes that nothing bounds it. Dividing by peak
    // must not produce NaN or a spurious true.
    assert!(!is_irrupting(true, 0.0, 0));
}
```

The placeholder in the third test is the only one in this plan, and it is deliberate: the plan author must not supply a number that Task 2 chooses. Replace it with your measured value before running.

- [ ] **Step 2: Run, and verify the red is behavioural**

Run: `cargo nextest run -p hornvale-worldgen irruption > /tmp/hv-task3.log 2>&1; echo "exit=$?"`

Expected first: FAIL to compile — `is_irrupting` not found. **A red from a compile error proves nothing about an assertion.** Once the function exists but is unimplemented, capture a *behavioural* red before implementing.

- [ ] **Step 3: Implement minimally**

A pure function. Guard the `peak == 0` case explicitly rather than relying on float behaviour — **`0.0 / 0.0` is `NaN`, and every comparison against `NaN` is false**, which looks like a correct refusal for the wrong reason and would survive any test that only checks the boolean.

- [ ] **Step 4: Run, verify pass**

Run: `cargo nextest run -p hornvale-worldgen irruption > /tmp/hv-task3b.log 2>&1; echo "exit=$?"`

Expected: PASS, all four.

- [ ] **Step 5: fmt, gate, commit**

```
cargo fmt
make gate-commit
git add windows/worldgen/src/irruption.rs windows/worldgen/src/lib.rs
git commit -m "feat(planes): the irruption predicate --- scar plus decline"
```

---

### Task 4: The closure rule, and `CauseOfEnd::Irruption`

**Files:**
- Modify: `domains/history/src/record.rs` (`CauseOfEnd`)
- Modify: `windows/worldgen/src/history_bake.rs` (the rule; calls `close`)

**Interfaces:**
- Consumes: `is_irrupting`, `IRRUPTION_DECLINE_RATIO` (Task 3); `Bake::close(&mut self, idx: usize, year: f64, cause: CauseOfEnd, ended_by: Ended<BakeId>)`
- Produces: `CauseOfEnd::Irruption`, live in every match over that enum.

- [ ] **Step 1: Widen the enum and let the compiler enumerate**

Add `Irruption` with a one-line doc comment. Then:

Run: `cargo check --workspace --all-targets > /tmp/hv-enum.log 2>&1; echo "exit=$?"`

**Do not consult a list of match sites — this plan deliberately does not contain one.** For an enum widening the compiler *is* the enumeration, and a hand-written list goes stale. Work the errors. As a progress sanity check only: 16 files reference `CauseOfEnd`, 8 outside tests. Never treat that as the list.

For each non-exhaustive match you fix, decide deliberately: does `Irruption` behave like an existing arm, or need its own? `vestige.rs`'s `CauseOfEnd -> HazardKind` map is the one where the answer is probably "its own" — `HazardKind::Numinous` already exists and is what a pre-human scar carries — but **verify that against the code, and say what you chose and why.**

- [ ] **Step 2: Write the failing test for the closure rule**

A test asserting that a built world contains at least one occupation with `cause == Some(CauseOfEnd::Irruption)`, pooled over Task 1's panel. Real assertion; state the seeds.

- [ ] **Step 3: Run, verify it fails**

Expected: FAIL — zero irruptions, because the rule does not exist yet.

- [ ] **Step 4: Implement the rule in the bake**

Call `is_irrupting` at the point in the epoch loop where a community's viability is already being tested, and close with `close(idx, year, CauseOfEnd::Irruption, Ended::Nature)`.

`Ended::Nature` because there is no antagonist entity: **nothing is named** (Global Constraints). If you find yourself wanting `Ended::By(..)`, that is the design drifting toward naming an entity — stop and report.

**The rule must draw nothing.** After implementing, confirm no `Stream`/`Seed` call appears anywhere on the path you added.

- [ ] **Step 5: Run, verify pass**

Run: `cargo nextest run -p hornvale-worldgen > /tmp/hv-task4.log 2>&1; echo "exit=$?"`

- [ ] **Step 6: Prove the rule fires AND does not fire**

Per Ruling 2 and spec §5.4. Both directions required:

- neutralise the **scar** half → the irruption count goes to zero
- neutralise the **decline** half → the count goes to *every* scar-sited occupation

**A rule that fires on everything and a rule that works are identical in a count.** Paste both reds. Choose the mutations yourself.

- [ ] **Step 7: Re-pin every golden this moved, IN THIS COMMIT**

The bake now closes occupations differently, so world identity moves.

```
make rebaseline
make rebaseline-goldens
git diff --stat -- $(grep -v '^#' docs/generated-paths.txt | grep -v '^$')
```

```
gallery / census / almanacs moved -> EXPECTED. This campaign changes
                                     history. Re-pin HERE, in this commit,
                                     never deferred to close.
NOTHING moved at all              -> SUSPICIOUS. The rule fired in a test
                                     and changed no committed world.
                                     Investigate before committing: a green
                                     test over an unmoved artifact usually
                                     means the test built its own world and
                                     the shipped path is untouched.
```

- [ ] **Step 8: fmt, gate, commit**

```
cargo fmt
make gate-commit
git add -A
git commit -m "feat(planes): a declining settlement over a scar ends by irruption"
```

---

### Task 5: The fact

**Files:**
- Modify: `windows/worldgen/src/history_emit.rs`

**Interfaces:**
- Consumes: `ConceptRegistry::register_predicate(&mut self, name: &str, functional: bool, doc: &str) -> Result<(), RegistryError>`; `Ledger::commit(&mut self, fact: Fact, registry: &ConceptRegistry) -> Result<bool, LedgerError>`; the local helper `fn fact(subject: EntityId, predicate: &str, object: Value, day: f64) -> Fact` at `history_emit.rs:117`.
- Produces: a registered predicate and committed facts. **This is the campaign's save-format change.**

- [ ] **Step 1: Write the failing test**

Assert that a built seed-42 world's ledger contains at least one fact with the new predicate, and that the registry defines it. Follow the naming convention history's predicates already use (`occ-cause`, `occ-founded` — **read `history_emit.rs` for the actual convention rather than inventing one**; decision 0025 gives one concept one owner).

- [ ] **Step 2: Run, verify it fails**

- [ ] **Step 3: Register and commit**

Register the predicate alongside history's existing registrations. Commit one fact per irruption, using the existing `fact()` helper so `provenance` and `place` stay consistent with every other history fact.

**Nothing is named.** The object records the event, never an entity or a kind of entity. If the object seems to need a value beyond the event itself, report what and why before adding it.

- [ ] **Step 4: Run, verify pass**

- [ ] **Step 5: Prove source-blindness structurally**

Spec §4.4 claims a future domain could consume this fact **without importing terrain or history**. Demonstrate it: a test that reads the fact out of the ledger using only `hornvale_kernel` types and asserts on it. If that test needs a `hornvale_terrain` or `hornvale_history` import to compile, **the claim is false and you must report that** — do not add the import and move on.

- [ ] **Step 6: Re-pin, fmt, gate, commit**

```
make rebaseline
make rebaseline-goldens
cargo fmt
make gate-commit
git add -A
git commit -m "feat(planes): an irruption is a committed fact"
```

Every `world.json` moves in this commit. That is expected, and is the ruling at ledger #10.

---

### Task 6: Narration

**Files:**
- Modify: `windows/almanac/src/history.rs`
- Modify: `windows/lab/src/metrics.rs`

**Interfaces:**
- Consumes: `CauseOfEnd::Irruption` (Task 4), the committed fact (Task 5).
- Produces: an almanac line; a census column.

- [ ] **Step 1: Read `windows/lab/CLAUDE.md` before registering a metric**

It carries the registration trap. Registering a metric wrong is a known-cost mistake in this repo.

- [ ] **Step 2: Write the failing tests**

One asserting the almanac names irruptions when a world has them **and says nothing when it has none** — a line that always appears is not narration, it is a template. One asserting the census column exists and is populated.

- [ ] **Step 3: Run, verify they fail**

- [ ] **Step 4: Implement**

The almanac line must not name what came through. Read the existing residue lines in `windows/worldgen/src/lib.rs` near the `sealed ward` text for the register to match.

- [ ] **Step 5: Run, verify pass. Re-pin, fmt, gate, commit**

```
make rebaseline
make rebaseline-goldens
cargo fmt
make gate-commit
git add -A
git commit -m "feat(planes): the almanac and the census can see an irruption"
```

---

### Task 7: Does it cascade?

**A measurement whose null is publishable.** The spec preregisters this: if irruptions never cascade, *that is the headline*, reported as a finding — not a bar to move.

**Files:**
- Create: `windows/worldgen/tests/irruption_cascade.rs`

**Interfaces:**
- Consumes: everything above.
- Produces: the readout that goes in the chronicle.

- [ ] **Step 1: Write the probe**

Pooled across Task 1's panel, count and print:

1. irruptions total
2. irruptions landing on a patron seat (`Notability::Seat`, holding vassals)
3. vassals freed by those closures
4. freed vassals that themselves subsequently fail, and their causes

- [ ] **Step 2: Run once, inspect many**

Run: `cargo nextest run -p hornvale-worldgen --test irruption_cascade --no-capture > /tmp/hv-task7.log 2>&1; echo "exit=$?"`

- [ ] **Step 3: Apply the branch table**

```
irruptions on patron seats == 0 across the panel
      -> a FINDING. Report it as the headline: the mechanism exists and
         never reaches a seat. Do NOT re-weight anything to make it reach
         one. Record the count and stop.

vassals freed > 0, none subsequently fail
      -> a FINDING. The kingdom is FREED, not destroyed. Report the
         distinction plainly --- it is a more interesting result than the
         one the campaign hoped for, and it is the honest one.

freed vassals subsequently fail
      -> the cascade is real. Report the depth distribution, and state
         explicitly whether the cascade used machinery that already
         shipped (lift_portfolio + displacement) or anything this campaign
         added. Attribution is this project's top failure mode and a
         cascade is exactly where it goes wrong.
```

- [ ] **Step 4: Pin the readout as a witness, fmt, gate, commit**

Pin the figures as a committed witness with a doc comment naming what would change the verdict, so a later campaign that moves them has to read this one.

```
cargo fmt
make gate-commit
git add windows/worldgen/tests/irruption_cascade.rs
git commit -m "test(planes): the cascade readout"
```

---

### Task 8: Definition of Done

**Files:**
- Create: `book/src/chronicle/the-planes.md`; `docs/retrospectives/the-planes.md`; `docs/decisions/<next>-an-irruption-is-a-dated-fact.md`
- Modify: `book/src/SUMMARY.md`; `docs/superpowers/specs/2026-08-12-the-chorography-metaplan.md`; `book/src/frontier/idea-registry.md`; `docs/retrospectives/README.md`; `cli/tests/fixtures/` and `clients/game/core/tests/fixtures/` (keystone refreeze); possibly `book/src/open-questions.md`

**Interfaces:**
- Consumes: Task 7's readout.
- Produces: the campaign's durable record.

- [ ] **Step 1: Amend the metaplan's campaign-3 paragraph**

Spec §2 is the amendment text. Apply it to the metaplan **in place, with the original paragraph left visible next to the correction.** A spec that reads as though it were always right teaches nothing.

- [ ] **Step 2: Chronicle and retrospective**

Chronicle at `book/src/chronicle/the-planes.md`, name-only designation (decision 0026), wired into `SUMMARY.md`. Retrospective at `docs/retrospectives/the-planes.md` — process lessons, not product — plus a one-line entry in `docs/retrospectives/README.md`.

- [ ] **Step 3: Registry flips**

`MAP-irruption` flips `spec'd` → `shipped` and repoints **Where** at the chronicle. `MAP-underneath-is-the-mantle` flips `spec'd` → `shipped` (Task 0). Never delete a row.

- [ ] **Step 4: Decision record**

Number **contiguously from main's last at the time you write it**, and confirm the next free number at merge. A gap is legal since `81809fe5` dropped the contiguity check, but `decision_numbers_are_unique` still refuses duplicates, and **a collision is resolved by renumbering against the MERGED tree** — only it holds both copies.

- [ ] **Step 5: Refreeze the keystone fixtures FROM MAIN'S TIP**

Spec §6. These are a different thing from the golden pins re-pinned in Tasks 4–6: pins re-pin in the commit that drifts them; **keystones refreeze at merge**, so that identity invariants measure exactly this campaign's delta rather than aliasing a parallel campaign's physics into it.

`cli/tests/fixtures/world-seed-42.json` and the committed session snapshots. Do this **after** the final absorption of main, not before.

```
git log --oneline -1 origin/main
make rebaseline-goldens
git diff --stat -- cli/tests/fixtures/ clients/game/core/tests/fixtures/
```

```
fixtures moved     -> EXPECTED. Commit the refreeze with the absorption.
fixtures unmoved   -> state that plainly in the report. It is a possible
                      and legitimate outcome; it is NOT evidence the
                      refreeze was unnecessary, only that main did not
                      move them.
```

- [ ] **Step 6: Confidence Gradient**

Run: `grep -n -i "scar\|vestige\|underworld\|residue" book/src/open-questions.md`

```
a bet moved  -> re-score that chapter (decision 0030)
none moved   -> say so explicitly in the retrospective, HAVING ACTUALLY
                GREPPED. "No bet obviously moved" without the grep is the
                documented mistake.
```

- [ ] **Step 7: Full drift check, fmt, gate, commit**

```
make rebaseline
make rebaseline-goldens
git diff --exit-code -- $(grep -v '^#' docs/generated-paths.txt | grep -v '^$')
cargo fmt
make gate-commit
git add -A
git commit -m "docs(planes): chronicle, retrospective, metaplan amendment, decision record"
```

---

## Notes for the executor

- **Absorb main at every task boundary.** `make sluice-stage BRANCH=campaign/the-planes REF=<full-sha>`. The last campaign went ten boundaries with zero absorptions and was caught by a peer's board post rather than by any gate. A clean auto-merge is not evidence a premise survived.
- **You may override this plan.** Every defect in the last two campaigns originated in the plan text, and in all three cases where an implementer disagreed with a controller ruling, the implementer was right. If a step's premise is false, say so in your report and do what is correct.
- **Never tune a probe until it passes.** Investigate instead.
