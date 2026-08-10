# The Docket — a comparison record, and a verdict recoverable to it

**Status:** spec, awaiting G3 · **Date:** 2026-08-10 · **Branch:** `the-docket`
· **Base:** `337c16e2`

Follows The Armature. Where that campaign declared the frame and measured it
once, this one repairs the instrument that renders the verdict, under the
decision that campaign's own findings produced.

---

## 1. What this is

The Armature's D5 detector answers one question per declared link — *does the
observed band equal the declared class?* — and publishes the answer as one of
three names. That single question is doing the work of three, and the answer
throws away enough that a reader cannot get back to the facts underneath it.

This campaign splits the question. `detect_d5` computes an explicit
**comparison record** per declaration — testability, magnitude, sign, margin —
and *projects* that record to zero or more verdicts. `D5 strength` and
`D5 direction` retire; `D5 over-claim`, `D5 under-claim` and `D5 backwards`
replace them. The survey publishes the record itself, and the denominators the
verdicts are counted against.

It is a change to the instrument, not to the frame. `studies/expectations.json`
is byte-identical at the end.

## 2. Why a change already refused is reopened

`CENS-d5-backwards-taxonomy` records the refusal in the terms it deserves: the
taxonomy change was declined as **"tuning a vocabulary after seeing which rows
it moves."** That is the phase-order violation decision 0016 exists to prevent,
and it was the right call at the time. Reopening it needs new information, not
a fresh preference.

The new information is **decision 0119**, ratified after the refusal and out of
the same campaign. Its principle is that a reader who sees nothing must be able
to conclude exactly one thing, and that any outcome which would otherwise share
silence's channel needs a name of its own. The corollary the record does not
spell out, but which follows from it directly, is about the *non*-silent
channel: **a verdict must be recoverable to the facts that produced it.** A
name that cannot be inverted to the comparison behind it puts two different
worlds behind one word, which is silence's defect displaced one step.

`D5 strength` is not recoverable, in two independent ways:

- **It discards the sign.** Task 4c put the observed sign back into the
  *detail prose*, so a human reading the sentence can see it. Nothing
  machine-readable carries it. The verdict name is the thing counted, tallied,
  and quoted, and it says only that a band moved.
- **It conflates a declaration that overshot with one that undershot.** "I said
  dominant and got weak" and "I said moderate and got dominant" are opposite
  errors about the author's calibration. One is over-confidence in the model
  and the other is under-confidence, and the frame's own falsification clause
  turns on being able to tell them apart — a frame that only ever over-claims
  is a frame tuned to flatter itself, and you cannot notice that from a count
  of `19`.

Neither argument cites a row. Both follow from 0119 alone and would hold
against a census nobody had looked at. That is what makes this a reopening on
new information rather than a relitigation.

**And the campaign freezes its predicted effect before writing the code**
(§5), so the refusal's specific worry — a vocabulary chosen to move a
particular set of rows — is answered mechanically as well as in argument.

The campaign also closes a live violation of 0119 sitting inside the module
that ships it (§4.4), which is not a taxonomy question at all.

## 3. What the instrument does today, precisely

`detect_d5` iterates declarations, builds paired columns, and branches:

| condition | today |
|---|---|
| either column constant across paired worlds | `D5 unmeasurable` |
| fewer than two paired rows | **silent** |
| `pearson` returns `None` via the retained `var <= 0.0` backstop | **silent** |
| observed band ≠ declared class | `D5 strength` (sign named in prose only) |
| band matches, band ≠ `none`, sign opposite | `D5 direction` |
| band matches, sign agrees | silent |

Three separate facts — testability, magnitude, sign — are decided inside one
`if`/`else if` chain, so they cannot be reported independently, and two of the
rows route to silence for reasons that are not "the claim held".

## 4. Design

### 4.1 A comparison record, computed once

`detect_d5` gains an explicit intermediate. One record per declaration, in
declaration order:

```rust
pub struct D5Comparison {
    pub index: usize,          // 1-based position in expectations.json
    pub metric: String,
    pub tracks: String,
    pub declared: String,      // the declared class, verbatim
    pub direction: String,     // the declared sign, verbatim
    pub pairs: usize,
    pub r: Option<f64>,        // None exactly when not testable
    pub testability: Testability,
    pub magnitude: Magnitude,
    pub sign: Sign,
    pub margin: Option<f64>,   // None exactly when not testable
}
```

The three verdict axes are **enums, not strings**, so the projection table in
§4.2 is exhaustively matched and a later widening is enumerated by the
compiler rather than by a grep:

- `Testability` — `Testable` | `Untestable(Reason)`, where `Reason` is
  `MetricFrozen` | `TracksFrozen` | `BothFrozen` | `TooFewPairs` |
  `ZeroVariance`. The last two are §4.4's silence paths; `ZeroVariance` is the
  retained `var <= 0.0` backstop, which exists in the enum precisely because
  it must never again route to silence.
- `Magnitude` — `OverClaim` | `Match` | `UnderClaim` | `NotApplicable`.
  *Over-claim* means the declared class is **stronger** than the observed band;
  *under-claim* means the declared class is **weaker**.
- `Sign` — `Agrees` | `Backwards` | `NotComparable`.

**One structural invariant, asserted rather than assumed:** a record is
`Untestable(_)` **iff** `r` is `None`, **iff** `margin` is `None`, **iff**
`magnitude == NotApplicable` and `sign == NotComparable`. The converse does not
hold for `Sign` alone — a testable record is `NotComparable` whenever the
observed band is `none` or the declaration is signless — so the equivalence is
stated over the whole tuple, not axis by axis.

Comparing classes for "stronger" requires an ordinal over the closed set
`none < weak < moderate < strong < dominant`. That rank function is new code
over an existing frozen vocabulary: **`band_of`'s thresholds and
`DECLARED_CLASSES` do not move** (§6), and the rank is asserted to be exactly
the order `DECLARED_CLASSES` already lists.

`margin` is the distance from `|r|` to the **nearest band boundary**, where the
boundaries are `{0.1, 0.3, 0.5, 0.7}`. `0.0` and `1.0` are not boundaries —
`|r|` cannot cross them — so a row in the `none` or `dominant` band measures to
its single adjacent boundary.

The record is computed by `pub fn d5_comparisons(c, exps) -> Vec<D5Comparison>`.
`detect_d5` becomes that call plus a flat-map over a pure
`fn project(&D5Comparison) -> Vec<Finding>`, which is what §4.2's table can be
tested against directly, without a census.

### 4.2 Projection to verdicts

| record | findings emitted |
|---|---|
| `Untestable(_)` | `D5 unmeasurable`, naming the reason |
| `Testable` + `OverClaim` | `D5 over-claim` |
| `Testable` + `UnderClaim` | `D5 under-claim` |
| `Testable` + `Backwards` | `D5 backwards`, **independent of magnitude** |
| `Testable` + `Match` + (`Agrees` \| `NotComparable`) | **nothing** (the residual — no rule above applies) |

The rows above are independent rules that compose: a testable record that is
both `UnderClaim` and `Backwards` emits **two** findings. That is the whole
point of the decomposition, and §5's P2/P6 make it a falsifiable prediction
rather than an intention.

**Each finding's detail states its own axis and no other.** The magnitude
findings carry the declared class, the observed band, `r` and the pair count —
and **not** the "— and the sign is backwards" clause Task 4c added to
`D5 strength`, because that clause is now a finding of its own and stating it
twice would double-report one defect on the page. Symmetrically, the
`D5 backwards` detail states the declared and observed signs and does not
re-argue the band. The `D5 unmeasurable` detail for a **frozen column keeps
its present wording verbatim** ("… is frozen at *v* … across *n* paired
worlds"), so the six existing biology findings do not drift; the two new
reasons in §4.4 get their own sentences.

Two rules that must survive unchanged, both inherited:

- **`Sign` is `NotComparable` when the observed band is `none`.** The sign of a
  near-zero `r` is noise; reporting it manufactures findings. This is The
  Armature's §4.2 rule and it is preserved verbatim in behaviour.
- **`Sign` is `NotComparable` when the declared direction is `none`.** A claim
  of no relationship has no sign to contradict. `load_expectations` enforces
  `declared == "none"` ⟺ `direction == "none"` as a biconditional, so this case
  is exactly the two expect-none rows. It holds *regardless* of the observed
  band: an expect-none row that turns out coupled is a magnitude finding
  (`D5 under-claim` — declared weaker than observed), never a sign finding.
  That reading of "under-claim" for a spurious coupling is odd, and §11 raises
  it rather than inventing a fifth verdict for a case no row exercises today.

Verdict names sort as `D5 backwards` < `D5 over-claim` < `D5 under-claim` <
`D5 unmeasurable` (byte order: `d` precedes `m` in `under-`/`unmeasurable`), so
`detect`'s sort and the index's `BTreeSet` both order them that way.
`DECLARED_DETECTORS` gains the three new names and loses two, going from ten
entries to eleven; `guard::every_emitted_detector_name_is_declared` continues
to check `observed ⊆ declared`.

### 4.3 Populations as a first-class output

**The denominators cannot be derived from the findings**, because a declaration
that holds emits nothing. The Armature's headline null — "zero backwards links"
— was true of a denominator of three and was published against an implied
thirty; the chronicle had to correct that in prose. Prose is the wrong place
for a denominator.

So D5 returns a populations value alongside its findings:

| population | definition | today |
|---|---|---|
| declared | rows in `expectations.json` | 30 |
| testable | `Testability::Testable` | 24 |
| sign-comparable | testable **and** observed band ≠ `none` | 12 |
| sign-eligible | sign-comparable **and** `Magnitude::Match` | 3 |

`sign-eligible` is retained specifically because it is the denominator the
"zero backwards links" headline implicitly used and never published. Under the
new projection it stops being the denominator for `D5 backwards` — which now
counts against *sign-comparable* — and that change of denominator is itself
the thing the pair of numbers makes visible.

```rust
pub struct D5Populations { pub declared: usize, pub testable: usize,
                           pub sign_comparable: usize, pub sign_eligible: usize }
pub fn d5_populations(cs: &[D5Comparison]) -> D5Populations
```

### 4.4 Silence gets exactly one meaning

Two paths route "the instrument could not tell" into silence today, and both
become `D5 unmeasurable` with a detail naming **which**:

1. **Fewer than two paired rows.** Checked *before* the constancy test, not
   after. Order matters: a one-row pairing is trivially constant on both sides,
   so testing constancy first would publish "frozen at *v*" — a specific and
   false claim about the world — where the true statement is "the census does
   not hold enough paired worlds to say". A zero-row pairing takes the same
   branch.
2. **`pearson`'s retained `var <= 0.0` backstop.** It returns `None`, and
   `detect_d5` currently reads that `None` as silence. Under §4.1's record,
   `pearson` is reached only for a pairing already known to have two or more
   rows and no constant column, so a `None` from it can *only* be the variance
   backstop — and it becomes `Untestable(ZeroVariance)`, with a detail saying
   the variance guard fired and naming which side. There is no remaining path
   by which a `None` correlation reaches silence.

This closes `CENS-d5-variance-backstop-silent`, which is a *live* violation of
0119 inside the module that ships 0119 — the decision's own "cost accepted"
paragraph names it and declines to resolve it. After this, silence from D5
means the claim held, and nothing else.

Neither branch fires on today's census (§5's P5). That is a null with content:
it measures whether either was ever reachable, and it is the reason the repair
is worth making by argument rather than by observing a wrong number.

### 4.5 Margin published, and where it has to go

Row #28 (`climate-displacement-events` ~ `habitable-fraction`) sits **0.010**
from the `0.300` boundary. Row #15 sits 0.011 from `0.100`. Either crossing
changes which population a row belongs to, and The Armature could only record
that in a code comment and a registry cell.

Here is the constraint that shapes the answer: **#28 and #15 are silent rows.**
They match their declared band and agree in sign, so they emit no finding, and
a margin attached to findings would publish margins for exactly the rows whose
verdicts are least fragile while hiding the two most fragile. Margin therefore
cannot ride on the finding channel.

So the survey index gains **the docket**: one row per declared expectation, in
declaration order, carrying the comparison record.

| # | metric | tracks | declared | observed | r | magnitude | sign | margin |
|---|---|---|---|---|---|---|---|---|

Untestable rows render `—` for observed/`r`/margin and name their reason.
Declaration order — not margin order — keeps the generated diff reviewable
across regenerations and avoids a float sort in a rendered artifact entirely.
Findings still carry their own margin in the detail text, so a domain page
remains readable on its own.

This does not weaken §4.4. The docket is a **record**; findings are the
**verdict channel**. Silence in the verdict channel still means the claim
held; the docket says how narrowly.

### 4.6 The renderer seam

`render.rs` takes findings only:

```rust
pub fn render_index(c: &Census, findings: &[Finding]) -> String
```

It gains the comparisons:

```rust
pub fn render_index(c: &Census, findings: &[Finding], d5: &[D5Comparison]) -> String
```

and calls `d5_populations` itself. The renderer folds and formats; it computes
nothing about the world. Callers to update: `cli/src/main.rs`'s
`cmd_lab_domesday` (which already loads census, comparators and expectations,
so it can call `d5_comparisons` beside `detect`) and four call sites in
`render.rs`'s own tests (lines 766, 804, 832, 849 at the base commit).
`render_domain`'s signature is unchanged.

The union rule in `render_index` — `DECLARED_DETECTORS ∪ observed names` — is
untouched and is what keeps `D5 backwards | 3` and any future zero row
publishable.

## 5. Preregistration — and what kind of predictions these are

**Freeze before the code**, exactly as decision 0016 requires. But be honest
about the epistemic status of what is being frozen, because dressing it up
would be the same dishonesty in the other direction.

**These are refactor-invariance predictions, not physics predictions.** The
census is committed and already measured; The Armature published every one of
these correlations. Nothing here is blind and nothing here tests the world.
Their function is narrow and worth stating plainly: **to catch the
reclassification doing something unintended.** A reclassification that silently
moved a row's magnitude, or fired `D5 backwards` on a fourth row, or changed a
count nobody predicted, would otherwise look exactly like success — the tally
would still be internally consistent and the pages would still render.

The Armature's own retrospective is the precedent for naming this distinction
rather than blurring it: it separated "the frame was authored blind" from "the
re-measurement after The Signet's epoch was not blind, and did not need to be".
A prediction whose subject is a refactor is admissible evidence about the
refactor and no evidence at all about Hornvale.

### 5.1 How these were derived

Every number below was re-derived from `studies/expectations.json` and
`book/src/laboratory/generated/the-census/rows.csv` by an independent
reimplementation of `pearson`/`band_of`/`constant_value`, before this spec was
written — not read off The Armature's published pages.

**The arithmetic trap this project has now paid for twice:** Python's built-in
`sum()` is Neumaier-compensated (CPython 3.12+) and does **not** reproduce
Rust's `iter().sum::<f64>()`. A verification that uses it will disagree with
the instrument in the last digits, and — the case that actually matters — will
*not* reproduce the summation residue that defeated `pearson`'s original
variance guard. Any re-derivation must accumulate explicitly left to right.
The derivation behind §5.2 does.

### 5.2 THE FROZEN PREDICTIONS

| id | prediction |
|---|---|
| **P1** | Exactly **3** rows emit `D5 backwards`: **#8** (`habitable-fraction` ~ `mountain-coverage`, declared moderate negative, `r = +0.151`), **#10** (`shelf-fraction` ~ `ocean-fraction`, declared moderate positive, `r = −0.755`), **#13** (`shoreline-development` ~ `largest-continent-share`, declared moderate negative, `r = +0.130`). No fourth row. |
| **P2** | The 19 current `D5 strength` findings split **16 over-claims / 3 under-claims**. The three under-claims are #9 (`fertile-land-fraction` ~ `mean-land-temperature-c`, `+0.730`), #10 (`−0.755`) and #30 (`tribute-relations-standing` ~ `settlement-count`, `+0.951`). |
| **P3** | No row's **magnitude** classification changes. Every row that fires a magnitude verdict today fires one after, and every row silent on magnitude today stays silent on magnitude. `16 + 3 = 19` is the arithmetic that says so. |
| **P4** | Populations read **declared 30, testable 24, sign-comparable 12, sign-eligible 3**. |
| **P5** | *(a null)* The §4.4 silence repair moves **no** count. Neither the too-few-pairs branch nor the `var <= 0.0` backstop fires on today's census — minimum pairing across the thirty rows is 952 — so `D5 unmeasurable` stays at **6**. This also measures whether either branch was ever reachable. |
| **P6** | **25** rows emit at least one finding and **5** stay silent — unchanged — while the **total** D5 finding count rises **25 → 28**, because #8, #10 and #13 each carry two. Whole-survey findings go **136 → 139**. |
| **P7** | The three tightest margins are **#28 at 0.010** (`|r| = 0.310` against the `0.300` edge), **#15 at 0.011** (`0.111` against `0.100`), **#27 at 0.012** (`0.288` against `0.300`). |
| **P8** | Exactly **six** of the thirteen generated pages change: `index.md`, `climate.md`, `hydrology.md`, `settlement.md`, `demography.md`, `society.md`. The other seven — `astronomy`, `terrain`, `biology`, `religion`, `language`, `naming`, `history` — are **byte-identical**. `biology.md` is the interesting one: it holds six D5 findings, all `D5 unmeasurable`, whose name and detail wording §4.2 preserves, so a change there would mean the unmeasurable detail drifted. Counts on the base commit: `grep -c "D5 " book/src/domesday/*.md` reads astronomy 0, biology 6, climate 7, demography 2, history 0, hydrology 6, index 3, language 0, settlement 3, religion 0, naming 0, society 1, terrain 0. |

Derived per-domain consequences of P6, stated so the regenerated index can be
checked rather than accepted: Climate's weakness count goes **9 → 10** (#8's
`habitable-fraction` is a climate metric) and Hydrology's **9 → 11** (#10 and
#13 are both hydrology). Every other domain is unchanged.

**A correction to the brief this spec was written from, recorded because it is
the kind of thing that survives into a plan if nobody writes it down.** The
brief singled out #10 as "a wrong-band row that is *also* backwards, so it
appears in two buckets". That is true of **all three** backwards rows: #8 and
#13 are over-claims that are also backwards, and #10 is an under-claim that is
also backwards. No backwards row is a magnitude match. Which means the
acceptance criterion must be stated over all three (S6), not over #10 alone —
a check that only verified #10's double-count would pass against an
implementation that lost #8's and #13's.

That fact has a second consequence worth naming: **sign-eligible (3) and
backwards (3) are disjoint sets that happen to have the same cardinality.**
The three sign-eligible rows (#15, #25, #28) all agree; the three backwards
rows are all magnitude mismatches. A reader who sees `3` twice on the index
must not read it as the same three rows, and the docket table is what makes
that recoverable.

## 6. Non-goals and constraints

- **`studies/expectations.json` stays frozen.** The frame is The Armature's
  preregistration; this campaign changes the instrument, never the frame.
  Byte-identical at the end, evidenced by a pasted `git diff --exit-code`.
- **`band_of`'s thresholds and `DECLARED_CLASSES` are unchanged.** Retiring
  verdict *names* is in scope. Moving a *threshold* is not, and no finding of
  this campaign may be answered by moving one.
- **`DIRECTIONS` and `load_expectations`'s biconditional are unchanged.**
- **No census is re-run.** The Domesday is a pure read over the committed CSV.
  Never set `HV_CENSUS=1`; the once-per-campaign refresh is the controller's,
  through `scripts/census-run.sh` on the canonical host (decisions
  0063/0079/0081).
- **Not repairing anything the frame reveals.** The severed-coupling
  candidates stay open; repairing one needs its own preregistration.
- **Not new metrics, not new expectations, not a new detector D9.** D5 reports
  under more names; the detector roster stays eight.
- Determinism: `total_cmp` for any float ordering, no `HashMap`/`HashSet`,
  quantize at emit. The docket table introduces no new float-serialization
  boundary — correlations and margins are formatted at fixed precision
  (`{:+.3}` / `{:.3}`) exactly as D5's existing detail text already does.
- Rust edition 2024, `#![warn(missing_docs)]` on every new public item, field
  and variant. `type-audit:` tags on the new pub-boundary primitives:
  `index` → `bare-ok(index: index)`, `pairs` → `bare-ok(count: pairs)`,
  `r` → `bare-ok(ratio: r)`, `margin` → `bare-ok(ratio: margin)`,
  `declared`/`direction`/`metric`/`tracks` → `bare-ok(identifier-text: …)`,
  the four `D5Populations` fields → `bare-ok(count: …)`. The type-audit
  **report** drifts on any new pub boundary and is regenerated in the same
  commit as the change that drifts it.
- **Registry IDs may not appear anywhere in `book/src` outside
  `book/src/frontier/`.** `docs_consistency::the_book_carries_no_registry_ids_
  or_process_vocabulary` scans `book/src` only, so the ban binds The Docket's
  chronicle and its Confidence Gradient edit but not this spec — specs and
  plans under `docs/` cite IDs freely and by long precedent, which is why they
  appear in §2, §4.4 and §10.2 here and must not appear in §10.1's book work.
  The check is stricter than a reader might infer from its name: it fires on
  the *first* registry-shaped token in a non-frontier page.

## 7. Preregistered success criteria

- **S1.** `git diff 337c16e2 -- studies/expectations.json` is empty at close,
  and the output is pasted, not asserted. (If the branch absorbs main first,
  the comparison is against the absorbed main's `expectations.json`, which is
  byte-identical to this base — check that, do not assume it.)
- **S2.** `band_of`, `DECLARED_CLASSES`, `DIRECTIONS` and
  `load_expectations`'s validation are unchanged; `band_of_pins_the_
  conventional_edges` passes untouched. A test asserts the new class rank is
  exactly `DECLARED_CLASSES`' order, so the rank cannot silently re-order the
  frozen vocabulary.
- **S3.** `d5_comparisons` returns exactly one record per declaration, in
  declaration order, for a synthetic census; each of the four axes is asserted
  directly on fixtures, without the live census.
- **S4.** `project` is a pure function and is exercised by a table covering
  every combination in §4.2, including both `NotComparable` routes and the
  no-finding case.
- **S5.** `D5 strength` and `D5 direction` appear nowhere under `windows/`,
  `cli/` (zero today, and must stay zero) or `book/src/domesday/` after the
  change;
  `every_emitted_detector_name_is_declared` is green and
  `DECLARED_DETECTORS` carries the three new names.
- **S6. The decomposition actually happened.** On the live census the D5
  tallies read `D5 over-claim` 16, `D5 under-claim` 3, `D5 backwards` 3,
  `D5 unmeasurable` 6 — and a test asserts that **each of #8, #10 and #13
  carries two findings**, by naming all three metric/driver pairs. *If the
  counts do not double-count all three, the decomposition did not happen*
  and the campaign has shipped a rename.
- **S7.** Populations render on the index as declared 30 / testable 24 /
  sign-comparable 12 / sign-eligible 3, computed — not restated — and a test
  reads them out of the rendered page.
- **S8.** The docket table renders one row per declaration with a margin for
  every testable row, and #28's margin renders as `0.010`.
- **S9.** Both §4.4 silence paths report `D5 unmeasurable` with details that
  distinguish them from each other and from a frozen column. Unit tests cover
  a one-row pairing, a zero-row pairing, and a synthetic `var <= 0.0` case.
  The one-row case asserts the detail does **not** claim a frozen value.
- **S10.** The positive control in §9 passes, including its mutation.
- **S11.** `make rebaseline` regenerates cleanly and the drift check is green
  across `book/src/domesday/`, `docs/audits/`, `docs/digest/` and the rest of
  the enumerated set; `make gate` is green; the regenerated index matches P6's
  per-domain arithmetic and the regenerated tree matches P8's changed/unchanged
  partition (`git diff --stat book/src/domesday/` pasted, not asserted).
- **S12.** The book sweep in §10.1 and the registry updates in §10.2 are
  complete, with the grep that proves the sweep pasted.

## 8. Falsification

**What would mean the decomposition was a mistake, stated before the code:**

1. **If over-claims + under-claims ≠ 19** — the reclassification did something
   other than partition an existing verdict. It is a defect to diagnose, not a
   discovery to publish, and P3 is the prediction it falsifies.
2. **If `D5 backwards` fires on a row other than #8, #10, #13** — the sign rule
   is doing something the design did not intend, most likely by dropping one of
   the two `NotComparable` guards. A fourth backwards row on an unchanged
   census is a bug report about this campaign.
3. **If no row double-counts** — the two axes are still fused and the campaign
   has renamed `D5 strength` to two things without decomposing it. Report that
   and revert; a cosmetic vocabulary change is worse than none, because it
   costs a rename and buys nothing.
4. **If a reader cannot recover a verdict to its record** — the campaign's own
   premise. If, having landed, the survey's D5 section is *harder* to use than
   the three-name version, the honest response is to say so in the chronicle
   rather than to defend the vocabulary. The specific failure mode to watch is
   verdict proliferation: four D5 names plus a thirty-row table may bury the
   three findings that matter under a record nobody reads.

And the inherited one, which still binds: **no threshold moves to rescue a
prediction.** If a margin turns out to sit on the wrong side of a boundary,
that is a finding about the census, not an argument about `band_of`.

## 9. Positive control — the new verdict must be shown able to fail

`D5 backwards` observed green is worth nothing; a guard that cannot fail is the
family this module has now produced eight instances of. Four demonstrations,
all required:

- **Able to fire.** A synthetic census whose two columns are anti-correlated at
  `|r| ≈ 1` against a declaration of `moderate positive` must emit **both**
  `D5 under-claim` and `D5 backwards` — two findings, asserted by name. This is
  #10's shape in miniature and it fires on the *magnitude-mismatch* path, which
  is precisely the path the old `D5 direction` could not reach.
- **Able to fail, by mutation.** Restore the old rule — require the observed
  band to match the declared class before comparing signs — and the test above
  must go **red**. The red output is pasted into the campaign ledger and the
  chronicle. A test asserted to be a regression guard without having been seen
  to fail is not one.
- **Run against the old code.** The Armature's retrospective §6 records a test
  that was green before the feature existed. Every new test in this campaign is
  run against pre-change `detect.rs` and required to fail, or its passing is
  explained.
- **Negative controls, also required.** A near-zero `r` whose raw sign opposes
  the declaration must **not** emit `D5 backwards` (band `none` ⇒
  `NotComparable`), and an expect-none row must never emit `D5 backwards`
  whatever the observed band.

## 10. Two obligations this campaign carries

### 10.1 Book freshness (decision 0013)

Retiring two verdict names strands The Armature's chronicle — published one day
earlier — on vocabulary that no longer exists. **The chronicle is a dated
account of what was measured and must not be rewritten**; the same rule that
made re-fitting the frame unthinkable makes back-dating its prose unthinkable.
So: The Docket's chronicle carries the rename and its reasoning, and The
Armature's entry gets a **one-line forward pointer** at the point where
`D5 direction | 0` appears.

Every site naming a retiring verdict, from
`grep -rn "D5 strength\|D5 direction" book/ docs/ windows/ cli/` on the base
commit:

| site | kind | action |
|---|---|---|
| `book/src/domesday/index.md` (2), `climate.md` (7), `hydrology.md` (6), `settlement.md` (3), `demography.md` (2), `society.md` (1) | **generated** | regenerated by `hornvale lab domesday`; no hand edit — but the diff is reviewed against P6, not accepted blind |
| `windows/lab/src/domesday/detect.rs` (24) | code | the change itself |
| `windows/lab/src/domesday/render.rs` (2) | code/comments | update the two comments naming `D5 direction` as the headline null |
| `book/src/chronicle/the-armature.md:229` | dated chronicle | **not rewritten**; one-line forward pointer added |
| `book/src/frontier/idea-registry.md:1358` | registry | §10.2 |
| `docs/retrospectives/the-armature.md:118,166` | dated retrospective | **not rewritten** |
| `docs/superpowers/plans/2026-08-09-the-armature.md` (13), `docs/superpowers/specs/2026-08-09-the-armature-design.md` (2) | dated campaign records | **not rewritten** |

Line numbers are as at the base commit. Three further sites were checked and
hold no verbatim occurrence, but are adjacent enough that the sweep must read
them rather than trust the grep:

- **`book/src/open-questions.md`** (the Confidence Gradient) — line 237
  describes the historical defect as "bare strength mismatches", which stays
  true of the past, and line 255 names `D5 unmeasurable`, which is not
  retiring. The chapter's cannot-fire-family section is where 0119's principle
  is stated as a design rule, and this campaign extends that rule to the
  non-silent channel. Decision 0030 therefore applies: **re-score and extend
  that chapter as part of the sweep.**
- **`book/src/chronicle/the-domesday.md:78`** — "the mis-declared-strength
  detector", descriptive prose in a dated chronicle. Left alone.
- **`book/src/laboratory/`** — grepped; no occurrence of either name. The
  laboratory overview does not enumerate detector verdicts.

### 10.2 Registry (rows flip status and repoint **Where**; never delete)

| row | action |
|---|---|
| `CENS-d5-backwards-taxonomy` | **resolved.** Status flips; the Idea cell keeps the refusal and its reason and records that 0119 supplied the new information; **Where** repoints to The Docket's chronicle. |
| `CENS-d5-variance-backstop-silent` | **resolved.** Both silence paths now report `D5 unmeasurable`; **Where** repoints. |
| `CENS-declared-causal-frame` | **amended.** Its open clause ("two silent rows sit within 0.011 of a band edge, and either crossing takes the direction denominator below 3") is superseded in form: the margin and both denominators are now published on the index. The clause's *substance* — that a crossing changes what the null means — stands, and the row says where to read it. |
| `CENS-severed-terrain-couplings` | **untouched in substance.** Its seven rows are magnitude findings and none of them moves. Worth a re-read only to confirm the quoted correlations still match after regeneration. |
| `BIO-climate-links-untestable` | **untouched.** The six unmeasurable rows are unchanged (P5), and the row remains the standing acceptance test for the biology repair. |

No row is deleted. A resolved row keeps its Idea text; the resolution is
recorded, not substituted for it.

## 11. Risks

| risk | mitigation |
|---|---|
| The vocabulary is being chosen to move known rows | §5 freezes the predicted effect before the code; §2 grounds the change in 0119 without citing a row; §8's clause 3 fails the campaign if the change is cosmetic |
| Verdict proliferation makes the survey less legible | §8's clause 4 names it as a falsification condition rather than a thing to argue away at the close; the docket table is one section, not per-domain |
| The rank function quietly re-orders or re-thresholds the classes | S2 asserts the rank against `DECLARED_CLASSES`, and `band_of`'s edge test is untouched |
| The new `D5 backwards` branch is green but cannot fire | §9's mutation, plus the run-against-old-code rule |
| The one-row pairing reports "frozen at *v*" | §4.4's explicit ordering, plus S9's assertion on the detail text |
| A regenerated artifact accepted blind | P6's per-domain arithmetic (Climate 9→10, Hydrology 9→11) and P8's changed/unchanged partition give the diff a predicted shape to be checked against |
| Two campaigns land in `book/src/domesday/` at once | a generated artifact has no merge; regenerate after any absorption rather than resolving a conflict |
| The renderer signature change ripples further than expected | `render_domain` is untouched; `render_index`'s callers are `cmd_lab_domesday` and four test call sites, enumerated in §4.6 |

## 12. Open — for G3

- **`D5 spurious`.** An expect-none row that turns out coupled reports
  `D5 under-claim` under §4.2 — formally correct ("declared weaker than
  observed") and semantically odd, since the claim was that no relationship
  exists. 0119's logic arguably wants its own name for it: *the physics
  forbids this and it happened* is a different statement from *I said moderate
  and got dominant*. Against that: neither expect-none row fires today, so
  adding the verdict now means adding an **unreachable branch**, which 0119's
  own cost paragraph says must be justified rather than trusted. My
  recommendation is to keep `D5 under-claim` for v1 with the detail text saying
  "declared no relationship" explicitly, and to register the question. It is
  Nathan's call.
- **The docket table's size.** Thirty rows and nine columns on the index page,
  against three findings that actually moved. The alternative is to publish
  only the populations line plus margins for the testable rows, and to leave
  the full record unrendered. I recommend the full table — the campaign's
  premise is that a verdict must be recoverable, and a partial record is a
  partial recovery — but it is the largest single addition to a published page
  this campaign makes.
- **Where the margin's *usefulness* is asserted.** §4.5 argues margin matters
  because #28 could cross. Nothing tests that a crossing would be noticed; the
  proof would be a synthetic census that moves a row across a boundary and a
  test that the docket reports the new band. Worth one task or worth
  registering — I lean to including it, since a published number nobody
  verifies is the shape of defect this module keeps producing.
