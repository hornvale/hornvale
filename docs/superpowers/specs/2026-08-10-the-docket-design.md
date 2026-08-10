# The Docket — a comparison record, and a verdict recoverable to it

**Status:** spec, awaiting G3 (revised post-ideonomy) · **Date:** 2026-08-10
· **Branch:** `the-docket` · **Frame base:** `337c16e2` · **Tree base:**
`d6caabd0` (main absorbed)

Follows The Armature. Where that campaign declared the frame and measured it
once, this one repairs the instrument that renders the verdict, under the
decision that campaign's own findings produced.

> **Revision note.** This spec was first written against three magnitude
> terms and a thirty-row published table. An ideonomy pass on the two G3
> opens overturned both (`.superpowers/sdd/decision-ledger-addendum.md`,
> entries #5–#7): the magnitude axis takes **five** terms, and margin leaves
> the page for a tripwire, a two-row list and a generated record file. Every
> number below has been re-derived against the absorbed tree, not carried
> over.

---

## 1. What this is

The Armature's D5 detector answers one question per declared link — *does the
observed band equal the declared class?* — and publishes the answer as one of
three names. That single question is doing the work of three, and the answer
throws away enough that a reader cannot get back to the facts underneath it.

This campaign splits the question. `detect_d5` computes an explicit
**comparison record** per declaration — testability, magnitude, sign, margin —
and *projects* that record to zero or more verdicts. `D5 strength` and
`D5 direction` retire. Six names replace them: `D5 severed`,
`D5 over-claim`, `D5 under-claim`, `D5 spurious`, `D5 backwards` and the
unchanged `D5 unmeasurable`. The survey publishes the denominators those
verdicts are counted against, and the full record ships beside the pages as a
generated, drift-checked file.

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

### 2.1 The second reopening: the project already owns the missing words

The ideonomy pass laid the magnitude axis out as a **saturated grid** —
declared class × observed band, every cell required to carry a verdict name —
and the grid showed that the three-term vocabulary is not merely lossy but
*misnamed on its largest family*:

```
                              OBSERVED
                 none     weak    moderate  strong  dominant
               +--------+--------+--------+--------+--------+
      none     | match  |spurious|spurious|spurious|spurious|
  D   weak     |SEVERED | match  | under  | under  | under  |
  E   moderate |SEVERED | over   | match  | under  | under  |
  C   strong   |SEVERED | over   | over   | match  | under  |
  L   dominant |SEVERED | over   | over   | over   | match  |
               +--------+--------+--------+--------+--------+
```

The left column — *declared a link, observed nothing* — holds **ten of the
nineteen** magnitude findings on today's census, the single largest family,
and the current vocabulary calls it `D5 strength`, the same word it gives to
"I said strong and got weak". The top row is its mirror: declared no link,
observed one.

**Both words already exist in the project's prose and neither ever reached the
code.** Verified by reading the sources, not from memory:

- `docs/superpowers/specs/2026-08-09-the-armature-design.md` §1, fourth
  paragraph: *"The payoff is that a severed link becomes a **finding** rather
  than an absence."* (The brief this revision was written from said §1 "opens
  with" that sentence; it does not — §1 opens on The Domesday's inability to
  report what fails to cause what. The sentence itself is quoted accurately.)
- The same spec, §4.3 *Expect-none claims*: *"These test for **spurious**
  coupling — a link the physics forbids but the implementation might create."*
- The registry row is literally `CENS-severed-terrain-couplings`
  (`book/src/frontier/idea-registry.md`, line 1364 at the tree base).

So the campaign's most-cited result had to be written as a sentence because
the instrument had no column for it — and The Armature's chronicle says so out
loud, in the passage that partitions the twenty-five firings: *"Six, four,
three, two and ten: the twenty-five firings partition without remainder.
(That partition is the author's judgement, not a measurement; the measurement
is the table.)"* Naming `severed` converts that judgement into the
measurement. `D5 severed | 10` is a counted column where a prose cluster used
to be.

The registry row and the column reconcile exactly, and the difference is
informative rather than a discrepancy: the row counts **seven** declared
*moderate* links below `|r| = 0.1`; the column counts **ten**, because three
more (#3, #5, #14) were declared only *weak*. The chronicle already draws that
distinction in prose and declines to offer the weak three as evidence. The
column carries both and the record says which is which.

**This retires the earlier objection to `D5 spurious`.** The first draft of
this spec declined to add it on the grounds that 0119's own cost paragraph
warns against unreachable branches invented on spec. That reasoning does not
survive the grid: `spurious` is not invented, it is the **mirror edge of a
column carrying ten findings**, and symmetry — not speculation — is what
justifies it. Its emptiness is then informative rather than decorative. Today
the survey reports "the frame invented no coupling that the implementation
does not have" as a prose sentence over two silent rows; after this campaign
it reports `D5 spurious | 0`, which is the same claim in the channel 0119
requires. The branch is reachable in principle — either expect-none row rising
above `|r| = 0.1` fires it — and empty in fact.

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

The fourth row of that table is the one the grid indicts. `observed band ≠
declared class` is a single condition covering four distinct relationships,
and on today's census the majority of its hits are the one relationship it
names least well.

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
    pub observed: Option<&'static str>, // the observed band, None when not testable
    pub testability: Testability,
    pub magnitude: Magnitude,
    pub sign: Sign,
    pub margin: Option<f64>,   // None exactly when not testable
    pub nearest_boundary: Option<f64>, // which edge `margin` measures to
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
- `Magnitude` — `Severed` | `Over` | `Match` | `Under` | `Spurious` |
  `NotApplicable`. Defined over the ordinal rank of the declared class `d` and
  the observed band `o` (§4.1a), with the two edges taking precedence over the
  ordinal comparison:

  | condition | variant |
  |---|---|
  | `d > 0 && o == 0` | `Severed` — declared a link, observed none |
  | `d == 0 && o > 0` | `Spurious` — declared none, observed a link |
  | `d > o` (both non-zero) | `Over` — observed below declared |
  | `d < o` (both non-zero, `d > 0`) | `Under` — observed above declared |
  | `d == o` | `Match` |
  | not testable | `NotApplicable` |

  The first two rows are written first and are not an optimisation: without
  them, `Severed` would fall to `Over` and `Spurious` to `Under`, which is
  exactly the collapse §2.1 exists to undo.
- `Sign` — `Agrees` | `Backwards` | `NotComparable`.

**One structural invariant, asserted rather than assumed:** a record is
`Untestable(_)` **iff** `r` is `None`, **iff** `observed` is `None`, **iff**
`margin` is `None`, **iff** `nearest_boundary` is `None`, **iff**
`magnitude == NotApplicable` and `sign == NotComparable`. The converse does not
hold for `Sign` alone — a testable record is `NotComparable` whenever the
observed band is `none` or the declaration is signless — so the equivalence is
stated over the whole tuple, not axis by axis. It does not hold for `Magnitude`
alone either: `NotApplicable` is reserved for untestable records and is never
the verdict on a measured one.

#### 4.1a The rank, the margin, and their tie-breaks

Comparing classes for "stronger" requires an ordinal over the closed set
`none < weak < moderate < strong < dominant`. That rank function is new code
over an existing frozen vocabulary: **`band_of`'s thresholds and
`DECLARED_CLASSES` do not move** (§6), and the rank is asserted against that
constant rather than against a second hand-written list. **Mind the
direction:** `DECLARED_CLASSES` is `["dominant", "strong", "moderate",
"weak", "none"]` — strongest *first* — so `rank(c)` must equal
`DECLARED_CLASSES.len() - 1 - position(c)`, i.e. the reverse of its index
order. The assertion is written that way round, over the whole constant, so
that a future reordering of `DECLARED_CLASSES` cannot leave the rank silently
disagreeing with it.

`margin` is the distance from `|r|` to the **nearest band boundary**, where the
boundaries are `{0.1, 0.3, 0.5, 0.7}`. `0.0` and `1.0` are not boundaries —
`|r|` cannot cross them — so a row in the `none` or `dominant` band measures to
its single adjacent boundary. Excluding them is not cosmetic: treating `0.0` as
a boundary would report #6's margin as `0.000`, which reads as "on the edge of
a reclassification" when the row is in fact as far from one as the axis allows.

**Ties are broken toward the lower boundary.** `|r| = 0.2` is equidistant from
`0.1` and `0.3`; `nearest_boundary` is then `0.1`. The selection is an explicit
scan over the four boundaries keeping the first strict improvement, not a sort
— there is no float ordering to make deterministic, and no `total_cmp` needed
at this seam. (`total_cmp` *is* needed at the one place §4.5b sorts; it is
named there.)

The record is computed by `pub fn d5_comparisons(c, exps) -> Vec<D5Comparison>`.
`detect_d5` becomes that call plus a flat-map over a pure
`fn project(&D5Comparison) -> Vec<Finding>`, which is what §4.2's table can be
tested against directly, without a census.

### 4.2 Projection to verdicts

| record | findings emitted |
|---|---|
| `Untestable(_)` | `D5 unmeasurable`, naming the reason |
| `Testable` + `Severed` | `D5 severed` |
| `Testable` + `Over` | `D5 over-claim` |
| `Testable` + `Under` | `D5 under-claim` |
| `Testable` + `Spurious` | `D5 spurious` |
| `Testable` + `Backwards` | `D5 backwards`, **independent of magnitude** |
| `Testable` + `Match` + (`Agrees` \| `NotComparable`) | **nothing** (the residual — no magnitude rule above applies and the sign is not backwards) |

The magnitude rules are mutually exclusive; the sign rule composes with all of
them. A testable record that is both `Under` and `Backwards` emits **two**
findings. That is the whole point of the decomposition, and §5's P3/P7 make it
a falsifiable prediction rather than an intention.

**Each finding's detail states its own axis and no other.** The magnitude
findings carry the declared class, the observed band, `r` and the pair count —
and **not** the "— and the sign is backwards" clause Task 4c added to
`D5 strength`, because that clause is now a finding of its own and stating it
twice would double-report one defect on the page. Symmetrically, the
`D5 backwards` detail states the declared and observed signs and does not
re-argue the band.

Three detail-wording rules, each load-bearing for a prediction:

- The `D5 unmeasurable` detail for a **frozen column keeps its present wording
  verbatim** ("… is frozen at *v* … across *n* paired worlds"), so the six
  existing biology findings do not drift and `biology.md` stays byte-identical
  (P9). The two new reasons in §4.4 get their own sentences.
- `D5 severed` renders `|r|` unsigned (`|r| = 0.058`), exactly as the present
  `none`-band branch does, because the sign of a near-zero `r` is noise and
  the severed column is precisely the `none` column. A severed detail that
  printed `r = +0.058` would publish a number the instrument declines to
  claim — the failure The Armature's retrospective records against its own
  chronicle prose.
- `D5 spurious` states "declared **no** relationship" explicitly rather than
  rendering `none` as if it were a band, since the whole content of the
  finding is that a forbidden coupling appeared.

Two rules that must survive unchanged, both inherited:

- **`Sign` is `NotComparable` when the observed band is `none`.** The sign of a
  near-zero `r` is noise; reporting it manufactures findings. This is The
  Armature's §4.2 rule and it is preserved verbatim in behaviour. It is also
  the rule that makes the entire `Severed` column signless — see §4.3a.
- **`Sign` is `NotComparable` when the declared direction is `none`.** A claim
  of no relationship has no sign to contradict. `load_expectations` enforces
  `declared == "none"` ⟺ `direction == "none"` as a biconditional, so this case
  is exactly the two expect-none rows. It holds *regardless* of the observed
  band: an expect-none row that turns out coupled emits `D5 spurious` alone,
  never a sign finding.

Verdict names sort in byte order as `D5 backwards` < `D5 over-claim` <
`D5 severed` < `D5 spurious` < `D5 under-claim` < `D5 unmeasurable`
(`severed` before `spurious` on `e` < `p`; `under-claim` before
`unmeasurable` on `d` < `m`), so `detect`'s sort and the index's `BTreeSet`
both order them that way. `DECLARED_DETECTORS` loses two names and gains five,
going from **ten entries to thirteen**;
`guard::every_emitted_detector_name_is_declared` continues to check
`observed ⊆ declared` and is unmodified.

**A consequence of the new sort that a reviewer must not misread.** Within one
metric, `detect` sorts by detector name and the sort is stable, so today two
`D5 strength` findings on the same metric render in declaration order. After
the split they render in *verdict-name* order. On `climate.md`,
`habitable-fraction`'s two findings (#2 severed, #8 over-claim + backwards)
therefore reorder. **Line movement in the regenerated pages is expected;
line loss is not.** P9's per-page counts are what distinguishes them.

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

Two reconciliations the index states so a reader can check the page against
itself:

- **`testable` is the magnitude denominator.** Every testable record carries
  exactly one magnitude verdict, so `severed + over + under + spurious +
  match = testable`: `10 + 6 + 3 + 0 + 5 = 24`.
- **`sign-comparable` is the sign denominator.** `agrees + backwards =
  sign-comparable`: `9 + 3 = 12`.

`sign-eligible` is retained specifically because it is the denominator the
"zero backwards links" headline implicitly used and never published. Under the
new projection it stops being the denominator for `D5 backwards` — which now
counts against *sign-comparable* — and that change of denominator is itself
the thing the pair of numbers makes visible.

```rust
pub struct D5Populations { pub declared: usize, pub testable: usize,
                           pub sign_comparable: usize, pub sign_eligible: usize }
```

#### 4.3a Why the sign denominator is small — and what that is a fact about

*(Addendum finding #7. Not a decision; a result the chronicle must carry.)*

The obvious reading of "12 of 24 rows reach a sign comparison" is that the
guard is fussy. It is not. **Sign is undefined on the entire `none` column of
the grid, and that column is where most of the world is.** Of the twelve
testable rows that are not sign-comparable, **ten are severed** and two are
expect-none rows that came out uncoupled. You cannot ask which way a wire runs
where there is no wire.

So the denominator is small **not because of a quirk in a branch condition but
because the world is mostly severed**. This reframes The Armature's "zero
backwards links, and that is zero out of three" from an artifact of the
detector into a consequence of the measurement: the sign axis is narrow
because the magnitude axis found so little to sign. Under the old vocabulary
that sentence could not be written from the published numbers, because the
`none` column had no name and therefore no count. Under the new one it is
`10` and `12` on the same page.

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

Neither branch fires on today's census (§5's P6). That is a null with content:
it measures whether either was ever reachable, and it is the reason the repair
is worth making by argument rather than by observing a wrong number.

### 4.5 Margin: a tripwire, a two-row list, and a record file

The first draft of this spec put the margin on the index as a thirty-row,
nine-column table. That is withdrawn. **Margin is a sibling of the verdict,
not a column of it**: a verdict is a statement about the *claim*, a margin is a
statement about the *instrument's confidence in its own classification*. They
answer to different readers and they move on different clocks, and folding one
into the other is what made the thirty-row table look necessary.

Three probes converged on withdrawing it (addendum #6). The decisive one is
**rate**: a margin is a derivative, and the survey is memoryless. A derivative
published with no history is unactionable — a reader sees `0.010` and has no
way to know whether the row is settling or approaching. And the census clock
has already been measured *faster than a campaign*: The Signet replaced the
census under The Armature mid-close. Fragility is therefore urgent, and a
static table is the wrong instrument for the fastest-moving clock in the
artifact.

So margin splits three ways: a check that costs no page, a list short enough
to read, and a record complete enough to build a history from later.

#### 4.5a The drift evidence these thresholds are set against

Both thresholds below are set against a measurement made for this spec, not
against a preference. The frozen frame was run over the **seven committed
censuses** from `4731b926` to `0af883d7` (six refresh transitions; **no census
was re-run** — each version was read out of git history with `git show`).
Command and full output are in the campaign scratch; the derivation script
accumulates strictly left to right (§5.1).

| quantity | value |
|---|---|
| non-frozen row-transitions examined | 136 (rows #16–21 are frozen throughout) |
| transitions where `r` moved at all | 16 |
| nonzero `\|Δr\|` — min / median / p90 / max | 0.00096 / **0.0184** / 0.032 / 0.0797 |
| rows #1–#21 | **never moved**, to the last digit, across all six refreshes |
| band-boundary crossings observed | 2, both on row #27 (`weak → moderate → weak`) |
| tightest margin seen anywhere in the window | **0.0071**, row #27, immediately before it crossed `0.300` |

Three things follow, and they shape everything below.

1. **A refresh that touches a row typically moves it ~0.018.** That is larger
   than *any* margin on today's census. Fragility is not hypothetical.
2. **A threshold set from that drift scale would be red on arrival.** Four
   rows (#28 0.010, #15 0.011, #27 0.012, #11 0.017) already sit within one
   median refresh of a band edge. A tripwire cannot be a risk threshold.
3. **Today's tightest margin is not the tightest this frame has seen.** #27
   sat at 0.0071 for four consecutive censuses and then crossed. Any threshold
   calibrated on today alone would encode today as normal.

#### 4.5b (a) The pinned tripwire

A constant beside the detector, asserted in the live-acceptance test that
already exists (`the_live_census_reproduces_the_preregistered_findings`, in
`windows/lab/src/domesday/detect.rs`'s test module — the test that already
goes red to force investigation when a count moves):

```rust
/// No declared row may sit closer than this to a band boundary without a
/// human looking. See spec §4.5b for the derivation.
pub const MIN_BAND_MARGIN: f64 = 0.005;
```

The assertion is over **every** boundary, not only the `none` edge: today's
binding row is #28 against `0.300`, which is precisely why the tripwire and
§4.5c's list are different instruments rather than one written twice.

**Why 0.005, stated so the fit is visible rather than hidden.** Two facts
bound the threshold from above:

- it must be green on today's census, whose tightest margin is **0.0096**; and
- it must be green against the census history in §4.5a, whose tightest margin
  is **0.0071** — otherwise the pin encodes "today is normal" and would have
  been red for four consecutive censuses in the recent past.

`0.007` also satisfies both, and was rejected: it clears the tightest state
the frame has actually produced by `0.0001`, so it is a pin on a coin flip and
would fire on ordinary variation rather than on a new extreme. `0.005` sits
about 30 % below that state — it cannot fire on anything this frame has yet
produced, and fires only on a census strictly tighter than any observed.

That *is* a fit to the data, and naming it is better than dressing it as a
principle: the objective being fitted is **maximum sensitivity subject to
being green against the observed history**, not a desired verdict, and the
record file makes the fit auditable rather than asserted. If a later campaign
accumulates enough record files to measure the margin distribution properly,
re-deriving this constant from that history is an improvement, not a
relitigation — but it is re-derived, never loosened to clear a red run (§8).

**What it can and cannot do, said plainly.** With a median refresh move of
0.018, a row can go from a margin of 0.02 to across a boundary without ever
being observed inside 0.005. The tripwire is therefore **a floor on how close
the census may sit to an edge without a human looking — not a predictor of the
next crossing.** The crossing itself is already caught, by the tally pins in
the same test: a band change moves a verdict and moves a count. The tripwire
covers the case those pins cannot see, which is a row approaching an edge and
stopping there.

The tripwire must be shown able to fire (§9), not merely observed green.

#### 4.5c (b) The published list — margins to the `none` boundary only

One boundary is qualitatively unlike the other three. Crossing `0.300`,
`0.500` or `0.700` relabels a verdict. Crossing `0.100` **moves a row into or
out of the sign axis entirely**, and flips it between `severed`/`spurious` and
a signed magnitude verdict. It is a change of which questions the row can be
asked, not a change of answer — so it is the one margin the index publishes.

The index publishes, for every testable row whose `|r|` lies within a stated
window of `0.100`:

```rust
/// One typical census refresh, rounded from the 0.0184 median in §4.5a.
/// Rows this close to the `none` edge could change sign-eligibility on the
/// next refresh.
pub const NONE_EDGE_WINDOW: f64 = 0.020;
```

Today that is exactly two rows, and they sit on opposite sides — which is why
the list is worth a section rather than a sentence:

| # | metric ~ tracks | `\|r\|` | distance to `0.100` | today | a crossing would make it |
|---|---|---|---|---|---|
| 15 | `karst-fraction` ~ `mean-land-temperature-c` | 0.111 | **0.011** | weak, match, sign-comparable | severed, and off the sign axis |
| 11 | `waterfall-count` ~ `mountain-coverage` | 0.083 | **0.017** | none, severed | a signed weak link, and on the sign axis |

Rules for the section, all of which must be tested:

- **Ordering** is ascending by distance to `0.100`, tie-broken by declaration
  index. This is the one place the campaign sorts floats in a rendered
  artifact, so it uses `total_cmp` with the index tie-break, and a test covers
  the tie.
- **An empty list renders an explicit sentence** — "No declared row lies
  within 0.020 of the `none` boundary" — never an absent section. That is
  decision 0119 applied to the campaign's own new output; a missing section
  would mean both *this survey does not publish that* and *nothing qualified*.
- **The list length is data, not a design promise.** If a future census puts
  twelve rows in it, twelve rows render. "Short" describes today's census, not
  a cap.

#### 4.5d (c) The record file

The complete per-declaration record ships as a generated, drift-checked file
beside the pages:

```
book/src/domesday/d5-comparisons.csv
```

**Precedent, followed rather than invented.** This is the census
`rows.csv` ↔ Domesday pages relationship one level down: the record is
complete and checkable, the page is readable, and they are separate artifacts.
The conventions it adopts, each read out of the repo rather than assumed:

- **Location.** `book/src/domesday/` is already on the enumerated
  drift-check path list — in the root `CLAUDE.md` and, executably, in
  `.github/workflows/ci.yml`'s `git diff --exit-code book/src/gallery/ …
  book/src/domesday/ …` — so the record is drift-checked from the first
  commit with **no edit to `scripts/regenerate-artifacts.sh` and no new path
  in that diff**.
  Non-`.md` generated files already live under `book/src` (`book/src/gallery/`
  holds `.png`, `.json` and `.js`), and a book page already links to one
  (`book/src/gallery/atlas.md` links `./scene-tiles-seed-42.json`), so the
  index linking `./d5-comparisons.csv` follows an existing pattern. It needs
  no `SUMMARY.md` entry — it is an asset, not a chapter.
- **Writer.** `hornvale lab domesday` writes it in the same pass that writes
  the pages, from the same `Vec<D5Comparison>`. `regenerate-artifacts.sh`
  already invokes that command, so the script is unchanged.
- **Format.** CSV, header row, one row per declaration in declaration order,
  no comment marker — matching `rows.csv`, which carries none either (a `#`
  line would break a plain CSV reader; the index's link says the file is
  generated, and the page carrying the link carries the `GENERATED FILE`
  header).
- **Floats.** `r` and `margin` are quantized through
  `hornvale_kernel::quantize` at emit and then displayed with default Rust
  formatting — exactly `runner.rs`'s `render_csv` rule, and the reason the
  record is safe to drift-check across hosts. Quantization is at this emit
  boundary only; the compute path is untouched.

Columns:

```
index,metric,tracks,declared,direction,testability,pairs,r,observed,magnitude,sign,margin,nearest_boundary
```

- `testability` carries one closed-vocabulary token: `testable`,
  `metric-frozen`, `tracks-frozen`, `both-frozen`, `too-few-pairs`,
  `zero-variance`.
- Untestable rows leave `r`, `observed`, `margin` and `nearest_boundary`
  **empty** (`rows.csv`'s convention for an absent value), and carry
  `magnitude = not-applicable`, `sign = not-comparable`.
- The record carries `r` — the measurement — plus the classifications the
  survey publishes verdicts and tripwires against. It deliberately does **not**
  carry every derivable distance: the `none`-edge distance in §4.5c is
  `|‌|r| − 0.100|` and is re-derived by the check that verifies the page,
  rather than stored twice.

**"The rendered survey reads over it" means one computation, two emissions —
not that the renderer parses the file.** The renderer must never read a file
this command also writes; that would introduce an ordering dependency and a
stale-read hazard between two artifacts of the same run. `cmd_lab_domesday`
computes the comparisons once, writes the CSV, and hands the renderer only the
small summary of §4.6.

**The hazard this introduces, named because nothing guards it.**
`git diff --exit-code <path>` is silently vacuous against a file with no index
entry. The commit that introduces `d5-comparisons.csv` must `git add` it, or
the drift check will pass *because the file is invisible*. S12 requires the
positive control: mutate the committed CSV by one byte and show the drift
check red.

This does not weaken §4.4. The record is a **record**; findings are the
**verdict channel**. Silence in the verdict channel still means the claim
held; the record says how narrowly, and the tripwire shouts if "narrowly"
becomes "barely".

### 4.6 The renderer seam

`render.rs` takes findings only:

```rust
pub fn render_index(c: &Census, findings: &[Finding]) -> String
```

It gains one small computed value:

```rust
pub fn render_index(c: &Census, findings: &[Finding], d5: &D5Summary) -> String
```

where

```rust
pub struct D5Summary {
    pub populations: D5Populations,
    /// §4.5c's list: testable rows within `NONE_EDGE_WINDOW` of 0.100,
    /// ascending by `distance`, tie-broken by `index`. Empty is legal and
    /// renders an explicit sentence.
    pub none_edge: Vec<D5NoneEdge>,
}

/// One row of the `none`-boundary list. Every field is copied from the
/// comparison it came from; nothing here is recomputed by the renderer.
pub struct D5NoneEdge {
    pub index: usize,          // 1-based position in expectations.json
    pub metric: String,
    pub tracks: String,
    pub abs_r: f64,
    pub distance: f64,         // | |r| - 0.100 |
    pub observed: &'static str,// the band it is in today: "none" or "weak"
}

pub fn d5_summary(cs: &[D5Comparison]) -> D5Summary
```

`d5_summary` is computed by the **caller**, not by the renderer. The renderer
already folds and formats what it is handed — it counts metrics and findings —
and this change must not widen that: it runs no correlation, applies no band,
and re-derives no comparison. Callers to update:
`cli/src/main.rs`'s `cmd_lab_domesday` (line 1434 at the tree base, which
already loads census, comparators and expectations, so it can call
`d5_comparisons` beside `detect`) and four call sites in `render.rs`'s own
tests (lines 766, 804, 832 and 849 at the tree base — verified by
`grep -rn render_index windows/ cli/` on the absorbed tree, not carried over
from the pre-merge draft). `render_domain`'s signature is unchanged.

**A deliberate reading of the amendment, flagged for G3.** The instruction was
that the third parameter carry *populations only — not margins, not the
record*. A strict reading conflicts with §4.5c, which puts a two-row margin
list on the index: strictly obeyed, it forces a **fourth** parameter, which
increases exactly the coupling the instruction exists to limit. `D5Summary` is
the resolution — a single small value type holding four counts and the short
edge list. What the amendment forbids is honoured completely: **`render_index`
never receives `&[D5Comparison]`**, and the record reaches the page only as a
link. If G3 prefers the literal reading, the change is a one-line signature
edit and no other design consequence follows.

The union rule in `render_index` — `DECLARED_DETECTORS ∪ observed names` — is
untouched and is what keeps `D5 spurious | 0` publishable.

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
`book/src/laboratory/generated/the-census/rows.csv` **on the absorbed tree**
(`d6caabd0`) by an independent reimplementation of
`pearson`/`band_of`/`constant_value`, before this revision was written — not
read off The Armature's published pages and not carried over from the
pre-amendment draft. Both inputs are byte-identical to the frame base
(`git diff --exit-code 337c16e2 HEAD -- studies/expectations.json` and the
same over `rows.csv` both returned clean).

**The arithmetic trap this project has now paid for twice:** Python's built-in
`sum()` is Neumaier-compensated (CPython 3.12+) and does **not** reproduce
Rust's `iter().sum::<f64>()`. A verification that uses it will disagree with
the instrument in the last digits, and — the case that actually matters — will
*not* reproduce the summation residue that defeated `pearson`'s original
variance guard. Any re-derivation must accumulate explicitly left to right.
The derivation behind §5.2 does, in both the single-census script and the
seven-census drift script of §4.5a.

**One number moved because of the absorption, and it is not a D5 number.**
Main's `domains/person` crate (The Particular) joined the D8 roster, so D8
fires **3** where the pre-merge draft said 2, and the whole-survey total is
**137**, not 136. Any prediction below stated over the whole survey uses 137.

### 5.2 THE FROZEN PREDICTIONS

| id | prediction |
|---|---|
| **P1** | The magnitude axis splits **10 severed / 6 over-claim / 3 under-claim / 0 spurious / 5 match**. Severed: #2, #3, #5, #6, #7, #11, #12, #14, #23, #24. Over-claim: #1, #8, #13, #22, #26, #27. Under-claim: #9, #10, #30. Match: #4, #15, #25, #28, #29. Spurious: none. |
| **P2** | That reconciles with today's published tally two ways, and both are asserted: `10 + 6 + 3 + 0 = 19`, the current `D5 strength` count; and `10 + 6 + 3 + 0 + 5 = 24`, the testable population. |
| **P3** | Exactly **3** rows emit `D5 backwards`: **#8** (`habitable-fraction` ~ `mountain-coverage`, declared moderate negative, `r = +0.151`), **#10** (`shelf-fraction` ~ `ocean-fraction`, declared moderate positive, `r = −0.755`), **#13** (`shoreline-development` ~ `largest-continent-share`, declared moderate negative, `r = +0.130`). No fourth row. All three are magnitude mismatches (#8 and #13 over-claim, #10 under-claim), so all three double-count. |
| **P4** | The severed ten reconcile with `CENS-severed-terrain-couplings`' seven: the row counts declared-*moderate* links below `\|r\| = 0.1` (#2, #6, #7, #11, #12, #23, #24 = 7); the column adds the three declared only *weak* (#3, #5, #14). `7 + 3 = 10`. |
| **P5** | Populations read **declared 30, testable 24, sign-comparable 12, sign-eligible 3**; sign splits **9 agrees / 3 backwards / 12 not-comparable**, and of the 12 not-comparable, **10 are severed** and 2 are expect-none rows observed at `none` (#4, #29). |
| **P6** | *(a null)* The §4.4 silence repair moves **no** count. Neither the too-few-pairs branch nor the `var <= 0.0` backstop fires on today's census — minimum pairing across the thirty rows is 952 (row #4) — so `D5 unmeasurable` stays at **6**. This also measures whether either branch was ever reachable. |
| **P7** | **25** rows emit at least one finding and **5** stay silent — unchanged — while the **total** D5 finding count rises **25 → 28**, because #8, #10 and #13 each carry two. Whole-survey findings go **137 → 140**. |
| **P8** | The three tightest margins are **#28 at 0.010** (`\|r\| = 0.310` against the `0.300` edge), **#15 at 0.011** (`0.111` against `0.100`), **#27 at 0.012** (`0.288` against `0.300`) — so `MIN_BAND_MARGIN = 0.005` is green with the tightest row at roughly twice it. The §4.5c list holds exactly **two** rows: #15 at 0.011 and #11 at 0.017. The next nearest to the `none` edge is #13 at 0.030, outside the 0.020 window. |
| **P9** | Exactly **six** of the thirteen generated pages change — `index.md`, `climate.md`, `hydrology.md`, `settlement.md`, `demography.md`, `society.md` — and **one new file appears**, `d5-comparisons.csv`. The other seven pages — `astronomy`, `terrain`, `biology`, `religion`, `language`, `naming`, `history` — are **byte-identical**. `biology.md` is the interesting one: it holds six D5 findings, all `D5 unmeasurable`, whose name and detail wording §4.2 preserves, so a change there would mean the unmeasurable detail drifted. D5 line counts per page on the tree base (`grep -c "D5 " book/src/domesday/*.md`): astronomy 0, biology 6, climate 7, demography 2, history 0, hydrology 6, index 3, language 0, settlement 3, religion 0, naming 0, society 1, terrain 0. |

Derived per-page consequences of P7 and P9, stated so the regenerated tree can
be checked rather than accepted:

| page | D5 findings before → after | index weakness count |
|---|---|---|
| `climate.md` | 7 → 8 (4 severed, 2 over-claim, 1 under-claim, 1 backwards) | **9 → 10** |
| `hydrology.md` | 6 → 8 (4 severed, 1 over-claim, 1 under-claim, 2 backwards) | **9 → 11** |
| `settlement.md` | 3 → 3 (2 severed, 1 over-claim) | 9 → 9 |
| `demography.md` | 2 → 2 (2 over-claim) | 6 → 6 |
| `society.md` | 1 → 1 (1 under-claim) | 3 → 3 |
| `biology.md` | 6 → 6 (unchanged wording) | 34 → 34 |
| `index.md` | 3 detector rows → 6 | — |

The three domains whose weakness count does not move still change: their
verdict *names* do. A per-page check that only compared counts would pass
against a build that had not renamed anything.

**Two corrections to the briefs this spec was written from, recorded because
this is the kind of thing that survives into a plan if nobody writes it down.**

1. *(from the original brief)* It singled out #10 as "a wrong-band row that is
   *also* backwards, so it appears in two buckets". That is true of **all
   three** backwards rows. Which means the acceptance criterion must be stated
   over all three (S7), not over #10 alone — a check that only verified #10's
   double-count would pass against an implementation that lost #8's and #13's.
2. *(from the revision brief)* The expected five-way split, `~10 / 6 / 3 / 0 /
   5`, is **exactly right** — 10 severed, 6 over, 3 under, 0 spurious, 5
   match. The only inaccuracy found in the revision brief is the citation in
   §2.1: the "severed link becomes a finding" sentence is in The Armature's
   spec §1 but is not its opening sentence.

That fact from correction 1 has a second consequence worth naming:
**sign-eligible (3) and backwards (3) are disjoint sets that happen to have
the same cardinality.** The three sign-eligible rows (#15, #25, #28) all agree;
the three backwards rows (#8, #10, #13) are all magnitude mismatches. A reader
who sees `3` twice on the index must not read it as the same three rows, and
the record file is what makes that recoverable.

## 6. Non-goals and constraints

- **`studies/expectations.json` stays frozen.** The frame is The Armature's
  preregistration; this campaign changes the instrument, never the frame.
  Byte-identical at the end, evidenced by a pasted `git diff --exit-code`.
- **`band_of`'s thresholds and `DECLARED_CLASSES` are unchanged.** Retiring
  verdict *names* is in scope. Moving a *threshold* is not, and no finding of
  this campaign may be answered by moving one. This binds the new constants
  too: `MIN_BAND_MARGIN` and `NONE_EDGE_WINDOW` are thresholds of the
  *instrument's self-check*, not of the classification, and neither may be
  loosened to rescue a red run (§8).
- **`DIRECTIONS` and `load_expectations`'s biconditional are unchanged.**
- **No census is re-run.** The Domesday is a pure read over the committed CSV,
  and §4.5a's drift measurement is a pure read over `git show`. Never set
  `HV_CENSUS=1`; the once-per-campaign refresh is the controller's, through
  `scripts/census-run.sh` on the canonical host (decisions 0063/0079/0081).
- **Not repairing anything the frame reveals.** The severed couplings stay
  open; repairing one needs its own preregistration. Naming the family is not
  fixing it.
- **Not new metrics, not new expectations, not a new detector D9.** D5 reports
  under more names; the detector roster stays eight.
- Determinism: `total_cmp` for the one float ordering the campaign introduces
  (§4.5c's list), no `HashMap`/`HashSet`, quantize at emit. The rendered pages
  introduce no new float-serialization boundary — correlations and margins are
  formatted at fixed precision (`{:+.3}` / `{:.3}`) exactly as D5's existing
  detail text already does. The record file introduces one, and it goes
  through `hornvale_kernel::quantize` (§4.5d).
- Rust edition 2024, `#![warn(missing_docs)]` on every new public item, field
  and variant. `type-audit:` tags on the new pub-boundary primitives, using
  only ratified classes: `index` → `bare-ok(index: index)`, `pairs` →
  `bare-ok(count: pairs)`, `r` → `bare-ok(ratio: r)`, `margin` →
  `bare-ok(ratio: margin)`, `nearest_boundary` →
  `bare-ok(ratio: nearest_boundary)`, `observed` →
  `bare-ok(identifier-text: observed)`,
  `declared`/`direction`/`metric`/`tracks` → `bare-ok(identifier-text: …)`,
  the four `D5Populations` fields → `bare-ok(count: …)`, `D5NoneEdge`'s
  `index` → `bare-ok(index: index)`, `abs_r`/`distance` →
  `bare-ok(ratio: …)`, its `metric`/`tracks`/`observed` →
  `bare-ok(identifier-text: …)`, and `MIN_BAND_MARGIN` / `NONE_EDGE_WINDOW`
  → `bare-ok(ratio)`. The type-audit **report** drifts on any new pub
  boundary and is regenerated in the same commit as the change that drifts
  it — the whole `d5_comparisons` / `d5_summary` surface is new, so the
  report will move substantially and must not be left to the close.
- **Registry IDs may not appear anywhere in `book/src` outside
  `book/src/frontier/`.** `docs_consistency`'s
  `the_book_carries_no_registry_ids_or_process_vocabulary` walks
  `book/src` only (verified: `md_files(&root.join("book/src"), …)`, with
  `rel.starts_with("book/src/frontier")` as the sole exemption), so the ban
  binds The Docket's chronicle and its Confidence Gradient edit but **not this
  spec** — specs and plans under `docs/` cite IDs freely and by long
  precedent, which is why they appear in §2, §2.1, §4.4 and §10.2 here and
  must not appear in §10.1's book work. The check is stricter than a reader
  might infer from its name: it fires on the *first* registry-shaped token in
  a non-frontier page.

## 7. Preregistered success criteria

- **S1.** `git diff 337c16e2 -- studies/expectations.json` is empty at close,
  and the output is pasted, not asserted. (Checked already on the absorbed
  tree and clean; re-check at close rather than assuming the absorption is the
  last one.)
- **S2.** `band_of`, `DECLARED_CLASSES`, `DIRECTIONS` and
  `load_expectations`'s validation are unchanged; `band_of_pins_the_
  conventional_edges` passes untouched. A test asserts the new class rank is
  exactly the reverse of `DECLARED_CLASSES`' order, so the rank cannot
  silently re-order the frozen vocabulary.
- **S3.** `d5_comparisons` returns exactly one record per declaration, in
  declaration order, for a synthetic census; each of the axes is asserted
  directly on fixtures, without the live census. The §4.1 structural invariant
  (`Untestable` ⟺ every `Option` field is `None` ⟺ `NotApplicable` +
  `NotComparable`) is asserted over every record.
- **S4.** `project` is a pure function and is exercised by a table covering
  **every cell of §2.1's grid** — all 25 declared × observed combinations —
  plus both `NotComparable` routes and the no-finding residual. In particular
  `Severed` and `Spurious` are each asserted on more than one cell, so a rule
  written as `d > o` without the edge cases fails the table.
- **S5.** `D5 strength` and `D5 direction` appear nowhere under `windows/`,
  `cli/` (zero today, and must stay zero) or `book/src/domesday/` after the
  change; `every_emitted_detector_name_is_declared` is green and
  `DECLARED_DETECTORS` holds thirteen entries carrying all five new names.
- **S6. The vocabulary lands where the prose already was.** The index publishes
  `D5 severed | 10` and `D5 spurious | 0`, and a test reads both out of the
  rendered page. The `0` row is the one that matters: it is the campaign's
  proof that an empty verdict is published rather than inferred.
- **S7. The decomposition actually happened.** On the live census the D5
  tallies read `D5 severed` 10, `D5 over-claim` 6, `D5 under-claim` 3,
  `D5 spurious` 0, `D5 backwards` 3, `D5 unmeasurable` 6 — and a test asserts
  that **each of #8, #10 and #13 carries two findings**, by naming all three
  metric/driver pairs. *If the counts do not double-count all three, the
  decomposition did not happen* and the campaign has shipped a rename.
- **S8.** Populations render on the index as declared 30 / testable 24 /
  sign-comparable 12 / sign-eligible 3, computed — not restated — and a test
  reads them out of the rendered page. Both §4.3 reconciliations
  (`10+6+3+0+5 = 24`, `9+3 = 12`) are asserted as arithmetic over the
  computed values, not as literals.
- **S9. Margin, all three halves.** (i) `MIN_BAND_MARGIN` is asserted in the
  live-acceptance test and is green, with #28's margin reported in the failure
  message so a future red says which row moved. (ii) The `none`-edge section
  renders exactly rows #15 and #11, in that order, and a unit test covers both
  the tie-break and the empty-list sentence. (iii) `d5-comparisons.csv` is
  generated, `git add`ed, carries thirty data rows plus a header, and its
  untestable rows leave `r`/`observed`/`margin`/`nearest_boundary` empty.
- **S10.** Both §4.4 silence paths report `D5 unmeasurable` with details that
  distinguish them from each other and from a frozen column. Unit tests cover
  a one-row pairing, a zero-row pairing, and a synthetic `var <= 0.0` case.
  The one-row case asserts the detail does **not** claim a frozen value.
- **S11.** The positive controls in §9 all pass, including their mutations.
- **S12. The record is really drift-checked.** `make rebaseline` regenerates
  cleanly and the drift check is green across `book/src/domesday/`,
  `docs/audits/`, `docs/digest/` and the rest of the enumerated set; `make
  gate` is green; the regenerated tree matches P9's changed / unchanged /
  new partition (`git diff --stat book/src/domesday/` pasted, not asserted);
  and a **one-byte mutation of the committed `d5-comparisons.csv` is shown to
  turn the drift check red**, with the red output pasted. Without that last
  step the file's protection is unproven, because an unindexed path passes
  `git diff --exit-code` vacuously.
- **S13.** The book sweep in §10.1 and the registry updates in §10.2 are
  complete, with the grep that proves the sweep pasted.

## 8. Falsification

**What would mean the decomposition was a mistake, stated before the code:**

1. **If severed + over-claim + under-claim + spurious ≠ 19** — the
   reclassification did something other than partition an existing verdict. It
   is a defect to diagnose, not a discovery to publish, and P2 is the
   prediction it falsifies.
2. **If `D5 severed` is not the largest of the four magnitude verdicts** — the
   whole argument of §2.1 is that the majority family was misnamed. If severed
   comes out small, the grid was read wrong and the vocabulary change loses its
   justification even if the arithmetic balances.
3. **If `D5 backwards` fires on a row other than #8, #10, #13** — the sign rule
   is doing something the design did not intend, most likely by dropping one of
   the two `NotComparable` guards. A fourth backwards row on an unchanged
   census is a bug report about this campaign.
4. **If no row double-counts** — the two axes are still fused and the campaign
   has renamed `D5 strength` to five things without decomposing it. Report that
   and revert; a cosmetic vocabulary change is worse than none, because it
   costs a rename and buys nothing.
5. **If `D5 spurious` cannot be made to fire** — a synthetic expect-none row
   with `|r| ≈ 1` must emit it (§9). If the branch is unreachable in code
   rather than merely empty on this census, then it *is* the invented
   unreachable branch 0119's cost paragraph warns about, and it should be
   removed rather than defended.
6. **If a reader cannot recover a verdict to its record** — the campaign's own
   premise. If, having landed, the survey's D5 section is *harder* to use than
   the three-name version, the honest response is to say so in the chronicle
   rather than to defend the vocabulary. The specific failure mode to watch is
   verdict proliferation: six D5 names on one page is twice today's count, and
   splitting the page's three most-cited findings across four columns could
   make the survey less legible, not more.

And the inherited one, which still binds: **no threshold moves to rescue a
prediction.** If a margin turns out to sit on the wrong side of a boundary,
that is a finding about the census, not an argument about `band_of` — and, new
with this campaign, not an argument about `MIN_BAND_MARGIN` either. A red
tripwire is investigated and reported; it is never loosened in the commit that
makes it red.

## 9. Positive controls — every new verdict must be shown able to fail

A verdict observed green is worth nothing; a guard that cannot fire is the
family this module has now produced eight instances of. **Seven
demonstrations, all required** — three showing a new check *can* fire, two
mutations that must turn one red, one run against the pre-change code, and one
set of negatives:

- **`D5 backwards` able to fire.** A synthetic census whose two columns are
  anti-correlated at `|r| ≈ 1` against a declaration of `moderate positive`
  must emit **both** `D5 under-claim` and `D5 backwards` — two findings,
  asserted by name. This is #10's shape in miniature and it fires on the
  *magnitude-mismatch* path, which is precisely the path the old `D5 direction`
  could not reach.
- **`D5 spurious` able to fire.** A synthetic census with a declaration of
  `none`/`none` and two columns correlated at `|r| ≈ 1` must emit
  `D5 spurious` and **no sign finding**. This is the demonstration that the
  empty column in §5.2's P1 is an empty *reachable* branch and not a dead one
  — the distinction falsification clause 5 turns on.
- **`D5 severed` distinguished from `D5 over-claim`, by mutation.** Delete the
  `d > 0 && o == 0` edge rule so severed collapses into over-claim, and the
  live-census tallies must go **red** (`over-claim` would read 16, `severed`
  0). The red output is pasted into the campaign ledger and the chronicle.
- **The margin tripwire able to fire.** A synthetic record whose margin is
  below `MIN_BAND_MARGIN` must turn the check red. A floor asserted without
  ever being seen to reject something is not a floor.
- **The old rule restored must go red.** Require the observed band to match the
  declared class before comparing signs — the pre-campaign behaviour — and the
  backwards test above must go **red**. A test asserted to be a regression
  guard without having been seen to fail is not one.
- **Run against the old code.** The Armature's retrospective §6 records a test
  that was green before the feature existed. Every new test in this campaign is
  run against pre-change `detect.rs` and required to fail, or its passing is
  explained.
- **Negative controls, also required.** A near-zero `r` whose raw sign opposes
  the declaration must **not** emit `D5 backwards` (band `none` ⇒
  `NotComparable`, and the row is `D5 severed` instead), and an expect-none row
  must never emit `D5 backwards` whatever the observed band.

## 10. Two obligations this campaign carries

### 10.1 Book freshness (decision 0013)

Retiring two verdict names strands The Armature's chronicle — published one day
earlier — on vocabulary that no longer exists. **The chronicle is a dated
account of what was measured and must not be rewritten**; the same rule that
made re-fitting the frame unthinkable makes back-dating its prose unthinkable.
So: The Docket's chronicle carries the rename and its reasoning, and The
Armature's entry gets a **one-line forward pointer** at the point where
`D5 direction | 0` appears.

The chronicle must also carry §4.3a — *the sign denominator is small because
the world is mostly severed* — as a finding, not as a footnote. It is the one
place this campaign says something about Hornvale rather than about its own
instrument, and it re-reads The Armature's headline null.

Every site naming a retiring verdict, from
`grep -rn "D5 strength\|D5 direction" book/ docs/ windows/ cli/` on the
absorbed tree (counts per file, this spec excluded):

| site | kind | action |
|---|---|---|
| `book/src/domesday/index.md` (2), `climate.md` (7), `hydrology.md` (6), `settlement.md` (3), `demography.md` (2), `society.md` (1) | **generated** | regenerated by `hornvale lab domesday`; no hand edit — but the diff is reviewed against P7/P9, not accepted blind |
| `windows/lab/src/domesday/detect.rs` (24) | code | the change itself |
| `windows/lab/src/domesday/render.rs` (2, at lines 559 and 820) | code/comments | update the two comments naming `D5 direction` as the headline null |
| `book/src/chronicle/the-armature.md` (1) | dated chronicle | **not rewritten**; one-line forward pointer added |
| `book/src/frontier/idea-registry.md` (1) | registry | §10.2 |
| `docs/retrospectives/the-armature.md` (2) | dated retrospective | **not rewritten** |
| `docs/superpowers/plans/2026-08-09-the-armature.md` (13), `docs/superpowers/specs/2026-08-09-the-armature-design.md` (2) | dated campaign records | **not rewritten** |

Three further sites hold no verbatim occurrence but are adjacent enough that
the sweep must read them rather than trust the grep:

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
| `CENS-declared-causal-frame` | **amended.** Its open clause ("two silent rows sit within 0.011 of a band edge, and either crossing takes the direction denominator below 3") is superseded in form: the two denominators are on the index, the margins are in the record file, and the `none`-boundary crossings are published as their own list. The clause's *substance* — that a crossing changes what the null means — stands, and the row says where to read it. |
| `CENS-severed-terrain-couplings` | **amended, not merely re-read.** The row's seven moderate links become a named, counted column: the survey now publishes a `D5 severed` tally of ten, of which these seven are the moderate subset and #3/#5/#14 the weak remainder (P4). The Idea cell keeps its seven and its clusters; the amendment records that the family is now measured rather than partitioned in prose, and **Where** gains The Docket's chronicle. |
| `BIO-climate-links-untestable` | **untouched.** The six unmeasurable rows are unchanged (P6), and the row remains the standing acceptance test for the biology repair. |

No row is deleted. A resolved row keeps its Idea text; the resolution is
recorded, not substituted for it. Registry-row edits are subject to
`docs_consistency`'s five-column and 600-character rules — an amended Idea cell
that grows past 600 characters fails the gate, and the fix is a shorter
amendment, never a waiver entry.

## 11. Risks

| risk | mitigation |
|---|---|
| The vocabulary is being chosen to move known rows | §5 freezes the predicted effect before the code; §2 grounds the change in 0119 without citing a row, and §2.1 grounds the two new names in the project's own prose rather than in the census; §8's clause 4 fails the campaign if the change is cosmetic |
| Verdict proliferation makes the survey less legible | §8's clause 6 names it as a falsification condition rather than a thing to argue away at the close; the thirty-row table is gone, so the index gains six tally rows, a four-number populations line and a two-row list, not a page of data |
| `D5 spurious` is an unreachable branch after all | §9's second positive control requires it to fire on a synthetic census; §8's clause 5 says remove it if it cannot |
| The rank function quietly re-orders or re-thresholds the classes | S2 asserts the rank against the *reverse* of `DECLARED_CLASSES` (the constant is listed strongest-first), and `band_of`'s edge test is untouched |
| The severed/over edge rule is written as a plain ordinal compare and collapses | S4 covers all 25 grid cells; §9's third control mutates the edge rule and requires red |
| `MIN_BAND_MARGIN` is a number that can never fire | §9's fourth control; and §4.5b states plainly what the tripwire does not cover, so nobody reads it as a crossing predictor |
| The record file is committed but not actually drift-checked | S12's one-byte mutation, required because an unindexed path passes `git diff --exit-code` vacuously |
| A regenerated artifact accepted blind | the per-page table derived from P7/P9 (Climate 7→8, Hydrology 6→8, three pages that change names but not counts) and P9's changed / unchanged / new partition give the diff a predicted shape to be checked against |
| Reordered lines within a page read as lost findings | §4.2's closing note: the new names sort differently, so line movement is expected and only the counts are diagnostic |
| Two campaigns land in `book/src/domesday/` at once | a generated artifact has no merge; regenerate after any absorption rather than resolving a conflict. This already bit once: the absorption of main moved D8 from 2 to 3 and the whole-survey total from 136 to 137 |
| The renderer signature change ripples further than expected | `render_domain` is untouched; `render_index`'s callers are `cmd_lab_domesday` and four test call sites, re-verified on the absorbed tree in §4.6 |

## 12. Open — for G3

- **`D5Summary` versus the literal amendment.** §4.6 passes a small struct
  holding populations *and* the two-row `none`-edge list, where the amendment
  said the third parameter carries populations only. The alternative that obeys
  the letter is a fourth parameter, which increases the coupling the
  instruction was limiting. Flagged rather than assumed; a one-line change
  either way.
- **`NONE_EDGE_WINDOW = 0.020` rests on sixteen observations.** The median
  single-refresh move in §4.5a is computed over 16 nonzero transitions across
  six census refreshes. That is a small sample, and the number is a rounded
  empirical scale rather than a law. It is also the least dangerous of the new
  constants: it controls only which rows are *listed*, never which verdict a
  row receives, so a wrong value cannot launder a result. Worth revisiting
  once the record file has accumulated a few censuses of history — which is
  the whole reason the record file exists.
- **Nothing yet tests that a boundary crossing would be noticed.** §4.5 argues
  margin matters because #28 could cross; §4.5a shows #27 actually did, twice.
  A synthetic census that moves a row across a boundary and asserts the record
  reports the new band and the tripwire's arithmetic follows would close it.
  One task. I lean to including it, since a published number nobody verifies
  is the shape of defect this module keeps producing.
- **Whether the chronicle leads with §4.3a.** "The world is mostly severed" is
  a stronger sentence than "the verdict taxonomy got five terms", and it is
  the one finding here that is about Hornvale. My recommendation is that it is
  the chronicle's headline and the taxonomy is the mechanism paragraph beneath
  it, but the campaign's *title* is about the instrument, and Nathan may prefer
  the reverse ordering.
