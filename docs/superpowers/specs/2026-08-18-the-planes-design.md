# The Planes — design

**Campaign 3 of [The Chorography](2026-08-12-the-chorography-metaplan.md).**
Consumer of campaign 0 (The Fathom, the column) and campaign 1 (The Axes, the
basis). Sibling of campaign 2 (The Underworld).

**Status:** spec, awaiting G3.
**Autopilot:** engaged. Ledger at `.superpowers/sdd/decision-ledger.md`.

---

## 1. What occasioned it

The metaplan's campaign-3 paragraph reads:

> **3. THE PLANES** — transit realms with their own index, generated top-down
> from world-derived boundary conditions, on demand. Address-derived, never
> generation-ordered; events in an override map, never written to the ledger.
> The observer axis rides the existing `KnownChannel`.

Three things about that paragraph did not survive contact with the tree, and
§2 amends it rather than replacing it. What survives is its instinct — that a
plane is reached rather than walked to, and that it is derived rather than
stored. What does not survive is the assumption that any of this needed
building from nothing.

**The world already has the door.** `windows/worldgen/src/vestige.rs` ships
`VestigeKind::GateScar` — "Dormant dimensional wound in the primordial deep
(pre-human)" — with a containment lifecycle, a valence, a `HazardKind::
Numinous`, and a dread field consumed by the almanac, the census and a
committed gallery map. Its module doc states the scope it stopped at, in one
sentence:

> *no live mutation, no committed facts, **no metaphysics — the door and its
> dread, not the entity**.*

The Vestige built the door and deliberately declined the far side. This
campaign does not open the far side either. It adds the one arrow the world is
missing: **the door can act.**

## 2. The metaplan's campaign-3 paragraph, amended

The original text stands above. Three corrections, each stated next to the
claim it replaces, per the discipline The Underworld's close recorded (a spec
that reads as though it were always right teaches nothing).

**2.1 — "transit realms with their own index" is withdrawn.** Every shipped
realm co-registers on `CellId` and differs by stratum, and `MAP-realm-column`
states why that is the physics rather than a limit: *a water cycle cannot
close across independently-indexed spaces.* A transit realm is therefore not a
fourth sibling of overworld/waterworld/underdark — it is the first member of a
different genus, and calling it a `Realm` would be the category error the
program exists to avoid. **No new spatial index is built by this campaign.**

**2.2 — "generated top-down from world-derived boundary conditions" is kept,
and is the half that was right.** It is also in tension with 2.1's clause,
which the original paragraph did not notice: from-the-boundary-in never needs
coordinates, while its-own-index needs them first. Resolving that tension in
favour of the boundary is what makes this campaign small.

**2.3 — "events in an override map, never written to the ledger" is
REVERSED, by Nathan's ruling (ledger #10).** An irruption is a committed fact.
The scar is a pure function of the seed and stays derived; the ward is derived
from history; the irruption is derivable from neither alone, because it exists
only where geology and history intersect **at a date**. That is what a ledger
is for, and the override map is for events that must not outlive a session.

**2.4 — the arc's spine does not reach this campaign, and that is worth
recording.** Campaigns 0–2 are organised by *depth ≡ age ≡ forgottenness* —
the rock column is the deep-time archive read top-down. An irruption is dated
and historical, not stratigraphic. The spine that unifies the column does not
extend to what comes through it; this campaign is joined to the arc by the
column it reads, not by the insight that organises it.

## 3. The findings this rests on

All verified in the tree at `2fc70c9a`, not inferred.

### 3.1 A gate-scar is scenery

`GeneratedTerrain::prehuman_scar_at` is land, plus ancient crust, plus a noise
dip below a threshold. `prehuman_vestige` then returns a **constant**:
`seal_state: Breached`, `valence: Forgotten`, `hazard: Numinous`,
`dread: 0.9`, `warning_legibility: 0.0`, `founded_day: None`. There is no
lifecycle, no event, and no consequence beyond a static dread field on old
rock.

### 3.2 A gate-scar is pre-human, so it cannot *cause* anything narrated

Its own doc: pre-human residue "predates the narrated (people) timeline
entirely." A scar was breached before there was anyone to be harmed by it, so
"a rupture ended this settlement" is not expressible: nothing ruptured during
the narrated era. **This is the finding that shapes the whole design** — the
thing that changes over time is not the hole, it is whether anyone is still
holding a lid on it.

### 3.3 The palimpsest already co-locates a scar and a ward

`vestiges_at` returns a stack per cell: the pre-human layer first (if any),
then every people-occupation layer, oldest-founded-first. So one cell may hold
a pre-human `GateScar` **and** a later human ward — a `SealedVault` from a
Fort/Cult site, whose `SealState` is read from its keeper's fate
(`Maintained` / `Lapsing` / `Breached`). The relation this campaign fires on is
already representable. **Nothing has ever asked whether it is there.**

### 3.4 History cannot say a place died of this

`CauseOfEnd` is `{ Famine, Burned, Plague, Fled, Migrated }`. The causal arrow
that exists runs the other way — `Plague → HazardKind::Pestilent`,
`Burned → Cursed` — how a place died colours what haunts its ruin. The scar
never kills anyone.

### 3.5 History is write-only on the trace protocol

Measured across `domains/*/src`: history commits facts in 5 source files and
reads phenomena or facts in **zero**. terrain touches phenomena in 6 and
commits facts in 15; language 5 and 8; astronomy 2 and 7. The bus (decision
0003) is real and load-bearing; history simply never consumes it. Giving it a
read is therefore a deliberate architectural act, not a local change
(ledger #11).

### 3.6 A kingdom is representable and has never been destroyed from below

There is no polity type — an `Occupation` is one people, one cell. But
`history_bake` carries a **patron/vassal tribute graph**, and `lift_portfolio`
frees every vassal when a patron's seat closes, after which the evicted
"cascades onward" through shipped displacement machinery. A kingdom's fall is
already expressible as a seat ending and a tribute graph collapsing.

### 3.7 `Access` is declared and entirely inert

`domains/climate/src/facets.rs` declares nine `Access` variants
(`Sealed`, `Crack`, `CaveMouth`, `WorkedWay`, `Gate`, `ShaftNet`, `Merged`,
`Default`, `Dive`). `grep -rn "Access::" --include=*.rs domains/ windows/`
outside `facets.rs` returns **nothing** — not one is constructed anywhere,
while `MAP-realm-column` names access as the very thing that separates a plane
from the column. Recorded as a finding; **not consumed by this campaign**
(§7).

### 3.8 `Stratum::Underneath` is the mantle, not a threshold

Its doc calls it "the primordial substrate / threshold to the not-here" and it
is neither. `domains/terrain/src/strata.rs` builds it with
`top_depth_m: moho_m.max(dtb)` where `moho_m = crust_thickness_km * 1000.0`,
rock `Gabbro`. Its top is the Moho — the base of the crust, tens of km down.
"0 of 55,947 caves" is not scarcity but **structural impossibility**. The doc
comment's register is not a mechanism, and this campaign fixes the sentence
(§6, Task 0).

## 4. The design

### 4.1 Three objects, and only one of them is new

```
THE SCAR        permanent geography. Pre-human, always breached,
                dormant, derived from the seed. UNCHANGED by this
                campaign --- no new state, no lifecycle.

THE WARD        what people build over a scar: an occupation layer in
                the same cell's palimpsest, whose SealState follows
                its keeper's fate. UNCHANGED.

THE IRRUPTION   NEW. A dated event: a dormant wound vents because the
                ward over it stopped being maintained. A committed
                fact. Names nothing about what came through.
```

### 4.2 The rule — CORRECTED AT SPEC SELF-REVIEW, 2026-08-18

**The first version of this section was circular and could never fire.** It is
kept here, struck, because the correction is the more instructive half.

> ~~a pre-human GateScar + an occupation layer whose ward has LAPSED~~

`SealState` is not an independent property of a ward. `vestige_from_occupation`
derives it from `occ.core.ended`: `None => Maintained`, `Some(end) =>
Lapsing | Breached`. A ward is `Maintained` exactly while the place is still
lived in, and lapses only **because** the occupation already ended. So "the
ward lapsed, therefore the occupation ends" requires a settlement that is
simultaneously ended and live. It is unreachable in exactly the case it was
written for — the identical shape The Underworld found at its own Task 8, and
written here after that lesson had been cited twice.

**The corrected rule triggers on DECLINE, which is live**, and is closer to the
frontier essay's own words (*"the ward fails when the civilization that paid to
maintain it declines"* — decline, not end):

```
IN one cell, at one bake year:
    a pre-human GateScar                          (terrain, derived)
  + a LIVE occupation over it whose community is
    IN DECLINE --- population fallen toward
    VIABLE_MIN, or bled down by its patron        (history_bake, live)
  ------------------------------------------------------------------
  = an irruption. Close that occupation by it.
```

Every quantity is shipped: `VIABLE_MIN`, the live `population` the bake already
tests against it, `peak_population`, and the tribute-bleeding signal
(`history_bake` §4.2b's shrinking vassal). The rule introduces no field and no
new geography.

**The direction is now right, and the vestige stack proves it:** after an
irruption the ward reads `Breached` as a *consequence*, which is how dread
already works. The readout follows the event instead of causing it.

**The decline threshold itself is NOT fixed here.** Choosing it from measured
data is Task 1's job, on the same reasoning The Underworld used for its rung
boundaries: a constant picked before the distribution is known is a constant
tuned to nothing. What is frozen is the *shape* (a live community below some
function of its own peak, or bled), never the number.

### 4.3 Three properties that are non-negotiable

Each is a way this design could quietly become authored content, so each is
stated as a rule an implementer may cite against me:

1. **The scar never changes.** If a task adds state to a scar, the design has
   drifted; stop and report.
2. **The trigger is decline, not intrusion.** No pickaxe, no adventurer, no
   player action. The ward fails because the civilisation paying for it
   declined — the frontier essay's mechanism, and the better story.
3. **Nothing is named.** The fact records that an occupation ended by
   irruption. It does not record what came through, because nothing knows.
   Decision 0003's source-blindness is the feature here, not a limitation.

### 4.4 The channel — CORRECTED AT SPEC SELF-REVIEW, 2026-08-18

The irruption is committed as a fact, and the fact — not an import — is the
channel between geology and history. Terrain never imports history; history
never imports terrain. That is Nathan's ruling (#11) and it holds.

**What does NOT hold is the claim that history becomes a consumer**, which I
put in the ledger and the first draft of §8's task list. §3.5's measurement was
right and my explanation of it was wrong: `domains/history` is
`record.rs` / `flesh.rs` / `descent.rs` / `streams.rs` — **pure types and pure
functions that never take a `&World`**. It reads zero facts because it is a
vocabulary, not a system with a read side. Restructuring it to have one is a
larger change than this campaign, and probably the wrong one.

**So the honest statement of what the bus buys here:** the irruption is a
committed, source-blind fact that **any future domain can consume without
importing terrain or history**. Today's consumer is the composition root. The
fact is what makes tomorrow's consumer possible, and that is the durable half
of the ruling.

Decision 0003's source-blindness remains the feature: a consumer receives an
appearance, never a source. A settlement does not learn what came through its
floor.

### 4.5 Scale

An irruption ends **one occupation**. Everything beyond that is machinery that
already ships: `lift_portfolio` frees the closed seat's vassals and the
evicted cascade onward. A kingdom's fall is therefore a **tail** of this
mechanism, read off the record afterwards and never declared — the discipline
`SOC-trope-tails` states ("name the tails, never author them"). Whether a
cascade happens at all is measured in §5, not asserted here.

## 5. Preregistration

Frozen before the code that could move it (decision 0016). Written as branch
tables, not predictions: a prediction can be wrong, a table covering the
responses cannot.

### 5.1 Is there a population? (Task 1, before anything is built)

Across the seed panel, per world:

- **(a)** cells holding both a pre-human scar and a ward layer
- **(b)** of those, cells whose occupation is LIVE AND IN DECLINE at some
  bake year (the corrected §4.2 trigger, not a lapsed ward)

```
(b) = 0 on a majority of seeds -> the trigger is WRONG. Change the
                                  trigger. Do NOT widen the ward
                                  predicate to manufacture hits.
(b) = 1-5 per world            -> viable but thin. Pool across the
                                  panel; single-seed claims banned.
(b) > 5 per world              -> proceed.
(b) > 25 per world             -> TOO COMMON. Irruption has become an
                                  ordinary way to die and the rule
                                  needs narrowing. A floor without a
                                  ceiling is a one-directional guard.
```

### 5.2 Does it cascade?

Of irruptions landing on a patron seat, the count of vassals freed, and
whether any freed vassal subsequently fails.

```
no cascade on any seed -> a FINDING, reported as the headline. The
                          Downdelving story does not emerge from this
                          mechanism, and the campaign says so rather
                          than tuning until it does.
```

### 5.3 Determinism

- `world.json` for seed 42 changes **once**, in the commit that introduces the
  fact, and is re-pinned in that same commit.
- The rule **draws nothing**. If a task finds it needs a draw, that is a
  stop-and-report, not a quiet addition: a draw perturbs `history_bake`'s
  stream and rewrites every world's history.

### 5.4 Both directions

The rule must be shown to fire **and** shown to not-fire: neutralise the
ward-lapsed half, observe the count fall to zero, restore. A rule that fires
on everything and a rule that works are identical in a count. Mutations are
applied with `scripts/mutate.py`, which refuses a target that is missing or
ambiguous.

## 6. Save-format and epoch consequences

**Additive, never a rename — not an epoch.**

- A new predicate enters the registry; irruption facts enter the ledger. Both
  live in `World { seed, registry, ledger }`, so **every `world.json` moves**,
  and with it every almanac and history-narrating artifact.
- `CauseOfEnd` gains one variant. 16 files reference it, 8 outside tests. The
  plan will **not** enumerate the match sites — for an enum widening the
  compiler is the enumeration, and a hand-written list goes stale.
- `OccupationRecord` derives only `Clone, Debug, PartialEq` — no `Serialize` —
  so the record type itself is derived, not saved.
- Keystone fixtures (`cli/tests/fixtures/world-seed-42.json`, the committed
  session snapshots) refreeze **at merge, from main's tip**.
- Task 0 fixes `Stratum::Underneath`'s misleading doc comment (§3.8). A doc
  change, no behaviour.

## 7. Non-goals

Stated so a later campaign inherits an open door rather than an omission.

- **No re-sealing.** `Breached → Maintained` would be an event on the override
  path. Buildable, out of scope, deliberately left.
- **No new spatial index, and no crossing.** §2.1 withdrew the index; with it
  goes the traversal. Going *in* is a later campaign — this one completes the
  outward direction the world already half-models as dread.
- **No metaphysics.** `thaumic` stays 0.0; UNI-2 stays unratified. Nothing is
  named.
- **No scene.** "Broken tools and skeletons in the mine, blood on the walls" is
  `windows/locale` grammar and client rendering (decision 0022). This campaign
  ships the *state* such prose would read from. The prerequisites are already
  registered as `MAP-underworld-dressing` (the cave `variant_pool` is still
  `&[]`) and `MAP-underworld-chart` (the underworld has no pane of its own).
- **`Access` is not consumed** (§3.7), despite being the stated
  plane/column discriminator. Recorded, not spent.

## 8. Task shape

```
0  doc fix: Stratum::Underneath is the mantle       (no behaviour)
1  MEASURE the population (5.1). Nothing is built until it reports.
2  the predicate: scar + live declining occupation, co-located
3  the fact: predicate registered, committed, drift-checked
4  the closure rule in history_bake; CauseOfEnd widened
5  the fact is consumable: registered predicate, source-blind,
   readable by a domain that imports neither terrain nor history
6  narration: almanac + census column
7  cascade measurement (5.2) and the readout
8  book, chronicle, retrospective, metaplan amendment
```

## 9. Provenance

Brainstorm of 2026-08-18 under `campaign-autopilot`, immediately following The
Underworld's close. Two `ideonomy-plain` passes (cross-domain-reinstantiation
+ tree-finding over a cycle organon; then abstraction-lift over a notation
organon). The scar/ward/irruption split came from the second pass's *polarity*
dimension — the observation that Hornvale already models this boundary leaking
**outward**, as dread, and models nothing going in.

Two of the design's load-bearing moves are Nathan's, not mine, and are marked
as such in the ledger: the trace protocol as the channel (#11, raised from
NSNotificationCenter and re-deriving decision 0003), and the irruption as a
committed fact (#10). One of my claims was withdrawn under his doubt — that
`Stratum::Underneath` was a usable threshold (#5) — and the search that
followed the withdrawal is what found `GateScar`.

---

# AMENDMENT, 2026-08-19: the mechanism is replaced

Everything above stands as written and is **superseded from §4.2 onward**. It
is kept because the falsification is the most instructive thing this campaign
produced, and a spec that reads as though it were always right teaches
nothing.

## A.1 What Task 1 measured, and what it actually falsified

```
seed    land cells   scar cells        occupations   over scars
  42        11,283      0 (0.000%)             625            0
   7        19,332      0 (0.000%)             801            0
1234        11,684     36 (0.308%)           1,084            0
```

Preregistered branch 1: the trigger is wrong, stop. Mutation control (forcing
`prehuman_scar_at` true) moves the count to 625/801/1084, so the instrument
was not blind.

**But the diagnosis in §3 was wrong about the cause, and the real cause
changes the design rather than the constant.** `crust_age` is not a statement
about deep time. Its primary job is deciding crust thickness —
`peak = 33 km + 12 km × (1 − age)`, so old means *thin*. The scar gate reads
that number as if it meant "primordial", and its distribution was shaped by
thickness requirements no one connected to scars:

```
major cratons     age = next_f64()               [0.00, 1.00]   ~20% clear 0.8
microcontinents   age = 0.3 + 0.5 * next_f64()   [0.30, 0.80]   CANNOT clear 0.8
terranes          age = 0.05 + 0.25 * next_f64() [0.05, 0.30]   CANNOT clear 0.8
```

Two of three crust sources are capped below the gate **by construction**, and
the microcontinent cap sits at exactly `0.8` for a thickness reason (keeping
peak ≥ 35.4 km, comfortably continental). `ANCIENT_CRUST_AGE = 0.8` collides
with it by coincidence. Worse, terranes cap at `0.30` and `age_at` returns the
*terrane's* age when its envelope wins — so a terrane lying over an ancient
craton actively pushes that cell below the threshold.

**So the shipped gate says "ancient" and mechanically selects "the thinnest
crust in the world" (< 35.4 km).** That is a better fiction than the one
written down, and it is not what the doc claims.

## A.2 The design error, stated generally

**An absolute threshold was applied to a quantity whose distribution nobody
measured, and whose range is governed by an unrelated requirement.** That is
why the population is 0 / 0 / 36 — wildly unstable between worlds, and
structurally incapable of being tuned, because the constant that bounds it
belongs to the thickness model.

This is the same shape The Underworld found at its Task 8 (a rule unreachable
in exactly the case it was written for) and the same shape as this campaign's
own §4.2 defect (a trigger derived from a readout of its own effect). Three
instances in two campaigns.

## A.3 The replacement: a wound is a terminus, selected by RANK

**Nathan's framing, 2026-08-19:** a gate-scar should sit at the extreme lower
terminus of a *fraction* of the world's subterranean systems. The shipped
model derives from one end (the surface, downward). It should derive from
two.

**Both ends already ship and one is never consulted.**

```
FROM BELOW   Cave { kind, deepest_band, depth_reach_m }   --- terrain
             `depth_reach_m` is a pure derivation from void closure under
             lithostatic load: how far down rock can hold a hole open.
             EVERY CAVE ALREADY HAS A LOWER TERMINUS, IN METRES.
             `deepest_band == band_at_depth(column, depth_reach_m)` is a
             derived-field invariant enforced by construction (`#[non_exhaustive]`,
             E0639 on any literal). Nothing in the scar path reads it.

FROM ABOVE   the stratigraphic column at that terminus --- band, era,
             unconformity. Also shipped.
```

**The mechanism:** a wound is not a feature stamped onto the deep. It is
**the place where void closure fails and does not resume** — the deepest tail
of a distribution the world already computes. No new field, no new geography.

**Selection is by rank within a world, never by an absolute threshold.**

```
THRESHOLD (what shipped)     RANK (the replacement)
absolute cut on a scalar     order statistic over this world's own caves
0 / 0 / 36 across seeds      a controlled, non-zero count in EVERY world
needs a constant tuned       needs no constant
against a distribution       self-normalising when terrain changes
nobody measured              underneath it
```

A rank selection is also the literal implementation of "a fraction of the
world's subterranean systems". The model currently contains no rank
selections anywhere; this would be the first.

**The wound gets an address.** A `ChamberAddr { cell, entrance, band, slot }`
at the bottom of a specific cave is somewhere a delver can *arrive*. A cell
flag never was. This is what revives the campaign's original question — an
occupation may sit above a delve whose bottom is a wound — which §4.2's
measurement found at zero precisely because a cell flag and an occupation
were never related by depth at all.

## A.4 What is still NOT decided, and stays undecided

- **What makes a terminus a wound rather than a dead end.** Every cave stops.
  The model has exactly one reason for stopping (pressure closed it); a wound
  is a second reason. Naming what is on the other side is the metaphysics gate
  (`thaumic` stays 0.0, UNI-2 stays unratified, ledger #1). **The honest
  version keeps a wound a CLASSIFICATION OF A TERMINUS and names nothing
  beyond it.**
- **The fraction.** Chosen from the measured distribution in Task 1, not here.
  Freezing it now would repeat the error this amendment exists to correct.

## A.5 Preregistration — REPLACES §5.1

Nothing is built until the distribution is measured. Branch table, not
prediction.

```
Measure, across the seed panel [42, 7, 1234], over every cave in the world:
  (a) count of caves
  (b) the distribution of `depth_reach_m` --- min, quartiles, p90, p99, max
  (c) the distribution of `deepest_band` at those termini
  (d) how many caves are ENTERABLE (a way in), not merely present

  the reach distribution has no tail (p99 ~ max ~ median)
      -> rank selection buys nothing; a wound at "the deepest 2%" is
         indistinguishable from a wound anywhere. STOP and report --- the
         two-ended model is refuted and that is a finding.
  a tail exists but (d) is ~0 on a majority of seeds
      -> wounds are real and unreachable. Report before proceeding;
         `MAP-underworld-reachability` already measured 7/30 worlds with no
         reachable cave at all.
  a tail exists and (d) > 0
      -> proceed. Choose the fraction from (b), and state the count it
         selects at that value AND at one value either side. A fraction whose
         neighbours select wildly different counts sits on a cliff.
```

**A floor needs a ceiling.** Whatever fraction is chosen, assert the
absurd-high value too: a world where wounds are common has the same defect as
one where they are absent.

## A.6 What carries over unchanged from the original spec

- The scar/ward/irruption split (§4.1) and its three non-negotiables (§4.3) —
  though "the scar" is now a terminus rather than a cell.
- The irruption as a committed fact (ledger #10, Nathan's ruling) and the
  trace protocol as the channel (#11), with §4.4's correction: the composition
  root is the consumer, not `domains/history`.
- Every non-goal in §7. No re-sealing, no crossing, no metaphysics, no scene.
- `MAP-underneath-is-the-mantle` (§3.8) shipped in Task 0 and is unaffected.
