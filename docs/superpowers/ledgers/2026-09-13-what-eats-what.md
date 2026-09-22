# What Eats What — Campaign Ledger

## #1 [G1] — campaign shape

**Question:** Should the complete ecology program be one giant campaign, a
detached prototype, or a staged program with shared contracts?

**Decision:** Adopt a staged ecology program with one canonical acquisition and
transfer substrate, followed by separate Matter Cycle, Forage Cycle, and Human
Food System campaigns.

**Why:** The current system already has useful capability and local-realization
machinery, while transfer accounting, source states, preference history, and
cultural logistics have different persistence and verification risks. A single
rewrite would hide those boundaries; a detached prototype would diverge from
the deterministic worldgen. This follows the repository's decomposition and
epoch discipline.

**Alternatives discarded:** One giant rewrite; detached simulation prototype.

**Ideonomy passes / overturns:** Four passes; no overturn. The passes added the
capability/admissibility/realization/preference/yield separation, the need for a
cycle with explicit loss-side accounting, and the staged-program boundary.

**Capture actions:** Recorded here; Campaign A scope written to the spec. The
follow-on program is named in the spec rather than left as conversation-only
scope.

## #2 [G2] — canonical acquisition boundary

**Question:** What is the smallest stable model that can support marine fauna,
flora, carrion, detritus, and later cultural food systems without parallel
exceptions?

**Decision:** Use one layered pipeline: `AcquisitionProfile` ->
`AdmissibleEdge` -> `RealizedEdge` -> `Transfer`, with the current predator-edge
map retained only as a compatibility projection during migration.

**Why:** Capability, local realization, preference, and matter transfer answer
different questions and have different lifetimes. Collapsing them recreates the
vacuous marine coverage failure and makes future source modes pretend to be
animal predation.

**Alternatives discarded:** New marine resource axis as the primary fix; dense
authored eater-by-source matrix; separate local-web implementation.

**Ideonomy passes / overturns:** Four convergence passes; no overturn. The
cross-domain and state-machine passes strengthened the explicit mode and
source-state boundaries.

**Capture actions:** Recorded here and promoted into sections 5-7 of the
Campaign A spec. Save-format, epoch, predicate representation, and conversion
units are flagged for G3.

## #3 [G2] — supply dependency and roster sequencing

**Question:** Should acquisition vocabulary and fauna be authored in parallel
with The Trencher's supply work, or should the shared biota wait for the supply
basis to settle?

**Decision:** The Trencher lands supply stages 0–3 first. Its Stage 4 fauna is
cut/deferred. What Eats What authors the biota once, afterwards, against the
settled acquisition vocabulary. Neither campaign reserves a future roster or
axis ID speculatively.

**Why:** Supply axes and acquisition receptors form an orthogonal lattice, but
the supply foundation has longer longevity than an early roster. Authoring both
in parallel would duplicate migration and conceal whether a change is a supply
contract change or an ecology-model change. The board ruling also makes the
axis basis conditional until The Trencher actually lands.

**Alternatives discarded:** Parallel fauna rosters; building receptors against
the unmerged Trencher basis; reserving IDs by conversation rather than by the
landed append-only contract.

**Ideonomy passes / overturns:** One pass using cross-domain re-instantiation
and list (seed 91509); no overturn. It reinforced decomposing the substrate
into orthogonal concerns and treating the dependency handoff as a lifecycle
boundary.

**Capture actions:** Added Stage 0 to the spec, made axis IDs explicitly
conditional, deferred the fauna stage, and prohibited roster creation in both
campaigns until the handoff gate passes.

## #4 [G2] — fixed-snapshot scope

**Question:** Should Campaign A implement a population equilibrium solver, or
stop at a conserved support-rate derivation over a fixed world snapshot?

**Decision:** Stop at fixed-snapshot support accounting. Define finite shared
stocks, eater demand, conversion, allocation, byproducts, and simultaneous
commit. Defer population equilibrium, stock advancement, and trophic-cycle
convergence to Matter Cycle and Forage Cycle.

**Why:** The existing coupling has no explicit source/eater units or production,
maintenance, replenishment, and loss balance. Calling it an equilibrium would
turn an accounting substrate into an untestable population claim and would risk
double-charging competition. A fixed snapshot gives Campaign A a conservation
and determinism boundary that can be verified now.

**Alternatives discarded:** Repeating snapshot allocation to an unspecified
equilibrium; preserving density changes as if they were transfer records.

**Ideonomy passes / overturns:** One pass using cross-domain re-instantiation
and list (seed 91509); no overturn. The pass made the decomposable accounting
boundary explicit.

**Capture actions:** Replaced equilibrium language in sections 6–8, added the
quantity/conversion contract, and changed the Stage 3 gate to conservation,
shared-stock, and local marine support tests.

## #5 [G3] — quantity, ownership, and integration contracts

**Question:** What must be fixed before Campaign A can be planned without
silently inventing conservation, source identity, or history ownership?

**Decision:** Define one caller-supplied snapshot interval `dt` and three
full-precision internal quantities: `source_qty`, `energy_qty`, and
`material_qty`. Quantize only at emission, following the kernel contract. Every
eater has one demand budget across all sources; every source pool has one finite
quantity and one owner. Aliases such as body parts, carrion, and stored stock
refer to a pool but never own or duplicate it. Transfers partition consumed
material into assimilated and returned material, and outputs cannot fund another
transfer in the same pass.

Campaign A owns ecological transfer records and support diagnostics. Existing
history-bake inventory remains the owner of person-phase production and
consumption until Human Food System migrates it; the adapter is read-only.

Marine support is tested as basal-throughput support through three explicit
snapshots: basal producer to grazer, materialized grazer gain to predator, and
the same sequence with only basal producer input zeroed. Opening prey stocks are
reported separately and are not treated as proof of basal support.

**Why:** This closes the four blockers identified by Astra: undefined units and
shared budgets, an ambiguous marine ablation, source-instance double spending,
and undecided production ownership. Calibration values and epoch numbering can
remain review topics because they do not change the ownership or conservation
shape.

Campaign A adds no persistent transfer-record schema, retires no ResourceAxis,
and treats predicates as internal typed structures rather than serialized
public data. If integrated outputs change seed-derived world products, closure
must name a worldgen epoch bump and regenerate fixtures.

**Alternatives discarded:** Treating density as biomass implicitly; quantizing
inside computation; allowing same-pass trophic chaining; giving each source
view its own quantity; letting Campaign A mutate history-bake inventory;
ablation by deleting an axis while leaving opening stocks unchanged.

**Ideonomy passes / overturns:** One pass using negation and chart (seed
914091); no overturn. It highlighted the need to chart natural source pools
against synthetic/inventory pools and to reject “unowned quantity” as the
opposite of the conservation contract.

**Capture actions:** Added sections 5.3–5.4, fixed the Stage 3 and Stage 4
acceptance language, added shared-demand/alias/no-chaining proof families,
defined the three-snapshot marine fixture, and closed the persistence,
predicate, and epoch policies.

## #6 [G3] — Astra review cleared

**Review:** Astra reread the current spec and ledger after the quantity,
marine-fixture, ownership, persistence, and stale-wording corrections.

**Verdict:** Accept for implementation planning. No substantive blockers remain.

**Conditions carried forward:** The Trencher supply handoff remains a Stage 0
prerequisite; numeric conversion calibration, final epoch number, fixture
retirement mechanics, and measured performance budget remain implementation
planning inputs rather than unresolved architecture.

## Task 1 — dependency handoff verification

The 2026-09-14 verification did not clear Stage 0. Local `main` is
`f0aa29798d8b72e091b5e8bb71f4421355a5758e`; local
`campaign/the-trencher` is `9743e2262997c2a0ac1550b0a8ef9dbe90c3aa53`;
their merge base is `f0aa29798d8b72e091b5e8bb71f4421355a5758e`.
`git merge-base --is-ancestor campaign/the-trencher main` returned 1, while
the reverse ancestry check returned 0. The Trencher therefore contains current
`main`, but its supply work has not landed on `main`.

The roster named by the brief is exposed as `v1_basis()`, not
`ResourceAxis::all()`. At `main`, it contains IDs 0–6:
`PHOTOSYNTHATE`, `PLANT_FORAGE`, `ANIMAL_PREY`, `DETRITUS`, `MINERAL`,
`MARINE_FORAGE`, and `CHEMOSYNTHATE`; ID 7 is next free. The Trencher branch
alone appends four `Field` axes: `HYDROGEN` (7), `REDUCED_IRON` (8),
`REDUCED_SULPHUR` (9), and `METHANE` (10).

This is an observed dependency result, not a new design ruling, so no ideonomy
pass was run. The existing conditional policy applies unchanged: no branch-only
axis is copied or reserved, no fauna roster is created, and implementation does
not begin. Stage 0 must be rerun after The Trencher lands and this campaign has
absorbed the resulting `main`.
