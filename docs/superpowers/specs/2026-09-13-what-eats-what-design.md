# What Eats What: Acquisition Substrate

**Status:** Proposed Campaign A design, 2026-09-13

**Parent brief:** [`docs/design/what-eats-what.md`](../../design/what-eats-what.md)

## 1. Purpose

Hornvale currently describes food webs primarily through resource axes. That is
adequate for a first carrying-capacity model, but it conflates several distinct
questions:

1. Could this source satisfy this eater's capabilities?
2. Is that source present and available here?
3. Would the eater choose it?
4. What matter and energy move if acquisition occurs?

This campaign establishes a canonical acquisition and transfer substrate that
answers those questions separately. It is the foundation for marine trophic
depth, grazing, products, scavenging, detritus, prey switching, storage, trade,
and cultural food systems.

The campaign does not attempt to author the complete fauna roster or the full
human food economy. Those are follow-on campaigns built on this substrate.

## 2. Measured starting point

The current implementation has useful pieces that must be retained and
recomposed rather than duplicated:

- `domains/demography/src/niche.rs::predation` derives global capability edges
  from mass and trophic level.
- `domains/demography/src/coexist.rs::couple_trophic` already filters those
  edges through locally present species, caps predator density by local prey
  biomass, and applies top-down shadowing.
- `ResourceAxis` IDs are append-only save-format contracts in
  `kernel/src/ecology.rs`.
- `ResourceVector` and Pianka overlap are useful descriptions of resource use,
  but are not sufficient descriptions of acquisition semantics.

The current trophic coupling is not yet a complete transfer ledger: it changes
predator and prey density, but does not represent typed source loss, eater gain,
carrion, detritus, or conversion provenance. The campaign must make that
accounting explicit before adding preference or cultural history.

The existing marine probe and the 49-kind roster are the regression control for
this work. New marine species are out of scope until the control can distinguish
an empty roster, a flat roster, and a functioning trophic base.

## 3. Goals

- Define one canonical acquisition vocabulary for all source modes.
- Separate capability, admissibility, realization, preference, and transfer.
- Preserve deterministic, inspectable derivation from authored registries and
  world state.
- Make finite-source accounting explicit and testable.
- Provide a richer internal graph while offering compatibility projections for
  current consumers during migration.
- Provide an explicit support adapter for current trophic coupling and
  coexistence diagnostics.
- Make static worldgen and future ledger-driven play consume the same transfer
  semantics without making Campaign A the owner of history-bake inventories.
- Establish epoch, artifact, census, and regression obligations before landing
  world-moving behavior.

## 4. Non-goals

- No second local-web implementation.
- No dense authored eater-by-source matrix.
- No taxonomy-based edibility system.
- No new marine resource axis merely to repair trophic flatness.
- No implicit mutable preference state in derived fields.
- No complete marine fauna, flora, scavenger, or cultural roster in Campaign A.
- No rendering or client-specific food model.

## 5. Canonical model

### 5.1 Acquisition vocabulary

Acquisition is composable. A source kind, a removal operation, and a
management/logistics context are separate dimensions; they must not be forced
into one mutually exclusive mode enum.

| Mode | Source | Source survives? | Mass window |
|---|---|---:|---:|
| Source kind | Example | Lifecycle owner |
|---|---|---|
| `LivingBody` | prey, grazer, plant | Matter/Forage Cycle |
| `BodyPart` | leaf, flesh, marrow, wood | Matter Cycle |
| `Product` | milk, eggs, nectar, honey, sap | Forage/Human Food System |
| `Carrion` | a specific fresh kill | Matter Cycle |
| `DetritusField` | identity-less organic material | Matter Cycle |
| `StoredStock` | preserved or transported material | Human Food System |

Removal operations are independently named: `WholeBody`, `PartTaking`, and
`ProductTaking`. `Scavenging` and `Detritivory` describe source kinds or source
state, not removal operations. `Cultivation`, storage, and trade are management
or logistics contexts layered around the same transfer record. This permits a
cultivated plant product, a scavenged body part, or traded detritus without
inventing special cases.

Campaign A implements the substrate and synthetic fixtures for every vocabulary
dimension, plus the existing whole-body trophic projection. It does not author
the complete fauna, create persistent carrion instances, or implement
cultivation and trade behavior.

### 5.2 Profiles and edges

The internal model has four distinct layers:

```text
AcquisitionProfile
    -> AdmissibleEdge
        -> RealizedEdge
            -> Transfer
```

`AcquisitionProfile` is authored or derived per eater. It contains:

- a predicate over independent source traits;
- an acquisition mode;
- spatial and temporal requirements;
- sparse authored exclusions where narrative meaning requires them;
- source-grade and eater-recovery parameters or references.

The predicate dimensions are independent and may include tissue/material class,
relative mass band, medium, vertical band, mobility, defence, disposition,
freshness, and decay state. Taxonomic labels may remain descriptive, but they do
not decide edibility.

`AdmissibleEdge` is derived once per species roster and records the capability
evidence for an eater/source pair. `RealizedEdge` is derived per vertex or
transfer context by applying co-location, availability, freshness, reachability,
and current source state. `Transfer` records the actual source loss, eater gain,
byproducts, mode, and provenance.

The old `BTreeMap<predator_id, Vec<prey_id>>` result remains as a compatibility
projection while consumers migrate. It is not the long-term source of truth.

### 5.3 Transfer accounting

Campaign A uses explicit quantities. A source stock has a declared quantity and
an eater has a demand budget for a caller-supplied snapshot interval. The
canonical internal units are full-precision simulation quantities, not claims
about kilograms or calories:

- `source_qty`: full-precision source-material quantity held by one exclusive
  pool;
- `energy_qty`: full-precision usable-energy quantity requested and gained by an
  eater;
- `material_qty`: full-precision assimilated or returned material quantity;
- `dt`: the named snapshot interval, never inferred from iteration count.

A source kind declares conversion coefficients and bounds; calibration is
separate from the accounting contract. `source_grade` and `eater_recovery` are
dimensionless modifiers inside that relation, not free-floating multipliers.
Preference is an allocation weight over finite stock, never an additional source
of energy. Computation remains full precision; quantization happens only when
records or artifacts are emitted, using the kernel's quantize-at-emit-only
contract. The emission record retains enough unquantized diagnostic detail for
conservation checks before rounding.

For a source pool `S`, candidate transfer `i`, and interval `dt`, the solver
derives requested quantities from eater demand, recovery, and grade, then
allocates under both constraints:

```text
sum_i consumed_i(source_pool) <= source_pool.available_qty
sum_j usable_energy_j(eater) <= eater.energy_demand(dt)
```

The source pool is spent exactly once. Consumed material is partitioned into
assimilated material and named waste/byproduct pools, with the material balance
checked independently of energy conversion:

```text
usable_energy_i = consumed_i * source_energy_density * source_grade * eater_recovery
consumed_i = assimilated_material_i + returned_material_i
```

Units, interval semantics, shared-demand allocation, conversion bounds, and
material destinations are implementation contracts; numeric calibration remains
tunable. Source loss is consumed quantity, eater gain is the declared
conversion output, and every unconsumed remainder remains available.
Capability failure is represented by absence of an edge, never by a zero-yield
edge.

Each realized transfer emits a complete accounting record:

- source identity and state;
- eater identity;
- acquisition mode;
- source loss;
- eater gain;
- carrion, detritus, or waste byproduct;
- local context and deterministic ordering evidence.

The source-side and eater-side quantities are committed together. Conservation
tests must assert the declared conversion relation rather than merely checking
that a predator's density changed.

### 5.4 Source identity and ownership

An authored `SourceTemplate` describes traits and conversion policy; it does not
own quantity. A realized `SourceInstance` binds that template to one exclusive
`SourcePool`, which owns the quantity and has a stable identity:

- an organism or carcass uses a durable entity/event identity;
- a field uses `(location, source_kind, epoch)`;
- inventory or stored stock uses `(owner, container, slot, epoch)`;
- a byproduct pool uses the producing transfer identity and destination.

Views such as `BodyPart`, `Carrion`, and `StoredStock` may refer to the same
underlying pool, but aliases never own quantity and cannot spend it twice. A
transfer records pool identity, template identity, eater identity, and event
ordering evidence. Roster enumeration indices are temporary derivation inputs,
never durable provenance or save keys.

## 6. Deterministic dynamics

The solver uses snapshot allocation, not in-place graph mutation:

1. Snapshot source availability and eater demand.
2. Derive all realized candidate transfers from that snapshot.
3. Allocate finite shared sources in stable species/source order with explicit
   weights.
4. Emit source losses, eater gains, and byproducts.
5. Commit the complete delta simultaneously.

This is a fixed-snapshot support-rate derivation. Campaign A does **not** solve
population equilibrium, advance stocks through time, or claim that a trophic
cycle converges. One evaluation pass never feeds newly produced output into
another transfer in the same pass; a caller must provide a new snapshot for
staged throughput. The marine acceptance fixture is three explicit calls: (1)
basal producer material is injected and allocated to a grazer, (2) the caller
materializes the first transfer's declared grazer material gain as a new grazer
source pool, and (3) that pool is allocated to a predator. The ablated fixture
zeros only the basal producer input, repeats the same three calls, and must
produce no grazer pool and therefore no predator support. Materialization is an
explicit test adapter, not hidden same-pass chaining or a population model.
Population dynamics belong to Matter Cycle and Forage Cycle after production,
maintenance, replenishment, and loss equations have been specified.
The current bottom-up cap and top-down shadow may be adapted as compatibility
diagnostics, but they are not allowed to masquerade as conserved transfer.

## 7. Time and persistence boundary

Seed-derived facts are pure functions of authored registries and the seed:

- profiles and admissible edges;
- baseline supply and availability;
- baked fixed-snapshot support outputs;
- trophic levels and coexistence fields.

Ledger-derived facts are explicit world events:

- acquisition and death;
- spoilage and decomposition;
- storage and trade;
- preference learning, tradition, and taboo;
- cultivation and deliberate tending.

Derived graphs and support fields are never authoritative save state. A
cache may accelerate replay, but removing it cannot change the resulting world.
Campaign A owns ecological transfer records and support diagnostics. Existing
history-bake inventory remains the owner of person-phase production and
consumption until Human Food System migrates it; the adapter reads that
inventory as source pools and does not produce or spend history inventory.
This single-owner rule prevents double production and double consumption. Any
behavior that changes world identity is treated as an epoch decision, even
when it does not add a resource axis. Adding an axis is independently
save-sensitive because axis IDs are append-only.

## 8. Campaign stages and gates

### Stage 0: Dependency handoff

The dependency check on 2026-09-14 found local `main` at `f0aa29798` and local
`campaign/the-trencher` at `9743e2262`, with `main` as their merge base.
`main` is an ancestor of The Trencher, but The Trencher is not an ancestor of
`main`; its supply stages therefore have not landed.

The landed `kernel/src/ecology.rs::v1_basis()` remains the seven-axis basis:
`PHOTOSYNTHATE` (0), `PLANT_FORAGE` (1), `ANIMAL_PREY` (2), `DETRITUS` (3),
`MINERAL` (4), `MARINE_FORAGE` (5), and `CHEMOSYNTHATE` (6). The next free ID
on `main` is 7. The Trencher branch conditionally appends `HYDROGEN` (7),
`REDUCED_IRON` (8), `REDUCED_SULPHUR` (9), and `METHANE` (10), all `Field`,
but those names and IDs are branch-only and are not a basis for implementation
here.

Stage 0 remains incomplete. Wait for The Trencher's supply stages 0–3 to land,
then absorb the resulting `main` and re-read `v1_basis()` from the landed
source. Do not author a biota roster, reserve IDs, or begin later campaign
stages against the conditional branch basis. The Trencher's Stage 4 fauna is
deferred so the biota is authored once against the settled acquisition
vocabulary.

**Gate:** The Trencher is an ancestor of the absorbed `main`, the basis is
recorded from that absorbed commit, no duplicate roster exists, and the spec's
supply-axis language matches the landed source.

### Stage 1: Baseline instrument

Measure current loss-side coupling, local realization, competition interaction,
marine trophic output, and same-seed determinism. Add positive and negative
controls for every measurement. Do not change model behavior.

**Gate:** the probes distinguish capability from realization and can detect a
non-working transfer implementation.

### Stage 2: Canonical graph and vocabulary

Introduce profiles, source kinds, removal operations, admissible edges, realized
edges, and compatibility projections. Use synthetic fixtures to prove that
carrion, detritus, products, cultivation context, and stored stock compose
without special-case graph types. Do not author the shared fauna roster yet.

**Gate:** old and new projections agree for the existing roster, and the new
graph can represent a marine grazer, marine predator, sessile source, and
identity-bearing carrion source without special cases.

### Stage 3: Fixed-snapshot transfer substrate

Implement typed source loss, eater gain, grade, recovery, finite-stock
allocation, and byproducts using snapshot/commit dynamics. Provide an adapter
that can feed existing capacity diagnostics without claiming to replace
population dynamics.

**Gate:** conservation, determinism, order-independence, shared-stock, and
dormant-apex tests pass. The marine regression probe must pass the explicit
three-snapshot producer-to-grazer-to-predator fixture and must show zero grazer
or predator support when only the basal producer input is ablated. Opening
stocks are measured separately and cannot be mistaken for basal support. The
probe must not rely on a new marine axis.

### Stage 4: Integration boundary

Define the explicit read-only adapter from fixed-snapshot transfer outputs to
current coexistence/capacity diagnostics and from existing history-bake
inventory snapshots into source pools. Campaign A owns neither person-phase
production nor history inventory mutation. Do not replace dynamic coexistence
or introduce population equilibrium until the follow-on campaigns specify
production, maintenance, replenishment, and loss equations.

**Gate:** all changed world products have named epoch treatment, seed panels,
and artifact regeneration obligations. No new fauna are authored if a mechanism
failure remains unresolved.

### Stage 5: Closure and handoff

Retire stale fixtures, regenerate committed artifacts, update the concept and
idea registries, and write the follow-on specs for Matter Cycle, Forage Cycle,
and Human Food System.

**Gate:** the Campaign A spec, ledger, tests, artifacts, and census obligations
are complete and reviewable independently of the follow-on campaigns.

## 9. Verification strategy

Required proof families include:

- capability and realization are independently observable;
- a source absent from a vertex cannot support a realized transfer;
- source loss and eater gain balance under the declared conversion rules;
- one eater's demand is never exceeded across several source pools;
- one source pool is never spent twice through aliases or competing eaters;
- changing traversal order does not change results;
- outputs from one pass cannot fund another transfer without a new snapshot;
- the same seed and ledger replay byte-identically;
- cyclic graphs remain representable without an unsupported convergence claim;
- marine local support disappears when basal supply is ablated, while land
  trophic heights remain unchanged in the control;
- flora, products, carrion, and detritus do not require fake animal edges;
- source templates, instances, pools, aliases, and ownership remain distinct;
- compatibility projections preserve existing consumers during migration.

Any generated-artifact or tool-behavior claim in the implementation plan must
be accompanied by the command and observed output that established it.

## 10. Remaining G3 calibration

The design contracts needed for implementation planning are settled. G3 still
chooses only the numeric calibration of source conversion and recovery, the
epoch number and fixture-retirement mechanics at closure, and any measured
performance budget. Those choices must obey the settled policies below; they
must not reopen persistence, predicate representation, source ownership, or
axis retirement.

The following are resolved at the design level and must be implemented rather
than reopened during planning: full-precision snapshot quantities
(`source_qty`, `energy_qty`, `material_qty`, `dt`), quantize-at-emit-only,
shared source/eater constraints, exclusive source-pool ownership, no same-pass
output chaining, the three-snapshot basal-throughput ablation fixture, the
read-only history-bake adapter, and stable template/instance/pool/event
identity roles. Campaign A introduces no persistent transfer-record schema and
does not retire any ResourceAxis. Predicates are internal typed structures, not
serialized public data. If integrated outputs change seed-derived world
products, closure must name a worldgen epoch bump and regenerate fixtures; the
campaign does not silently change saved contracts.
