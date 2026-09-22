# The Staple D5B — decision ledger

## #1 [G4] — complementary-source calibration

**Question:** What approved intervention tests the diagnosed lack of local
complementary sources without changing the default model?

**Decision:** Add an opt-in terrain-derived composition treatment. Preserve the
legacy amplitude split at `lambda = 0`; blend it with `1 - river_proximity` at
`lambda = 0.5` and use the terrain-only value at `lambda = 1`.

**Why:** The live trace found no selected counterparties, while the bilateral
clearing fixtures and earlier D2 activation study prove that the exchange
mechanism can settle. This treatment varies source composition alone, adds no
randomness or persistent specialization state, and keeps the default path as a
control.

**Alternatives discarded:** More population/prehistory, opening-stock gifts,
route changes, funding changes, and a permanent biome table.

**Ideonomy passes / overturns:** Astra ran one architecture-level comparison;
the recommendation did not overturn the initial terrain-derived direction. It
added positive-delivery filtering to the D5 source attribution.

**Capture actions:** Design and plan are committed beside this ledger. Any
permanent adoption remains a later dynamics decision with epoch and census
obligations.

## #2 [G4] — D5B intervention readout

The fixed probe was run once locally with seeds `1..=8`, years `-2000..0`,
genesis scale `8x`, and the existing four observation windows. Candidate
opportunities are separate from selected counterparties; realized sources
require `delivered > 0`.

```text
D5B composition=Legacy seeds=8 years=-2000..0 genesis_scale=8 attempts=76661 eligible_partner_opportunities=2318 selected_counterparties=1 positive_deliveries=1 distinct_positive_pairs=1 recurring_identities=472 shortfall_sum_a=13914.75271289668 shortfall_sum_b=19679.112742104287 verdicts={"MixedOrUnderpowered": 8}
D5B composition=Midpoint seeds=8 years=-2000..0 genesis_scale=8 attempts=138691 eligible_partner_opportunities=1188 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=426 shortfall_sum_a=84448.71914909028 shortfall_sum_b=1155.9804319460811 verdicts={"MixedOrUnderpowered": 8}
D5B composition=TerrainOnly seeds=8 years=-2000..0 genesis_scale=8 attempts=302151 eligible_partner_opportunities=660 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=381 shortfall_sum_a=243642.3554288408 shortfall_sum_b=805.6470596189354 verdicts={"MixedOrUnderpowered": 8}
```

The intervention did not create a usable complementary-source ecology. The
legacy control produced one positive delivery across the roster; both terrain
treatments produced none, and every seed remained `MixedOrUnderpowered`.
Therefore D5 is not ready to advance to D6. The result also confirms that the
skeletal exchange mechanism is not the immediate blocker: changing source
composition changed opportunity counts but did not produce reciprocal realized
deliveries. Permanent adoption is rejected; the next investigation must target
why the terrain signal selects poorly or why positive capacities disappear
before selection.

## #3 [G5] — exchange funnel trace

The second probe added additive census counters at the actual clearing
boundary and reran the same fixed D5B roster. The stages are: neighboring
opportunities, directional reciprocal-capacity requests, mutually declared
proposals, positively funded proposals, and positive delivery records.

```text
D5B composition=Legacy seeds=8 years=-2000..0 genesis_scale=8 attempts=76661 eligible_partner_opportunities=2318 reciprocal_capacity_requests=4 declared_proposals=2 funded_proposals=2 positive_delivery_records=4 selected_counterparties=1 positive_deliveries=1 distinct_positive_pairs=1 recurring_identities=472 shortfall_sum_a=13914.75271289668 shortfall_sum_b=19679.112742104287 verdicts={"MixedOrUnderpowered": 8}
D5B composition=Midpoint seeds=8 years=-2000..0 genesis_scale=8 attempts=138691 eligible_partner_opportunities=1188 reciprocal_capacity_requests=6 declared_proposals=3 funded_proposals=3 positive_delivery_records=6 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=426 shortfall_sum_a=84448.71914909028 shortfall_sum_b=1155.9804319460811 verdicts={"MixedOrUnderpowered": 8}
D5B composition=TerrainOnly seeds=8 years=-2000..0 genesis_scale=8 attempts=302151 eligible_partner_opportunities=660 reciprocal_capacity_requests=0 declared_proposals=0 funded_proposals=0 positive_delivery_records=0 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=381 shortfall_sum_a=243642.3554288408 shortfall_sum_b=805.6470596189354 verdicts={"MixedOrUnderpowered": 8}
```

This identifies production/capacity as the primary bottleneck, not distance.
There are thousands of traversable-neighbor opportunities, but only 4–6
directional capacity requests across the entire eight-seed roster. Once a
proposal exists, funding is not the observed loss: every declared proposal
was funded and produced positive delivery records. Terrain-only composition
eliminated reciprocal capacity entirely. The remaining limitation is that
the current trace does not yet distinguish whether the small reciprocal
capacity pool is caused by local production, opening-stock reservation, or
the typed shortfall geometry; those are the next sub-cases if D5 work
continues.

## #4 [G5] — capacity-component trace

The next probe split every directional exchange-capacity candidate into its
three inputs: positive offered surplus, positive opposite-resource shortfall,
and their positive minimum. It also counted candidates blocked by missing
surplus, missing shortfall, or both. These counters are measured after the
existing local subsistence basket reservation, so they are not yet a direct
production-vs-opening-inventory decomposition.

```text
D5B composition=Legacy seeds=8 years=-2000..0 genesis_scale=8 attempts=76661 eligible_partner_opportunities=2318 reciprocal_capacity_requests=4 positive_surpluses=662053 positive_shortfalls=76661 positive_capacities=45077 capacity_blocked_by_surplus=31584 capacity_blocked_by_shortfall=616976 capacity_blocked_by_both=45083 declared_proposals=2 funded_proposals=2 positive_delivery_records=4 selected_counterparties=1 positive_deliveries=1 distinct_positive_pairs=1 recurring_identities=472 shortfall_sum_a=13914.75271289668 shortfall_sum_b=19679.112742104287 verdicts={"MixedOrUnderpowered": 8}
D5B composition=Midpoint seeds=8 years=-2000..0 genesis_scale=8 attempts=138691 eligible_partner_opportunities=1188 reciprocal_capacity_requests=6 positive_surpluses=544014 positive_shortfalls=138690 positive_capacities=110886 capacity_blocked_by_surplus=27804 capacity_blocked_by_shortfall=433128 capacity_blocked_by_both=110886 declared_proposals=3 funded_proposals=3 positive_delivery_records=6 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=426 shortfall_sum_a=84448.71914909028 shortfall_sum_b=1155.9804319460811 verdicts={"MixedOrUnderpowered": 8}
D5B composition=TerrainOnly seeds=8 years=-2000..0 genesis_scale=8 attempts=302151 eligible_partner_opportunities=660 reciprocal_capacity_requests=0 positive_surpluses=354585 positive_shortfalls=302151 positive_capacities=277271 capacity_blocked_by_surplus=24880 capacity_blocked_by_shortfall=77314 capacity_blocked_by_both=277271 declared_proposals=0 funded_proposals=0 positive_delivery_records=0 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=381 shortfall_sum_a=243642.3554288408 shortfall_sum_b=805.6470596189354 verdicts={"MixedOrUnderpowered": 8}
```

The result sharpens the diagnosis. The world is not short of raw surplus in
the aggregate: every treatment has hundreds of thousands of positive-surplus
observations. Nor is it short of demand: every attempted exchange has a
positive shortfall observation. The loss is in *co-location and typed
complementarity*: only 45,077 of 662,053 Legacy directional observations,
110,886 of 544,014 Midpoint observations, and 277,271 of 354,585 TerrainOnly
observations have both sides positive. Yet only 4, 6, and 0 reciprocal
capacity requests respectively survive the direct-neighbor matching step.
Thus the immediate blocker is not simply production capacity or geographic
distance. It is the much narrower intersection of (a) a local surplus in one
resource, (b) a local shortfall in the other resource, and (c) a neighboring
community with the reciprocal typed condition. The next useful probe is to
attribute that intersection before and after opening-stock reservation, then
decide whether the fix belongs in production, stock reservation, or matching
geometry. D6 is still not justified by this trace alone.

## #5 [G5] — opening-stock reservation probe

The next probe compared directional capacity before and after reserving the
local complementary basket. `raw_positive_capacities` uses the same opening
stock and typed shortfall but does not subtract the local basket from offered
stock. `positive_capacities` is the existing post-reservation value.
`capacity_eliminated_by_reservation` counts raw-positive candidates reduced to
zero by that reservation. Geography, adjacency, and proposal selection were
otherwise unchanged.

```text
D5B composition=Legacy seeds=8 years=-2000..0 genesis_scale=8 attempts=76661 eligible_partner_opportunities=2318 reciprocal_capacity_requests=4 positive_surpluses=662053 positive_shortfalls=76661 raw_positive_capacities=50231 positive_capacities=45077 capacity_eliminated_by_reservation=5154 capacity_blocked_by_surplus=31584 capacity_blocked_by_shortfall=616976 capacity_blocked_by_both=45083 declared_proposals=2 funded_proposals=2 positive_delivery_records=4 selected_counterparties=1 positive_deliveries=1 distinct_positive_pairs=1 recurring_identities=472 shortfall_sum_a=13914.75271289668 shortfall_sum_b=19679.112742104287 verdicts={"MixedOrUnderpowered": 8}
D5B composition=Midpoint seeds=8 years=-2000..0 genesis_scale=8 attempts=138691 eligible_partner_opportunities=1188 reciprocal_capacity_requests=6 positive_surpluses=544014 positive_shortfalls=138690 raw_positive_capacities=114533 positive_capacities=110886 capacity_eliminated_by_reservation=3647 capacity_blocked_by_surplus=27804 capacity_blocked_by_shortfall=433128 capacity_blocked_by_both=110886 declared_proposals=3 funded_proposals=3 positive_delivery_records=6 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=426 shortfall_sum_a=84448.71914909028 shortfall_sum_b=1155.9804319460811 verdicts={"MixedOrUnderpowered": 8}
D5B composition=TerrainOnly seeds=8 years=-2000..0 genesis_scale=8 attempts=302151 eligible_partner_opportunities=660 reciprocal_capacity_requests=0 positive_surpluses=354585 positive_shortfalls=302151 raw_positive_capacities=279200 positive_capacities=277271 capacity_eliminated_by_reservation=1929 capacity_blocked_by_surplus=24880 capacity_blocked_by_shortfall=77314 capacity_blocked_by_both=277271 declared_proposals=0 funded_proposals=0 positive_delivery_records=0 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=381 shortfall_sum_a=243642.3554288408 shortfall_sum_b=805.6470596189354 verdicts={"MixedOrUnderpowered": 8}
```

Reservation removes roughly 10% of Legacy raw-positive capacity observations,
3% of Midpoint observations, and less than 1% of TerrainOnly observations.
That makes the basket reservation a measurable but secondary loss. The much
larger loss happens before it: even the raw-positive capacity pool is only
50,231, 114,533, and 279,200 directional observations respectively, and only
4, 6, and 0 of those survive reciprocal direct-neighbor matching. The next
probe should therefore inspect typed matching geometry and resource-direction
co-location, rather than relaxing the local basket first. D6 remains blocked.

## #6 [G5] — typed-neighbor matching trace

The matching trace counted typed neighboring matches immediately before the
proposal maps are built. A match exists when one endpoint has positive A
capacity and its neighbor has positive B capacity, or vice versa. The result
was compared with the existing reciprocal-request counter.

```text
D5B composition=Legacy seeds=8 years=-2000..0 genesis_scale=8 attempts=76661 eligible_partner_opportunities=2318 typed_neighbor_matches=4 reciprocal_capacity_requests=4 positive_surpluses=662053 positive_shortfalls=76661 raw_positive_capacities=50231 positive_capacities=45077 capacity_eliminated_by_reservation=5154 capacity_blocked_by_surplus=31584 capacity_blocked_by_shortfall=616976 capacity_blocked_by_both=45083 declared_proposals=2 funded_proposals=2 positive_delivery_records=4 selected_counterparties=1 positive_deliveries=1 distinct_positive_pairs=1 recurring_identities=472 shortfall_sum_a=13914.75271289668 shortfall_sum_b=19679.112742104287 verdicts={"MixedOrUnderpowered": 8}
D5B composition=Midpoint seeds=8 years=-2000..0 genesis_scale=8 attempts=138691 eligible_partner_opportunities=1188 typed_neighbor_matches=6 reciprocal_capacity_requests=6 positive_surpluses=544014 positive_shortfalls=138690 raw_positive_capacities=114533 positive_capacities=110886 capacity_eliminated_by_reservation=3647 capacity_blocked_by_surplus=27804 capacity_blocked_by_shortfall=433128 capacity_blocked_by_both=110886 declared_proposals=3 funded_proposals=3 positive_delivery_records=6 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=426 shortfall_sum_a=84448.71914909028 shortfall_sum_b=1155.9804319460811 verdicts={"MixedOrUnderpowered": 8}
D5B composition=TerrainOnly seeds=8 years=-2000..0 genesis_scale=8 attempts=302151 eligible_partner_opportunities=660 typed_neighbor_matches=0 reciprocal_capacity_requests=0 positive_surpluses=354585 positive_shortfalls=302151 raw_positive_capacities=279200 positive_capacities=277271 capacity_eliminated_by_reservation=1929 capacity_blocked_by_surplus=24880 capacity_blocked_by_shortfall=77314 capacity_blocked_by_both=277271 declared_proposals=0 funded_proposals=0 positive_delivery_records=0 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=381 shortfall_sum_a=243642.3554288408 shortfall_sum_b=805.6470596189354 verdicts={"MixedOrUnderpowered": 8}
```

Typed-neighbor matches exactly equal reciprocal capacity requests in every
treatment. Therefore proposal construction is not throwing away a meaningful
pool: the pool is already only 4, 6, or 0 matches across the full roster.
This closes the current matching-geometry hypothesis at the direct-neighbor
boundary. The remaining issue is upstream: the composition treatment creates
many positive capacities, but almost none are arranged as opposite typed
capacities on neighboring communities. Further work should inspect the
spatial/resource correlation that produces those capacities, not the proposal
or funding machinery. D6 remains blocked.

## #7 [G5] — spatial/resource correlation trace

The next trace classified every positive post-reservation capacity endpoint
by neighborhood: whether it had any alive neighbor, and whether at least one
neighbor had the complementary typed capacity.

```text
D5B composition=Legacy seeds=8 years=-2000..0 genesis_scale=8 attempts=76661 eligible_partner_opportunities=2318 typed_neighbor_matches=4 positive_capacity_endpoints_with_any_neighbor=5317 positive_capacity_endpoints_with_complementary_neighbor=4 reciprocal_capacity_requests=4 positive_surpluses=662053 positive_shortfalls=76661 raw_positive_capacities=50231 positive_capacities=45077 capacity_eliminated_by_reservation=5154 capacity_blocked_by_surplus=31584 capacity_blocked_by_shortfall=616976 capacity_blocked_by_both=45083 declared_proposals=2 funded_proposals=2 positive_delivery_records=4 selected_counterparties=1 positive_deliveries=1 distinct_positive_pairs=1 recurring_identities=472 shortfall_sum_a=13914.75271289668 shortfall_sum_b=19679.112742104287 verdicts={"MixedOrUnderpowered": 8}
D5B composition=Midpoint seeds=8 years=-2000..0 genesis_scale=8 attempts=138691 eligible_partner_opportunities=1188 typed_neighbor_matches=6 positive_capacity_endpoints_with_any_neighbor=16282 positive_capacity_endpoints_with_complementary_neighbor=5 reciprocal_capacity_requests=6 positive_surpluses=544014 positive_shortfalls=138690 raw_positive_capacities=114533 positive_capacities=110886 capacity_eliminated_by_reservation=3647 capacity_blocked_by_surplus=27804 capacity_blocked_by_shortfall=433128 capacity_blocked_by_both=110886 declared_proposals=3 funded_proposals=3 positive_delivery_records=6 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=426 shortfall_sum_a=84448.71914909028 shortfall_sum_b=1155.9804319460811 verdicts={"MixedOrUnderpowered": 8}
D5B composition=TerrainOnly seeds=8 years=-2000..0 genesis_scale=8 attempts=302151 eligible_partner_opportunities=660 typed_neighbor_matches=0 positive_capacity_endpoints_with_any_neighbor=43378 positive_capacity_endpoints_with_complementary_neighbor=0 reciprocal_capacity_requests=0 positive_surpluses=354585 positive_shortfalls=302151 raw_positive_capacities=279200 positive_capacities=277271 capacity_eliminated_by_reservation=1929 capacity_blocked_by_surplus=24880 capacity_blocked_by_shortfall=77314 capacity_blocked_by_both=277271 declared_proposals=0 funded_proposals=0 positive_delivery_records=0 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=381 shortfall_sum_a=243642.3554288408 shortfall_sum_b=805.6470596189354 verdicts={"MixedOrUnderpowered": 8}
```

This rules out simple geographic isolation. Thousands of positive-capacity
endpoints have neighbors, but almost none have a neighbor with the opposite
typed capacity: 4 of 5,317 Legacy endpoints, 5 of 16,282 Midpoint endpoints,
and 0 of 43,378 TerrainOnly endpoints. The limiting factor is therefore the
spatial/resource correlation itself: communities with useful capacity are
clustered or aligned in the same resource direction rather than forming
complementary local pairs. The next investigation should inspect how the
composition function maps terrain to resource direction and whether a
longer-range or mixed-composition neighborhood is the intended model. D6
remains blocked.
## #8 [G5] — same-direction neighborhood trace

The composition probe classified positive capacity endpoints by whether any
neighbor carried capacity in the same resource direction. This separates
same-resource clustering from simple neighborhood sparsity.

```text
D5B composition=Legacy seeds=8 years=-2000..0 genesis_scale=8 attempts=76661 eligible_partner_opportunities=2318 typed_neighbor_matches=4 positive_capacity_endpoints_with_any_neighbor=5317 positive_capacity_endpoints_with_same_direction_neighbor=3414 positive_capacity_endpoints_with_complementary_neighbor=4 reciprocal_capacity_requests=4 positive_surpluses=662053 positive_shortfalls=76661 raw_positive_capacities=50231 positive_capacities=45077 capacity_eliminated_by_reservation=5154 capacity_blocked_by_surplus=31584 capacity_blocked_by_shortfall=616976 capacity_blocked_by_both=45083 declared_proposals=2 funded_proposals=2 positive_delivery_records=4 selected_counterparties=1 positive_deliveries=1 distinct_positive_pairs=1 recurring_identities=472 shortfall_sum_a=13914.75271289668 shortfall_sum_b=19679.112742104287 verdicts={"MixedOrUnderpowered": 8}
D5B composition=Midpoint seeds=8 years=-2000..0 genesis_scale=8 attempts=138691 eligible_partner_opportunities=1188 typed_neighbor_matches=6 positive_capacity_endpoints_with_any_neighbor=16282 positive_capacity_endpoints_with_same_direction_neighbor=12517 positive_capacity_endpoints_with_complementary_neighbor=5 reciprocal_capacity_requests=6 positive_surpluses=544014 positive_shortfalls=138690 raw_positive_capacities=114533 positive_capacities=110886 capacity_eliminated_by_reservation=3647 capacity_blocked_by_surplus=27804 capacity_blocked_by_shortfall=433128 capacity_blocked_by_both=110886 declared_proposals=3 funded_proposals=3 positive_delivery_records=6 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=426 shortfall_sum_a=84448.71914909028 shortfall_sum_b=1155.9804319460811 verdicts={"MixedOrUnderpowered": 8}
D5B composition=TerrainOnly seeds=8 years=-2000..0 genesis_scale=8 attempts=302151 eligible_partner_opportunities=660 typed_neighbor_matches=0 positive_capacity_endpoints_with_any_neighbor=43378 positive_capacity_endpoints_with_same_direction_neighbor=37426 positive_capacity_endpoints_with_complementary_neighbor=0 reciprocal_capacity_requests=0 positive_surpluses=354585 positive_shortfalls=302151 raw_positive_capacities=279200 positive_capacities=277271 capacity_eliminated_by_reservation=1929 capacity_blocked_by_surplus=24880 capacity_blocked_by_shortfall=77314 capacity_blocked_by_both=277271 declared_proposals=0 funded_proposals=0 positive_delivery_records=0 selected_counterparties=0 positive_deliveries=0 distinct_positive_pairs=0 recurring_identities=381 shortfall_sum_a=243642.3554288408 shortfall_sum_b=805.6470596189354 verdicts={"MixedOrUnderpowered": 8}
```

Same-direction clustering is substantial: 3,414 Legacy, 12,517 Midpoint,
and 37,426 TerrainOnly positive-capacity endpoints have same-resource
neighbors, while only 4, 5, and 0 have complementary neighbors. This confirms
that the terrain-derived composition is spatially coherent but economically
too homogeneous for local exchange. The next experiment should vary the
composition mapping toward a balanced or locally mixed regime, with trade
radius held fixed, before changing transport distance. D6 remains blocked.

## #9 [G5] — deterministic spatial-mix treatment

The next intervention held terrain, population, production total, and trade
radius fixed while assigning a deliberately mixed 80/20 resource split by
site identity parity. It is a diagnostic counterfactual, not a proposed
default: its purpose is to test whether local resource complementarity is
causal.

```text
D5B composition=SpatialMix seeds=8 years=-2000..0 genesis_scale=8 attempts=191794 eligible_partner_opportunities=516 typed_neighbor_matches=23772 positive_capacity_endpoints_with_any_neighbor=32059 positive_capacity_endpoints_with_same_direction_neighbor=12637 positive_capacity_endpoints_with_complementary_neighbor=20811 reciprocal_capacity_requests=23772 positive_surpluses=457919 positive_shortfalls=188833 raw_positive_capacities=165221 positive_capacities=161995 capacity_eliminated_by_reservation=3226 capacity_blocked_by_surplus=26838 capacity_blocked_by_shortfall=295924 capacity_blocked_by_both=161995 declared_proposals=11886 funded_proposals=11886 positive_delivery_records=23772 selected_counterparties=22542 positive_deliveries=22542 distinct_positive_pairs=130 recurring_identities=354 shortfall_sum_a=49076.82352720769 shortfall_sum_b=62586.70760104856 verdicts={"MixedOrUnderpowered": 8}
```

SpatialMix increased typed-neighbor matches from 4–6 in the controls to
23,772, and produced 11,886 funded proposals and 22,542 positive deliveries.
That is strong causal evidence that local resource complementarity is the
exchange bottleneck, not the exchange mechanism or transport radius. However,
all eight seeds still remained `MixedOrUnderpowered`; the treatment improves
exchange activity but does not yet satisfy D5’s adequacy criteria. The next
step is to diagnose which adequacy clause remains false under SpatialMix
before choosing a less artificial production mapping. D6 remains blocked.

## #10 [G5] — SpatialMix adequacy breakdown

The SpatialMix readout was extended to count the actual D5 evidence branches,
not just the final verdict. This distinguishes exchange throughput from the
adequacy conditions used by the D5 reducer.

```text
D5B composition=SpatialMix seeds=8 years=-2000..0 genesis_scale=8 attempts=191794 eligible_partner_opportunities=516 typed_neighbor_matches=23772 positive_capacity_endpoints_with_any_neighbor=32059 positive_capacity_endpoints_with_same_direction_neighbor=12637 positive_capacity_endpoints_with_complementary_neighbor=20811 reciprocal_capacity_requests=23772 positive_surpluses=457919 positive_shortfalls=188833 raw_positive_capacities=165221 positive_capacities=161995 capacity_eliminated_by_reservation=3226 capacity_blocked_by_surplus=26838 capacity_blocked_by_shortfall=295924 capacity_blocked_by_both=161995 declared_proposals=11886 funded_proposals=11886 positive_delivery_records=23772 selected_counterparties=22542 positive_deliveries=22542 distinct_positive_pairs=130 recurring_identities=354 shortfall_sum_a=49076.82352720769 shortfall_sum_b=62586.70760104856 evidence_branches={"Incomplete": 354, "InsufficientSourceDiversity": 353, "InsufficientTypeDiversity": 354, "Isolated": 332, "Unavailable": 350, "Zero": 4} verdicts={"MixedOrUnderpowered": 8}
```

SpatialMix does not fail because it lacks exchange volume. It fails because
the D5 observation evidence remains structurally thin: every observed
identity has an incomplete/zero-window branch, every identity lacks the
required two typed channels, 353 of 354 lack two realized sources, and 332
are still isolated under the settlement-level evidence rules. The next step
is therefore not more production or a larger trade radius; it is to determine
whether the observation windows are too sparse for the new exchange activity
or whether the model needs repeated source/type turnover across phases.
D6 remains blocked.

## #11 [G5] — active-phase adequacy probe

To separate observation-boundary debt from real turnover, the readout was
reduced three ways: the normal evidence, complete phases only, and active
non-zero phases only. The last reduction is diagnostic only; it does not alter
the preregistered D5 verdict.

```text
D5B composition=SpatialMix seeds=8 years=-2000..0 genesis_scale=8 attempts=191794 eligible_partner_opportunities=516 typed_neighbor_matches=23772 positive_capacity_endpoints_with_any_neighbor=32059 positive_capacity_endpoints_with_same_direction_neighbor=12637 positive_capacity_endpoints_with_complementary_neighbor=20811 reciprocal_capacity_requests=23772 positive_surpluses=457919 positive_shortfalls=188833 raw_positive_capacities=165221 positive_capacities=161995 capacity_eliminated_by_reservation=3226 capacity_blocked_by_surplus=26838 capacity_blocked_by_shortfall=295924 capacity_blocked_by_both=161995 declared_proposals=11886 funded_proposals=11886 positive_delivery_records=23772 selected_counterparties=22542 positive_deliveries=22542 distinct_positive_pairs=130 recurring_identities=354 shortfall_sum_a=49076.82352720769 shortfall_sum_b=62586.70760104856 evidence_branches={"Incomplete": 354, "InsufficientSourceDiversity": 353, "InsufficientTypeDiversity": 354, "Isolated": 332, "Unavailable": 350, "Zero": 4} verdicts={"MixedOrUnderpowered": 8} complete_only_evidence_branches={"Incomplete": 354, "InsufficientSourceDiversity": 353, "InsufficientTypeDiversity": 354, "Isolated": 332, "Unavailable": 350, "Zero": 4} complete_only_verdicts={"MixedOrUnderpowered": 8} active_only_evidence_branches={"Incomplete": 290, "InsufficientSourceDiversity": 353, "InsufficientTypeDiversity": 354, "Isolated": 332, "Unavailable": 350, "Zero": 1} active_only_verdicts={"MixedOrUnderpowered": 2, "QualifiedFailure": 6}
```

Removing boundary and zero-flow phases improves the surface verdict for six
seeds, so the observation schedule contributes noise. But it does not repair
the core adequacy clauses: 353 of 354 identities still have fewer than two
realized sources, and all 354 still have fewer than two realized flow types.
The next step is therefore to test source/type turnover—whether a community
can receive both resources from multiple counterparties across phases—not to
change the window schedule alone. D6 remains blocked.

## #12 [G5] — source/type turnover and temporal-mix probe

The turnover trace counted positive delivered resources per phase and across
each identity's full observed lifetime. SpatialMix generated substantial
source activity, but no phase ever delivered both resource types to one
community, and no identity received both types across its lifetime.

```text
D5B diversity composition=SpatialMix phase_records=1100748 phase_multi_source_records=7862 phase_multi_type_records=0 lifetime_multi_source_identities=30 lifetime_multi_type_identities=0
```

This is a real model limitation, not just observation-boundary debt. The
SpatialMix treatment fixes each site's 80/20 direction, so a community keeps
one persistent deficit type. The exchange mechanism then settles a bundle as
one A-forward/B-backward edge; a recipient can receive one typed resource per
bundle, but the current production and stock rules do not make that recipient
change deficit types with meaningful recurrence.

As a controlled counterfactual, TemporalMix alternated the 80/20 direction by
site and phase while leaving production totals, transport, and population
unchanged:

```text
D5B composition=TemporalMix seeds=8 years=-2000..0 genesis_scale=8 attempts=62561 eligible_partner_opportunities=1900 typed_neighbor_matches=2250 positive_capacity_endpoints_with_any_neighbor=5606 positive_capacity_endpoints_with_same_direction_neighbor=2071 positive_capacity_endpoints_with_complementary_neighbor=2045 reciprocal_capacity_requests=2250 declared_proposals=1125 funded_proposals=1125 positive_delivery_records=2250 selected_counterparties=1966 positive_deliveries=1966 distinct_positive_pairs=26 recurring_identities=453 evidence_branches={"Incomplete":453,"InsufficientSourceDiversity":453,"InsufficientTypeDiversity":453,"Isolated":453,"Unavailable":422,"Zero":18} verdicts={"MixedOrUnderpowered":8} active_only_verdicts={"MixedOrUnderpowered":8} phase_multi_source_records=698 phase_multi_type_records=0 lifetime_multi_source_identities=4 lifetime_multi_type_identities=2
```

Temporal turnover improves typed-neighbor matching from 23,772 under the
spatial counterfactual's static mix to 2,250 in this fixed roster, but it does
not create the repeated two-type evidence D5 requires. The root cause is now
narrowed to the production/stock/demand interaction that keeps communities
effectively single-deficit, not to distance, proposal construction, funding,
or the observation reducer. D6 remains blocked. The next intervention should
test genuine within-community resource heterogeneity or a stock/demand rule
that permits repeated type turnover; merely extending prehistory or toggling
the fixed site direction is not sufficient.

## #13 [G5] — community and pulse composition matrix

The next matrix separated geographic correlation from turnover strength. The
new arms remained diagnostic-only and preserved total production, transport,
population, and the fixed D5B roster.

```text
D5B composition=CommunityMix typed_neighbor_matches=30126 positive_deliveries=28294 distinct_positive_pairs=153 recurring_identities=392 phase_multi_source_records=10869 phase_multi_type_records=0 lifetime_multi_source_identities=37 lifetime_multi_type_identities=0 verdicts={"MixedOrUnderpowered":8}
D5B composition=CommunityTemporalMix typed_neighbor_matches=3420 positive_deliveries=3158 distinct_positive_pairs=40 recurring_identities=453 phase_multi_source_records=1054 phase_multi_type_records=0 lifetime_multi_source_identities=4 lifetime_multi_type_identities=4 verdicts={"MixedOrUnderpowered":8}
D5B composition=CommunityPulseMix typed_neighbor_matches=6282 positive_deliveries=5674 distinct_positive_pairs=193 recurring_identities=450 phase_multi_source_records=1309 phase_multi_type_records=0 lifetime_multi_source_identities=45 lifetime_multi_type_identities=16 verdicts={"MixedOrUnderpowered":8}
```

Identity-level specialization breaks the terrain clustering and substantially
raises exchange throughput, but it does not create type diversity. Adding
phase turnover helps only when the pulse is extreme, and even then only 16 of
450 seed-identity instances receive both types across their lifetime. The
obstruction is therefore stronger than geographic correlation: the reciprocal
exchange rule and the stock/demand dynamics make each recipient effectively
single-deficit in almost every phase.

## #14 [G5] — pulse aggregation surface

The strongest pulse arm was measured at three surfaces to distinguish model
absence from observation aggregation:

```text
D5B pulse aggregation phase_records=1150320 phase_multi_type_records=0 window_records=1710 window_multi_type_records=64 lifetime_identities=450 lifetime_multi_type_identities=16
```

Aggregating within an observation window recovers two-type flow in 64 of 1,710
windows, while no individual phase contains both types. This means a future
observation design could preserve more signal by aggregating complete phases,
but aggregation alone cannot establish D5: the overwhelming majority of
identities still lack recurring multi-type flow, and the fixed D5 reducer is
correctly refusing to call this an apex. The next experiment should target the
exchange/stock semantics—resource pooling or independent typed imports over
time—not another production-share permutation. D6 remains blocked.

## #15 [G5] — independent typed-import exchange probe

The exchange-side counterfactual removed only the reciprocal A-for-B bundle
requirement. A supplier could export stock above its own basket to a neighbor's
same-typed shortfall; production, population, transport, and observation
windows were unchanged. A focused fixture confirmed that a one-way A import
settles and conserves stock even when the requester offers no B in return.

```text
D5B independent_imports composition=SpatialMix attempts=219231 typed_neighbor_matches=34762 declared_proposals=54288 funded_proposals=54288 positive_deliveries=54288 phase_multi_type_records=1877 lifetime_multi_type_identities=87 evidence_branches={"Incomplete":470,"InsufficientSourceDiversity":441,"InsufficientTypeDiversity":470,"Isolated":415,"Unavailable":430,"Zero":22} verdicts={"MixedOrUnderpowered":8}
D5B independent_imports composition=CommunityPulseMix attempts=93673 typed_neighbor_matches=8574 declared_proposals=20746 funded_proposals=20746 positive_deliveries=20746 phase_multi_type_records=1344 lifetime_multi_type_identities=126 evidence_branches={"Incomplete":569,"InsufficientSourceDiversity":548,"InsufficientTypeDiversity":569,"Isolated":520,"Unavailable":513,"Zero":35} verdicts={"MixedOrUnderpowered":8}
```

Independent typed imports are therefore necessary to create more multi-flow
settlement evidence: the pulse arm moves from 16 to 126 lifetime multi-type
identities. They are not sufficient; all eight seeds remain
`MixedOrUnderpowered`, and source diversity, incomplete evidence, and isolation
still block an adequate D5 apex.

The same pulse arm was compared at the current last-phase profile and an
aggregate complete-window profile:

```text
D5B independent window aggregation current_type_failures=2055 aggregate_type_failures=1579 aggregate_source_failures=1131 current_evidence=2055 aggregate_evidence=2055
```

This confirms a second useful change in the evidence surface: preserving
complete-window typed flow removes 476 type-diversity failures, but 1,579 of
2,055 windows still lack it and source diversity remains thin in 1,131. The
next model probe should combine independent typed imports with explicit source
pooling or catchment-level aggregation; changing production composition alone
is now ruled out as the primary path. D6 remains blocked.

## #16 [G5] — lifetime activity, catchment scale, and population-capacity matrix

The next matrix used the independent typed-import treatment and
`CommunityPulseMix`, then separated three questions: whether a settlement's
own evidence becomes adequate when pooled over its lifetime, whether nearby
communities collectively contain the missing channels, and whether larger
genesis populations improve the result. Catchment profiles are explicitly an
upper-bound readout, not D5 evidence: they pool other communities' realized
flows into the target's spatial neighborhood.

The first full-lifetime aggregation produced zero `Adequate` profiles on all
seeds because the aggregated profile retained zero-flow phases, and D5
correctly marks any zero-flow phase as incomplete. Filtering only those
quiescent phase records while preserving all positive deliveries changed the
answer materially: every seed's active lifetime profile set reduced to
`TransientApex`, with 5–36 active-adequate identities per seed. Active
catchment pooling then produced many more adequate profiles, even at small
radii; at radius 32 the per-seed adequate counts were 38, 59, 182, 61, 27,
38, 40, and 47.

The population-scale arm did not support “make communities larger” as the
solution. Across eight seeds, active lifetime pooling measured:

```text
scale=1  identities=2567  type_failures=1307  source_failures=272  adequate=906
scale=4  identities=1022  type_failures=491   source_failures=110  adequate=213
scale=8  identities=569   type_failures=186   source_failures=49   adequate=126
scale=16 identities=395   type_failures=76    source_failures=30    adequate=51
```

Absolute source failures fall with scale, but the adequate fraction declines
from about 35% at 1x to about 13% at 16x; larger population is not the missing
lever. The evidence now points primarily at the observation contract: the
model can generate the required type/source diversity during active flow, but
the current D5 reducer refuses a profile that also contains a quiescent phase.
Independent imports remain necessary to create the flow; production-share
permutations, more distance, and larger population are not sufficient.

Decision: stop adding production “sugars” and stop widening trade radius for
now. The next step is a focused observation-semantics probe: compare the
preregistered zero-phase refusal with a recurrence-aware reducer that treats
quiescent phases as absence of an episode rather than incomplete evidence,
without weakening missing-production or missing-exchange debt. D6 remains
blocked under the current contract. Ideonomy passes / overturns: 1 / 0;
tree/lift/cross-domain expansion added the phase-versus-catchment matrix and
the active-only branch; no earlier conclusion was overturned. Alternatives
discarded: larger populations, broader static composition, and radius-only
expansion.

## #17 [G5] — authored terrain resources versus D2 exchange inputs

To test whether “more crops, products, ores, and minerals” was simply missing
physical variety, the independent-import pulse arm was joined against the
already-authored terrain and climate readouts at settlement sites. The world
already exposes crop and deposit variety without any new content:

```text
seed=1  active_adequate=13  adequate_with_crop=13  adequate_with_deposit=10  crop_kinds=5  deposit_kinds=3
seed=2  active_adequate=15  adequate_with_crop=14  adequate_with_deposit=13  crop_kinds=5  deposit_kinds=2
seed=3  active_adequate=36  adequate_with_crop=28  adequate_with_deposit=21  crop_kinds=4  deposit_kinds=1
seed=4  active_adequate=35  adequate_with_crop=35  adequate_with_deposit=4   crop_kinds=3  deposit_kinds=2
seed=5  active_adequate=5   adequate_with_crop=5   adequate_with_deposit=2   crop_kinds=2  deposit_kinds=1
seed=6  active_adequate=6   adequate_with_crop=6   adequate_with_deposit=3   crop_kinds=1  deposit_kinds=1
seed=7  active_adequate=9   adequate_with_crop=9   adequate_with_deposit=3   crop_kinds=2  deposit_kinds=1
seed=8  active_adequate=7   adequate_with_crop=7   adequate_with_deposit=6   crop_kinds=3  deposit_kinds=3
```

These are physical terrain facts, not D2 trade goods. D2 currently collapses
subsistence production into exactly two generic typed stocks, A and B; crop
identity, commodity identity, and deposit richness do not enter its production,
inventory, demand, or exchange clearing. Therefore adding more names to the
crop/commodity catalog alone would not change the D5 evidence. The existing
active-adequacy result already proves that the two-stock layer can generate
the required flow shape once independent imports and active-flow pooling are
allowed. More material categories become relevant only as a coupled model
change that wires them through production, storage, demand, and exchange.

Decision: do not widen the terrain commodity roster as a D5 fix. Preserve the
existing authored crop/ore richness and pursue the recurrence-aware observation
probe first. Ideonomy passes / overturns: 1 / 0; the terrain-resource census
confirmed the materiality distinction but did not overturn the observation
root cause. D6 remains blocked under the current zero-phase contract.

## #18 [G5] — recurrence-aware observation semantics

The recurrence-aware probe compared the current lifetime reducer with a
readout-only counterfactual over the same independent-import,
`CommunityPulseMix`, eight-seed span. The counterfactual omitted complete
zero-flow phases as “no episode” while retaining every explicitly recorded
incomplete phase debt. The current reducer included all pooled complete phases,
so a zero-flow record made the whole lifetime profile incomplete.

```text
seed  identities  current_profiles  recurrence_profiles  zero_records  debt_records  current_adequate  recurrence_adequate
1     45           45                 22                   120352        0              0                  13
2     65           64                 42                   113752        0              0                  15
3     192          173                147                  219706        0              0                  36
4     71           70                 45                   147470        0              0                  35
5     45           45                 5                    155768        0              0                  5
6     49           49                 8                    163876        0              0                  6
7     47           47                 15                   155737        0              0                  9
8     55           55                 28                   127711        0              0                  7
```

Every recurrence-aware seed produced `TransientApex`, matching the active-only
readout. The current reducer produced zero adequate profiles and an
`Incomplete` branch for every current profile. The counterfactual therefore
confirms that quiescent observation records are the immediate reducer-level
blocker, while the probe also confirms that this particular run contains no
explicit incomplete-phase debt to be hidden. It does not authorize weakening
D5: a real missing-production, missing-exchange, or missing-shortfall debt would
remain an `Incomplete` phase and still block the apex.

Decision: the next implementation should separate “no episode occurred” from
“an episode was observed incompletely” in the observation contract, then rerun
D5’s canonical evidence and peer comparison. Do not add more terrain resources
or population scale as a substitute. D6 remains blocked until that contract is
implemented and the full gate/census evidence is green. Ideonomy passes /
overturns: 1 / 0; the recurrence probe confirms the active-flow diagnosis and
does not overturn the prior causal conclusions.

## #19 [G5] — production quiescence ruling and retained empty-window debt

Implemented on 2026-09-11 against the defect demonstrated by `977a73755`.
Phase completeness now has its own `D5PhaseCompleteness` vocabulary:
`Complete`, `Quiescent`, `Incomplete`, and `Unavailable`. Channel availability
retains its existing three states. A shared enum would allow a zero channel
to stand in for proof that a whole phase was observed. D4 supplies that proof
only through `DiagnosticPortfolioPhase`: its accumulator emits a phase after
production, exchange clearing, and shortfall have all been observed, and emits
`DiagnosticPortfolioPhaseDebt` separately otherwise.

The D4-to-D5 adapter marks only a complete phase with an entirely observed
zero flow vector and no counterparties as quiescent. The pure reducer skips
that record for recurrence without discarding the raw observation or adding
`Incomplete`. Phase identities remain paired with their filtered signatures.
A quiescent label on nonzero, non-finite, or counterparty-bearing data is
malformed; missing channels remain unavailable/incomplete. An ordinary zero
record without the quiescence proof keeps its old incomplete-window behavior.
A wholly quiet profile remains `Zero`, with no evidentiary recurrence and no
adequacy. A positive snapshot cannot borrow evidence from a wholly quiet
history. Coercive-only, isolated, malformed, and peer refusal branches remain
covered by the original fixtures.

The lifetime, window, and last-phase joins retain explicit phase debt. The
lifetime join also retains an empty captured window as `Incomplete`: no
captured phase is not proof that a complete no-flow phase happened. This was
another omission in the diagnostic counterfactual, which kept named phase
debt but silently skipped empty captures. The separate recurrence-aware
helper is removed; the readout feeds the complete lifetime observations to
`d5_convergence_evidence`, `d5_compare_peers`, and `d5_apex_verdict` directly.

Fresh readout, same fixed seeds, years `-2000..0`, genesis scale `8`,
`EnabledIndependentImports`, and `CommunityPulseMix` as #18:

```text
seed  profiles  quiescent_records  incomplete_records  adequate  verdict
1     45        120352             2                   13        MixedOrUnderpowered
2     65        113752             2                   15        MixedOrUnderpowered
3     192       219706             42                  36        MixedOrUnderpowered
4     71        147470             7                   29        MixedOrUnderpowered
5     45        155768             0                   5         TransientApex
6     49        163876             0                   6         TransientApex
7     47        155737             0                   9         TransientApex
8     55        127711             3                   7         MixedOrUnderpowered
```

All identities now receive a profile, including quiet-only and empty captures.
The quiescent counts exactly match #18's zero records. The new incomplete
records expose empty captures, distinct from #18's zero named-phase debt.
Seven seeds recover the same local adequate counts as #18; seed 4 recovers
29 instead of 35 because empty-window debt blocks six previously admitted
identities. The five mixed seed verdicts are retained refusals, not a reason
to restore filtering. Quiescence was a reducer defect; the all-eight transient
claim was conditional on the diagnostic population and does not survive the
full observation contract. D6 remains blocked pending the controller's
campaign evidence and close; no census was run here.

Verification commands and observed output:

```text
timeout 3600 cargo nextest run -p hornvale-worldgen -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
Summary [   7.062s] 60 tests run: 60 passed, 1236 skipped

timeout 3600 cargo test -p hornvale-worldgen --test suite staple_d5b_recurrence_aware_observation_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 687 filtered out; finished in 21.69s

cargo fmt --check
(exit 0)
```

The regressions were observed red before the reducer fixes: quiet recurrence
returned `Incomplete` instead of `Transient`, an invalid quiescent label
escaped the malformed branch, and a positive snapshot with wholly quiet
history escaped incompleteness. The final focused run includes all existing
D5/D4 fixtures and the live D4 determinism/save-inertness check. The approved
plan needs no change: this corrects the existing observation contract without
changing the bake, stream labels, save fields, or census references.

```text
timeout 3600 make gate-commit
subfloor-run-chunked: all 4 chunk(s) passed.
timed.sh: 'gate-commit' wall=76.618s user=296.117s sys=52.273s cpu_ratio=4.55 (recorded) rc=0
```

All commands completed in the foreground with a one-hour limit for test/gate
runs. The generated `docs/timings.md` changes are left outside this commit.

Controller review found one additional boundary case in the staged adapter:
voluntary-exchange availability debt was not part of its quiescence guard.
The adapter now requires all four core mechanisms—production, voluntary
exchange, imports, and shortfall—to be available before it can label a phase
quiescent, and the outbound D5 channel carries voluntary-exchange availability.
The focused D4/D5 suite was rerun after that correction: 31 tests passed, with
no failures.

## #20 [G5] — merge cumulative captures before lifetime aggregation

**Hypothesis:** `capture_window` copies the cumulative D4 history, while the
lifetime readout appended every capture as if it contained new episodes.
That multiplies flow and can manufacture recurrence from repeated observations
of a single delivery. The first-boundary trace established exact prefix overlap
between every consecutive capture in the eight-seed roster. Seed 1 pooled
33,900 observed phases into 132,362 records: 98,460 repeated phases plus two
empty-window debts.

The correction is confined to `aggregate_identity_profile_filtered` in the
D5 test/readout adapter. Captures are processed in deterministic window order,
then merged before flow, provenance, source sets, and recurrence records are
aggregated. The merge key includes community, within-year phase label, and
occurrence within the cumulative history. A phase label alone would collapse
different years. Complete records retain complete-history order; the earliest
complete capture supplies their observation-window metadata and the latest
capture supplies their values and position.

D4 splits complete phases and debt into separate lists and supplies no epoch
key on debt. The readout therefore uses remaining occurrence slots for each
label's outstanding debt, rather than claiming an exact historical epoch for
it. A later completion fills a slot; debt still present in that later capture
occupies a remaining slot. Merely omitting a debt cannot erase it without a
completion. Empty captures remain separate `(community, window)` debts and
cannot be filled by an episode. The same merge precedes both normal and
active-only lifetime views; the catchment caller retains community identity in
the key. No bake, save, stream, census, D5 threshold, or verdict rule changed.

Four regressions were observed red before the fix:

- one recaptured episode produced imports `[12, 8]` instead of `[6, 4]`;
- a completed upgrade retained two records instead of one;
- repeated-year phase labels produced `[24, 16]` instead of `[18, 12]`;
- debt still outstanding beside a new same-label completion produced three
  records instead of two.

They now pass. The fixtures also check source/provenance preservation, input
order independence, complete-phase order, both activity filters, and retained
unresolved and empty-window debt. The live roster has no named-phase debt, so
the upgrade behavior is established by fixtures, not by this readout.

Fresh measurement on 2026-09-11, with the same seeds, years, scale, and
independent-import/CommunityPulseMix treatment as #19:

```text
seed  quiet_before  quiet_after  incomplete  adequate  verdict
1     120352        30825        2           13        MixedOrUnderpowered
2     113752        29552        2           15        MixedOrUnderpowered
3     219706        58039        42          36        MixedOrUnderpowered
4     147470        38066        7           29        MixedOrUnderpowered
5     155768        39746        0           5         TransientApex
6     163876        41824        0           6         TransientApex
7     155737        39746        0           9         TransientApex
8     127711        32884        3           7         MixedOrUnderpowered
```

The per-seed branch counts, local adequate counts, and verdict matrix are
unchanged. Removing repeated history corrects the evidence but does not by
itself resolve D5. The five mixed seeds retain explicit empty-window debt.
The next boundary is distinct-source aggregation: the window and lifetime
helpers still use `source_sets.iter().flatten().count()` for the union-level
count, whereas the phase adapter takes a set union. A supplier delivering both
types can therefore count twice downstream. That separate defect, and its
effect on adequacy and peer ranks, is not repaired in this slice. D6 remains
unjustified.

Foreground verification (one-hour `timeout 3600` wrappers; no census or
artifact regeneration):

```text
timeout 3600 cargo test -p hornvale-worldgen --test suite cumulative_snapshots -- --nocapture
test result: FAILED. 0 passed; 4 failed; 0 ignored; 0 measured; 688 filtered out; finished in 0.00s

timeout 3600 cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
Finished `dev` profile [optimized + debuginfo] target(s) in 2.38s

timeout 3600 cargo nextest run -p hornvale-worldgen -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
Summary [   6.938s] 64 tests run: 64 passed, 1236 skipped

timeout 3600 cargo test -p hornvale-worldgen --test suite staple_d5b_recurrence_aware_observation_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 691 filtered out; finished in 21.28s
```

The pre-existing `docs/timings.md` edit is outside this slice and remains
untouched. This delivery is for controller review, not campaign close.

## #21 [G5] — distinct source union across resource kinds

**Hypothesis:** window and lifetime aggregation inflate union-level source
diversity by summing the sizes of the per-resource source sets. One supplier
delivering A and B therefore satisfies a two-source requirement incorrectly,
even though the phase adapter already reports the correct union.

The focused regression uses one supplier for both resources and compares the
phase profile, window aggregate, lifetime aggregate, and active-only lifetime
aggregate. Before the fix, their distinct-source counts were `[1, 2, 2, 2]`
instead of `[1, 1, 1, 1]`. The test now also checks per-resource counts `[1, 1]`,
voluntary provenance, two observed types, and the explicit
`InsufficientSourceDiversity` evidence branch at all four surfaces.

The implementation changes only the two faulty union calculations to
`source_sets.iter().flatten().collect::<BTreeSet<_>>().len()`, matching
`flow_from_phase`. Per-resource counts and the cumulative-capture merge are
unchanged. No D4, bake, save, stream, census, threshold, or verdict code changed.

The fixed roster was rerun on 2026-09-11 with the same configuration as #20:

```text
seed  adequate_before  adequate_after  verdict_before        verdict_after
1     13               4               MixedOrUnderpowered   MixedOrUnderpowered
2     15               7               MixedOrUnderpowered   MixedOrUnderpowered
3     36               30              MixedOrUnderpowered   MixedOrUnderpowered
4     29               19              MixedOrUnderpowered   MixedOrUnderpowered
5     5                3               TransientApex         MeasurementCollapse
6     6                3               TransientApex         MeasurementCollapse
7     9                5               TransientApex         TransientApex
8     7                3               MixedOrUnderpowered   MeasurementCollapse
```

Local adequate profiles fall from 120 to 74. All per-seed quiescent, incomplete,
type-diversity, isolated, and zero counts remain as in #20; source-diversity
failures increase. The three new collapse verdicts come from the existing
peer/control comparison. `d5_apex_verdict` checks `ControlCollapse` before
incomplete evidence, explaining why seed 8 now reports collapse despite
retaining its three empty-window debts. This run does not identify which
control matches each seed's structural ordering.

The next earliest evidence boundary is provenance availability during
aggregation: the D4 producer marks coercive transfer and protection access as
`Debt(Temporal)`, the phase adapter converts them to `Unavailable`, and both
aggregators then overwrite those provenance availabilities with `Available`.
That disagreement needs a separate contract/regression slice before accepting
aggregate adequacy. It was not changed here. After that, attribute the three
control collapses explicitly; a source-count correction does not establish D6.

Foreground verification, with one-hour limits on all test/clippy commands:

```text
timeout 3600 cargo test -p hornvale-worldgen --test suite one_counterparty_across_both_resources_stays_one_source_at_every_boundary -- --nocapture
assertion `left == right` failed
  left: [1, 2, 2, 2]
 right: [1, 1, 1, 1]
test result: FAILED. 0 passed; 1 failed; 0 ignored; 0 measured; 692 filtered out; finished in 0.00s

timeout 3600 cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
Finished `dev` profile [optimized + debuginfo] target(s) in 2.24s

timeout 3600 cargo nextest run -p hornvale-worldgen -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
Summary [   7.127s] 65 tests run: 65 passed, 1236 skipped

timeout 3600 cargo test -p hornvale-worldgen --test suite staple_d5b_recurrence_aware_observation_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 692 filtered out; finished in 20.83s
```

The existing `docs/timings.md` edit remains byte-identical. No commit, census,
or artifact regeneration is part of this slice.

## #22 [G5] — preserve provenance availability while pooling

**Hypothesis:** the window and lifetime aggregators replace known temporal
debt with false availability. D4 reports `Debt(Temporal)` for coercive transfer
and protection access; `flow_from_phase` correctly maps it to `Unavailable`,
but the aggregates overwrite it with `Available` after summing magnitudes.

The focused regression was observed red: window, lifetime, and active-only
lifetime aggregates all returned available coercive/protection channels where
the phase adapter returned unavailable channels. It now verifies preservation
through both phase orders, through quiet and active phases, and through a
later fully observed phase. A separate precedence table covers all nine pairs
of availability states across all three provenance kinds and both directions.

The readout now folds provenance availability with
`Unavailable > Incomplete > Available`, before any active-only phase filtering.
Both aggregators use the same helper and no longer reset provenance
availability at the end. Core raw channels, numeric aggregation, cumulative
episode merging, source unions, D4, bake, save, stream, census, and the pure D5
reducer/verdict rules are unchanged.

Fresh fixed-roster result on 2026-09-11, same configuration as #21:

```text
seed  adequate_before  adequate_after  unavailable  verdict_before        verdict_after
1     4                0               45           MixedOrUnderpowered   QualifiedFailure
2     7                0               64           MixedOrUnderpowered   QualifiedFailure
3     30               0               173          MixedOrUnderpowered   QualifiedFailure
4     19               0               70           MixedOrUnderpowered   QualifiedFailure
5     3                0               45           MeasurementCollapse   QualifiedFailure
6     3                0               49           MeasurementCollapse   QualifiedFailure
7     5                0               47           TransientApex         QualifiedFailure
8     3                0               55           MeasurementCollapse   QualifiedFailure
```

All 548 profiles containing complete D4 phases now retain unavailable imposed
provenance. The other 21 profiles have only empty-capture debt. Quiet-record,
incomplete-record, source-diversity, type-diversity, and isolation counts are
unchanged. `Zero` branches disappear because unavailable provenance cannot
establish observed zero under the current pure reducer. Local adequate
profiles fall from 74 to zero; no peers are ranked, so the disappearance of
control-collapse verdicts does not establish that the controls are sound.

The next boundary is `d5_apex_verdict`'s refusal precedence. Its
`ranked.len() < 2` arm returns `QualifiedFailure` when any normalized profile
also has an isolation/source/type/coercion refusal, before reaching the later
`Unavailable`/`Incomplete`/`Malformed` check. This explains all eight outputs;
it does not establish measured absence of convergence. The next slice should
discriminate insufficient measurement from a measured structural failure with
focused fixtures and the D5 contract. No verdict or adequacy requirement was
weakened here, and no D6 conclusion is supported.

Foreground verification, with one-hour limits:

```text
timeout 3600 cargo test -p hornvale-worldgen --test suite provenance_availability_survives_window_and_lifetime_aggregation -- --nocapture
test result: FAILED. 0 passed; 1 failed; 0 ignored; 0 measured; 693 filtered out; finished in 0.00s

timeout 3600 cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
Finished `dev` profile [optimized + debuginfo] target(s) in 2.28s

timeout 3600 cargo nextest run -p hornvale-worldgen -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
Summary [   6.757s] 67 tests run: 67 passed, 1236 skipped

timeout 3600 cargo test -p hornvale-worldgen --test suite staple_d5b_recurrence_aware_observation_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 694 filtered out; finished in 20.94s
```

No commit, census, or artifact regeneration. The existing `docs/timings.md`
edit remains byte-identical; this slice is ready for controller review.

## #23 [G5] — completeness precedes a measured-refusal verdict

**Hypothesis:** `d5_apex_verdict`'s early underpowered-peer arm can report
`QualifiedFailure` from structural refusal branches before noticing
incomplete, unavailable, malformed, or underpowered evidence. This mistakes
inadequate measurement for a measured refusal, as #22's eight outputs showed.

The existing guard is moved intact to immediately after `ControlCollapse`
and before ranked-peer evaluation. Empty-evidence and control-collapse
precedence are unchanged. No profile, availability, recurrence, comparison,
threshold, D4, bake, save, stream, or census behavior changed.

The new mixed-evidence regression was observed red (`QualifiedFailure` versus
`MixedOrUnderpowered`). It checks all four guarded branches using actual
`d5_compare_peers` results, including unavailable provenance on an observation
that also has structural refusals. A clean-refusal control passed both before
and after the move for isolated, one-source, one-type, and coercive evidence.

The first integration run exposed an old fixture expecting `QualifiedFailure`
despite an ordinary zero phase carrying `Incomplete`. Inspection found a
second old expectation with the same precedence assumption: mutating one of
two adequate settlements leaves the other marked `UnderpoweredPeers`. Both
expectations now assert their specific debt branch and expect
`MixedOrUnderpowered`; their evidence inputs and the clean-refusal controls
are unchanged. The final full focused run passes all 69 selected tests.

Fresh fixed-roster result on 2026-09-11, same configuration as #22:

```text
seed  adequate  unavailable  incomplete_records  verdict_before    verdict_after
1     0         45           2                   QualifiedFailure  MixedOrUnderpowered
2     0         64           2                   QualifiedFailure  MixedOrUnderpowered
3     0         173          42                  QualifiedFailure  MixedOrUnderpowered
4     0         70           7                   QualifiedFailure  MixedOrUnderpowered
5     0         45           0                   QualifiedFailure  MixedOrUnderpowered
6     0         49           0                   QualifiedFailure  MixedOrUnderpowered
7     0         47           0                   QualifiedFailure  MixedOrUnderpowered
8     0         55           3                   QualifiedFailure  MixedOrUnderpowered
```

Only verdicts change: the profiles, quiet records, incomplete records, and all
local evidence branches/counts remain as in #22. The result now states the
measurement limit directly. It does not establish either a realized apex or
its measured absence.

The next root-cause boundary is the producer's temporal coverage against D5's
required-provenance contract. `DiagnosticPortfolioAccumulator::witness`
unconditionally emits `Debt(Temporal)` for coercive transfer and protection
access; their portfolio fields are explicitly absent until typed,
phase-resolved paths exist. `d5_convergence_evidence` checks those provenance
channels alongside voluntary flow. Thus 548 profiles remain unavailable and
21 carry only empty-capture debt. The next slice should trace what existing
epoch-level evidence can actually supply at this phase boundary, without
inventing a phase attribution or converting missing data to zero. No further
verdict defect is established here; D6 remains unsupported.

Foreground verification, with one-hour limits:

```text
timeout 3600 cargo test -p hornvale-worldgen --lib d5::tests::verdict_ -- --nocapture
assertion `left == right` failed
  left: QualifiedFailure
 right: MixedOrUnderpowered
test result: FAILED. 2 passed; 1 failed; 0 ignored; 0 measured; 604 filtered out; finished in 0.00s

timeout 3600 cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
Finished `dev` profile [optimized + debuginfo] target(s) in 2.11s

timeout 3600 cargo nextest run -p hornvale-worldgen --no-fail-fast -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
Summary [   6.811s] 69 tests run: 69 passed, 1236 skipped

timeout 3600 cargo test -p hornvale-worldgen --test suite staple_d5b_recurrence_aware_observation_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 694 filtered out; finished in 20.82s
```

No commit, census, or artifact regeneration. The existing `docs/timings.md`
edit remains untouched. This is a controller-review delivery, not a close.

## #24 [G5] — temporal provenance debt is real; explanation is not measurement

**Hypothesis tested:** the universal D5 refusal is caused by requiring a
complete mixed-flow observation from a producer that only supplies typed,
phase-resolved voluntary flows, not by overlooking an existing compatible
coercive/protection witness. **Decision: no code or test changes in this
slice.** This is a diagnostic finding, not an automatic change to the
approved measurement contract; no ideonomy/design pass was run.

The producer and reader search found no legitimate missing join:

- `history_bake.rs:1176-1191` defines the two optional values as unjoined
  epoch-level channels, absent until typed, phase-resolved paths exist.
  `record_delivery` writes only voluntary exports/imports; `witness`
  (`1347-1362`) unconditionally reports `Debt(Temporal)` for both other
  channels. The accumulator regression (`10080`) asserts concrete exports
  `[1.5, 0]`, imports `[0, 0.75]`, two `None` values, and both temporal debts.
- `collect_tribute` (`4970`, `5062-5078`) moves an untyped scalar remittance
  from subordinate population into patron stores and aggregate tally. The
  test-only runtime event (`4843-4849`) carries only the epoch's total
  collected amount. Neither provides an A/B split or a D2 phase join.
- `DiagnosticReturnWitness` (`1572-1596`) explicitly contains dimensionless
  ratios at `now`, with no applied outflow. `diagnostic_returns_at_now`
  (`5132-5167`) derives protection from patron stores / portfolio count /
  subordinate population. It is not a realized typed protection delivery.
- `TributeRelation` (`1526-1546`) and `history_emit.rs:515-540` supply party
  identity and establishment time, not typed remittances. The stock/flow
  distinction is also explicit in `tribute_stock_agreement_probe.rs:1-40`;
  the lab's standing-relation metric cannot reconstruct either missing
  phase channel. The D3 tests inspect closing ratios and identity; the D4
  readers retain debt and reject missing mechanisms. No alternate writer
  was found in the repository-wide field/type and tribute-reader searches.

Exact search commands used (all repository-relative):

```bash
rg -l 'coercive_transfer|protection_access|DiagnosticReturnWitness|diagnostic_returns|TributeRelation' --glob '*.rs'
rg -n 'coercive_transfer|protection_access' windows/worldgen/src --glob '*.rs'
rg -l 'diagnostic_returns|\.tribute\b|tribute_collected' --glob '*.rs'
rg -l 'protection|coercive' --glob '*.rs'
```

The first command's complete file roster was:

```text
windows/worldgen/src/lib.rs
windows/worldgen/src/d4.rs
windows/worldgen/src/history_bake.rs
windows/worldgen/tests/suite/history_emit.rs
windows/worldgen/tests/suite/staple_d5_probe.rs
windows/worldgen/tests/suite/staple_d4_probe.rs
windows/worldgen/tests/suite/staple_d3_probe.rs
```

**Contract interpretation:** D5 spec §4 requires raw magnitudes in their
existing units and explicit missing evidence, including provenance when the
trace distinguishes it. §8 adopts D4's complete-window rules; the D4 profile
contains all six mechanisms (§4), and its implementation requires their
availability (`d4.rs:113-124`, `164-190`). D4's missing-mechanism fixture
(`staple_d4_probe.rs:471`) and D5's missing-channel fixtures
(`d5.rs:999`, `1052`) pin that interpretation.

The important counterweight is D5 §9: "Tiers 2 and 3 strengthen interpretation
but are not silently required for the first observation." D4 §8 similarly
rejects a world-completeness requirement for causal explanation. Therefore
one must NOT infer that a voluntary Tier 1 contrast requires a complete
theory of coercion. Status visibility is not itself proof that every possible
question needs every channel. Existing tests demonstrate the implemented
full-profile interpretation; they do not override those spec qualifications.

However, the current D5 statistic is not consistently voluntary-only:
`flow_from_phase` (`staple_d5_probe.rs:419-480`) adds available imposed
amounts into raw inbound flow and puts numeric zero placeholders in absent
slots while retaining their unavailability in provenance. The voluntary
provenance vector has imports/source counts but no exports. Source/type
diversity is voluntary-only, yet balance and normalization use combined raw
flow (`d5.rs:397-421`), recurrence normalizes raw phase records (`334-351`),
and peer comparison consumes those quantities (`525-550`). Deleting two
vectors from the availability scan (`427-444`) would let the placeholders
participate in an adequate mixed-flow comparison as though they were measured
zeros. Optional causal explanation does not license that substitution.

Thus the all-channel guard is defensible for the current full-profile
verdict, but over-broad if advertised as a universal prerequisite for any
qualified voluntary-only observation. No narrow availability waiver is
justified for the statistic as currently constructed. Copying epoch totals,
splitting them across A/B or phases, treating closing ratios as material
flows, or declaring unavailable channels observed zero would violate the
raw-unit/provenance/complete-window contract. An unchanged full-profile
verdict depends upstream on a genuine typed, temporally joined imposed-flow
observation path; adding one is not a D5 readout repair.

**Next actionable slice:** the measurement basis at `flow_from_phase` ->
`D5SettlementProfile` -> comparison. Establish an explicitly qualified
voluntary-only Tier 1 view, with consistent voluntary inbound AND outbound,
phase recurrence, normalization, and corresponding throughput controls;
retain coercive/protection values and debt beside it. Specify its relationship
to the existing full-profile verdict before implementing it. This is the
recommended controller-review question, not authorization to weaken the
existing verdict or a requirement to build new world mechanisms merely to
get an initial observation. Empty-window debt, source/type inadequacy,
peer/control discrimination, and recurrence still need independent checks.
D6 remains unsupported.

Foreground verification on 2026-09-11 (shell one-hour limits; all commands
completed, exit 0):

```text
timeout 3600 cargo nextest run -p hornvale-worldgen --no-fail-fast -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio) | test(staple_d3_probe) | test(runtime_epoch_collects_existing_tribute_after_exchange_and_growth)'
Summary [   9.716s] 74 tests run: 74 passed, 1231 skipped

timeout 3600 cargo test -p hornvale-worldgen --test suite staple_d5b_recurrence_aware_observation_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 694 filtered out; finished in 20.57s

diff -u <(rg '^D5B recurrence_observation' /tmp/hv-staple-d5b-verdict-precedence-readout.log) <(rg '^D5B recurrence_observation' /tmp/hv-staple-d5b-temporal-contract-readout.log)
(no output; exit 0)
```

All eight seeds remain `MixedOrUnderpowered`, with zero adequate profiles;
all eight complete printed rows, including branch counts, are identical to
#23. Logs are `/tmp/hv-staple-d5b-temporal-contract-tests.log` and
`/tmp/hv-staple-d5b-temporal-contract-readout.log`. Only this ledger entry
changed in this slice; prior code/test changes remain intact. No commit,
census, artifact regeneration, or edit to `docs/timings.md`.

## #25 [G5] — seed-5 upstream substrate and flow-loss audit

**Scope (2026-09-11):** Added the ignored
`staple_d5b_upstream_substrate_readout` in
`windows/worldgen/tests/suite/staple_d5_probe.rs`. One fixed seed, `5`, at the
existing `-2000..0` horizon and `8x` genesis population, using both the
`Enabled + Legacy` control and the already-existing
`EnabledIndependentImports + CommunityPulseMix` arm. The latter changes two
variables together: its difference is not an isolated composition or matching
effect. This audit introduces no treatment, adequacy threshold, or verdict.

The trace separates three observation bases: present physical fields at all
historically occupied sites, captured window opportunities, and complete phase
episodes deduplicated by `(community, phase, occurrence)`. Each phase keeps its
first capture window and observation time, not an invented epoch date. Site,
community, people, lineage, founding/end dates, and available endpoint identities
remain explicit. Quantiles use sorted order statistics; distinct float counts
use exact values (the eleven measured Legacy A shares include rounding
differences, not eleven resource categories). Numeric summaries do not pool
different denominators into a causal funnel.

**First loss, stated at both relevant boundaries:** The structural reduction
is the resource-axis dot product into one site/people capacity, followed by
harvest weighting and a two-stock A/B partition. Crop/commodity identities and
soil fertility are exposed physical information but are not inputs to that
partition. Measured capacity variance has NOT disappeared: 110 surface
people/site pairs retain 108 distinct weighted supplies and 108 distinct final
surface products. Weighted supply ranges `0.032821836083178436..0.75`;
saturation compresses this to `73.20214784647358..134.80077944720784` headcount,
then tolerance/affinity gives `10.50861885728879..83.95026254489329`.
All 180 Legacy window rows have positive effective capacity, with 45 distinct
values. These reconstructed surface factors are not historical underworld
scores; the trace prints public seating multipliers separately and names the
missing live era/rung join.

The first large numerical reduction in the whole-bake trading funnel is the
surplus/opposite-shortfall intersection: only 6,738 of 86,496 directional
candidate observations have positive complementary capacity. Of the rejected
candidates, 69,222 have surplus but lack opposite-resource shortfall, 3,792
have shortfall but lack surplus, and 6,744 lack both. Lack of shortfall is not
itself a production defect. Local reservation eliminates 651 of 7,389
raw-positive capacities. The next reduction removes 6,633 of 6,738 positive
capacities at live-neighbor availability: only 105 have any neighbor, 12 have
a same-direction neighbor, and ZERO have a complementary neighbor. No mutual
proposal is built. Funding is therefore unexercised in this control, not an
observed cause of failed delivery. This seed-specific result qualifies #7's
claim that geography was ruled out: counting thousands of opportunities across
eight seeds did not establish that isolation was a small loss for seed 5.

Exact whole-bake output (the `ExchangeCensus` here is an in-memory diagnostic;
no census artifact was run or changed):

```text
SUBSTRATE whole_bake arm=legacy directional_candidates=86496 census=ExchangeCensus { attempts: 10530, proposed: 10530, accepted: 0, settled: 0, partial: 0, refused: 277, impossible: 10253, typed_neighbor_matches: 0, positive_capacity_endpoints_with_any_neighbor: 105, positive_capacity_endpoints_with_same_direction_neighbor: 12, positive_capacity_endpoints_with_complementary_neighbor: 0, reciprocal_capacity_requests: 0, declared_proposals: 0, funded_proposals: 0, positive_deliveries: 0, positive_surpluses: 75960, positive_shortfalls: 10530, positive_capacities: 6738, raw_positive_capacities: 7389, capacity_eliminated_by_reservation: 651, capacity_blocked_by_surplus: 3792, capacity_blocked_by_shortfall: 69222, capacity_blocked_by_both: 6744, conservation_residuals: [0.0, 0.0] }
SUBSTRATE whole_bake arm=pulse_independent directional_candidates=86496 census=ExchangeCensus { attempts: 11081, proposed: 11081, accepted: 242, settled: 224, partial: 18, refused: 478, impossible: 10361, typed_neighbor_matches: 18, positive_capacity_endpoints_with_any_neighbor: 532, positive_capacity_endpoints_with_same_direction_neighbor: 330, positive_capacity_endpoints_with_complementary_neighbor: 18, reciprocal_capacity_requests: 0, declared_proposals: 242, funded_proposals: 242, positive_deliveries: 242, positive_surpluses: 75415, positive_shortfalls: 11081, positive_capacities: 7319, raw_positive_capacities: 7769, capacity_eliminated_by_reservation: 450, capacity_blocked_by_surplus: 3762, capacity_blocked_by_shortfall: 68096, capacity_blocked_by_both: 7319, conservation_residuals: [0.0, 0.0] }
```

`proposed` counts the status attached to every attempt, including impossible
ones; `declared_proposals` counts actual mutual proposals (or independently
declared typed requests in the independent-import arm). Likewise independent
imports do not use `reciprocal_capacity_requests`: their zero is not evidence
of no realized flow. The diagnostic reports these counters separately.

**Confirmed upstream and observation effects:** Both arms visit 113 distinct
sites with five nonempty crop kinds and five nonempty deposit commodity kinds.
Freshwater/river proximity have only two exact values there, `0.75` and `1.0`;
soil, mineral and capacity values still vary. Exactly half the retained phases
have zero output, and every one matches a zero public harvest-curve sample:

```text
SUBSTRATE zero_production arm=legacy classes={"dormant_curve": 20118}
SUBSTRATE zero_production arm=pulse_independent classes={"dormant_curve": 20058}
```

The curve's dormant half-year explains these zeros without a capacity collapse.
`phase_shares` normalizes its samples, so amplitude alone does not scale the
annual total; Legacy reuses amplitude as its A share. This is verified from
`harvest::Curve::at`, `phase_shares`, and `produce_subsistence_phase` in the
source, and the probe prints the public curve samples and normalized shares.

Legacy has 296 historical identities, only 45 captured identities, 40,236
unique complete phases, 117,468 repeated captures removed, and no active flow
phases. Each of its four late windows has 45 alive communities, only two with
an eligible partner. Pulse/independent has 306 historical identities, 45
captured identities, 40,116 unique phases, 117,108 repeated captures removed,
370 active flow phases, and four communities with eligible partners per window.
Neither arm has incomplete phase debt in these captures.

The pulse arm delivers 242 typed movements over the whole bake; only 178
requester receipts remain in late-window histories, spanning 13 directed typed
edges. Thus 64 delivery receipts are outside the captured destination cohort.
This is an observation loss, separate from exchange failure. The complete log
joins all 178 retained receipts to source/destination occupation identities
and sites, including sources that died before the late windows. For example:

```text
SUBSTRATE edge arm=pulse_independent from=20 from_site=3396 to=31 to_site=13508 resource=A records=1 quantity=40
SUBSTRATE edge arm=pulse_independent from=20 from_site=3396 to=31 to_site=13508 resource=B records=1 quantity=40
SUBSTRATE edge arm=pulse_independent from=157 from_site=3396 to=31 to_site=13508 resource=B records=70 quantity=1109.0185291639489
```

Retained imports `[463.000621941345, 2616.0651167613755]` and exports
`[1128.6310717434467, 2995.5190682270904]` are not a closed-system balance;
parties outside the captured cohort account for its open boundary. The
whole-bake stock-creation residual is exactly `[0, 0]` in both arms. Assertions
check that residual, unique/valid occupation endpoints, immutable recaptured
complete phases, receipt-to-import agreement within floating-point summation
error, and positive delivery requiring proposal/acceptance and a source.
They do not assert adequacy or impose a new success cut.

**Unresolved:** Per-phase opening/closing stock, phase population and demand
amounts, live capacity modifiers/era masks, exact eligible neighbor identities
at clearing, and directional capacity components are not retained in the public
phase witnesses. Shortfall is a ratio, not a demand quantity. The probe prints
these as gaps instead of substituting later population or zero inventory.
Geosphere neighbor identities are explicitly geometric, not asserted to be
the historical conductance-positive exchange graph. Complete phase occurrence
is not a global epoch key, so source exports cannot be matched to recipient
receipts at an exact epoch from this boundary. The public present-day supply
reconstruction is not the missing historical capacity decomposition. Imposed
typed flows retain their existing unavailability. This audit does not settle
the cause of the stock/shortfall geometry or infer a D5 verdict from these counts.

**Next diagnostic slice:** A test-only runtime clearing-boundary witness for
the same seed/config: one epoch/phase key shared by both endpoints, the full
alive cohort, opening stock before production, stock entering clearing,
phase population/demand, raw and reserved capacity, eligible counterparties,
mutual declaration, funding, receipt and closing stock. Preserve extinct
identities so the 64 missing receipts can be reconciled. This distinguishes
seasonal carryover/population demand from spatial complementarity without
changing production or relaxing a verdict. It needs a test-local observation
inside the runtime boundary, not a new production accessor; no such change is
made in this slice.

**Verification:** Commands ran to completion with explicit shell one-hour
limits. This runner exposes no Bash `timeout: 3600000` field, so `timeout
3600s` enforced the same limit; yielded foreground sessions were polled until
their exit result. No watcher or background build was started. The first
compile found two probe API spelling errors (`Sky.0` is private; `Fertility`
is a vector). The final code uses public `Sky::system` and all three public
fertility components; no accessor was added. Final exact commands/results:

```text
rustfmt --edition 2024 windows/worldgen/tests/suite/staple_d5_probe.rs
(exit 0; also formats the pre-existing edits in this test file)

timeout 3600s cargo fmt --all -- --check
(no output; exit 0)

timeout 3600s cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
    Finished `dev` profile [optimized + debuginfo] target(s) in 2.10s

timeout 3600s cargo test -p hornvale-worldgen --test suite staple_d5b_upstream_substrate_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 695 filtered out; finished in 5.82s
PROBE_EXIT=0

timeout 3600s cargo nextest run -p hornvale-worldgen --no-fail-fast -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
     Summary [   6.875s] 69 tests run: 69 passed, 1237 skipped

timeout 3600s cargo test -p hornvale-worldgen --test suite staple_d5b_upstream_substrate_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 695 filtered out; finished in 5.63s
REPEAT_EXIT=0

diff -u <(rg '^SUBSTRATE ' /tmp/hv-staple-d5b-substrate-readout.log) <(rg '^SUBSTRATE ' /tmp/hv-staple-d5b-substrate-repeat.log)
TRACE_DIFF_EXIT=0
```

Full stdout/stderr: `/tmp/hv-staple-d5b-substrate-readout.log` (96,128 lines,
46,249,126 bytes); repeat: `/tmp/hv-staple-d5b-substrate-repeat.log`.
Compact extracted results: `/tmp/hv-staple-d5b-substrate-summary.log`.
Check logs: `/tmp/hv-staple-d5b-substrate-tests.log`,
`/tmp/hv-staple-d5b-substrate-clippy.log`,
`/tmp/hv-staple-d5b-substrate-fmt.log`. All `SUBSTRATE` rows, including raw
phase values and endpoints, are identical between the two final runs.

Only this ledger and the existing ignored-probe test file were edited in this
slice. The pre-existing `windows/worldgen/src/d5.rs` and `docs/timings.md`
edits remain byte-identical to their opening state, respectively SHA-256
`4124586756d8f6a0e6b0dd3c749fe93b2d7881c8224a5d0316f28053812dcf1f` and
`085de321aee3c7315e9477b97aa8a50d91491aad02d69b2e79774cd0672f813c`.
No commit, production-semantic change, census or artifact regeneration.
Directory/branch evidence:

```text
/Users/nathan/.config/superpowers/worktrees/hornvale/the-staple-d5b
campaign/the-staple-d5b
f4bdaa2d127eca0ca2a83135bb25cbaa3305c080
```

The SHA is the unchanged existing HEAD, not a commit produced by this audit.

## 2026-09-11 — Upstream capacity-funnel continuation (diagnostic only)

Continued from the dirty worktree and the controller's runtime witness. Added
`windows/worldgen/tests/suite/staple_substrate_funnel.rs`, registered as a child
module of the existing D5 probe (three added lines). The new readout is ignored,
uses public APIs only, and never passes its reconstructed fields or diagnostic
input ablations back into a bake. No endpoint clearing trace is duplicated.
The seed/config is unchanged: seed 5, default sky/terrain/settlement pins,
years -2000..0, genesis scale 8, Legacy/enabled and Pulse/independent arms.

The readout preserves occupation, lineage, people, site, founding/end, window,
and community/phase identity. It prints physical/material/crop/deposit rows for
every historically occupied site; distributions over all vertices, land,
positive present seated-capacity candidates per people, and occupied people/sites;
species-weighted supply components, saturation, each tolerance, binding axes,
affinity, realm best-rung score, seating, and final capacity. Public carrying-input
ablations isolate combined NPP and water/coast/hostility deltas. Late-window
population and capacity remain actual observations. Positive phase output also
recovers capacity algebraically through the known normalized curve; this is
explicitly not an independent historical measurement. Recaptured complete
phases are deduplicated by community/phase/occurrence. Summaries include exact
distinct values, min/quartiles/max, mean, SD, coefficient of variation (CV),
Pearson correlations and average-tie Spearman ranks. Composition bins are a
display-only view; raw arithmetic and rule residuals are retained.

**Where variance narrows, and where it does not.** There is no single scalar
funnel from geology through composition: magnitude and A/B partition diverge.
On the magnitude path, weighted supply -> Michaelis-Menten saturation is the
first measured compression of relative spread. Human positive candidates have
supply CV 0.602954 -> saturated headcount CV 0.245320. This retains ordering;
occupied human supply -> saturation has Spearman 1.0, with CV 0.074058 ->
0.011062. It is not a constant-capacity boundary.

The first large **cohort** collapse is available ground -> selected occupied
ground. Across 11,073 land vertices freshwater has 3,985 exact values, range
0..1, CV 0.874985. Across 113 occupied sites it has only 0.75 and 1.0, CV
0.090356. A matched-species comparison confirms the selection concentration:
10,888 positive present human candidates have capacity CV 0.241355, versus
0.009495 over 11 occupied human sites. Their final capacity still has 11
distinct values, 35.165944..36.287275. Elevation binds human tolerance at all
11 sites. Source inspection explains a selection pressure: founding restricts
each people to 64 top vacant vertices ranked by species capacity times
`1 + 2 * river_proximity`, then draws within that pool
(`history_bake.rs`, genesis block and `river_factor`). The readout does NOT
pretend that a present-day positive candidate set reconstructs the historical
vacancy/draw pool or proves which founding decision caused each selection.

Across the whole late-window cohort, variation survives: Legacy window 0 has
45 positive, distinct capacities, range 10.508619..83.950263, CV 0.484115;
population CV 0.499141 and capacity/population Pearson 0.988392, Spearman
0.989723. The present reconstruction equals all 45 window-0 capacities exactly.
The component reconstruction error is exactly zero for every occupied
people/site in all 15 Legacy peoples, including subterranean ones. Positive
retained phase capacity differs from the present reconstruction by at most
1.4210854715202004e-14 in Legacy (inverse arithmetic rounding). This closes the
earlier readout's missing present underground-capacity decomposition; it does
not supply missing historical era/rung observations.

**The categorical collapse is coarse biome -> A/B composition.** Legacy has
four ratios in positive retained phases: A shares 0.25, 0.35, 0.55, 0.70. Five
ratios exist across all occupied sites, but the Barren 0.05 class is absent
from the positive retained phase cohort. Every Forest observation has A share
0.55 up to division rounding (maximum Legacy rule error 1.1102230246251565e-16).
Within its 14,520 positive phases, mineral supply has 30 values spanning
0.060000000070580796..0.1766377312774578 and fertility-depth has 29 values
spanning 0..1; composition has one display bin. Rock/crop cross-tabs include
Alluvium, Andesite, Evaporite, Gneiss, Granite, Marble, Sandstone and Schist,
and several crop kinds, with the same Forest partition. Conditional
mineral/composition and fertility/composition correlations are undefined
because composition is constant, not evidence of a zero-strength relationship.
Unconditional correlations mix biome geography and are not causal evidence.
Source inspection confirms the partition reads `curve.amplitude()` only in
Legacy; material/mineral/fertility do not enter it. Pulse composition reads
community-plus-phase parity only. Both findings concern partition, not whether
materials contribute to species supply or capacity.

Exact terminal summaries:

```text
FUNNEL share_bins arm=legacy positive_phase_counts_per_million={250000: 408, 350000: 414, 550000: 14520, 700000: 4776}
FUNNEL boundary arm=legacy historical_identities=296 occupied_sites=113 captured_identities=45 unique_retained_phases=40236 dormant_zero=20118 positive_curve_zero=0
FUNNEL share_bins arm=pulse_independent positive_phase_counts_per_million={0: 10029, 1000000: 10029}
FUNNEL boundary arm=pulse_independent historical_identities=306 occupied_sites=113 captured_identities=45 unique_retained_phases=40116 dormant_zero=20058 positive_curve_zero=0
```

Thus the dormant curve still explains every zero-output retained phase. This
does not revisit the controller's 242 runtime versus 178 retained deliveries,
change D4/D5 verdicts, or establish that capacity/composition narrowing alone
causes the absence of complementary live neighbors.

**Remaining gaps / next diagnostic slice.** Private individual Miami NPP terms
are not exposed; the neutral-input public map measures their combined result.
The exact custom-horizon era masks, contemporaneous genesis vacancy/rung pool,
river-weighted draw ranks, extinct-cohort phase observations and historical
phase population are not available at this public boundary. Next slice: a
test-local genesis/settlement-selection observation on the same seed/config,
retaining candidate eligibility, capacity and river-score rank before/after
top-64 truncation and vacancy exclusion, chosen site/rung, and founding
population. That would distinguish saturation from siting concentration at
the actual historical boundary; it needs no endpoint-clearing replay and is
not implemented or authorized as a production accessor by this slice.

**Verification.** The runner has no Bash `timeout: 3600000` parameter; every
long command used the equivalent foreground `timeout 3600s`, and every yielded
session was polled to completion. Initial compile/lint caught and corrected
only diagnostic code issues: u32 peak population needed conversion to f64,
and a cloned singleton affinity slice needed `slice::from_ref`. Final commands:

```text
rustfmt --edition 2024 windows/worldgen/tests/suite/staple_substrate_funnel.rs
timeout 3600s cargo fmt --all -- --check
(no output; exit 0)
timeout 3600s cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
    Finished `dev` profile [optimized + debuginfo] target(s) in 2.16s

timeout 3600s cargo test -p hornvale-worldgen --test suite staple_d5b_upstream_variance_funnel_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 696 filtered out; finished in 7.90s
PROBE_EXIT=0

timeout 3600s cargo test -p hornvale-worldgen --test suite staple_d5b_upstream_variance_funnel_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 696 filtered out; finished in 7.79s
REPEAT_EXIT=0

diff -u <(rg '^FUNNEL ' /tmp/hv-staple-upstream-funnel.pOj3oc/final.log) <(rg '^FUNNEL ' /tmp/hv-staple-upstream-funnel.pOj3oc/repeat.log)
TRACE_DIFF_EXIT=0

timeout 3600s cargo nextest run -p hornvale-worldgen --no-fail-fast -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
     Summary [   6.734s] 69 tests run: 69 passed, 1239 skipped
FOCUSED_EXIT=0
```

Logs: `/tmp/hv-staple-upstream-funnel.pOj3oc/final.log` (10,933 lines,
3,394,824 bytes), `repeat.log`, and `focused.log` in the same directory.
Assertions cover finite measurements, paired sample lengths, occupation/site
identity and immutable repeated complete phases; no result counts or success
thresholds are asserted. This slice changes only the new test helper, the
three-line module registration and this appended ledger entry. No commit,
census or artifact regeneration; production and timing edits are preserved.
Existing HEAD remains `f4bdaa2d127eca0ca2a83135bb25cbaa3305c080`.

## 2026-09-11 — Historical settlement-selection funnel (diagnostic only)

Astra traced the actual historical settlement boundary for seed 5, the same
default sky/terrain/settlement pins, years `-2000..0`, genesis population scale
8, and both the Legacy and Pulse/independent-import arms. The observer is
`#[cfg(test)]`, ignored, save-inert, and records no draws or candidate lists
back into the bake. It covers genesis ranking/draws, later refuge/working/
relocation scans, openings/closures, and pressure-driven moves.

The key result is that the world is not materially uniform upstream. At the
genesis boundary, each ordinary surface people has about 10,847–10,888
eligible sites out of 40,962 vertices, with 30,074 zero-capacity vertices. Sea
elves have 40,740 eligible sites because their subterranean/underwater capacity
profile differs. The current policy ranks the eligible sites by seated species
capacity multiplied by `1 + 2 * river_proximity`, keeps only the top 64, then
draws the requested 2–4 communities uniformly without replacement. The
capacity-only top-64 overlap ranges from 2 to 45 of 64 across the ordinary
peoples, so river proximity materially changes the founding cohort; it is not
just a cosmetic tie-break. The later observed cohort is only 113 unique sites
across 296 Legacy or 306 Pulse openings, with 116 unique people/site pairs.

The trace therefore distinguishes two separate phenomena:

* Raw terrain and capacity contain substantial variation. For human genesis
  candidates, capacity has 10,876 distinct values; freshwater has 3,985;
  mineral supply has 5,655; fertility depth has 4,731; and river proximity has
  five values.
* Historical observation is strongly selection-shaped. A 64-site truncation,
  river weighting, vacancy exclusion, and later relocation/pressure rules
  constrain which of those gradients become inhabited. The probe does not claim
  that the top-64 policy is wrong; it identifies it as a high-leverage upstream
  cause of the narrow occupied cohort and of the apparent loss of environmental
  diversity downstream.

The probe also confirms that the Legacy and Pulse/independent arms have
identical genesis pools and draws; their later opening counts differ only after
the historical dynamics run. The main remaining historical gaps are exact
era-specific vacancy/rung masks at founding, contemporaneous candidate pools for
each later opening, and population/capacity observations for extinct cohorts.
Those gaps matter before changing selection semantics.

Verification:

```text
timeout 3600s cargo test -p hornvale-worldgen --lib historical_settlement_selection_readout -- --ignored --nocapture
test result: ok; 1 passed; 0 failed; 608 filtered out; 19.63s

repeat: test result: ok; 1 passed; 0 failed; 608 filtered out; 22.76s
diff -u <(key SELECT lines from both runs)
DIFF_EXIT=0; 130 lines in each key trace

timeout 3600s cargo fmt --all -- --check
timeout 3600s cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
both passed
```

The exact logs are `/tmp/hv-selection-lib.log` and
`/tmp/hv-selection-lib-repeat.log`. Existing D5 semantic edits and timing
drift were preserved; no production behavior, census, artifact, or commit was
made in this slice. Existing HEAD remains
`f4bdaa2d127eca0ca2a83135bb25cbaa3305c080`.

## 2026-09-11 — Actual historical settlement-selection funnel (diagnostic only)

Completed the next upstream slice on the existing dirty branch. Added the
ignored unit probe `history_bake::settlement_selection_probe::historical_settlement_selection_readout`
in `windows/worldgen/src/history_bake/settlement_selection_probe.rs`, with
only `#[cfg(test)]` hooks in `history_bake.rs`. Existing endpoint instrumentation
is preserved. No production accessor, semantic change, random draw, D4/D5 rule
change, artifact/census regeneration, timing edit, or commit.

The observation uses seed 5, default pins, -2000..0, genesis population scale
8, and both Legacy/enabled and Pulse/independent treatments. It captures every
genesis candidate before truncation, the actual sorted ranks, vacancy by
site/rung, actual draw indices and shrinking swap-remove pools, all later
candidate rings that execute, epoch occupancy, pressure decisions, and every
open/close with community, predecessor, lineage, site, rung, year, population,
and actual seated capacity. Actual refuge choices are checked against the
disclosed ordering and joined to their new community endpoints. Candidate
scan occurrences and unique occupied sites/people-sites have separate
denominators. Physical rows name their fields and retain full precision.

Freshwater, temperature, precipitation and land are reconstructed with the
same custom-horizon era adjustments; mineral supply and fertility are the
era-invariant **surface context**, not a claim about underground food supply.
The probe prints species biosphere, realm, biome affinity and environment niche,
and checks public reference seating against the bake's actual species/site rung.
Each candidate reports the seating multiplier as well as its actual capacity.
Both observed builds equal their unobserved controls in history records,
diagnostic portfolio windows, exchange census and serialized world ledger.

**First-loss classification: selection-policy cohort concentration at top-64
truncation.** Human measurements at the actual genesis boundary:

| Cohort | Sites | Capacity CV | Freshwater distinct | Freshwater range |
|---|---:|---:|---:|---|
| Positive capacity before vacancy | 10,888 | 0.24135482899674962 | 3,984 | 0.000016696838274449232..1 |
| Vacant before ranking | 10,857 | 0.24156422369545458 | 3,984 | same |
| River-weighted top 64 | 64 | 0.005960117489837131 | 1 | 1..1 |
| Actual genesis draws | 3 | 0.003930159023847319 | 1 | 1..1 |
| Unique historical human sites | 11 | 0.009494725661937493 | 2 | 0.75..1 |

Human eligibility counts are `zero_capacity=30074`, `occupied_rung=31`,
`eligible=10857`, out of 40,962 vertices. Vacancy removes 31 positive-capacity
places and barely moves relative spread. The hard ranking boundary takes
10,857 to 64, all Forest (versus 5,790 Forest, 2,869 Grassland, 885 Arid,
831 Barren, 482 Cold in the eligible pool). Sorting is descending
`capacity * (1 + 2 * river_proximity)`, then ascending Vertex. The sorted
human pool contains 13 adjacent exact score ties; ordering, including the
vertex tie-break, is asserted. The top 64 capacities themselves have 64
distinct values, 35.796340822389745..36.59956607905719: no hard constant cap.

Actual human draws, all at year -2000 with population 80 and rung Surface:

```text
ordinal=0 pool_len=64 index=13 site=37149 original_rank=13 next_community=BakeId(34)
ordinal=1 pool_len=63 index=29 site=13723 original_rank=29 next_community=BakeId(35)
ordinal=2 pool_len=62 index=45 site=28336 original_rank=45 next_community=BakeId(36)
```

A read-only reranking of the **same eligible pool**, using capacity alone,
retains 45/64 members of the real top 64, capacity CV 0.005101811936889019,
but freshwater has four values, 0.13..1 (mean 0.8684375000000001). Thus selecting
the capacity upper tail already compresses capacity; the explicit river
multiplier further concentrates water. This is an input-pool ablation, not a
counterfactual history. Michaelis-Menten compression measured in the preceding
slice remains upstream, but neither saturation nor lack of varied available
ground explains away this newly observed cohort-selection boundary.

**Material variance survives selection.** Human top-64 mineral supply has 45
values, 0.06000000000579362..0.10397960830705408; fertility depth has 57,
0..1. Across 113 unique occupied sites, mineral has 85 values, 0..0.4661856796080358,
and fertility depth has 93, 0..1. Freshwater has exactly two, 0.75 and 1,
CV 0.09035649359445977, reproducing the preceding public probe. All 11
historical human sites are Forest, but retain 11 capacity values and 11
fertility-depth values. These observations do not change the earlier finding
that Legacy's A/B partition reads coarse biome and ignores within-biome
material/fertility variation.

**Later selection is refuge migration on this configuration, not daughters.**
Legacy opens 49 genesis communities and 247 later ones; Pulse opens 49 and
257. Every later opening has a matching actual refuge choice and predecessor.
Legacy sees 251 pressure-triggered migration attempts and 3,353 ordinary
growth steps; Pulse sees 261 and 3,343. Neither arm ever reaches the
daughter-pressure-eligible branch, so there are zero daughter, working or
roll-downhill candidate scans. Instrumentation exists for those paths but
this run is not evidence about their runtime outcomes.

Refuges use the nearest traversable graph ring, positive own capacity,
ice admission and vacancy on the species' chosen rung; within the first
usable ring they prefer refugia, then river proximity, then lowest vertex.
Capacity is an eligibility test, **not** that path's ranking objective.
Legacy's 1,446 scanned candidate occurrences split into 1,396 eligible,
13 occupied-rung exclusions and 37 zero-capacity exclusions. Four searches
find no destination. Its 251 closures all free their own rung; there are no
replacement-preserving closures. Human refuge candidates span freshwater
0.5..1; winners span 0.75..1. The observed later geography therefore preserves
the initial water concentration through local refuge choice.

The first human's actual pressure witness is:

```text
SELECT pressure year=-2000 era=0 community=BakeId(34) site=37149 rung=Surface population=80 capacity=36.28727540310765 base_pressure=2.2046295598469974 shortfall=0.6532143734800634 adapted_pressure=3.644725276538082 collapse_threshold=2 daughter_threshold=0.7 action=migrate
```

**Era/realm and measurement checks.** All 25 supplied era maps have zero ice
exclusions, 39,110 diagnostic-habitable vertices, identical sea level
-1122.0149932917695, and zero capacity cells different from genesis. The
diagnostic habitability mask does not gate founding. Actual epochs use the
bake-year axis (last running epoch uses era 23); absolute paleo day is printed
separately. This run supplies no changing-climate explanation for the narrow
cohort and confirms the earlier present-day capacity comparison was not hiding
historical capacity changes. There is no global land-only eligibility rule:
sea-elf has 40,777 positive sites before vacancy, and four occupied sites
are water. Drow has 659 positive candidates at its own rung. Realm and
species differences enter seated capacity, and occupancy keys include rung;
another rung in the same column is not an exclusion. Rung seating is ranked
on chamber fit with shallower-rung ties, with drainage cost applied afterward
(`delve_seating::seat_at`); the test checks the resulting map, not an alternate
seating policy. The combined zero-capacity reasons are observed at the bake
boundary, not individually attributed to every species tolerance axis here.

**Confirmed / unresolved / next slice.** Available geography is varied;
vacancy is a small exclusion on this seed; top-64 siting policy is the first
large historical cohort loss; later refuge choice retains concentration;
material and capacity variance remain real. Equal observed/unobserved histories,
complete occupation coverage and repeat-identical traces rule out observer
perturbation or late-window-only sampling as explanations for these results.
The causal contribution of each supply/saturation/tolerance term to the
upper-tail ranking is not isolated by the capacity-only pool comparison.
Nor does this establish that siting concentration alone causes the already
observed absence of complementary live exchange neighbors. Next diagnostic
slice: join this founding/refuge lineage to the existing runtime endpoint
witness and decompose pressure into population/capacity and accumulated typed
shortfall around the first migrations, retaining site/epoch/phase identities.
Distinguish scale-8 initial overshoot, recurring shortfall and graph/biome
neighbor composition; do not change selection, composition or verdict rules.

**Verification — completed, foreground, one-hour timeouts.** The available
runner has no `timeout: 3600000` argument; `timeout 3600s` enforced the same
limit, and every yielded session was polled to completion. The initial lint
pass identified the diagnostic's wrong config constructor and the required
scoped decision-0092 construction-site annotation; both were corrected. An
initial probe passed before adding choice/open joins and pressure observations.
Final source was verified by these commands and actual outputs:

```text
timeout 3600s cargo fmt --all -- --check
FMT_EXIT=0

timeout 3600s cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
    Finished `dev` profile [optimized + debuginfo] target(s) in 6.65s
CLIPPY_EXIT=0

timeout 3600s cargo test -p hornvale-worldgen --lib historical_settlement_selection_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 608 filtered out; finished in 22.83s
PROBE_EXIT=0

timeout 3600s cargo test -p hornvale-worldgen --lib historical_settlement_selection_readout -- --ignored --nocapture
test result: ok. 1 passed; 0 failed; 0 ignored; 0 measured; 608 filtered out; finished in 22.78s
REPEAT_EXIT=0

diff -u <(rg '^SELECT ' /tmp/hv-staple-selection.fIRKRT/final.log) <(rg '^SELECT ' /tmp/hv-staple-selection.fIRKRT/repeat.log)
TRACE_DIFF_EXIT=0

timeout 3600s cargo nextest run -p hornvale-worldgen --no-fail-fast -E 'test(d5::) | test(d4::) | test(staple_d5_probe) | test(staple_d4_probe) | test(d4_portfolio)'
     Summary [   7.102s] 69 tests run: 69 passed, 1240 skipped
FOCUSED_EXIT=0
```

Logs: `/tmp/hv-staple-selection.fIRKRT/` contains `final.log` (1,245,430
lines, 586,769,200 bytes), `repeat.log`, `initial.log`, `focused.log`,
`clippy.log`, and `fmt.log`. All `SELECT` rows compare equal, including raw
candidate values, draw indices, occupation endpoints and epoch identities.
Assertions cover finite values, aligned seating, actual eligibility/order,
unique occupation identities, chosen/opened endpoints and observational
inertness; measured result counts are not pinned as invariants.

Only the new test-only module, its `#[cfg(test)]` registration/calls in
`history_bake.rs`, and this ledger append changed in this slice. Existing
`d5.rs`, D5 probe, substrate funnel and runtime endpoint helper hashes match
their opening state. `docs/timings.md` remains SHA-256
`085de321aee3c7315e9477b97aa8a50d91491aad02d69b2e79774cd0672f813c`.

```text
/Users/nathan/.config/superpowers/worktrees/hornvale/the-staple-d5b
campaign/the-staple-d5b
f4bdaa2d127eca0ca2a83135bb25cbaa3305c080
```

This is the unchanged existing HEAD, not a new commit.

**Controller confirmation / test discovery.** The new probe is registered by
`#[cfg(test)] mod settlement_selection_probe;` in `history_bake.rs` and is a
**library unit test**, not a `--test suite` integration test. Private `Bake`
state stays within the explicitly authorized unit-test boundary, so the exact
command above must use `--lib`; finding zero tests under `--test suite` is
a target mismatch, not a missing unit-test registration. The controller
independently ran `cargo test -p hornvale-worldgen --lib
historical_settlement_selection_readout -- --ignored --nocapture` and reported
it passed in **19.63s**. This is controller-reported evidence in addition to
the two captured final runs above. A proposed combined discovery/rerun command
was refused before execution by the local PreToolUse hook because it contained
two `cargo test` invocations; it produced no additional probe result. The
controller then requested finalization without further probing. No integration
wrapper or production accessor was added.

## 2026-09-11 — Astra full-chain energy-to-exchange audit (diagnostic only)

Astra performed a read-only audit of the causal chain from energy sources to
settled D2 exchange. Exact checkout evidence was the D5B worktree on
`campaign/the-staple-d5b`, unchanged HEAD
`f4bdaa2d127eca0ca2a83135bb25cbaa3305c080`. No files, tests, artifacts,
censuses, or semantics were changed.

The demonstrated chain is:

* Solar inputs reach climate and surface carrying capacity. The seven named
  subterranean sources are serpentinization, iron reduction, radiolysis,
  sulphide oxidation, methanogenesis, geothermal energy, and detrital import.
  Their yields are averaged into one scalar per rung. The dominant-source label
  is retained for diagnostics, but no production caller consumes it.
* The scalar subterranean energy field feeds `CHEMOSYNTHATE`; Xorn is the only
  authored consumer with a chemosynthate weight (`0.35` alongside mineral), and
  Xorn is `Solitary`. History selects `Settled` kinds. No settled kind consumes
  chemosynthate, so geothermal/redox energy and drainage-driven detrital import
  currently do not become settled usable production. Geothermal still affects
  underground geometry, temperature, seating, and reachability.
* Carrying capacity reduces several resource axes to a species-weighted scalar,
  applies saturation, condition tolerance, and affinity, and takes a maximum
  across subterranean rungs. This preserves some magnitude variation while
  losing source composition, non-winning rung identity, and provenance.
* D2 production is `effective_capacity × 12 × normalized_harvest_share`.
  Harvest reads latitude sign, coarse biome, and a canonical 365.25-day clock,
  not live insolation, weather, rotation, obliquity, orbital phase, or crop
  identity. The annual normalization cancels biome amplitude from total annual
  quantity; Legacy reuses biome amplitude only as the A/B partition
  (`Forest=.55`, `Grassland=.70`, `Arid=.25`, `Cold=.35`, `Barren=.05`).
* Named crops and deposits do participate in exposure/naming, diagnostics, and
  some alchemy/reachability paths, but they never become D2 stock identities and
  do not enter A/B production, demand, or exchange. Generic mineral
  prospectivity remains a separate capacity input.
* Stocks preserve A/B type through production, clearing, delivery, and
  consumption. Demand is `[population/2, population/2]` with no substitution;
  reciprocal exchange is the intersection of complementary surplus and
  shortfall across positive-conductance occupied neighbors. Existing seed-5
  evidence measured `6,738` positive capacities, `105` endpoints with any
  neighbor, `0` complementary neighbors, and `0` declared proposals in Legacy.

Two structural underground mismatches are real but not yet measured at a live
endpoint: cached capacity tolerance uses surface moisture/insolation even for
subterranean temperature, while suitability uses rung substrate; and seating
chooses a rung independently from the rung that maximizes physical capacity.
The next decisive diagnostic is to join per-rung supplies/tolerances, capacity-
winning rung, seated rung/multiplier, and actual production for live underground
communities. Follow that with an energy-contribution ablation using Xorn as the
positive control, then a harvest-clock probe holding biome/capacity fixed.

The orientation command `timeout 60 make doctor` timed out with exit 124 during
this audit; this was an operator-orientation timeout, not a model or test
failure. Existing focused diagnostics remain green as recorded above.

## 2026-09-11 — Underground endpoint probe attempt (incomplete, reverted)

Astra was dispatched to add the next test-only join of per-rung underground
energy, tolerance, capacity-winning rung, seating, and actual production. The
agent added temporary `#[cfg(test)]` hook references in `history_bake.rs` and
`lib.rs` but stalled before creating the corresponding probe module. The
partial diff was preserved, the agent was closed, and only those incomplete
references were removed. Pre-existing D5B diagnostics and ledger entries were
not reverted. `git diff --check`, `cargo fmt --all -- --check`, and
`cargo clippy -p hornvale-worldgen --all-targets -- -D warnings` pass after the
cleanup. No production behavior or public API changed.

## 2026-09-11 — Public underground endpoint join (diagnostic only)

The private-hook approach was replaced with a public-API ignored probe in
`windows/worldgen/tests/suite/staple_underworld_endpoint.rs`. It joins the
same fixed seed/config and both D5B arms across the live D4 portfolio with
reconstructed per-rung substrate and energy, dominant source, species niche
weight, per-rung capacity winner, seating rung/multiplier, fixed versus local
tolerance, and actual phase production. It never feeds reconstructed values
back into the bake and is save-inert.

The probe found two live underground Drow endpoints in each arm. Both have the
same physical result:

```text
site 894: best rung Nadir, best capacity 13.80758034371916,
  seated rung Undercroft, multiplier 0.875, final capacity 12.081632800754264,
  chemosynthate niche weight 0,
  energy Undercroft..Nadir = .2057, .2297, .2922, .3285, .3318,
  dominant sources = DetritalImport, DetritalImport, SulphideOxidation,
    SulphideOxidation, SulphideOxidation
site 14056: best rung Nadir, best capacity 13.599975488231786,
  seated rung Undercroft, multiplier 0.875, final capacity 11.899978552202812,
  chemosynthate niche weight 0,
  energy Undercroft..Nadir = .1943, .2224, .2883, .3261, .3298,
  dominant sources = DetritalImport, SulphideOxidation, SulphideOxidation,
    SulphideOxidation, SulphideOxidation
```

The capacity winner/seating mismatch is therefore realized, not merely
structural. The fixed surface moisture/insolation tolerance is about `.45`,
while the best rung's local tolerance is about `.28`; the best rung is hot,
fully moist, and has zero insolation. Actual production is nonzero and typed,
but the subterranean energy gradient contributes nothing directly to these
settled Drow communities because their chemosynthate weight is exactly zero.
Pulse changes the A/B composition, not the upstream endpoint result.

The test ran twice internally and compared the compact endpoint summaries;
both arms were deterministic. Verification:

```text
staple_d5b_underground_endpoint_join_readout: 1 passed, 0 failed
cargo fmt --all -- --check: passed
cargo clippy -p hornvale-worldgen --all-targets -- -D warnings: passed
focused D4/D5 nextest: 69 passed, 1241 skipped
```

No production semantics, public APIs, save formats, streams, censuses, or
artifacts changed. Existing HEAD remains
`f4bdaa2d127eca0ca2a83135bb25cbaa3305c080`.

## 2026-09-11 — Post-Ceiling capacity shadow (diagnostic only)

The Ceiling clarified that `per_species_capacity_at` derives the
chemosynthate field internally, so an external supply ablation is impossible
through the public API. The correct shadow treatment is therefore **niche
ablation**: clone the canonical Xorn condition/tolerance row, substitute a
candidate niche with CHEMOSYNTHATE dominant, and compare it with the same row
reduced to MINERAL only. The authored Ceiling kind remains authoritative when
it lands; these profiles are diagnostic only.

`windows/worldgen/tests/suite/staple_post_ceiling_shadow.rs` implements the
ignored, public-API-only probe over the frozen twelve-seed set. It measures
total capacity, positive vertices, maximum capacity, winning-rung counts, and
per-source provenance at winning vertices. It does not invoke settlement
placement, production, exchange, or trade, and prints an explicit
`d6_ready=false` boundary.

Full candidate profiles use CHEMOSYNTHATE weights `0.51`, `0.65`, and `0.80`,
with the remainder MINERAL; each ablated profile uses MINERAL `1.0`. The
probe rebuilds every seed twice and compares the complete summaries.

Measured result:

```text
all 36 full/ablated profile pairs finite and deterministic
all 36 full profiles changed at least one capacity statistic after niche ablation
full profiles retain a mixed winning-rung distribution
ablated profiles select Undercroft exclusively in the observed summaries
```

The result is evidence that a CHEMOSYNTHATE-dominant settled kind would be
capacity-sensitive to subterranean energy under the current substrate model.
It is not evidence of placement, production, typed stock, exchange, trade, or
D6 readiness. Those require The Ceiling's authored registry kind and the
actual history builder.

Verification:

```text
timeout 3600 cargo nextest run -p hornvale-worldgen --test suite \
  -E 'test(staple_post_ceiling_shadow_capacity_readout)' --run-ignored all --no-capture
Summary: 1 passed, 0 failed, 698 skipped; 25.470s

timeout 3600 cargo fmt --all -- --check
passed

timeout 3600 cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
passed

timeout 3600 cargo nextest run -p hornvale-worldgen --no-fail-fast
Summary: 1172 passed, 129 skipped; 17 slow; 641.244s
```

The ordinary focused nextest invocation skipped the ignored probe and exited
with `no tests to run`; the explicit `--run-ignored all` invocation above is
the authoritative measurement command. No production semantics, save format,
stream labels, census, or artifact behavior changed.

## 2026-09-11 — Post-review correction

The comparison assertion now checks every one of the 12 seeds for each of the
three full/ablated niche pairs, rather than checking only seed 1. The probe's
readout reports `differing_seeds=12/12` for each CHEMOSYNTHATE weight.

Across all 36 pairs, summaries were finite and deterministic; full profiles
retained mixed winning-rung distributions, while the observed ablated profiles
selected Undercroft exclusively. The readout continues to mark `d6_ready=false`.
Verification after the correction:

```text
focused ignored probe: 1 passed, 0 failed, 698 skipped
full local commit gate: 383 passed, 0 failed
```

This remains a capacity-only shadow. It does not establish placement,
production, exchange, trade, authored-kind readiness, or D6 readiness.
