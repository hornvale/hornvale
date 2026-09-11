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

## 2026-09-11 — Post-review correction

The comparison assertion now checks every one of the 12 seeds for each of the
three full/ablated niche pairs, rather than checking only seed 1. The probe's
readout reports `differing_seeds=12/12` for each CHEMOSYNTHATE weight.

Verification after the correction:

```text
focused ignored probe: 1 passed, 0 failed, 698 skipped
full local commit gate: 383 passed, 0 failed
```

This remains a capacity-only shadow. It does not establish placement,
production, exchange, trade, authored-kind readiness, or D6 readiness.

Across all 36 pairs, summaries were finite and deterministic; full profiles
retained mixed winning-rung distributions, while the observed ablated profiles
selected Undercroft exclusively. The readout continues to mark `d6_ready=false`.
