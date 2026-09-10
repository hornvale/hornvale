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
