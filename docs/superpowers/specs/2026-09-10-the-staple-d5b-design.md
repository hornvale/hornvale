# The Staple D5B — complementary source calibration

**Status:** Approved design; experimental treatment only.

## Goal

Test whether a deterministic terrain-derived resource-composition signal can
create the complementary local surpluses required for voluntary typed exchange
in the long-prehistory D5 probe.

## Evidence

The D5B trace found 5,196 phase attempts and zero selected counterparties in
the 8x/seed-1 reproduction. Bilateral exchange fixtures settle correctly. The
live survivors were mostly Forest/Grassland, while the few Arid settlements
did not form mutual local pairs. The obstruction is therefore complementary
source availability, not route traversal or clearing funding.

## Treatment

The existing amplitude-based composition remains the exact `lambda = 0`
control. The experimental share is derived from the existing terrain field:

```text
legacy_share = clamp(curve.amplitude(), 0, 1)
terrain_share = 1 - river_proximity(site)
a_share = (1 - lambda) * legacy_share + lambda * terrain_share
```

The treatment accepts `lambda` values `0`, `0.5`, and `1`. It adds no random
draw, city label, persistent specialization state, conversion, or save field.
It preserves total production, seasonal phase shares, exact typed partitioning,
and the disabled-treatment identity. `lambda = 0` must retain a literal legacy
branch so the control cannot drift through arithmetic rearrangement.

This is a calibration experiment, not an adopted permanent production rule.
Any permanent adoption requires a separate dynamics decision, epoch review,
and census/rebaseline work.

## Measurement

The fixed D5B roster remains seeds `1..=8`, years `-2000..0`, genesis scale
`8x`, enabled exchange, and the existing four observation windows. Vary only
the composition treatment. Report the causal chain:

```text
local source variation -> reciprocal positive capacities -> selected
counterparties -> positive typed deliveries -> recurring exchange -> D5 evidence
```

Realized source diversity counts only attempts with positive delivery. Candidate
counterparties remain a separate opportunity measurement. Success means the
treatment creates positive reciprocal deliveries and preserves conservation;
it does not by itself establish cities or lower D5 thresholds.
