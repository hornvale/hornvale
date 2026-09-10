# The Staple — multi-window D5 observation

## Status

Design proposed after D5B found 87 live settlements with no observed phase.
This is a read-only measurement extension; it does not add a city mechanism or
change save-facing history.

## Goal

Determine whether D5 is underpowered because settlements are observed too soon,
or because the existing population and flow dynamics do not produce enough
complete comparative evidence.

## Design

Extend the existing diagnostic path to retain complete D4 portfolio evidence at
several observation windows during one deterministic bake. Each window records
the settlement identity, site, birth age, observed epoch/phase identity, and
whether the evidence is complete or carries explicit observation debt. A
settlement is not allowed to become adequate merely because incomplete windows
are pooled into a scalar.

The first experiment changes only the observation schedule. It keeps the
existing population, capacity, production, exchange, settlement, and stream
rules unchanged. The initial window roster is four evenly spaced late-bake
windows, including the existing terminal window, so a settlement born during
the bake can acquire multiple complete observation windows without requiring a
second world-generation rule.

The reducer will evaluate each window independently, then apply D5's existing
same-settlement recurrence rules across windows. It will report per seed:

- alive denominator at each window;
- joined, missing, duplicate, orphan, and site-mismatch counts;
- complete and incomplete observations by settlement age;
- no-observed-phase versus partial-phase debt;
- D5 verdict per window and across windows.

The result remains `MixedOrUnderpowered` unless every positive branch's
adequacy requirements are satisfied. A later window may add evidence; it may
not repair a malformed join or silently convert missing evidence into zero.

## Success criteria

1. A deterministic fixture proves that one settlement can be incomplete in an
   early window and complete in a later window.
2. The live fixed roster reports whether the 87 current no-phase settlements
   acquire evidence at later windows, with age and window identity visible.
3. The multi-window reducer preserves D5's refusal branches and recurrence
   semantics.
4. The experiment produces no save-facing, census, or production-path change.

## Explicit non-goals

- No change to `SETTLERS_PER_CAPACITY`, genesis population, growth, or capacity.
- No new production, exchange, route, price, sugar, city, seat, or notability
  mechanism.
- No census refresh or city verdict claim from an underpowered run.

## Follow-on decision

If later windows produce adequate recurring profiles, record the D5 result and
design the city-mechanism question separately. If they remain underpowered,
run a second, controlled experiment varying population scale before adding any
new authored sugar. Each intervention must remain isolated and deterministic.
