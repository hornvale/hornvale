# The Staple D5B Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax.

**Goal:** Add an opt-in terrain-derived resource-composition treatment and measure whether it relieves D5B's missing-complementary-source obstruction.

**Architecture:** Thread an explicit composition control through the existing settlement bake without changing the default builder. Keep `lambda = 0` as the legacy control, derive the experimental share from the existing river-proximity field, and expose only diagnostic treatment builders. Correct D5 source attribution so only positive deliveries count as realized sources.

**Tech Stack:** Rust workspace, `hornvale-worldgen`, deterministic `VertexMap` inputs, existing D2 exchange clearing, D4 portfolio witnesses, D5 multi-window probe, nextest.

**Spec:** `docs/superpowers/specs/2026-09-10-the-staple-d5b-design.md`

## Global Constraints

- No new random draws, city labels, persistent specialization state, conversion, or save fields.
- `lambda = 0` retains the exact legacy production-composition behavior.
- Disabled exchange remains save-inert and byte-identical.
- Preserve total production bit-for-bit, seasonal phase shares, atomic reciprocal clearing, conservation, and deterministic ordering.
- Realized source diversity requires positive delivered quantity; candidate opportunity is reported separately.
- The intervention is experimental; no permanent default change or census rebaseline is part of this plan.

### Task 1: Add the opt-in composition control

**Files:**
- Modify: `windows/worldgen/src/history_bake.rs`
- Modify: `windows/worldgen/src/lib.rs`
- Test: existing worldgen unit tests and `windows/worldgen/tests/suite/staple_d2_probe.rs`

**Interfaces:**
- Add a typed composition control with legacy `lambda = 0`, midpoint `lambda = 0.5`, and terrain-only `lambda = 1` cases.
- Preserve existing builders as legacy control paths.
- Add an additive diagnostic builder parameter; do not alter save-facing history shapes.

- [ ] Write failing tests for lambda validation, legacy identity, exact total conservation, and disabled-treatment identity.
- [ ] Run the focused tests and verify the new control is absent or the assertions fail for the expected missing interface.
- [ ] Implement the control and thread it through the bake's production partition using `river_prox[site]`.
- [ ] Run focused unit tests, D2 identity tests, formatting, and clippy.
- [ ] Commit with message `feat(staple-d5b): add opt-in source composition treatment`.

### Task 2: Correct D5 realized-source attribution

**Files:**
- Modify: `windows/worldgen/tests/suite/staple_d5_probe.rs`
- Test: `windows/worldgen/tests/suite/staple_d5_probe.rs`

**Interfaces:**
- Keep candidate counterparties as opportunity evidence.
- Insert a source identity into realized D5 flow only when the matching exchange attempt has `delivered > 0`.

- [ ] Add a failing fixture where a refused candidate must not increase realized source diversity.
- [ ] Run the focused fixture and verify it fails under the current selected-counterparty counting.
- [ ] Implement positive-delivery filtering without changing raw attempt preservation.
- [ ] Run all focused D5 tests and commit with message `fix(staple-d5b): count only realized exchange sources`.

### Task 3: Add and run the fixed D5B intervention probe

**Files:**
- Modify: `windows/worldgen/tests/suite/staple_d5_probe.rs`
- Modify: `docs/superpowers/ledgers/2026-09-10-the-staple-multi-window.md`

**Interfaces:**
- Run fixed seeds `1..=8`, years `-2000..0`, genesis scale `8x`, existing four windows, and lambda values `0`, `0.5`, `1`.
- Report source variation, reciprocal positive capacities, selected counterparties, positive deliveries, recurrence, shortfall, survival/collapse, and D5 verdict branches.

- [ ] Add structural tests for treatment roster and deterministic repeated output.
- [ ] Run the focused probe, including the ignored intervention readout at the sanctioned boundary.
- [ ] Record the measured result and rejected interpretations in the committed ledger.
- [ ] Run `make board` and the relevant local verification gates.
- [ ] Commit with message `test(staple-d5b): measure complementary source treatment`.
