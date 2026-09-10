# The Staple Multi-Window D5 Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add a read-only multi-window D5 measurement that distinguishes young settlements from settlements that never acquire adequate comparative flow evidence.

**Architecture:** Capture D4 portfolio witnesses at several deterministic observation windows during one bake, preserving window and settlement age alongside existing phase evidence. Feed each window through the existing D5 reducer, then combine only complete, identity-matched observations for recurrence; no simulation rule changes.

**Tech Stack:** Rust 2024, `hornvale-worldgen`, consolidated nextest integration suite, existing type/placement/plumb audits.

**Spec:** `docs/superpowers/specs/2026-09-10-the-staple-multi-window-design.md`

## Global Constraints

- Keep the diagnostic read-only and deterministic.
- Preserve typed flow evidence, source identity, phase identity, provenance, and explicit refusal branches.
- Do not change save-facing history, census fixtures, production, exchange, population, or settlement rules.
- Use TDD: each behavior begins with a failing test and is verified green before refactoring.
- Run formatting, clippy, relevant focused tests, and the project commit gate before completion.

---

## Stage 1: Windowed diagnostic capture
**Goal:** Make the existing D4 portfolio sidecar capable of retaining observations at named bake windows.
**Success Criteria:** A deterministic fixture captures the same settlement as incomplete at an early window and complete at a later window; window metadata is explicit and ordered.
**Tests:** Unit tests for window capture ordering, settlement age, complete evidence, and incomplete debt.
**Status:** Not Started

### Task 1: Define window metadata and capture seam

**Files:**
- Modify: `windows/worldgen/src/history_bake.rs`
- Modify: `windows/worldgen/src/lib.rs` only if the public diagnostic type must be re-exported
- Test: `windows/worldgen/src/history_bake.rs`

**Interfaces:**
- Consumes the existing `DiagnosticPortfolioAccumulator` and `diagnostic_portfolios_at_now` path.
- Produces a deterministic windowed witness collection keyed by `BakeId`, with window time/ordinal, site, settlement age, complete phases, and incomplete debt.

- [ ] Write a failing unit test that creates one live community, captures an early window before a complete phase, advances through a complete phase, captures a later window, and asserts the two window records retain distinct window identity and age.
- [ ] Run the focused unit test and verify it fails because no windowed capture exists.
- [ ] Implement the smallest window metadata and capture helper at the existing epoch boundary; do not alter the epoch dynamics.
- [ ] Run the focused unit test and verify it passes.
- [ ] Commit the windowed diagnostic capture.

## Stage 2: Multi-window D5 reduction
**Goal:** Reduce windowed witnesses without pooling incomplete evidence.
**Success Criteria:** A fixture classifies early incomplete/later complete evidence correctly, preserves join refusals, and requires recurrence across independently adequate windows for a positive candidate.
**Tests:** D5 fixture tests for age-only recovery, persistent identity, incomplete-window refusal, and deterministic ordering.
**Status:** Not Started

### Task 2: Add multi-window reducer tests

**Files:**
- Modify: `windows/worldgen/tests/suite/staple_d5_probe.rs`

**Interfaces:**
- Consumes the windowed witness type from Stage 1.
- Produces expected `D5ApexVerdict` and per-window/per-settlement report counts.

- [ ] Add a failing fixture for one settlement with an incomplete early window and an adequate later window; assert the report names both windows and does not count the early window as adequate.
- [ ] Add a failing fixture for two adequate windows with different settlement identities; assert cross-window recurrence does not pool them into one settlement.
- [ ] Run the focused fixtures and verify the new assertions fail for the missing reducer behavior.

### Task 3: Implement the reducer and report

**Files:**
- Modify: `windows/worldgen/tests/suite/staple_d5_probe.rs`

**Interfaces:**
- Consumes windowed witnesses and existing D5 profile reduction.
- Produces stable per-seed window summaries and an across-window verdict that remains conservative on incomplete or malformed joins.

- [ ] Implement the minimal per-window join and reduction helpers required by the failing fixtures.
- [ ] Run the focused D5 tests and verify all new and existing tests pass.
- [ ] Refactor only after green to keep window identity, age, and refusal accounting in named helpers.
- [ ] Commit the multi-window reducer.

## Stage 3: Live age-only experiment
**Goal:** Run the fixed seed roster at the approved late-bake windows and make the evidence decision visible.
**Success Criteria:** The readout reports whether the 87 no-phase settlements acquire complete evidence later, with no population/sugar intervention and no census mutation.
**Tests:** Full Staple focused suite plus the ignored fixed-roster multi-window readout.
**Status:** Not Started

### Task 4: Add and run the live readout

**Files:**
- Modify: `windows/worldgen/tests/suite/staple_d5_probe.rs`
- Modify: `docs/superpowers/ledgers/2026-09-10-the-staple-multi-window.md`

**Interfaces:**
- Consumes the deterministic world builder and multi-window reducer.
- Produces an ignored, printed per-seed readout; it does not write goldens or alter committed artifacts.

- [ ] Add the fixed late-window roster and print denominator, joined, complete, incomplete, age bands, debt reasons, and verdicts per window and across windows.
- [ ] Run the readout once with `cargo nextest run -p hornvale-worldgen --test suite -E 'test(staple_d5_multi_window_readout)' --run-ignored only --no-capture`.
- [ ] Record the observed result and the next decision in the campaign ledger; do not interpret an underpowered result as a city verdict.
- [ ] Run `cargo fmt --check`, clippy, focused D4/D5 tests, `git diff --check`, and the full commit gate.
- [ ] Commit the readout and ledger result.

## Stage 4: Closeout decision
**Goal:** Decide whether age alone resolved the evidence gap or whether a separate population-scale experiment is warranted.
**Success Criteria:** The ledger names one of: adequate D5 evidence, still underpowered and requiring population-scale study, or measured absence of a comparative apex; no untested “sugar” is added.
**Tests:** Verification results and clean worktree.
**Status:** Not Started

### Task 5: Record the boundary

**Files:**
- Modify: `docs/superpowers/ledgers/2026-09-10-the-staple-multi-window.md`

- [ ] Record the exact live readout and the evidence-supported interpretation.
- [ ] Record any population/sugar follow-up as a separate campaign decision, not an implicit implementation task.
- [ ] Confirm the worktree is clean and the committed diff contains no save-facing or census artifact changes.
