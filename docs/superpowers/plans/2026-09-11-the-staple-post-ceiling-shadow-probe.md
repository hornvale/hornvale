# The Staple post-Ceiling shadow probe Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Build an ignored, test-only capacity shadow probe that measures how candidate settled chemotroph niche profiles consume existing subterranean energy without pretending to simulate the not-yet-authored Ceiling kind.

**Architecture:** The probe reconstructs a fixed world through public worldgen APIs, clones the existing Xorn biosphere row as a condition-niche positive control, and substitutes parameterized resource weights with CHEMOSYNTHATE dominant. Each profile is compared with a niche-ablated counterpart on the same world. The probe reports capacity totals, positive-vertex counts, and capacity-winning subterranean rungs; it does not alter production code, registry state, settlement history, or the supply field.

**Tech Stack:** Rust, cargo nextest, ignored integration test under `windows/worldgen/tests/suite/`.

**Spec:** `docs/superpowers/specs/2026-09-10-the-staple-d5b-design.md`; the consumer contract is provisional per `docs/superpowers/specs/2026-09-11-the-ceiling-design.md` and the Ceiling board reply.

## Global Constraints

- Use public APIs only; do not add test-only production hooks.
- Keep the probe `#[ignore]`d and diagnostic; it must not change save semantics or production behavior.
- Ablate the candidate NICHE, never the subterranean supply field, because `per_species_capacity_at` derives supply internally.
- CHEMOSYNTHATE must be strictly greater than 0.5 in every full candidate profile; the exact authored Ceiling profile remains provisional.
- Treat output as readout, not as a stable machine-readable interface for another campaign.
- Preserve deterministic reconstruction by building each profile twice and comparing summaries.

---

### Task 1: Add the parameterized capacity shadow probe

**Files:**
- Create: `windows/worldgen/tests/suite/staple_post_ceiling_shadow.rs`
- Modify: `windows/worldgen/tests/suite.rs` (module declaration)
- Modify: `docs/superpowers/ledgers/2026-09-10-the-staple-d5b.md` (diagnostic result and scope)

**Interfaces:**
- Consumes: `biosphere_registry`, `per_species_capacity_at`, `subterranean_substrate_field_per_rung`, `build_world_to` or equivalent public world reconstruction, `SUPPLY_AXIS_ORDER`, `ResourceVector`, and the public energy helpers.
- Produces: one ignored test named `staple_post_ceiling_shadow_capacity_readout` that prints deterministic rows for full and niche-ablated profiles at fixed seeds.

- [ ] **Step 1: Write the ignored test and readout assertions first**

  Define fixed seeds `[1, 7, 42, 99, 123, 256, 512, 777, 1024, 1234, 4096, 9001]` and full profiles with CHEMOSYNTHATE weights `0.51`, `0.65`, and `0.80`, with the remainder assigned to MINERAL. For each profile, derive an ablated profile by setting CHEMOSYNTHATE to zero and assigning the full weight to MINERAL. Assert that every full profile has CHEMOSYNTHATE strictly greater than `0.5`, every row is finite, every capacity map is deterministic across two builds, and the readout contains both full and ablated rows.

- [ ] **Step 2: Run the focused test to verify the intended failure**

  Run:

  ```bash
  cargo nextest run -p hornvale-worldgen --test suite -E 'test(staple_post_ceiling_shadow_capacity_readout)' --no-fail-fast
  ```

  Expected: the new test target is absent or fails to compile because the probe module and helpers do not yet exist; no production behavior is changed.

- [ ] **Step 3: Implement the smallest public-API-only probe**

  Reconstruct each fixed seed using the existing Terrain-depth/public derivation path. Clone the Xorn `BiosphereTraits` row so its subterranean condition tolerance remains the positive control, replace only its `niche` with the parameterized full or ablated `ResourceVector`, and pass `HabitatRealm::Subterranean` with no biome affinity into `per_species_capacity_at`. For each returned capacity map, report total capacity, positive-vertex count, maximum capacity, and the capacity-winning rung distribution by recomputing per-rung scores from the public substrate and energy fields. Report the source contributions and `dominant_source` at positive vertices as observational provenance only; do not attempt a placement counterfactual or parse another test's println output.

- [ ] **Step 4: Run the focused test and inspect the readout**

  Run the focused nextest command from Step 2 with ignored tests enabled and captured output disabled. Confirm the two-build summaries compare equal, the full profiles differ from their niche-ablated counterparts in at least one measured capacity statistic, and the report explicitly labels the result as a capacity shadow rather than settlement, production, or trade evidence. If a profile shows no difference, retain it as a diagnostic finding rather than changing the profile or assertion.

- [ ] **Step 5: Run formatting and targeted checks**

  Run:

  ```bash
  cargo fmt --all -- --check
  cargo clippy -p hornvale-worldgen --all-targets -- -D warnings
  cargo nextest run -p hornvale-worldgen -E 'test(staple_post_ceiling_shadow_capacity_readout)'
  ```

  The ordinary test run may skip the ignored probe; the command with ignored tests is the measurement command and must be recorded in the ledger.

- [ ] **Step 6: Record the diagnostic boundary and result**

  Append the actual command outputs and result summary to the D5B ledger. State explicitly that the probe cannot establish settlement placement, production, exchange, trade, or D6 readiness until The Ceiling's authored kind exists in the registry and is run through the real history builder.

- [ ] **Step 7: Commit**

  Commit the probe, registration, and ledger entry with a message explaining that this is a test-only post-Ceiling capacity shadow, not a production model change.
