//! Per-seed D5 comparative-apex probe.
#![allow(clippy::disallowed_methods)]

#[path = "staple_substrate_funnel.rs"]
mod upstream_funnel;

#[path = "staple_underworld_endpoint.rs"]
mod underworld_endpoint;

use std::collections::{BTreeMap, BTreeSet};

use hornvale_astronomy::SkyPins;
use hornvale_kernel::{Seed, Vertex};
use hornvale_terrain::TerrainPins;
use hornvale_worldgen::{
    BakeId, D4Availability, D4MechanismAvailability, D5ApexVerdict, D5ControlValues,
    D5EvidenceBranch, D5FlowProvenance, D5FlowVector, D5ObservationAvailability,
    D5PhaseCompleteness, D5PhaseRecord, D5Recurrence, D5RegimeEvidence, D5SettlementProfile,
    DiagnosticPortfolioPhase, DiagnosticPortfolioPhaseDebt, DiagnosticPortfolioValues,
    DiagnosticPortfolioWindowWitness, DiagnosticPortfolioWitness, ExchangeAttempt, ExchangeStatus,
    ExchangeTreatment, ExchangeTreatmentBuild, SettlementPins, SubsistenceCompositionTreatment,
    SubsistenceResource, WorldComponents, build_world_with_exchange_treatment, d5_apex_verdict,
    d5_compare_peers, d5_convergence_evidence,
};

const PROBE_SEEDS: std::ops::RangeInclusive<u64> = 1..=8;

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct JoinBranches {
    missing: Vec<u64>,
    incomplete: Vec<u64>,
    incomplete_debt: BTreeMap<u64, Vec<DiagnosticPortfolioPhaseDebt>>,
    duplicate: Vec<u64>,
    isolated: Vec<u64>,
    orphan: Vec<u64>,
    site_mismatch: Vec<u64>,
}

#[derive(Clone, Debug, PartialEq)]
struct Report {
    seed: u64,
    denominator: usize,
    evidence: Vec<hornvale_worldgen::D5ConvergenceEvidence>,
    branches: JoinBranches,
    verdict: D5ApexVerdict,
}

#[derive(Clone, Debug, PartialEq)]
struct WindowProfile {
    window: u16,
    settlement_age: f64,
    profile: D5SettlementProfile,
}

#[derive(Clone, Debug, PartialEq)]
struct WindowReport {
    window: u16,
    denominator: usize,
    duplicate_settlements: Vec<u64>,
    settlement_ages: BTreeMap<u64, f64>,
    evidence: Vec<hornvale_worldgen::D5ConvergenceEvidence>,
    verdict: D5ApexVerdict,
}

#[derive(Clone, Debug, PartialEq)]
struct MultiWindowReport {
    windows: Vec<WindowReport>,
    duplicate_observations: Vec<(u16, u64)>,
    recurrence: BTreeMap<u64, D5Recurrence>,
    evidence: Vec<hornvale_worldgen::D5ConvergenceEvidence>,
    distinct_regimes: usize,
    verdict: D5ApexVerdict,
}

#[derive(Clone, Debug, PartialEq)]
struct LiveWindowReport {
    seed: u64,
    windows: Vec<LiveWindowSummary>,
    across: MultiWindowReport,
}

#[derive(Clone, Debug, PartialEq)]
struct LiveWindowSummary {
    report: WindowReport,
    branches: JoinBranches,
    alive_denominator: usize,
    joined: usize,
    complete: usize,
    incomplete: usize,
    no_observed_phase: usize,
    too_young: usize,
    no_productive_capacity: usize,
    had_phase_opportunity: usize,
    zero_exchange_partners: usize,
}

fn profile_from_window_witness(witness: &DiagnosticPortfolioWindowWitness) -> WindowProfile {
    let (raw, provenance) = witness
        .phases
        .last()
        .map(|phase| flow_from_phase(witness.community, phase))
        .unwrap_or((D5FlowVector::zero(), D5FlowProvenance::default()));
    let mut phase_records: Vec<_> = witness
        .phases
        .iter()
        .map(|phase| {
            let (raw, _) = flow_from_phase(witness.community, phase);
            record_from_complete_phase(phase, u32::from(witness.window), raw)
        })
        .collect();
    phase_records.extend(witness.incomplete_phases.iter().map(|debt| D5PhaseRecord {
        phase: debt.phase,
        window: witness.window as u32,
        raw: D5FlowVector::zero(),
        completeness: D5PhaseCompleteness::Incomplete,
    }));
    WindowProfile {
        window: witness.window,
        settlement_age: witness.settlement_age,
        profile: D5SettlementProfile {
            settlement_id: witness.community.0,
            raw,
            controls: D5ControlValues {
                population: 0.0,
                density: 0.0,
                throughput: raw
                    .inbound_magnitudes
                    .iter()
                    .chain(raw.outbound_magnitudes.iter())
                    .sum(),
                catchment_size: 0.0,
                settlement_age: witness.settlement_age,
                relation_count: raw.inbound_distinct_source_count,
            },
            phase_records,
            provenance,
        },
    }
}

fn reduce_window_witnesses(
    witnesses: Vec<DiagnosticPortfolioWindowWitness>,
    regimes: usize,
) -> MultiWindowReport {
    reduce_windows(
        witnesses.iter().map(profile_from_window_witness).collect(),
        regimes,
    )
}

fn reduce_window(
    window: u16,
    mut observations: Vec<WindowProfile>,
    regimes: usize,
) -> WindowReport {
    observations.sort_by_key(|observation| observation.profile.settlement_id);
    let mut counts = BTreeMap::<u64, usize>::new();
    for observation in &observations {
        *counts.entry(observation.profile.settlement_id).or_default() += 1;
    }
    let duplicate_settlements = counts
        .into_iter()
        .filter_map(|(settlement_id, count)| (count > 1).then_some(settlement_id))
        .collect::<Vec<_>>();
    let settlement_ages = observations
        .iter()
        .map(|observation| {
            (
                observation.profile.settlement_id,
                observation.settlement_age,
            )
        })
        .collect();
    let profiles = observations
        .into_iter()
        .map(|observation| observation.profile)
        .collect::<Vec<_>>();
    let mut evidence = d5_compare_peers(&profiles);
    for observation in &mut evidence {
        if duplicate_settlements.contains(&observation.settlement_id) {
            observation.branches = vec![D5EvidenceBranch::Malformed];
            observation.peer_rank = None;
            observation.recurrence = D5Recurrence::Incomplete;
        }
    }
    let verdict = if duplicate_settlements.is_empty() {
        d5_apex_verdict(
            &evidence,
            D5RegimeEvidence {
                distinct_regimes: regimes,
            },
        )
    } else {
        D5ApexVerdict::MixedOrUnderpowered
    };
    WindowReport {
        window,
        denominator: profiles.len(),
        duplicate_settlements,
        settlement_ages,
        evidence,
        verdict,
    }
}

fn reduce_windows(mut observations: Vec<WindowProfile>, regimes: usize) -> MultiWindowReport {
    observations.sort_by_key(|observation| (observation.window, observation.profile.settlement_id));

    let mut occurrence_counts = BTreeMap::<(u16, u64), usize>::new();
    for observation in &observations {
        *occurrence_counts
            .entry((observation.window, observation.profile.settlement_id))
            .or_default() += 1;
    }
    let duplicate_observations = occurrence_counts
        .into_iter()
        .filter_map(|(key, count)| (count > 1).then_some(key))
        .collect::<Vec<_>>();
    let duplicate_settlements = duplicate_observations
        .iter()
        .map(|(_, settlement_id)| *settlement_id)
        .collect::<BTreeSet<_>>();

    let mut by_window = BTreeMap::<u16, Vec<WindowProfile>>::new();
    let mut by_settlement = BTreeMap::<u64, Vec<WindowProfile>>::new();
    for observation in observations {
        by_window
            .entry(observation.window)
            .or_default()
            .push(observation.clone());
        by_settlement
            .entry(observation.profile.settlement_id)
            .or_default()
            .push(observation);
    }

    let windows = by_window
        .into_iter()
        .map(|(window, observations)| reduce_window(window, observations, regimes))
        .collect::<Vec<_>>();

    let mut recurrence = BTreeMap::new();
    let mut combined = Vec::new();
    for (settlement_id, mut observations) in by_settlement {
        if duplicate_settlements.contains(&settlement_id) {
            recurrence.insert(settlement_id, D5Recurrence::Incomplete);
            continue;
        }
        observations.sort_by_key(|observation| observation.window);
        let mut profile = observations[0].profile.clone();
        profile.phase_records = observations
            .iter()
            .flat_map(|observation| observation.profile.phase_records.iter().copied())
            .collect();
        profile
            .phase_records
            .sort_by_key(|record| (record.window, record.phase));
        let evidence = d5_compare_peers(std::slice::from_ref(&profile));
        let class = evidence
            .first()
            .map(|item| item.recurrence)
            .unwrap_or(D5Recurrence::Incomplete);
        recurrence.insert(settlement_id, class);
        combined.push(profile);
    }

    let across_evidence = d5_compare_peers(&combined);
    let has_recurrence = recurrence.values().any(|class| {
        matches!(
            class,
            D5Recurrence::Seasonal
                | D5Recurrence::Rotating
                | D5Recurrence::Drifting
                | D5Recurrence::PersistentCandidate
        )
    });
    let verdict = if duplicate_observations.is_empty() && has_recurrence {
        d5_apex_verdict(
            &across_evidence,
            D5RegimeEvidence {
                distinct_regimes: regimes,
            },
        )
    } else {
        D5ApexVerdict::MixedOrUnderpowered
    };
    MultiWindowReport {
        windows,
        duplicate_observations,
        recurrence,
        evidence: across_evidence,
        distinct_regimes: regimes,
        verdict,
    }
}

fn controls() -> D5ControlValues {
    D5ControlValues {
        population: 100.0,
        density: 10.0,
        throughput: 10.0,
        catchment_size: 20.0,
        settlement_age: 5.0,
        relation_count: 4,
    }
}

fn flow(inbound: [f64; 2], sources: [usize; 2], union_sources: usize) -> D5FlowVector {
    D5FlowVector {
        inbound_magnitudes: inbound,
        inbound_source_counts: sources,
        inbound_distinct_source_count: union_sources,
        ..D5FlowVector::zero()
    }
}

fn profile(id: u64, raw: D5FlowVector, phases: &[(u16, D5FlowVector)]) -> D5SettlementProfile {
    D5SettlementProfile {
        settlement_id: id,
        raw,
        controls: controls(),
        phase_records: phases
            .iter()
            .enumerate()
            .map(|(window, (phase, raw))| D5PhaseRecord {
                phase: *phase,
                window: window as u32,
                raw: *raw,
                completeness: D5PhaseCompleteness::Complete,
            })
            .collect(),
        provenance: D5FlowProvenance {
            voluntary: raw,
            ..D5FlowProvenance::default()
        },
    }
}

fn summarize(
    seed: u64,
    denominator: usize,
    mut profiles: Vec<D5SettlementProfile>,
    regimes: usize,
) -> Report {
    profiles.sort_by_key(|profile| profile.settlement_id);
    let branches = JoinBranches {
        isolated: profiles
            .iter()
            .filter(|profile| profile.raw == D5FlowVector::zero())
            .map(|profile| profile.settlement_id)
            .collect(),
        ..JoinBranches::default()
    };
    let evidence = d5_compare_peers(&profiles);
    let verdict = d5_apex_verdict(
        &evidence,
        D5RegimeEvidence {
            distinct_regimes: regimes,
        },
    );
    Report {
        seed,
        denominator,
        evidence,
        branches,
        verdict,
    }
}

fn adequate_pair() -> Vec<D5SettlementProfile> {
    let apex = flow([6.0, 4.0], [3, 2], 5);
    let peer = flow([4.0, 2.0], [2, 1], 3);
    vec![
        profile(1, apex, &[(0, apex)]),
        profile(2, peer, &[(0, peer)]),
    ]
}

fn d5_availability(availability: D4Availability) -> D5ObservationAvailability {
    match availability {
        D4Availability::Available => D5ObservationAvailability::Available,
        D4Availability::Debt(_) => D5ObservationAvailability::Unavailable,
    }
}

fn resource_index(resource: hornvale_worldgen::SubsistenceResource) -> usize {
    match resource {
        hornvale_worldgen::SubsistenceResource::A => 0,
        hornvale_worldgen::SubsistenceResource::B => 1,
    }
}

/// D4's phase accumulator emits this type only after observing production,
/// exchange clearing, and shortfall. That proof, plus observed zero flow,
/// licenses quiescence; a default vector alone never does. Debt is converted
/// separately and is never passed through this complete-phase adapter.
fn record_from_complete_phase(
    phase: &DiagnosticPortfolioPhase,
    window: u32,
    raw: D5FlowVector,
) -> D5PhaseRecord {
    let core_mechanisms_available = [
        phase.mechanism_availability.realized_output,
        phase.mechanism_availability.voluntary_exchange,
        phase.mechanism_availability.imports,
        phase.mechanism_availability.shortfall,
    ]
    .into_iter()
    .all(|availability| availability == D4Availability::Available);
    let completeness = if !core_mechanisms_available {
        D5PhaseCompleteness::Unavailable
    } else if raw == D5FlowVector::zero() {
        D5PhaseCompleteness::Quiescent
    } else {
        D5PhaseCompleteness::Complete
    };
    D5PhaseRecord {
        phase: phase.phase,
        window,
        raw,
        completeness,
    }
}

fn flow_from_phase(
    community: BakeId,
    phase: &DiagnosticPortfolioPhase,
) -> (D5FlowVector, D5FlowProvenance) {
    let coercive = phase.portfolio.coercive_transfer.unwrap_or([0.0; 2]);
    let protection = phase.portfolio.protection_access.unwrap_or([0.0; 2]);
    let mut source_sets = [BTreeSet::new(), BTreeSet::new()];
    for attempt in &phase.exchange_attempts {
        if attempt.requester == community
            && attempt.delivered > 0.0
            && let Some(counterparty) = attempt.counterparty
        {
            source_sets[resource_index(attempt.resource)].insert(counterparty);
        }
    }
    let union_sources = source_sets.iter().flatten().collect::<BTreeSet<_>>().len();
    let flow = D5FlowVector {
        inbound_magnitudes: [
            phase.portfolio.imports[0] + coercive[0] + protection[0],
            phase.portfolio.imports[1] + coercive[1] + protection[1],
        ],
        outbound_magnitudes: phase.portfolio.voluntary_exchange,
        inbound_source_counts: [source_sets[0].len(), source_sets[1].len()],
        inbound_distinct_source_count: union_sources,
        inbound_availability: [
            d5_availability(phase.mechanism_availability.imports),
            d5_availability(phase.mechanism_availability.imports),
        ],
        outbound_availability: [
            d5_availability(phase.mechanism_availability.voluntary_exchange),
            d5_availability(phase.mechanism_availability.voluntary_exchange),
        ],
        ..D5FlowVector::zero()
    };
    let provenance = D5FlowProvenance {
        voluntary: D5FlowVector {
            inbound_magnitudes: phase.portfolio.imports,
            inbound_source_counts: flow.inbound_source_counts,
            inbound_distinct_source_count: union_sources,
            inbound_availability: [
                d5_availability(phase.mechanism_availability.imports),
                d5_availability(phase.mechanism_availability.imports),
            ],
            ..D5FlowVector::zero()
        },
        coercive: D5FlowVector {
            inbound_magnitudes: coercive,
            inbound_availability: [
                d5_availability(phase.mechanism_availability.coercive_transfer),
                d5_availability(phase.mechanism_availability.coercive_transfer),
            ],
            ..D5FlowVector::zero()
        },
        protection: D5FlowVector {
            inbound_magnitudes: protection,
            inbound_availability: [
                d5_availability(phase.mechanism_availability.protection_access),
                d5_availability(phase.mechanism_availability.protection_access),
            ],
            ..D5FlowVector::zero()
        },
    };
    (flow, provenance)
}

/// Missing provenance cannot become observed merely by pooling phases.
fn merge_provenance_availability(aggregate: &mut D5FlowProvenance, observation: D5FlowProvenance) {
    use D5ObservationAvailability::{Available, Incomplete, Unavailable};
    for (aggregate, observation) in [
        (&mut aggregate.voluntary, observation.voluntary),
        (&mut aggregate.coercive, observation.coercive),
        (&mut aggregate.protection, observation.protection),
    ] {
        for (availability, observed) in aggregate
            .inbound_availability
            .iter_mut()
            .chain(aggregate.outbound_availability.iter_mut())
            .zip(
                observation
                    .inbound_availability
                    .into_iter()
                    .chain(observation.outbound_availability),
            )
        {
            *availability = match (*availability, observed) {
                (Unavailable, _) | (_, Unavailable) => Unavailable,
                (Incomplete, _) | (_, Incomplete) => Incomplete,
                (Available, Available) => Available,
            };
        }
    }
}

fn aggregate_window_profile(
    witness: &DiagnosticPortfolioWindowWitness,
) -> Option<D5SettlementProfile> {
    if witness.phases.is_empty() {
        return None;
    }
    let mut raw = D5FlowVector::zero();
    let mut provenance = D5FlowProvenance::default();
    let mut source_sets = [BTreeSet::new(), BTreeSet::new()];
    let mut phase_records = Vec::with_capacity(witness.phases.len());
    for phase in &witness.phases {
        let (phase_raw, phase_provenance) = flow_from_phase(witness.community, phase);
        merge_provenance_availability(&mut provenance, phase_provenance);
        for index in 0..2 {
            raw.inbound_magnitudes[index] += phase_raw.inbound_magnitudes[index];
            raw.outbound_magnitudes[index] += phase_raw.outbound_magnitudes[index];
            provenance.voluntary.inbound_magnitudes[index] +=
                phase_provenance.voluntary.inbound_magnitudes[index];
            provenance.coercive.inbound_magnitudes[index] +=
                phase_provenance.coercive.inbound_magnitudes[index];
            provenance.protection.inbound_magnitudes[index] +=
                phase_provenance.protection.inbound_magnitudes[index];
        }
        for attempt in &phase.exchange_attempts {
            if attempt.requester == witness.community
                && attempt.delivered > 0.0
                && let Some(counterparty) = attempt.counterparty
            {
                source_sets[resource_index(attempt.resource)].insert(counterparty);
            }
        }
        phase_records.push(record_from_complete_phase(
            phase,
            u32::from(witness.window),
            phase_raw,
        ));
    }
    phase_records.extend(witness.incomplete_phases.iter().map(|debt| D5PhaseRecord {
        phase: debt.phase,
        window: u32::from(witness.window),
        raw: D5FlowVector::zero(),
        completeness: D5PhaseCompleteness::Incomplete,
    }));
    raw.inbound_source_counts = [source_sets[0].len(), source_sets[1].len()];
    raw.inbound_distinct_source_count = source_sets.iter().flatten().collect::<BTreeSet<_>>().len();
    provenance.voluntary.inbound_source_counts = raw.inbound_source_counts;
    provenance.voluntary.inbound_distinct_source_count = raw.inbound_distinct_source_count;
    raw.inbound_availability = [D5ObservationAvailability::Available; 2];
    raw.outbound_availability = [D5ObservationAvailability::Available; 2];
    Some(D5SettlementProfile {
        settlement_id: witness.community.0,
        raw,
        controls: D5ControlValues {
            throughput: raw
                .inbound_magnitudes
                .iter()
                .chain(raw.outbound_magnitudes.iter())
                .sum(),
            catchment_size: 0.0,
            density: 0.0,
            population: 0.0,
            relation_count: raw.inbound_distinct_source_count,
            settlement_age: witness.settlement_age,
        },
        phase_records,
        provenance,
    })
}

/// Aggregate each observed episode once across cumulative D4 captures. This
/// readout-only lifetime view must not treat recapturing history as new flow.
fn aggregate_identity_profile(
    witnesses: &[&DiagnosticPortfolioWindowWitness],
) -> Option<D5SettlementProfile> {
    aggregate_identity_profile_filtered(witnesses, false)
}

fn aggregate_identity_profile_filtered(
    witnesses: &[&DiagnosticPortfolioWindowWitness],
    active_only: bool,
) -> Option<D5SettlementProfile> {
    let first = witnesses.first()?;
    let mut raw = D5FlowVector::zero();
    let mut provenance = D5FlowProvenance::default();
    let mut source_sets = [BTreeSet::new(), BTreeSet::new()];
    let mut phase_records = Vec::new();

    // `phase` repeats every year. Within a cumulative capture, distinguish
    // occurrences of each label, and keep community in the key because the
    // catchment diagnostic also uses this helper. Observation windows are
    // metadata, never episode identity.
    let mut ordered = witnesses.to_vec();
    ordered.sort_by_key(|witness| (witness.window, witness.community));
    let mut complete = BTreeMap::new();
    let mut incomplete = BTreeMap::new();
    let mut empty = BTreeMap::new();
    for witness in ordered {
        let mut occurrences = BTreeMap::<u16, usize>::new();
        for (position, phase) in witness.phases.iter().enumerate() {
            let occurrence = occurrences.entry(phase.phase).or_default();
            let key = (witness.community, phase.phase, *occurrence);
            *occurrence += 1;
            // Keep the first complete observation's window; a later capture
            // supplies the authoritative complete-history order and values.
            let entry = complete.entry(key).or_insert((witness, position, phase));
            entry.1 = position;
            entry.2 = phase;
            incomplete.remove(&key);
        }
        // D4 separates complete phases from debt without an epoch key. Give
        // outstanding debt the remaining occurrence slots of its label.
        // Completion fills a slot; debt still present in the newer capture
        // occupies a remaining slot instead of being forgiven. Omission
        // alone cannot clear previously observed debt.
        for debt in &witness.incomplete_phases {
            let occurrence = occurrences.entry(debt.phase).or_default();
            let key = (witness.community, debt.phase, *occurrence);
            *occurrence += 1;
            if !complete.contains_key(&key) {
                incomplete.entry(key).or_insert(D5PhaseRecord {
                    phase: debt.phase,
                    window: u32::from(witness.window),
                    raw: D5FlowVector::zero(),
                    completeness: D5PhaseCompleteness::Incomplete,
                });
            }
        }
        if witness.phases.is_empty() && witness.incomplete_phases.is_empty() {
            // An empty capture is missing evidence, not a fully observed
            // no-episode phase; later activity must not erase this window.
            empty
                .entry((witness.community, witness.window))
                .or_insert(D5PhaseRecord {
                    phase: 0,
                    window: u32::from(witness.window),
                    raw: D5FlowVector::zero(),
                    completeness: D5PhaseCompleteness::Incomplete,
                });
        }
    }
    let mut complete = complete.into_values().collect::<Vec<_>>();
    complete.sort_by_key(|(witness, position, _)| (witness.community, *position));
    for (witness, _, phase) in complete {
        let (phase_raw, phase_provenance) = flow_from_phase(witness.community, phase);
        merge_provenance_availability(&mut provenance, phase_provenance);
        for index in 0..2 {
            raw.inbound_magnitudes[index] += phase_raw.inbound_magnitudes[index];
            raw.outbound_magnitudes[index] += phase_raw.outbound_magnitudes[index];
            provenance.voluntary.inbound_magnitudes[index] +=
                phase_provenance.voluntary.inbound_magnitudes[index];
            provenance.coercive.inbound_magnitudes[index] +=
                phase_provenance.coercive.inbound_magnitudes[index];
            provenance.protection.inbound_magnitudes[index] +=
                phase_provenance.protection.inbound_magnitudes[index];
        }
        for attempt in &phase.exchange_attempts {
            if attempt.requester == witness.community
                && attempt.delivered > 0.0
                && let Some(counterparty) = attempt.counterparty
            {
                source_sets[resource_index(attempt.resource)].insert(counterparty);
            }
        }
        let record = record_from_complete_phase(phase, u32::from(witness.window), phase_raw);
        if !active_only || record.completeness != D5PhaseCompleteness::Quiescent {
            phase_records.push(record);
        }
    }
    phase_records.extend(incomplete.into_values());
    phase_records.extend(empty.into_values());
    if phase_records.is_empty() {
        return None;
    }
    raw.inbound_source_counts = [source_sets[0].len(), source_sets[1].len()];
    raw.inbound_distinct_source_count = source_sets.iter().flatten().collect::<BTreeSet<_>>().len();
    raw.inbound_availability = [D5ObservationAvailability::Available; 2];
    raw.outbound_availability = [D5ObservationAvailability::Available; 2];
    provenance.voluntary.inbound_source_counts = raw.inbound_source_counts;
    provenance.voluntary.inbound_distinct_source_count = raw.inbound_distinct_source_count;
    Some(D5SettlementProfile {
        settlement_id: first.community.0,
        raw,
        controls: D5ControlValues {
            throughput: raw
                .inbound_magnitudes
                .iter()
                .chain(raw.outbound_magnitudes.iter())
                .sum(),
            relation_count: raw.inbound_distinct_source_count,
            settlement_age: witnesses
                .iter()
                .map(|witness| witness.settlement_age)
                .fold(0.0, f64::max),
            ..D5ControlValues::default()
        },
        phase_records,
        provenance,
    })
}

fn catchment_sites(
    graph: &hornvale_topology::ConnectionGraph,
    origin: Vertex,
    radius: usize,
) -> BTreeSet<Vertex> {
    let mut sites = BTreeSet::from([origin]);
    let mut frontier = vec![origin];
    for _ in 0..radius {
        let mut next = Vec::new();
        for site in frontier {
            for edge in graph.edges(site) {
                if edge.conductance > 0.0 && sites.insert(edge.to) {
                    next.push(edge.to);
                }
            }
        }
        frontier = next;
    }
    sites
}

/// Pool the observed flow from communities in a one- or two-hop catchment.
/// This is deliberately an upper-bound probe, not D5 evidence: it measures
/// whether nearby communities collectively see the missing channels.
fn aggregate_catchment_profile(
    target: &DiagnosticPortfolioWindowWitness,
    witnesses: &[DiagnosticPortfolioWindowWitness],
    graph: &hornvale_topology::ConnectionGraph,
    radius: usize,
    active_only: bool,
) -> Option<D5SettlementProfile> {
    let sites = catchment_sites(graph, target.site, radius);
    let selected = witnesses
        .iter()
        .filter(|witness| sites.contains(&witness.site))
        .collect::<Vec<_>>();
    aggregate_identity_profile_filtered(&selected, active_only)
}

/// Mutation target: admitting a selected counterparty without a positive
/// delivery inflates realized source diversity with refused opportunities.
#[test]
fn refused_selected_counterparty_does_not_count_as_a_realized_source() {
    let community = BakeId(1);
    let delivered = ExchangeAttempt {
        requester: community,
        counterparty: Some(BakeId(2)),
        resource: SubsistenceResource::A,
        requested: 3.0,
        delivered: 3.0,
        statuses: vec![
            ExchangeStatus::Proposed,
            ExchangeStatus::Accepted,
            ExchangeStatus::Settled,
        ],
    };
    let refused = ExchangeAttempt {
        requester: community,
        counterparty: Some(BakeId(3)),
        resource: SubsistenceResource::A,
        requested: 2.0,
        delivered: 0.0,
        statuses: vec![ExchangeStatus::Proposed, ExchangeStatus::Refused],
    };
    let phase = DiagnosticPortfolioPhase {
        phase: 0,
        portfolio: DiagnosticPortfolioValues {
            imports: [3.0, 0.0],
            ..DiagnosticPortfolioValues::default()
        },
        exchange_attempts: vec![delivered.clone(), refused.clone()],
        mechanism_availability: D4MechanismAvailability::all_available(),
    };

    let (flow, provenance) = flow_from_phase(community, &phase);

    assert_eq!(flow.inbound_source_counts, [1, 0]);
    assert_eq!(flow.inbound_distinct_source_count, 1);
    assert_eq!(provenance.voluntary.inbound_source_counts, [1, 0]);
    assert_eq!(provenance.voluntary.inbound_distinct_source_count, 1);
    assert_eq!(phase.exchange_attempts, vec![delivered, refused]);
}

fn profile_from_witness(witness: &DiagnosticPortfolioWitness) -> Option<D5SettlementProfile> {
    let last = witness.phases.last()?;
    let (raw, provenance) = flow_from_phase(witness.community, last);
    let mut phase_records: Vec<_> = witness
        .phases
        .iter()
        .map(|phase| {
            let (raw, _) = flow_from_phase(witness.community, phase);
            record_from_complete_phase(phase, u32::from(phase.phase), raw)
        })
        .collect();
    phase_records.extend(witness.incomplete_phases.iter().map(|debt| D5PhaseRecord {
        phase: debt.phase,
        window: u32::from(debt.phase),
        raw: D5FlowVector::zero(),
        completeness: D5PhaseCompleteness::Incomplete,
    }));
    let throughput = raw
        .inbound_magnitudes
        .iter()
        .chain(raw.outbound_magnitudes.iter())
        .sum();
    Some(D5SettlementProfile {
        settlement_id: witness.community.0,
        raw,
        controls: D5ControlValues {
            population: 0.0,
            density: 0.0,
            throughput,
            catchment_size: 0.0,
            settlement_age: 0.0,
            relation_count: raw.inbound_distinct_source_count,
        },
        phase_records,
        provenance,
    })
}

fn build_live(seed: u64) -> ExchangeTreatmentBuild {
    let components = WorldComponents::assemble().expect("canonical components assemble");
    build_world_with_exchange_treatment(
        Seed(seed),
        &SkyPins::default(),
        &TerrainPins::default(),
        &SettlementPins::default(),
        &components,
        ExchangeTreatment::Enabled,
    )
    .expect("fixed D5 probe seed builds")
}

fn build_live_span(seed: u64, start_year: f64, end_year: f64) -> ExchangeTreatmentBuild {
    let components = WorldComponents::assemble().expect("canonical components assemble");
    hornvale_worldgen::build_world_with_exchange_treatment_and_years(
        Seed(seed),
        &SkyPins::default(),
        &TerrainPins::default(),
        &SettlementPins::default(),
        &components,
        ExchangeTreatment::Enabled,
        start_year,
        end_year,
    )
    .expect("fixed D5 prehistory probe seed builds")
}

fn build_live_span_with_genesis_scale(
    seed: u64,
    start_year: f64,
    end_year: f64,
    genesis_scale: f64,
) -> ExchangeTreatmentBuild {
    let components = WorldComponents::assemble().expect("canonical components assemble");
    hornvale_worldgen::build_world_with_exchange_treatment_and_years_and_genesis_scale(
        Seed(seed),
        &SkyPins::default(),
        &TerrainPins::default(),
        &SettlementPins::default(),
        &components,
        ExchangeTreatment::Enabled,
        start_year,
        end_year,
        genesis_scale,
    )
    .expect("fixed D5 population-scale probe seed builds")
}

fn build_live_span_with_genesis_scale_and_composition(
    seed: u64,
    start_year: f64,
    end_year: f64,
    genesis_scale: f64,
    composition: SubsistenceCompositionTreatment,
) -> ExchangeTreatmentBuild {
    build_live_span_with_genesis_scale_and_exchange_and_composition(
        seed,
        start_year,
        end_year,
        genesis_scale,
        ExchangeTreatment::Enabled,
        composition,
    )
}

fn build_live_span_with_genesis_scale_and_exchange_and_composition(
    seed: u64,
    start_year: f64,
    end_year: f64,
    genesis_scale: f64,
    exchange_treatment: ExchangeTreatment,
    composition: SubsistenceCompositionTreatment,
) -> ExchangeTreatmentBuild {
    let components = WorldComponents::assemble().expect("canonical components assemble");
    hornvale_worldgen::build_world_with_exchange_treatment_and_years_and_genesis_scale_and_composition(
        Seed(seed),
        &SkyPins::default(),
        &TerrainPins::default(),
        &SettlementPins::default(),
        &components,
        exchange_treatment,
        start_year,
        end_year,
        genesis_scale,
        composition,
    )
    .expect("fixed D5 composition probe seed builds")
}

fn live_report(seed: u64) -> Report {
    let built = build_live(seed);
    let live: BTreeMap<_, _> = built
        .history
        .records
        .iter()
        .filter(|record| record.core.is_alive())
        .map(|record| (record.community, record.core.site))
        .collect();
    let mut witnesses: BTreeMap<_, Vec<_>> = BTreeMap::new();
    for witness in &built.history.diagnostic_portfolios {
        witnesses
            .entry(witness.community)
            .or_default()
            .push(witness);
    }
    let mut branches = JoinBranches::default();
    let mut profiles = Vec::new();
    for (&community, &site) in &live {
        let Some(rows) = witnesses.get(&community) else {
            branches.missing.push(community.0);
            continue;
        };
        if rows.len() != 1 {
            branches.duplicate.push(community.0);
            continue;
        }
        if rows[0].site != site {
            branches.site_mismatch.push(community.0);
            continue;
        }
        if let Some(profile) = profile_from_witness(rows[0]) {
            profiles.push(profile);
        } else {
            branches.incomplete.push(community.0);
            if !rows[0].incomplete_phases.is_empty() {
                branches
                    .incomplete_debt
                    .insert(community.0, rows[0].incomplete_phases.clone());
            }
        }
    }
    branches.orphan = witnesses
        .keys()
        .filter(|community| !live.contains_key(community))
        .map(|community| community.0)
        .collect();
    let regimes = profiles
        .iter()
        .flat_map(|profile| profile.phase_records.iter().map(|record| record.phase))
        .collect::<BTreeSet<_>>()
        .len();
    let mut report = summarize(seed, live.len(), profiles, regimes);
    report.branches = branches;
    if !report.branches.missing.is_empty()
        || !report.branches.incomplete.is_empty()
        || !report.branches.duplicate.is_empty()
        || !report.branches.orphan.is_empty()
        || !report.branches.site_mismatch.is_empty()
    {
        report.verdict = D5ApexVerdict::MixedOrUnderpowered;
    }
    report
}

fn live_window_report(seed: u64) -> LiveWindowReport {
    live_window_report_from_build(seed, build_live(seed))
}

fn complete_only_multi_window_report(built: &ExchangeTreatmentBuild) -> MultiWindowReport {
    filtered_multi_window_report(built, false)
}

fn active_only_multi_window_report(built: &ExchangeTreatmentBuild) -> MultiWindowReport {
    filtered_multi_window_report(built, true)
}

fn filtered_multi_window_report(
    built: &ExchangeTreatmentBuild,
    active_only: bool,
) -> MultiWindowReport {
    let observations: Vec<_> = built
        .history
        .diagnostic_portfolio_windows
        .iter()
        .map(|witness| {
            let mut profile = profile_from_window_witness(witness);
            profile.profile.phase_records.retain(|record| {
                matches!(
                    record.completeness,
                    D5PhaseCompleteness::Complete | D5PhaseCompleteness::Quiescent
                ) && (!active_only
                    || record
                        .raw
                        .inbound_magnitudes
                        .iter()
                        .chain(record.raw.outbound_magnitudes.iter())
                        .sum::<f64>()
                        > 0.0)
            });
            profile
        })
        .collect();
    let regimes = observations
        .iter()
        .flat_map(|observation| {
            observation
                .profile
                .phase_records
                .iter()
                .map(|record| record.phase)
        })
        .collect::<BTreeSet<_>>()
        .len();
    reduce_windows(observations, regimes)
}

fn live_window_report_from_build(seed: u64, built: ExchangeTreatmentBuild) -> LiveWindowReport {
    let mut observations = Vec::new();
    let mut summaries = Vec::new();
    let mut by_window = BTreeMap::<u16, Vec<&DiagnosticPortfolioWindowWitness>>::new();
    for witness in &built.history.diagnostic_portfolio_windows {
        by_window.entry(witness.window).or_default().push(witness);
    }

    for (window, witnesses) in by_window {
        let observation_time = witnesses
            .first()
            .map(|witness| witness.observation_time)
            .expect("window has at least one witness");
        let live: BTreeMap<_, _> = built
            .history
            .records
            .iter()
            .filter(|record| {
                record.core.founded <= observation_time
                    && record
                        .core
                        .ended
                        // Windows are captured immediately before their epoch
                        // runs, so a same-time close has not happened yet.
                        .is_none_or(|ended| ended >= observation_time)
            })
            .map(|record| (record.community, record.core.site))
            .collect();
        let mut witness_by_community =
            BTreeMap::<BakeId, Vec<&DiagnosticPortfolioWindowWitness>>::new();
        for witness in witnesses {
            witness_by_community
                .entry(witness.community)
                .or_default()
                .push(witness);
        }

        let mut branches = JoinBranches::default();
        let mut profiles = Vec::new();
        let mut complete = 0;
        let mut incomplete = 0;
        let mut no_observed_phase = 0;
        let mut too_young = 0;
        let mut no_productive_capacity = 0;
        let mut had_phase_opportunity = 0;
        let mut zero_exchange_partners = 0;
        for (&community, &site) in &live {
            let Some(rows) = witness_by_community.get(&community) else {
                branches.missing.push(community.0);
                continue;
            };
            if rows.len() != 1 {
                branches.duplicate.push(community.0);
                continue;
            }
            let witness = rows[0];
            if witness.site != site {
                branches.site_mismatch.push(community.0);
                continue;
            }
            let is_complete = !witness.phases.is_empty() && witness.incomplete_phases.is_empty();
            if is_complete {
                complete += 1;
            } else {
                incomplete += 1;
                branches.incomplete.push(community.0);
                if witness.opportunity.eligible_exchange_partners == 0 {
                    zero_exchange_partners += 1;
                }
                if witness.phases.is_empty() && witness.incomplete_phases.is_empty() {
                    no_observed_phase += 1;
                    if witness.opportunity.prior_epoch_count == 0 {
                        too_young += 1;
                    } else if witness.opportunity.productive_capacity <= 0.0 {
                        no_productive_capacity += 1;
                    } else {
                        had_phase_opportunity += 1;
                    }
                }
                if !witness.incomplete_phases.is_empty() {
                    branches
                        .incomplete_debt
                        .insert(community.0, witness.incomplete_phases.clone());
                }
            }
            profiles.push(profile_from_window_witness(witness));
        }
        branches.orphan = witness_by_community
            .keys()
            .filter(|community| !live.contains_key(community))
            .map(|community| community.0)
            .collect();

        let regimes = profiles
            .iter()
            .flat_map(|profile| {
                profile
                    .profile
                    .phase_records
                    .iter()
                    .map(|record| record.phase)
            })
            .collect::<BTreeSet<_>>()
            .len();
        let mut report = reduce_window(window, profiles.clone(), regimes);
        if !branches.missing.is_empty()
            || !branches.incomplete.is_empty()
            || !branches.duplicate.is_empty()
            || !branches.orphan.is_empty()
            || !branches.site_mismatch.is_empty()
        {
            report.verdict = D5ApexVerdict::MixedOrUnderpowered;
        }
        observations.extend(profiles);
        summaries.push(LiveWindowSummary {
            report,
            branches,
            alive_denominator: live.len(),
            joined: complete + incomplete,
            complete,
            incomplete,
            no_observed_phase,
            too_young,
            no_productive_capacity,
            had_phase_opportunity,
            zero_exchange_partners,
        });
    }

    summaries.sort_by_key(|summary| summary.report.window);
    let regimes = observations
        .iter()
        .flat_map(|observation| {
            observation
                .profile
                .phase_records
                .iter()
                .map(|record| record.phase)
        })
        .collect::<BTreeSet<_>>()
        .len();
    let mut across = reduce_windows(observations, regimes);
    if summaries.iter().any(|summary| {
        !summary.branches.missing.is_empty()
            || !summary.branches.incomplete.is_empty()
            || !summary.branches.duplicate.is_empty()
            || !summary.branches.orphan.is_empty()
            || !summary.branches.site_mismatch.is_empty()
    }) {
        across.verdict = D5ApexVerdict::MixedOrUnderpowered;
    }
    LiveWindowReport {
        seed,
        windows: summaries,
        across,
    }
}

fn cumulative_window_fixture(window: u16) -> DiagnosticPortfolioWindowWitness {
    DiagnosticPortfolioWindowWitness {
        window,
        observation_time: f64::from(window),
        community: BakeId(1),
        site: Vertex(0),
        settlement_age: f64::from(window),
        opportunity: hornvale_worldgen::DiagnosticPortfolioOpportunity {
            population: 12.0,
            productive_capacity: 4.0,
            prior_epoch_count: 1,
            eligible_exchange_partners: 2,
        },
        phases: vec![DiagnosticPortfolioPhase {
            phase: 0,
            portfolio: DiagnosticPortfolioValues {
                imports: [6.0, 4.0],
                voluntary_exchange: [2.0, 3.0],
                ..DiagnosticPortfolioValues::default()
            },
            exchange_attempts: vec![
                ExchangeAttempt {
                    requester: BakeId(1),
                    counterparty: Some(BakeId(2)),
                    resource: SubsistenceResource::A,
                    requested: 6.0,
                    delivered: 6.0,
                    statuses: vec![ExchangeStatus::Settled],
                },
                ExchangeAttempt {
                    requester: BakeId(1),
                    counterparty: Some(BakeId(3)),
                    resource: SubsistenceResource::B,
                    requested: 4.0,
                    delivered: 4.0,
                    statuses: vec![ExchangeStatus::Settled],
                },
            ],
            mechanism_availability: D4MechanismAvailability::all_available(),
        }],
        incomplete_phases: Vec::new(),
    }
}

#[test]
fn provenance_availability_merge_uses_the_strongest_debt() {
    // Break caught: merging an available observation clears earlier debt,
    // or incomplete evidence weakens an unavailable channel.
    use D5ObservationAvailability::{Available, Incomplete, Unavailable};
    for (left, right, expected) in [
        (Available, Available, Available),
        (Available, Incomplete, Incomplete),
        (Available, Unavailable, Unavailable),
        (Incomplete, Available, Incomplete),
        (Incomplete, Incomplete, Incomplete),
        (Incomplete, Unavailable, Unavailable),
        (Unavailable, Available, Unavailable),
        (Unavailable, Incomplete, Unavailable),
        (Unavailable, Unavailable, Unavailable),
    ] {
        let vector = |availability| D5FlowVector {
            inbound_availability: [availability; 2],
            outbound_availability: [availability; 2],
            ..D5FlowVector::zero()
        };
        let mut aggregate = D5FlowProvenance {
            voluntary: vector(left),
            coercive: vector(left),
            protection: vector(left),
        };
        let observation = D5FlowProvenance {
            voluntary: vector(right),
            coercive: vector(right),
            protection: vector(right),
        };
        merge_provenance_availability(&mut aggregate, observation);
        for channel in [
            aggregate.voluntary,
            aggregate.coercive,
            aggregate.protection,
        ] {
            assert_eq!(channel.inbound_availability, [expected; 2]);
            assert_eq!(channel.outbound_availability, [expected; 2]);
        }
    }
}

#[test]
fn provenance_availability_survives_window_and_lifetime_aggregation() {
    // Break caught: zero-valued imposed channels with temporal debt become
    // falsely available when pooled, including after a fully observed phase.
    for quiet_debt in [false, true] {
        let mut early = cumulative_window_fixture(0);
        let debt = &mut early.phases[0];
        debt.mechanism_availability.coercive_transfer =
            D4Availability::Debt(hornvale_worldgen::D4AxisDebt::Temporal);
        debt.mechanism_availability.protection_access =
            D4Availability::Debt(hornvale_worldgen::D4AxisDebt::Temporal);
        if quiet_debt {
            debt.portfolio = DiagnosticPortfolioValues::default();
            debt.exchange_attempts.clear();
        }
        let (raw, provenance) = flow_from_phase(early.community, debt);
        assert_eq!(
            raw.inbound_availability,
            [D5ObservationAvailability::Available; 2]
        );
        assert_eq!(
            provenance.coercive.inbound_availability,
            [D5ObservationAvailability::Unavailable; 2]
        );
        assert_eq!(
            provenance.protection.inbound_availability,
            [D5ObservationAvailability::Unavailable; 2]
        );

        for debt_first in [true, false] {
            let mut later = cumulative_window_fixture(1);
            later.phases[0].phase = 1;
            if debt_first {
                later.phases.insert(0, early.phases[0].clone());
            } else {
                later.phases.push(early.phases[0].clone());
            }
            let profiles = [
                aggregate_window_profile(&later).unwrap(),
                aggregate_identity_profile_filtered(&[&early, &later], false).unwrap(),
                aggregate_identity_profile_filtered(&[&early, &later], true).unwrap(),
            ];
            assert_eq!(
                profiles.each_ref().map(|profile| (
                    profile.provenance.coercive.inbound_availability,
                    profile.provenance.protection.inbound_availability,
                )),
                [(
                    [D5ObservationAvailability::Unavailable; 2],
                    [D5ObservationAvailability::Unavailable; 2]
                ); 3]
            );
            for profile in profiles {
                assert_eq!(
                    profile.raw.inbound_availability,
                    [D5ObservationAvailability::Available; 2]
                );
                assert_eq!(
                    profile.raw.outbound_availability,
                    [D5ObservationAvailability::Available; 2]
                );
                assert_eq!(
                    profile.provenance.voluntary.inbound_availability,
                    [D5ObservationAvailability::Available; 2]
                );
                let evidence = d5_convergence_evidence(&profile);
                assert!(evidence.branches.contains(&D5EvidenceBranch::Unavailable));
                assert!(!evidence.branches.contains(&D5EvidenceBranch::Adequate));
            }
        }
    }
}

#[test]
fn one_counterparty_across_both_resources_stays_one_source_at_every_boundary() {
    // Break caught: summing the per-resource sets turns one supplier into
    // two union-level sources and falsely clears D5's source requirement.
    let mut witness = cumulative_window_fixture(0);
    witness.phases[0].exchange_attempts[1].counterparty = Some(BakeId(2));
    let (raw, provenance) = flow_from_phase(witness.community, &witness.phases[0]);
    assert_eq!(raw.inbound_source_counts, [1, 1]);
    assert_eq!(raw.inbound_distinct_source_count, 1);
    assert_eq!(provenance.voluntary.inbound_distinct_source_count, 1);

    let profiles = [
        profile_from_window_witness(&witness).profile,
        aggregate_window_profile(&witness).unwrap(),
        aggregate_identity_profile_filtered(&[&witness], false).unwrap(),
        aggregate_identity_profile_filtered(&[&witness], true).unwrap(),
    ];
    assert_eq!(
        profiles
            .each_ref()
            .map(|profile| profile.raw.inbound_distinct_source_count),
        [1; 4]
    );
    for profile in profiles {
        assert_eq!(profile.raw.inbound_source_counts, [1, 1]);
        assert_eq!(profile.provenance.voluntary.inbound_source_counts, [1, 1]);
        assert_eq!(
            profile.provenance.voluntary.inbound_distinct_source_count,
            1
        );
        let evidence = d5_convergence_evidence(&profile);
        assert_eq!(evidence.source_diversity, 1);
        assert_eq!(evidence.type_diversity, 2);
        assert_eq!(
            evidence.branches,
            [D5EvidenceBranch::InsufficientSourceDiversity]
        );
    }
}

#[test]
fn cumulative_snapshots_do_not_multiply_one_episode() {
    // Break caught: appending cumulative captures turns one delivery into
    // two deliveries and manufactures seasonal recurrence.
    let early = cumulative_window_fixture(0);
    let later = cumulative_window_fixture(1);
    for active_only in [false, true] {
        let profile = aggregate_identity_profile_filtered(&[&early, &later], active_only).unwrap();
        assert_eq!(profile.raw.inbound_magnitudes, [6.0, 4.0]);
        assert_eq!(profile.raw.outbound_magnitudes, [2.0, 3.0]);
        assert_eq!(profile.provenance.voluntary.inbound_magnitudes, [6.0, 4.0]);
        assert_eq!(profile.raw.inbound_source_counts, [1, 1]);
        assert_eq!(
            profile.provenance.voluntary.inbound_distinct_source_count,
            2
        );
        assert_eq!(profile.controls.throughput, 15.0);
        assert_eq!(profile.phase_records.len(), 1);
        assert_eq!(
            d5_convergence_evidence(&profile).recurrence,
            D5Recurrence::Transient
        );
        assert_eq!(
            aggregate_identity_profile_filtered(&[&later, &early], active_only).unwrap(),
            profile
        );
    }
}

#[test]
fn cumulative_snapshots_upgrade_phase_debt_but_retain_unresolved_and_empty_debt() {
    // Break caught: an upgraded episode keeps its obsolete refusal, or
    // selecting only the last capture silently drops unresolved/empty debt.
    let later = cumulative_window_fixture(1);
    let mut early = cumulative_window_fixture(0);
    early.phases.clear();
    early.incomplete_phases = vec![DiagnosticPortfolioPhaseDebt {
        phase: 0,
        production_observed: true,
        exchange_observed: false,
        shortfall_observed: false,
    }];
    for active_only in [false, true] {
        let profile = aggregate_identity_profile_filtered(&[&early, &later], active_only).unwrap();
        assert_eq!(profile.phase_records.len(), 1);
        assert_eq!(
            profile.phase_records[0].completeness,
            D5PhaseCompleteness::Complete
        );
        assert_eq!(
            d5_convergence_evidence(&profile).branches,
            [D5EvidenceBranch::Adequate]
        );
    }
    early.incomplete_phases.push(DiagnosticPortfolioPhaseDebt {
        phase: 1,
        ..early.incomplete_phases[0]
    });
    let mut empty = cumulative_window_fixture(2);
    empty.phases.clear();
    for active_only in [false, true] {
        let profile =
            aggregate_identity_profile_filtered(&[&early, &later, &empty], active_only).unwrap();
        assert_eq!(profile.raw.inbound_magnitudes, [6.0, 4.0]);
        assert_eq!(profile.phase_records.len(), 3);
        assert_eq!(
            profile
                .phase_records
                .iter()
                .filter(|record| record.completeness == D5PhaseCompleteness::Incomplete)
                .map(|record| (record.window, record.phase))
                .collect::<BTreeSet<_>>(),
            BTreeSet::from([(0, 1), (2, 0)])
        );
        assert!(
            d5_convergence_evidence(&profile)
                .branches
                .contains(&D5EvidenceBranch::Incomplete)
        );
    }
}

#[test]
fn cumulative_snapshots_keep_repeated_phase_labels_in_history_order() {
    // Break caught: keying only on the within-year phase erases later years,
    // while sorting by the label groups phases instead of preserving time.
    let early = cumulative_window_fixture(0);
    let mut later = cumulative_window_fixture(1);
    let mut next_phase = later.phases[0].clone();
    next_phase.phase = 1;
    later.phases.push(next_phase);
    later.phases.push(early.phases[0].clone());
    let profile = aggregate_identity_profile(&[&early, &later]).unwrap();
    assert_eq!(profile.raw.inbound_magnitudes, [18.0, 12.0]);
    assert_eq!(
        profile
            .phase_records
            .iter()
            .map(|record| record.phase)
            .collect::<Vec<_>>(),
        vec![0, 1, 0]
    );
}

#[test]
fn cumulative_snapshots_keep_same_phase_debt_when_a_new_episode_completes() {
    // Break caught: a completed phase with the same seasonal label forgives
    // debt that the later cumulative snapshot still explicitly carries.
    let mut early = cumulative_window_fixture(0);
    early.phases.clear();
    early.incomplete_phases.push(DiagnosticPortfolioPhaseDebt {
        phase: 0,
        production_observed: true,
        exchange_observed: false,
        shortfall_observed: false,
    });
    let mut later = cumulative_window_fixture(1);
    later.incomplete_phases = early.incomplete_phases.clone();
    let profile = aggregate_identity_profile(&[&early, &later]).unwrap();
    assert_eq!(profile.phase_records.len(), 2);
    assert!(
        d5_convergence_evidence(&profile)
            .branches
            .contains(&D5EvidenceBranch::Incomplete)
    );
}

#[test]
fn complete_d4_quiescence_uses_production_recurrence_and_retains_refusals() {
    // Break caught: the D4 adapter cannot distinguish fully observed quiet
    // phases from debt, or the lifetime join silently drops refused windows.
    let quiet = DiagnosticPortfolioPhase {
        phase: 0,
        portfolio: DiagnosticPortfolioValues::default(),
        exchange_attempts: Vec::new(),
        mechanism_availability: D4MechanismAvailability::all_available(),
    };
    let active = DiagnosticPortfolioPhase {
        phase: 1,
        portfolio: DiagnosticPortfolioValues {
            imports: [6.0, 4.0],
            ..DiagnosticPortfolioValues::default()
        },
        exchange_attempts: vec![
            ExchangeAttempt {
                requester: BakeId(1),
                counterparty: Some(BakeId(2)),
                resource: SubsistenceResource::A,
                requested: 6.0,
                delivered: 6.0,
                statuses: vec![ExchangeStatus::Settled],
            },
            ExchangeAttempt {
                requester: BakeId(1),
                counterparty: Some(BakeId(3)),
                resource: SubsistenceResource::B,
                requested: 4.0,
                delivered: 4.0,
                statuses: vec![ExchangeStatus::Settled],
            },
        ],
        ..quiet.clone()
    };
    let mut witness = DiagnosticPortfolioWindowWitness {
        window: 0,
        observation_time: 5.0,
        community: BakeId(1),
        site: Vertex(0),
        settlement_age: 5.0,
        opportunity: hornvale_worldgen::DiagnosticPortfolioOpportunity {
            population: 12.0,
            productive_capacity: 4.0,
            prior_epoch_count: 1,
            eligible_exchange_partners: 2,
        },
        phases: vec![quiet.clone(), active, quiet.clone()],
        incomplete_phases: Vec::new(),
    };
    let aggregate = aggregate_identity_profile(&[&witness]).unwrap();
    assert_eq!(aggregate.phase_records.len(), 3);
    let evidence = d5_convergence_evidence(&aggregate);
    assert_eq!(evidence.branches, vec![D5EvidenceBranch::Adequate]);
    assert_eq!(evidence.recurrence, D5Recurrence::Transient);
    let window_evidence = d5_convergence_evidence(&aggregate_window_profile(&witness).unwrap());
    assert_eq!(window_evidence.branches, vec![D5EvidenceBranch::Adequate]);
    assert_eq!(window_evidence.recurrence, D5Recurrence::Transient);
    assert_eq!(
        d5_convergence_evidence(&profile_from_window_witness(&witness).profile).recurrence,
        D5Recurrence::Transient
    );

    for (production_observed, exchange_observed, shortfall_observed) in [
        (false, true, true),
        (true, false, true),
        (true, true, false),
    ] {
        witness.incomplete_phases = vec![DiagnosticPortfolioPhaseDebt {
            phase: 2,
            production_observed,
            exchange_observed,
            shortfall_observed,
        }];
        for profile in [
            aggregate_identity_profile(&[&witness]).unwrap(),
            aggregate_window_profile(&witness).unwrap(),
            profile_from_witness(&DiagnosticPortfolioWitness {
                community: witness.community,
                site: witness.site,
                phases: witness.phases.clone(),
                incomplete_phases: witness.incomplete_phases.clone(),
            })
            .unwrap(),
        ] {
            let evidence = d5_convergence_evidence(&profile);
            assert!(evidence.branches.contains(&D5EvidenceBranch::Incomplete));
            assert_eq!(evidence.recurrence, D5Recurrence::Incomplete);
        }
    }
    witness.incomplete_phases.clear();
    witness.phases[0].mechanism_availability.imports =
        D4Availability::Debt(hornvale_worldgen::D4AxisDebt::Temporal);
    let evidence = d5_convergence_evidence(&aggregate_identity_profile(&[&witness]).unwrap());
    assert!(evidence.branches.contains(&D5EvidenceBranch::Unavailable));
    assert_eq!(evidence.recurrence, D5Recurrence::Incomplete);

    witness.phases[0].mechanism_availability.voluntary_exchange =
        D4Availability::Debt(hornvale_worldgen::D4AxisDebt::Temporal);
    let evidence = d5_convergence_evidence(&aggregate_identity_profile(&[&witness]).unwrap());
    assert!(evidence.branches.contains(&D5EvidenceBranch::Unavailable));
    assert_eq!(evidence.recurrence, D5Recurrence::Incomplete);

    witness.phases[0] = quiet.clone();
    let mut empty = witness.clone();
    empty.window = 1;
    empty.phases.clear();
    let evidence =
        d5_convergence_evidence(&aggregate_identity_profile(&[&witness, &empty]).unwrap());
    assert!(evidence.branches.contains(&D5EvidenceBranch::Incomplete));
    assert_eq!(evidence.recurrence, D5Recurrence::Incomplete);

    witness.phases = vec![quiet];
    let profile = aggregate_identity_profile(&[&witness]).unwrap();
    let evidence = d5_convergence_evidence(&profile);
    assert!(evidence.branches.contains(&D5EvidenceBranch::Zero));
    assert!(!evidence.branches.contains(&D5EvidenceBranch::Incomplete));
    assert!(!evidence.branches.contains(&D5EvidenceBranch::Adequate));
    assert_eq!(
        d5_apex_verdict(
            &d5_compare_peers(&[profile]),
            D5RegimeEvidence {
                distinct_regimes: 0
            }
        ),
        D5ApexVerdict::MixedOrUnderpowered
    );
}

#[test]
fn fixture_branches_keep_empty_zero_isolated_and_coercive_explicit() {
    let zero = profile(1, D5FlowVector::zero(), &[(0, D5FlowVector::zero())]);
    let coerced_raw = flow([6.0, 4.0], [3, 2], 5);
    let coerced = D5SettlementProfile {
        provenance: D5FlowProvenance {
            coercive: coerced_raw,
            ..D5FlowProvenance::default()
        },
        ..profile(2, coerced_raw, &[(0, coerced_raw)])
    };
    let report = summarize(1, 3, vec![zero, coerced], 0);

    assert!(report.branches.isolated.contains(&1));
    assert!(
        report.evidence[0]
            .branches
            .contains(&D5EvidenceBranch::Zero)
    );
    assert!(
        report.evidence[1]
            .branches
            .contains(&D5EvidenceBranch::CoerciveOnly)
    );
    assert!(
        report.evidence[0]
            .branches
            .contains(&D5EvidenceBranch::Incomplete)
    );
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);
}

#[test]
fn fixture_requires_multiple_adequate_settlements_and_regimes() {
    let report = summarize(7, 2, adequate_pair(), 1);
    assert_eq!(report.denominator, 2);
    assert_eq!(report.evidence.len(), 2);
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);

    let report = summarize(7, 2, adequate_pair(), 2);
    assert_eq!(report.verdict, D5ApexVerdict::TransientApex);
}

#[test]
fn fixture_distinguishes_same_phase_and_cross_phase_recurrence() {
    let mut same_phase = adequate_pair();
    let apex = same_phase[0].raw;
    let peer = same_phase[1].raw;
    same_phase[0].phase_records = vec![
        D5PhaseRecord {
            phase: 0,
            window: 0,
            raw: apex,
            completeness: D5PhaseCompleteness::Complete,
        },
        D5PhaseRecord {
            phase: 1,
            window: 1,
            raw: peer,
            completeness: D5PhaseCompleteness::Complete,
        },
        D5PhaseRecord {
            phase: 0,
            window: 2,
            raw: apex,
            completeness: D5PhaseCompleteness::Complete,
        },
        D5PhaseRecord {
            phase: 1,
            window: 3,
            raw: peer,
            completeness: D5PhaseCompleteness::Complete,
        },
    ];
    same_phase[1].phase_records = same_phase[0].phase_records.clone();
    assert_eq!(
        summarize(1, 2, same_phase, 2).verdict,
        D5ApexVerdict::SeasonalApexCandidate
    );

    let mut cross_phase = adequate_pair();
    for item in &mut cross_phase {
        item.phase_records = vec![
            D5PhaseRecord {
                phase: 0,
                window: 0,
                raw: item.raw,
                completeness: D5PhaseCompleteness::Complete,
            },
            D5PhaseRecord {
                phase: 1,
                window: 1,
                raw: item.raw,
                completeness: D5PhaseCompleteness::Complete,
            },
        ];
    }
    assert_eq!(
        summarize(2, 2, cross_phase, 2).verdict,
        D5ApexVerdict::PersistentApexCandidate
    );
}

#[test]
fn fixture_mixed_and_missing_join_denominators_do_not_pool_into_a_positive() {
    let mut profiles = adequate_pair();
    profiles.push(profile(
        3,
        flow([0.0, 0.0], [0, 0], 0),
        &[(0, D5FlowVector::zero())],
    ));
    let report = summarize(3, 4, profiles, 2);
    assert_eq!(report.denominator, 4);
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);

    let branches = JoinBranches {
        missing: vec![4],
        duplicate: vec![2],
        ..JoinBranches::default()
    };
    assert_eq!(branches.missing, vec![4]);
    assert_eq!(branches.duplicate, vec![2]);
}

#[test]
fn fixture_evidence_is_stably_ordered_by_settlement_identity() {
    let mut profiles = adequate_pair();
    profiles.reverse();
    let evidence = summarize(6, 2, profiles, 2).evidence;
    let ids: Vec<_> = evidence.iter().map(|item| item.settlement_id).collect();
    assert_eq!(ids, vec![1, 2]);
}

#[test]
fn fixture_covers_flat_and_control_collapse_verdicts() {
    let raw = flow([6.0, 4.0], [3, 2], 5);
    let flat = summarize(
        4,
        2,
        vec![profile(1, raw, &[(0, raw)]), profile(2, raw, &[(0, raw)])],
        2,
    );
    assert_eq!(flat.verdict, D5ApexVerdict::NoRealizedApex);

    let mut collapsed = adequate_pair();
    collapsed[0].controls.population = 200.0;
    let report = summarize(5, 2, collapsed, 2);
    assert_eq!(report.verdict, D5ApexVerdict::MeasurementCollapse);
}

#[test]
fn fixture_covers_unavailable_and_malformed_refusals() {
    let mut unavailable = profile(1, flow([6.0, 4.0], [3, 2], 5), &[]);
    unavailable.raw.inbound_availability[0] = D5ObservationAvailability::Unavailable;
    let unavailable_evidence = d5_compare_peers(&[unavailable])[0].clone();
    assert!(
        unavailable_evidence
            .branches
            .contains(&D5EvidenceBranch::Unavailable)
    );

    let malformed_raw = flow([f64::NAN, 4.0], [3, 2], 5);
    let malformed = profile(2, malformed_raw, &[(0, malformed_raw)]);
    let malformed_evidence = d5_compare_peers(&[malformed])[0].clone();
    assert!(
        malformed_evidence
            .branches
            .contains(&D5EvidenceBranch::Malformed)
    );
}

#[test]
fn live_d4_witness_join_has_a_per_seed_denominator() {
    let report = live_report(1);
    assert!(report.denominator > 0);
    assert!(report.evidence.len() <= report.denominator);
    assert!(report.branches.duplicate.is_empty());
    assert_eq!(
        report.evidence.len() + report.branches.missing.len() + report.branches.incomplete.len(),
        report.denominator
    );
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);
}

#[test]
fn mutation_of_source_diversity_or_phase_identity_refuses_the_apex() {
    let mut source_mutation = adequate_pair();
    source_mutation[0].raw.inbound_distinct_source_count = 1;
    source_mutation[0]
        .provenance
        .voluntary
        .inbound_distinct_source_count = 1;
    let report = summarize(8, 2, source_mutation, 2);
    assert!(
        report.evidence[1]
            .branches
            .contains(&D5EvidenceBranch::UnderpoweredPeers)
    );
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);

    let mut phase_mutation = adequate_pair();
    for profile in &mut phase_mutation {
        profile.phase_records.clear();
    }
    let report = summarize(9, 2, phase_mutation, 2);
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);
}

#[test]
fn reduction_is_deterministic_and_does_not_mutate_a_second_observation() {
    let first = live_report(2);
    let second = live_report(2);
    assert_eq!(first, second);
    assert_eq!(first.verdict, D5ApexVerdict::MixedOrUnderpowered);
}

#[test]
fn live_empty_portfolios_are_not_missing_witnesses() {
    let report = live_report(1);

    assert!(
        report.branches.missing.is_empty(),
        "empty portfolio observations must be reported as incomplete, not absent"
    );
    assert_eq!(report.branches.incomplete.len(), 13);
    assert!(report.branches.incomplete_debt.is_empty());
    assert!(report.branches.incomplete_debt.values().flatten().all(
        |debt| debt.production_observed && debt.exchange_observed && !debt.shortfall_observed
    ));
}

#[test]
fn windowed_reduction_keeps_incomplete_early_window_out_of_later_adequacy() {
    let raw = flow([6.0, 4.0], [3, 2], 5);
    let early = WindowProfile {
        window: 0,
        settlement_age: 1.0,
        profile: D5SettlementProfile {
            phase_records: vec![D5PhaseRecord {
                phase: 0,
                window: 0,
                raw,
                completeness: D5PhaseCompleteness::Incomplete,
            }],
            ..profile(1, raw, &[])
        },
    };
    let later = WindowProfile {
        window: 1,
        settlement_age: 5.0,
        profile: profile(1, raw, &[(0, raw)]),
    };
    let later_peer = WindowProfile {
        window: 1,
        settlement_age: 5.0,
        profile: profile(
            2,
            flow([4.0, 2.0], [2, 1], 3),
            &[(0, flow([4.0, 2.0], [2, 1], 3))],
        ),
    };

    let report = reduce_windows(vec![later, early, later_peer], 1);

    assert_eq!(
        report
            .windows
            .iter()
            .map(|window| window.window)
            .collect::<Vec<_>>(),
        vec![0, 1]
    );
    assert_eq!(report.windows[0].settlement_ages[&1], 1.0);
    assert!(
        report.windows[0].evidence[0]
            .branches
            .contains(&D5EvidenceBranch::Incomplete)
    );
    assert_eq!(report.windows[1].settlement_ages[&1], 5.0);
    assert_eq!(
        report.windows[1].evidence[0].branches,
        vec![D5EvidenceBranch::Adequate]
    );
    assert_eq!(report.recurrence[&1], D5Recurrence::Incomplete);
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);
}

#[test]
fn windowed_witness_conversion_preserves_identity_age_and_incomplete_debt() {
    let report = reduce_window_witnesses(
        vec![DiagnosticPortfolioWindowWitness {
            window: 3,
            observation_time: 12.0,
            community: BakeId(7),
            site: Vertex(0),
            settlement_age: 9.5,
            opportunity: hornvale_worldgen::DiagnosticPortfolioOpportunity {
                population: 12.0,
                productive_capacity: 4.0,
                prior_epoch_count: 1,
                eligible_exchange_partners: 2,
            },
            phases: Vec::new(),
            incomplete_phases: vec![DiagnosticPortfolioPhaseDebt {
                phase: 2,
                production_observed: true,
                exchange_observed: false,
                shortfall_observed: false,
            }],
        }],
        0,
    );

    assert_eq!(report.windows[0].window, 3);
    assert_eq!(report.windows[0].settlement_ages[&7], 9.5);
    assert!(
        report.windows[0].evidence[0]
            .branches
            .contains(&D5EvidenceBranch::Incomplete)
    );
}

#[test]
fn windowed_reduction_rejects_duplicate_window_settlement_observations() {
    let raw = flow([6.0, 4.0], [3, 2], 5);
    let report = reduce_windows(
        vec![
            WindowProfile {
                window: 0,
                settlement_age: 5.0,
                profile: profile(1, raw, &[(0, raw)]),
            },
            WindowProfile {
                window: 0,
                settlement_age: 5.0,
                profile: profile(1, raw, &[(0, raw)]),
            },
        ],
        0,
    );

    assert_eq!(report.windows[0].duplicate_settlements, vec![1]);
    assert_eq!(report.duplicate_observations, vec![(0, 1)]);
    assert!(
        report.windows[0]
            .evidence
            .iter()
            .all(|evidence| { evidence.branches.contains(&D5EvidenceBranch::Malformed) })
    );
    assert_eq!(
        report.windows[0].verdict,
        D5ApexVerdict::MixedOrUnderpowered
    );
    assert_eq!(report.recurrence[&1], D5Recurrence::Incomplete);
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);
}

#[test]
fn windowed_reduction_does_not_pool_different_settlement_identities() {
    let apex = flow([6.0, 4.0], [3, 2], 5);
    let peer = flow([4.0, 2.0], [2, 1], 3);
    let report = reduce_windows(
        vec![
            WindowProfile {
                window: 0,
                settlement_age: 5.0,
                profile: profile(1, apex, &[(0, apex)]),
            },
            WindowProfile {
                window: 1,
                settlement_age: 6.0,
                profile: profile(2, peer, &[(0, peer)]),
            },
        ],
        2,
    );

    assert_eq!(report.recurrence[&1], D5Recurrence::Transient);
    assert_eq!(report.recurrence[&2], D5Recurrence::Transient);
    assert_eq!(report.verdict, D5ApexVerdict::MixedOrUnderpowered);
}

#[test]
fn windowed_reduction_combines_adequate_windows_for_the_same_identity() {
    let apex = flow([6.0, 4.0], [3, 2], 5);
    let peer = flow([4.0, 2.0], [2, 1], 3);
    let report = reduce_windows(
        vec![
            WindowProfile {
                window: 0,
                settlement_age: 4.0,
                profile: profile(1, apex, &[(0, apex)]),
            },
            WindowProfile {
                window: 0,
                settlement_age: 4.0,
                profile: profile(2, peer, &[(0, peer)]),
            },
            WindowProfile {
                window: 1,
                settlement_age: 8.0,
                profile: profile(1, apex, &[(0, apex)]),
            },
            WindowProfile {
                window: 1,
                settlement_age: 8.0,
                profile: profile(2, peer, &[(0, peer)]),
            },
        ],
        2,
    );

    assert_eq!(report.recurrence[&1], D5Recurrence::Seasonal);
    assert_eq!(report.recurrence[&2], D5Recurrence::Seasonal);
}

#[test]
fn live_windowed_report_preserves_production_window_identities() {
    let report = live_window_report(1);

    assert_eq!(
        report
            .windows
            .iter()
            .map(|window| window.report.window)
            .collect::<Vec<_>>(),
        vec![0, 1, 2, 3]
    );
    assert!(
        report
            .windows
            .iter()
            .all(|window| window.branches.orphan.is_empty())
    );
}

#[test]
fn production_windows_carry_opportunity_evidence() {
    let built = build_live(1);
    let witness = built
        .history
        .diagnostic_portfolio_windows
        .first()
        .expect("the live probe has a first window witness");

    assert!(witness.opportunity.population > 0.0);
    assert!(witness.opportunity.productive_capacity >= 0.0);
    assert!(witness.opportunity.prior_epoch_count <= 80);
    assert!(witness.opportunity.eligible_exchange_partners <= 2000);
}

#[test]
fn prehistory_probe_ends_at_year_zero_and_contains_old_opportunities() {
    let built = build_live_span(1, -2000.0, 0.0);

    assert_eq!(built.history.now, 0.0);
    assert!(
        built
            .history
            .diagnostic_portfolio_windows
            .iter()
            .any(|witness| witness.opportunity.prior_epoch_count >= 50)
    );
}

#[test]
fn population_scale_changes_the_baked_population() {
    let control = build_live_span_with_genesis_scale(1, -2000.0, 0.0, 1.0);
    let scaled = build_live_span_with_genesis_scale(1, -2000.0, 0.0, 4.0);
    let control_population: u64 = control
        .history
        .records
        .iter()
        .map(|record| u64::from(record.core.peak_population))
        .sum();
    let scaled_population: u64 = scaled
        .history
        .records
        .iter()
        .map(|record| u64::from(record.core.peak_population))
        .sum();

    assert_ne!(
        control_population, scaled_population,
        "the population-scale arm must change the baked population"
    );
}

#[test]
/// claim: readout(off-gate, fixed D5 population-scale roster 1x/2x/4x/8x;
/// prints opportunity measurements only and remains ignored until the campaign gate)
#[ignore = "probe: fixed-roster D5 population-scale readout; run only at the sanctioned campaign boundary"]
fn staple_d5_population_scale_readout() {
    for scale in [1.0, 2.0, 4.0, 8.0] {
        for seed in PROBE_SEEDS {
            let built = build_live_span_with_genesis_scale(seed, -2000.0, 0.0, scale);
            let total_peak_population: u64 = built
                .history
                .records
                .iter()
                .map(|record| u64::from(record.core.peak_population))
                .sum();
            let exchange = built.exchange;
            let report = live_window_report_from_build(seed, built);
            let too_young = report
                .windows
                .iter()
                .map(|summary| summary.too_young)
                .sum::<usize>();
            let no_productive_capacity = report
                .windows
                .iter()
                .map(|summary| summary.no_productive_capacity)
                .sum::<usize>();
            let had_phase_opportunity = report
                .windows
                .iter()
                .map(|summary| summary.had_phase_opportunity)
                .sum::<usize>();
            let no_observed_phase = report
                .windows
                .iter()
                .map(|summary| summary.no_observed_phase)
                .sum::<usize>();
            let joined = report
                .windows
                .iter()
                .map(|summary| summary.joined)
                .sum::<usize>();
            let complete = report
                .windows
                .iter()
                .map(|summary| summary.complete)
                .sum::<usize>();
            let zero_exchange_partners = report
                .windows
                .iter()
                .map(|summary| summary.zero_exchange_partners)
                .sum::<usize>();
            let mut adequate = 0;
            let mut underpowered_peers = 0;
            let mut control_collapse = 0;
            let mut insufficient_source_diversity = 0;
            let mut insufficient_type_diversity = 0;
            let mut isolated = 0;
            let mut coercive_only = 0;
            for evidence in &report.across.evidence {
                for branch in &evidence.branches {
                    match branch {
                        hornvale_worldgen::D5EvidenceBranch::Adequate => adequate += 1,
                        hornvale_worldgen::D5EvidenceBranch::UnderpoweredPeers => {
                            underpowered_peers += 1
                        }
                        hornvale_worldgen::D5EvidenceBranch::ControlCollapse => {
                            control_collapse += 1
                        }
                        hornvale_worldgen::D5EvidenceBranch::InsufficientSourceDiversity => {
                            insufficient_source_diversity += 1
                        }
                        hornvale_worldgen::D5EvidenceBranch::InsufficientTypeDiversity => {
                            insufficient_type_diversity += 1
                        }
                        hornvale_worldgen::D5EvidenceBranch::Isolated => isolated += 1,
                        hornvale_worldgen::D5EvidenceBranch::CoerciveOnly => coercive_only += 1,
                        _ => {}
                    }
                }
            }
            println!(
                "D5 population-scale scale={} seed={} terminal_year=0 windows={} total_peak_population={} exchange_attempts={} exchange_proposed={} exchange_accepted={} exchange_settled={} exchange_partial={} exchange_refused={} exchange_impossible={} joined={} complete={} zero_exchange_partners={} no_observed_phase={} too_young={} no_productive_capacity={} had_phase_opportunity={} recurrence_identities={} regimes={} adequate={} underpowered_peers={} control_collapse={} insufficient_source_diversity={} insufficient_type_diversity={} isolated={} coercive_only={} verdict={:?}",
                scale,
                seed,
                report.windows.len(),
                total_peak_population,
                exchange.attempts,
                exchange.proposed,
                exchange.accepted,
                exchange.settled,
                exchange.partial,
                exchange.refused,
                exchange.impossible,
                joined,
                complete,
                zero_exchange_partners,
                no_observed_phase,
                too_young,
                no_productive_capacity,
                had_phase_opportunity,
                report.across.recurrence.len(),
                report.across.distinct_regimes,
                adequate,
                underpowered_peers,
                control_collapse,
                insufficient_source_diversity,
                insufficient_type_diversity,
                isolated,
                coercive_only,
                report.across.verdict,
            );
        }
    }
}

#[test]
/// claim: readout(off-gate, fixed D5 prehistory roster 1..=8; prints
/// opportunity measurements only and remains ignored until the campaign gate)
#[ignore = "probe: fixed-roster D5 prehistory readout; run only at the sanctioned campaign boundary"]
fn staple_d5_prehistory_readout() {
    for seed in PROBE_SEEDS {
        let report = live_window_report_from_build(seed, build_live_span(seed, -2000.0, 0.0));
        let too_young = report
            .windows
            .iter()
            .map(|summary| summary.too_young)
            .sum::<usize>();
        let no_productive_capacity = report
            .windows
            .iter()
            .map(|summary| summary.no_productive_capacity)
            .sum::<usize>();
        let had_phase_opportunity = report
            .windows
            .iter()
            .map(|summary| summary.had_phase_opportunity)
            .sum::<usize>();
        let no_observed_phase = report
            .windows
            .iter()
            .map(|summary| summary.no_observed_phase)
            .sum::<usize>();
        println!(
            "D5 prehistory seed={} terminal_year=0 windows={} no_observed_phase={} too_young={} no_productive_capacity={} had_phase_opportunity={} verdict={:?}",
            seed,
            report.windows.len(),
            no_observed_phase,
            too_young,
            no_productive_capacity,
            had_phase_opportunity,
            report.across.verdict,
        );
    }
}

#[test]
/// claim: readout(off-gate, fixed D5 probe roster 1..=8; prints measurements
/// only and remains ignored until the sanctioned campaign boundary)
#[ignore = "probe: fixed-roster D5 readout; run only at the sanctioned campaign boundary"]
fn staple_d5_fixed_roster_readout() {
    for seed in PROBE_SEEDS {
        let report = live_window_report(seed);
        for summary in &report.windows {
            let debt = summary
                .branches
                .incomplete_debt
                .values()
                .flatten()
                .collect::<Vec<_>>();
            let missing_production = debt.iter().filter(|item| !item.production_observed).count();
            let missing_exchange = debt.iter().filter(|item| !item.exchange_observed).count();
            let missing_shortfall = debt.iter().filter(|item| !item.shortfall_observed).count();
            println!(
                "D5 seed={} window={} alive_denominator={} joined={} complete={} incomplete={} no_observed_phase={} too_young={} no_productive_capacity={} had_phase_opportunity={} zero_exchange_partners={} debt_phases={} missing_production={} missing_exchange={} missing_shortfall={} duplicate={} orphan={} site_mismatch={} verdict={:?}",
                report.seed,
                summary.report.window,
                summary.alive_denominator,
                summary.joined,
                summary.complete,
                summary.incomplete,
                summary.no_observed_phase,
                summary.too_young,
                summary.no_productive_capacity,
                summary.had_phase_opportunity,
                summary.zero_exchange_partners,
                debt.len(),
                missing_production,
                missing_exchange,
                missing_shortfall,
                summary.branches.duplicate.len(),
                summary.branches.orphan.len(),
                summary.branches.site_mismatch.len(),
                summary.report.verdict,
            );
        }
        println!(
            "D5 seed={} across_windows={} duplicate_observations={} recurrence_identities={} verdict={:?}",
            report.seed,
            report.across.windows.len(),
            report.across.duplicate_observations.len(),
            report.across.recurrence.len(),
            report.across.verdict,
        );
    }
}

#[test]
/// claim: readout(off-gate, D5B fixed roster 1..=8, -2000..0, 8x genesis;
/// compares opt-in composition treatments and remains ignored)
#[ignore = "probe: D5B composition intervention readout; run only at the sanctioned campaign boundary"]
fn staple_d5b_composition_intervention_readout() {
    for treatment in [
        SubsistenceCompositionTreatment::Legacy,
        SubsistenceCompositionTreatment::Midpoint,
        SubsistenceCompositionTreatment::TerrainOnly,
        SubsistenceCompositionTreatment::SpatialMix,
        SubsistenceCompositionTreatment::TemporalMix,
        SubsistenceCompositionTreatment::CommunityMix,
        SubsistenceCompositionTreatment::CommunityTemporalMix,
        SubsistenceCompositionTreatment::CommunityPulseMix,
    ] {
        let mut eligible_partners = 0usize;
        let mut positive_deliveries = 0usize;
        let mut distinct_positive_pairs = BTreeSet::new();
        let mut shortfall = [0.0; 2];
        let mut recurring_identities = 0usize;
        let mut verdicts = BTreeMap::<String, usize>::new();
        let mut branch_counts = BTreeMap::<String, usize>::new();
        let mut complete_only_branch_counts = BTreeMap::<String, usize>::new();
        let mut complete_only_verdicts = BTreeMap::<String, usize>::new();
        let mut active_only_branch_counts = BTreeMap::<String, usize>::new();
        let mut active_only_verdicts = BTreeMap::<String, usize>::new();
        let mut phase_records = 0usize;
        let mut phase_multi_source_records = 0usize;
        let mut phase_multi_type_records = 0usize;
        let mut lifetime_multi_source_identities = 0usize;
        let mut lifetime_multi_type_identities = 0usize;
        let mut attempts = 0u64;
        let mut selected = 0usize;
        let mut typed_neighbor_matches = 0u64;
        let mut positive_capacity_endpoints_with_any_neighbor = 0u64;
        let mut positive_capacity_endpoints_with_same_direction_neighbor = 0u64;
        let mut positive_capacity_endpoints_with_complementary_neighbor = 0u64;
        let mut reciprocal_capacity_requests = 0u64;
        let mut declared_proposals = 0u64;
        let mut funded_proposals = 0u64;
        let mut positive_delivery_records = 0u64;
        let mut positive_surpluses = 0u64;
        let mut positive_shortfalls = 0u64;
        let mut positive_capacities = 0u64;
        let mut raw_positive_capacities = 0u64;
        let mut capacity_eliminated_by_reservation = 0u64;
        let mut capacity_blocked_by_surplus = 0u64;
        let mut capacity_blocked_by_shortfall = 0u64;
        let mut capacity_blocked_by_both = 0u64;

        for seed in PROBE_SEEDS {
            let built = build_live_span_with_genesis_scale_and_composition(
                seed, -2000.0, 0.0, 8.0, treatment,
            );
            attempts += built.exchange.attempts;
            typed_neighbor_matches += built.exchange.typed_neighbor_matches;
            positive_capacity_endpoints_with_any_neighbor +=
                built.exchange.positive_capacity_endpoints_with_any_neighbor;
            positive_capacity_endpoints_with_same_direction_neighbor += built
                .exchange
                .positive_capacity_endpoints_with_same_direction_neighbor;
            positive_capacity_endpoints_with_complementary_neighbor += built
                .exchange
                .positive_capacity_endpoints_with_complementary_neighbor;
            reciprocal_capacity_requests += built.exchange.reciprocal_capacity_requests;
            declared_proposals += built.exchange.declared_proposals;
            funded_proposals += built.exchange.funded_proposals;
            positive_delivery_records += built.exchange.positive_deliveries;
            positive_surpluses += built.exchange.positive_surpluses;
            positive_shortfalls += built.exchange.positive_shortfalls;
            positive_capacities += built.exchange.positive_capacities;
            raw_positive_capacities += built.exchange.raw_positive_capacities;
            capacity_eliminated_by_reservation += built.exchange.capacity_eliminated_by_reservation;
            capacity_blocked_by_surplus += built.exchange.capacity_blocked_by_surplus;
            capacity_blocked_by_shortfall += built.exchange.capacity_blocked_by_shortfall;
            capacity_blocked_by_both += built.exchange.capacity_blocked_by_both;
            eligible_partners += built
                .history
                .diagnostic_portfolio_windows
                .iter()
                .map(|witness| witness.opportunity.eligible_exchange_partners as usize)
                .sum::<usize>();
            selected += built
                .history
                .diagnostic_portfolios
                .iter()
                .flat_map(|witness| witness.phases.iter())
                .flat_map(|phase| phase.exchange_attempts.iter())
                .filter(|attempt| attempt.counterparty.is_some())
                .count();
            for witness in &built.history.diagnostic_portfolios {
                for phase in &witness.phases {
                    for (index, value) in phase.portfolio.shortfall.into_iter().enumerate() {
                        shortfall[index] += if value.is_finite() { value } else { 0.0 };
                    }
                    for attempt in &phase.exchange_attempts {
                        let Some(counterparty) = attempt.counterparty else {
                            continue;
                        };
                        if attempt.delivered > 0.0 {
                            positive_deliveries += 1;
                            distinct_positive_pairs.insert((witness.community, counterparty));
                        }
                    }
                }
            }
            let complete_only_report = complete_only_multi_window_report(&built);
            *complete_only_verdicts
                .entry(format!("{:?}", complete_only_report.verdict))
                .or_default() += 1;
            for evidence in &complete_only_report.evidence {
                for branch in &evidence.branches {
                    *complete_only_branch_counts
                        .entry(format!("{branch:?}"))
                        .or_default() += 1;
                }
            }
            let active_only_report = active_only_multi_window_report(&built);
            *active_only_verdicts
                .entry(format!("{:?}", active_only_report.verdict))
                .or_default() += 1;
            for evidence in &active_only_report.evidence {
                for branch in &evidence.branches {
                    *active_only_branch_counts
                        .entry(format!("{branch:?}"))
                        .or_default() += 1;
                }
            }
            let mut lifetime =
                BTreeMap::<BakeId, (BTreeSet<BakeId>, BTreeSet<SubsistenceResource>)>::new();
            for witness in &built.history.diagnostic_portfolio_windows {
                let entry = lifetime
                    .entry(witness.community)
                    .or_insert_with(|| (BTreeSet::new(), BTreeSet::new()));
                for phase in &witness.phases {
                    phase_records += 1;
                    let mut phase_sources = BTreeSet::new();
                    let mut phase_types = BTreeSet::new();
                    for attempt in &phase.exchange_attempts {
                        if attempt.requester != witness.community || attempt.delivered <= 0.0 {
                            continue;
                        }
                        let Some(counterparty) = attempt.counterparty else {
                            continue;
                        };
                        phase_sources.insert(counterparty);
                        phase_types.insert(attempt.resource);
                        entry.0.insert(counterparty);
                        entry.1.insert(attempt.resource);
                    }
                    if phase_sources.len() >= 2 {
                        phase_multi_source_records += 1;
                    }
                    if phase_types.len() >= 2 {
                        phase_multi_type_records += 1;
                    }
                }
            }
            lifetime_multi_source_identities += lifetime
                .values()
                .filter(|(sources, _)| sources.len() >= 2)
                .count();
            lifetime_multi_type_identities += lifetime
                .values()
                .filter(|(_, types)| types.len() >= 2)
                .count();
            let report = live_window_report_from_build(seed, built);
            recurring_identities += report.across.recurrence.len();
            for evidence in &report.across.evidence {
                for branch in &evidence.branches {
                    *branch_counts.entry(format!("{branch:?}")).or_default() += 1;
                }
            }
            *verdicts
                .entry(format!("{:?}", report.across.verdict))
                .or_default() += 1;
        }

        println!(
            "D5B composition={:?} seeds=8 years=-2000..0 genesis_scale=8 attempts={} eligible_partner_opportunities={} typed_neighbor_matches={} positive_capacity_endpoints_with_any_neighbor={} positive_capacity_endpoints_with_same_direction_neighbor={} positive_capacity_endpoints_with_complementary_neighbor={} reciprocal_capacity_requests={} positive_surpluses={} positive_shortfalls={} raw_positive_capacities={} positive_capacities={} capacity_eliminated_by_reservation={} capacity_blocked_by_surplus={} capacity_blocked_by_shortfall={} capacity_blocked_by_both={} declared_proposals={} funded_proposals={} positive_delivery_records={} selected_counterparties={} positive_deliveries={} distinct_positive_pairs={} recurring_identities={} shortfall_sum_a={} shortfall_sum_b={} evidence_branches={:?} verdicts={:?} complete_only_evidence_branches={:?} complete_only_verdicts={:?} active_only_evidence_branches={:?} active_only_verdicts={:?}",
            treatment,
            attempts,
            eligible_partners,
            typed_neighbor_matches,
            positive_capacity_endpoints_with_any_neighbor,
            positive_capacity_endpoints_with_same_direction_neighbor,
            positive_capacity_endpoints_with_complementary_neighbor,
            reciprocal_capacity_requests,
            positive_surpluses,
            positive_shortfalls,
            raw_positive_capacities,
            positive_capacities,
            capacity_eliminated_by_reservation,
            capacity_blocked_by_surplus,
            capacity_blocked_by_shortfall,
            capacity_blocked_by_both,
            declared_proposals,
            funded_proposals,
            positive_delivery_records,
            selected,
            positive_deliveries,
            distinct_positive_pairs.len(),
            recurring_identities,
            shortfall[0],
            shortfall[1],
            branch_counts,
            verdicts,
            complete_only_branch_counts,
            complete_only_verdicts,
            active_only_branch_counts,
            active_only_verdicts,
        );
        println!(
            "D5B diversity composition={:?} phase_records={} phase_multi_source_records={} phase_multi_type_records={} lifetime_multi_source_identities={} lifetime_multi_type_identities={}",
            treatment,
            phase_records,
            phase_multi_source_records,
            phase_multi_type_records,
            lifetime_multi_source_identities,
            lifetime_multi_type_identities,
        );
    }
}

#[test]
/// claim: readout(off-gate, D5B pulse arm, fixed roster; compares phase,
/// window, and lifetime type turnover without changing the D5 reducer)
#[ignore = "probe: D5B pulse aggregation readout; run only at the sanctioned campaign boundary"]
fn staple_d5b_pulse_aggregation_readout() {
    let mut phase_records = 0usize;
    let mut phase_multi_type_records = 0usize;
    let mut window_records = 0usize;
    let mut window_multi_type_records = 0usize;
    let mut lifetime_identities = BTreeMap::<(u64, BakeId), BTreeSet<SubsistenceResource>>::new();

    for seed in PROBE_SEEDS {
        let built = build_live_span_with_genesis_scale_and_composition(
            seed,
            -2000.0,
            0.0,
            8.0,
            SubsistenceCompositionTreatment::CommunityPulseMix,
        );
        for witness in &built.history.diagnostic_portfolio_windows {
            window_records += 1;
            let window_types = witness
                .phases
                .iter()
                .flat_map(|phase| phase.exchange_attempts.iter())
                .filter(|attempt| attempt.requester == witness.community && attempt.delivered > 0.0)
                .map(|attempt| attempt.resource)
                .collect::<BTreeSet<_>>();
            if window_types.len() >= 2 {
                window_multi_type_records += 1;
            }
            lifetime_identities
                .entry((seed, witness.community))
                .or_default()
                .extend(window_types);
            for phase in &witness.phases {
                phase_records += 1;
                let phase_types = phase
                    .exchange_attempts
                    .iter()
                    .filter(|attempt| {
                        attempt.requester == witness.community && attempt.delivered > 0.0
                    })
                    .map(|attempt| attempt.resource)
                    .collect::<BTreeSet<_>>();
                if phase_types.len() >= 2 {
                    phase_multi_type_records += 1;
                }
            }
        }
    }

    let lifetime_multi_type_identities = lifetime_identities
        .values()
        .filter(|types| types.len() >= 2)
        .count();
    println!(
        "D5B pulse aggregation phase_records={} phase_multi_type_records={} window_records={} window_multi_type_records={} lifetime_identities={} lifetime_multi_type_identities={}",
        phase_records,
        phase_multi_type_records,
        window_records,
        window_multi_type_records,
        lifetime_identities.len(),
        lifetime_multi_type_identities,
    );
}

#[test]
/// claim: readout(off-gate, D5B independent-import arm, fixed roster; tests
/// whether removing reciprocal bundles creates multi-type settlement flows)
#[ignore = "probe: D5B independent-import readout; run only at the sanctioned campaign boundary"]
fn staple_d5b_independent_imports_readout() {
    for composition in [
        SubsistenceCompositionTreatment::SpatialMix,
        SubsistenceCompositionTreatment::CommunityPulseMix,
    ] {
        let mut attempts = 0u64;
        let mut typed_neighbor_matches = 0u64;
        let mut declared_proposals = 0u64;
        let mut funded_proposals = 0u64;
        let mut positive_deliveries = 0u64;
        let mut phase_multi_type_records = 0usize;
        let mut lifetime_multi_type_identities = 0usize;
        let mut verdicts = BTreeMap::<String, usize>::new();
        let mut branch_counts = BTreeMap::<String, usize>::new();

        for seed in PROBE_SEEDS {
            let built = build_live_span_with_genesis_scale_and_exchange_and_composition(
                seed,
                -2000.0,
                0.0,
                8.0,
                ExchangeTreatment::EnabledIndependentImports,
                composition,
            );
            attempts += built.exchange.attempts;
            typed_neighbor_matches += built.exchange.typed_neighbor_matches;
            declared_proposals += built.exchange.declared_proposals;
            funded_proposals += built.exchange.funded_proposals;
            positive_deliveries += built.exchange.positive_deliveries;
            let mut lifetime = BTreeMap::<BakeId, BTreeSet<SubsistenceResource>>::new();
            for witness in &built.history.diagnostic_portfolio_windows {
                let entry = lifetime.entry(witness.community).or_default();
                for phase in &witness.phases {
                    let phase_types = phase
                        .exchange_attempts
                        .iter()
                        .filter(|attempt| {
                            attempt.requester == witness.community && attempt.delivered > 0.0
                        })
                        .map(|attempt| attempt.resource)
                        .collect::<BTreeSet<_>>();
                    if phase_types.len() >= 2 {
                        phase_multi_type_records += 1;
                    }
                    entry.extend(phase_types);
                }
            }
            lifetime_multi_type_identities +=
                lifetime.values().filter(|types| types.len() >= 2).count();
            let report = live_window_report_from_build(seed, built);
            *verdicts
                .entry(format!("{:?}", report.across.verdict))
                .or_default() += 1;
            for evidence in &report.across.evidence {
                for branch in &evidence.branches {
                    *branch_counts.entry(format!("{branch:?}")).or_default() += 1;
                }
            }
        }

        println!(
            "D5B independent_imports composition={:?} attempts={} typed_neighbor_matches={} declared_proposals={} funded_proposals={} positive_deliveries={} phase_multi_type_records={} lifetime_multi_type_identities={} evidence_branches={:?} verdicts={:?}",
            composition,
            attempts,
            typed_neighbor_matches,
            declared_proposals,
            funded_proposals,
            positive_deliveries,
            phase_multi_type_records,
            lifetime_multi_type_identities,
            branch_counts,
            verdicts,
        );
    }
}

#[test]
/// claim: readout(off-gate, D5B independent-import arm, fixed roster; compares
/// the current last-phase profile with an aggregate complete-window profile)
#[ignore = "probe: D5B aggregate profile readout; run only at the sanctioned campaign boundary"]
fn staple_d5b_independent_window_aggregation_readout() {
    let mut current_window_type_failures = 0usize;
    let mut aggregate_type_failures = 0usize;
    let mut aggregate_source_failures = 0usize;
    let mut current_window_evidence = 0usize;
    let mut aggregate_evidence = 0usize;

    for seed in PROBE_SEEDS {
        let built = build_live_span_with_genesis_scale_and_exchange_and_composition(
            seed,
            -2000.0,
            0.0,
            8.0,
            ExchangeTreatment::EnabledIndependentImports,
            SubsistenceCompositionTreatment::CommunityPulseMix,
        );
        for witness in &built.history.diagnostic_portfolio_windows {
            let Some(aggregate) = aggregate_window_profile(witness) else {
                continue;
            };
            current_window_evidence += 1;
            let current = profile_from_window_witness(witness);
            if d5_convergence_evidence(&current.profile)
                .branches
                .contains(&D5EvidenceBranch::InsufficientTypeDiversity)
            {
                current_window_type_failures += 1;
            }
            aggregate_evidence += 1;
            if d5_convergence_evidence(&aggregate)
                .branches
                .contains(&D5EvidenceBranch::InsufficientTypeDiversity)
            {
                aggregate_type_failures += 1;
            }
            if d5_convergence_evidence(&aggregate)
                .branches
                .contains(&D5EvidenceBranch::InsufficientSourceDiversity)
            {
                aggregate_source_failures += 1;
            }
        }
    }

    println!(
        "D5B independent window aggregation current_type_failures={} aggregate_type_failures={} aggregate_source_failures={} current_evidence={} aggregate_evidence={}",
        current_window_type_failures,
        aggregate_type_failures,
        aggregate_source_failures,
        current_window_evidence,
        aggregate_evidence,
    );
}

#[test]
/// claim: readout(off-gate, independent typed imports plus CommunityPulseMix;
/// compares identity lifetime pooling with one- and two-hop catchment pooling;
/// ignored because catchment pooling is an upper-bound diagnostic)
#[ignore = "probe: D5B lifetime and catchment pooling matrix"]
fn staple_d5b_pooling_matrix_readout() {
    for seed in PROBE_SEEDS {
        let built = build_live_span_with_genesis_scale_and_exchange_and_composition(
            seed,
            -2000.0,
            0.0,
            8.0,
            ExchangeTreatment::EnabledIndependentImports,
            SubsistenceCompositionTreatment::CommunityPulseMix,
        );
        let witnesses = &built.history.diagnostic_portfolio_windows;
        let mut by_community = BTreeMap::<BakeId, Vec<&DiagnosticPortfolioWindowWitness>>::new();
        for witness in witnesses {
            by_community
                .entry(witness.community)
                .or_default()
                .push(witness);
        }

        let mut lifetime_type_failures = 0usize;
        let mut lifetime_source_failures = 0usize;
        let mut lifetime_adequate = 0usize;
        let mut active_lifetime_adequate = 0usize;
        let mut active_profiles = Vec::new();
        for rows in by_community.values() {
            let Some(profile) = aggregate_identity_profile(rows) else {
                continue;
            };
            let evidence = d5_convergence_evidence(&profile);
            lifetime_type_failures += usize::from(
                evidence
                    .branches
                    .contains(&D5EvidenceBranch::InsufficientTypeDiversity),
            );
            lifetime_source_failures += usize::from(
                evidence
                    .branches
                    .contains(&D5EvidenceBranch::InsufficientSourceDiversity),
            );
            lifetime_adequate += usize::from(evidence.branches == [D5EvidenceBranch::Adequate]);
            if let Some(active_profile) = aggregate_identity_profile_filtered(rows, true) {
                active_lifetime_adequate += usize::from(
                    d5_convergence_evidence(&active_profile).branches
                        == [D5EvidenceBranch::Adequate],
                );
                active_profiles.push(active_profile);
            }
        }
        let active_regimes = active_profiles
            .iter()
            .flat_map(|profile| profile.phase_records.iter().map(|record| record.phase))
            .collect::<BTreeSet<_>>()
            .len();
        let active_evidence = d5_compare_peers(&active_profiles);
        let active_verdict = d5_apex_verdict(
            &active_evidence,
            D5RegimeEvidence {
                distinct_regimes: active_regimes,
            },
        );

        let graph = hornvale_worldgen::connection_graph_of(
            &built.world,
            &hornvale_worldgen::GraphConfig::default(),
        );
        let mut targets = BTreeMap::<BakeId, &DiagnosticPortfolioWindowWitness>::new();
        for witness in witnesses {
            targets.entry(witness.community).or_insert(witness);
        }
        let mut catchment_failures = BTreeMap::<usize, (usize, usize, usize)>::new();
        for radius in [1usize, 2usize, 3usize, 4usize, 8usize, 32usize] {
            let mut type_failures = 0usize;
            let mut source_failures = 0usize;
            let mut adequate = 0usize;
            for target in targets.values() {
                let Some(profile) =
                    aggregate_catchment_profile(target, witnesses, &graph, radius, true)
                else {
                    continue;
                };
                let evidence = d5_convergence_evidence(&profile);
                type_failures += usize::from(
                    evidence
                        .branches
                        .contains(&D5EvidenceBranch::InsufficientTypeDiversity),
                );
                source_failures += usize::from(
                    evidence
                        .branches
                        .contains(&D5EvidenceBranch::InsufficientSourceDiversity),
                );
                adequate += usize::from(evidence.branches == [D5EvidenceBranch::Adequate]);
            }
            catchment_failures.insert(radius, (type_failures, source_failures, adequate));
        }

        println!(
            "D5B pooling seed={} identities={} lifetime_type_failures={} lifetime_source_failures={} lifetime_adequate={} active_lifetime_adequate={} active_verdict={:?} active_catchment_failures={:?}",
            seed,
            by_community.len(),
            lifetime_type_failures,
            lifetime_source_failures,
            lifetime_adequate,
            active_lifetime_adequate,
            active_verdict,
            catchment_failures,
        );
    }
}

#[test]
/// claim: readout(off-gate, independent typed imports plus CommunityPulseMix;
/// reports production recurrence semantics over all complete phases, with
/// quiescent records and incomplete debt retained; ignored because this is
/// a campaign-scale diagnostic)
#[ignore = "probe: D5B recurrence-aware observation semantics"]
fn staple_d5b_recurrence_aware_observation_readout() {
    for seed in PROBE_SEEDS {
        let built = build_live_span_with_genesis_scale_and_exchange_and_composition(
            seed,
            -2000.0,
            0.0,
            8.0,
            ExchangeTreatment::EnabledIndependentImports,
            SubsistenceCompositionTreatment::CommunityPulseMix,
        );
        let mut by_community = BTreeMap::<BakeId, Vec<&DiagnosticPortfolioWindowWitness>>::new();
        for witness in &built.history.diagnostic_portfolio_windows {
            by_community
                .entry(witness.community)
                .or_default()
                .push(witness);
        }
        let profiles = by_community
            .values()
            .filter_map(|rows| aggregate_identity_profile(rows))
            .collect::<Vec<_>>();
        let mut branches = BTreeMap::<String, usize>::new();
        let mut adequate = 0usize;
        for profile in &profiles {
            let evidence = d5_convergence_evidence(profile);
            for branch in &evidence.branches {
                *branches.entry(format!("{branch:?}")).or_default() += 1;
            }
            adequate += usize::from(evidence.branches == [D5EvidenceBranch::Adequate]);
        }
        let records = profiles
            .iter()
            .flat_map(|profile| &profile.phase_records)
            .collect::<Vec<_>>();
        let quiescent_records = records
            .iter()
            .filter(|record| record.completeness == D5PhaseCompleteness::Quiescent)
            .count();
        let incomplete_records = records
            .iter()
            .filter(|record| record.completeness == D5PhaseCompleteness::Incomplete)
            .count();
        let regimes = records
            .iter()
            .filter(|record| record.completeness == D5PhaseCompleteness::Complete)
            .map(|record| record.phase)
            .collect::<BTreeSet<_>>()
            .len();
        let evidence = d5_compare_peers(&profiles);
        let verdict = d5_apex_verdict(
            &evidence,
            D5RegimeEvidence {
                distinct_regimes: regimes,
            },
        );
        println!(
            "D5B recurrence_observation seed={} identities={} profiles={} quiescent_records={} incomplete_records={} adequate={} verdict={:?} branches={:?}",
            seed,
            by_community.len(),
            profiles.len(),
            quiescent_records,
            incomplete_records,
            adequate,
            verdict,
            branches,
        );
    }
}

#[test]
/// claim: readout(off-gate, independent typed imports plus CommunityPulseMix;
/// compares genesis population scales 1x/4x/8x/16x using active lifetime
/// pooling; ignored because this is a campaign-scale diagnostic)
#[ignore = "probe: D5B population-capacity scale matrix"]
fn staple_d5b_population_scale_active_readout() {
    for scale in [1.0, 4.0, 8.0, 16.0] {
        let mut identities = 0usize;
        let mut type_failures = 0usize;
        let mut source_failures = 0usize;
        let mut adequate = 0usize;
        for seed in PROBE_SEEDS {
            let built = build_live_span_with_genesis_scale_and_exchange_and_composition(
                seed,
                -2000.0,
                0.0,
                scale,
                ExchangeTreatment::EnabledIndependentImports,
                SubsistenceCompositionTreatment::CommunityPulseMix,
            );
            let mut by_community =
                BTreeMap::<BakeId, Vec<&DiagnosticPortfolioWindowWitness>>::new();
            for witness in &built.history.diagnostic_portfolio_windows {
                by_community
                    .entry(witness.community)
                    .or_default()
                    .push(witness);
            }
            identities += by_community.len();
            for rows in by_community.values() {
                let Some(profile) = aggregate_identity_profile_filtered(rows, true) else {
                    continue;
                };
                let evidence = d5_convergence_evidence(&profile);
                type_failures += usize::from(
                    evidence
                        .branches
                        .contains(&D5EvidenceBranch::InsufficientTypeDiversity),
                );
                source_failures += usize::from(
                    evidence
                        .branches
                        .contains(&D5EvidenceBranch::InsufficientSourceDiversity),
                );
                adequate += usize::from(evidence.branches == [D5EvidenceBranch::Adequate]);
            }
        }
        println!(
            "D5B population_scale_active scale={} identities={} type_failures={} source_failures={} adequate={}",
            scale, identities, type_failures, source_failures, adequate,
        );
    }
}

#[test]
/// claim: readout(off-gate, independent typed imports plus CommunityPulseMix;
/// joins active adequacy to the already-authored crop and deposit fields at
/// settlement sites; ignored because this is a campaign-scale diagnostic)
#[ignore = "probe: D5B terrain resource richness readout"]
fn staple_d5b_terrain_resource_readout() {
    for seed in PROBE_SEEDS {
        let built = build_live_span_with_genesis_scale_and_exchange_and_composition(
            seed,
            -2000.0,
            0.0,
            8.0,
            ExchangeTreatment::EnabledIndependentImports,
            SubsistenceCompositionTreatment::CommunityPulseMix,
        );
        let terrain = hornvale_worldgen::terrain_of(&built.world).expect("terrain reconstructs");
        let climate = hornvale_worldgen::climate_from(&built.world, &terrain)
            .expect("climate reconstructs from terrain");
        let mut by_community = BTreeMap::<BakeId, Vec<&DiagnosticPortfolioWindowWitness>>::new();
        for witness in &built.history.diagnostic_portfolio_windows {
            by_community
                .entry(witness.community)
                .or_default()
                .push(witness);
        }

        let mut crop_sites = BTreeSet::new();
        let mut deposit_sites = BTreeSet::new();
        let mut active_identities = 0usize;
        let mut active_adequate = 0usize;
        let mut adequate_with_crop = 0usize;
        let mut adequate_with_deposit = 0usize;
        for rows in by_community.values() {
            let Some(profile) = aggregate_identity_profile_filtered(rows, true) else {
                continue;
            };
            let site = rows[0].site;
            let has_crop = hornvale_climate::crop_at(
                climate.biome_expr_at(site).formation,
                climate.mean_temperature_at(site),
                climate.moisture_at(site),
            )
            .inspect(|crop| {
                crop_sites.insert(crop.concept_name());
            })
            .is_some();
            let has_deposit =
                hornvale_worldgen::deposit_of(&terrain, &climate, terrain.geosphere(), site)
                    .inspect(|deposit| {
                        deposit_sites.insert(deposit.commodity);
                    })
                    .is_some();
            let adequate =
                d5_convergence_evidence(&profile).branches == [D5EvidenceBranch::Adequate];
            active_identities += 1;
            active_adequate += usize::from(adequate);
            adequate_with_crop += usize::from(adequate && has_crop);
            adequate_with_deposit += usize::from(adequate && has_deposit);
        }
        println!(
            "D5B terrain_resources seed={} active_identities={} active_adequate={} adequate_with_crop={} adequate_with_deposit={} crop_kinds={} deposit_kinds={}",
            seed,
            active_identities,
            active_adequate,
            adequate_with_crop,
            adequate_with_deposit,
            crop_sites.len(),
            deposit_sites.len(),
        );
    }
}

/// Sorted, unrounded samples: quantiles are nearest lower order statistics,
/// and `distinct` counts exact f64 values, not formatted buckets.
fn substrate_distribution(arm: &str, name: &str, mut samples: Vec<f64>) {
    assert!(samples.iter().all(|value| value.is_finite()));
    samples.sort_by(f64::total_cmp);
    let distinct = samples
        .iter()
        .map(|x| x.to_bits())
        .collect::<BTreeSet<_>>()
        .len();
    let quantiles = [0, 25, 50, 75, 100].map(|percent| {
        samples
            .get(samples.len().saturating_sub(1) * percent / 100)
            .copied()
    });
    println!(
        "SUBSTRATE distribution arm={arm} field={name} n={} positive={} distinct={distinct} min_p25_p50_p75_max={quantiles:?}",
        samples.len(),
        samples.iter().filter(|x| **x > 0.0).count()
    );
}

/// Audit only existing public observations. Neither a window ordinal nor a
/// within-year phase label is a global epoch key. Cumulative captures use
/// (community, phase, occurrence) just as the existing lifetime adapter does.
#[test]
#[ignore = "probe: D5B seed-5 upstream substrate and exchange boundary audit"]
fn staple_d5b_upstream_substrate_readout() {
    for (arm, exchange, composition) in [
        (
            "legacy",
            ExchangeTreatment::Enabled,
            SubsistenceCompositionTreatment::Legacy,
        ),
        (
            "pulse_independent",
            ExchangeTreatment::EnabledIndependentImports,
            SubsistenceCompositionTreatment::CommunityPulseMix,
        ),
    ] {
        let built = build_live_span_with_genesis_scale_and_exchange_and_composition(
            5,
            -2000.0,
            0.0,
            8.0,
            exchange,
            composition,
        );
        println!(
            "SUBSTRATE config arm={arm} seed=5 years=-2000..0 genesis_scale=8 exchange={exchange:?} composition={composition:?} now={}",
            built.history.now
        );
        let terrain = hornvale_worldgen::terrain_of(&built.world).expect("terrain reconstructs");
        let climate =
            hornvale_worldgen::climate_from(&built.world, &terrain).expect("climate reconstructs");
        let geo = terrain.geosphere();
        let inputs = hornvale_worldgen::carrying_inputs_of(geo, &terrain, &climate);
        let base = hornvale_demography::carrying_capacity(geo, &inputs);
        // Public input interventions isolate contributions in this readout;
        // these maps never enter a bake. No duplicated carrying formula.
        let no_freshwater = hornvale_demography::carrying_capacity(
            geo,
            &hornvale_kernel::VertexMap::from_fn(geo, |site| hornvale_demography::CarryingInput {
                freshwater: 0.0,
                ..*inputs.get(site)
            }),
        );
        let no_coast = hornvale_demography::carrying_capacity(
            geo,
            &hornvale_kernel::VertexMap::from_fn(geo, |site| hornvale_demography::CarryingInput {
                coastal: false,
                ..*inputs.get(site)
            }),
        );
        let no_hostility = hornvale_demography::carrying_capacity(
            geo,
            &hornvale_kernel::VertexMap::from_fn(geo, |site| hornvale_demography::CarryingInput {
                hostility: 0.0,
                ..*inputs.get(site)
            }),
        );
        let soil = hornvale_worldgen::soil_of(&terrain, &climate, geo);
        let water = hornvale_kernel::VertexMap::from_fn(geo, |site| terrain.water_kind_at(site));
        let river = hornvale_terrain::river_proximity(geo, &water, hornvale_terrain::RIVER_REACH);
        let sky = hornvale_worldgen::sky_of(&built.world).expect("sky reconstructs");
        let system = sky.system();
        let regime = match system.anchor.rotation {
            hornvale_astronomy::Rotation::Spinning { day, .. } => {
                hornvale_climate::RotationRegime::Spinning {
                    day_std: day.as_std_days(),
                }
            }
            hornvale_astronomy::Rotation::Locked => hornvale_climate::RotationRegime::Locked,
        };
        let supply = hornvale_worldgen::EraInvariantSupply::build(
            geo,
            &terrain,
            &climate,
            system.anchor.obliquity.get(),
            hornvale_astronomy::insolation_rel(&system.star, &system.anchor),
            &regime,
        );
        let substrate = hornvale_worldgen::substrate_field_at(
            geo,
            &terrain,
            &climate,
            &supply.insolation,
            &hornvale_worldgen::EraAdjust::present(&terrain),
        );
        let forage = hornvale_worldgen::forage_supply_field(geo, base.as_vertex_map());
        let prey = hornvale_worldgen::prey_supply_field(geo, &forage);
        let components = WorldComponents::assemble().expect("components assemble");
        let records: BTreeMap<_, _> = built
            .history
            .records
            .iter()
            .map(|row| (row.community, row))
            .collect();
        assert_eq!(
            records.len(),
            built.history.records.len(),
            "occupation identities are unique"
        );
        let mut distributions = BTreeMap::<String, Vec<f64>>::new();
        let mut crops = BTreeMap::<String, usize>::new();
        let mut deposits = BTreeMap::<String, usize>::new();
        let mut harvests = BTreeMap::new();
        // All occupied sites, including communities lost before the first
        // late window. Physical fields below are PRESENT reconstructions.
        let sites: BTreeSet<_> = records.values().map(|row| row.core.site).collect();
        for site in &sites {
            let site = *site;
            let material = terrain.material_at(site);
            let fertility = hornvale_terrain::fertility(*soil.get(site), &material.soil_depth);
            let crop = hornvale_climate::crop_at(
                climate.biome_expr_at(site).formation,
                climate.mean_temperature_at(site),
                climate.moisture_at(site),
            );
            let deposit = hornvale_worldgen::deposit_of(&terrain, &climate, geo, site);
            let curve = hornvale_worldgen::harvest::Curve::new(
                hornvale_worldgen::harvest::LatDeg::new(geo.coord(site).latitude)
                    .expect("site latitude is valid"),
                hornvale_worldgen::biome_class(climate.biome_at(site)),
            );
            // Twelve phases are the D2 contract. Public curve samples are a
            // reconstruction, not a read of the private phase buffer.
            let samples = std::array::from_fn::<_, 12, _>(|phase| {
                curve.at(phase as f64 * (hornvale_kernel::units::Years::DAYS_PER_YEAR / 12.0))
            });
            let sum = samples.iter().sum::<f64>();
            let shares = samples.map(|sample| if sum > 0.0 { sample / sum } else { 1.0 / 12.0 });
            harvests.insert(site, shares);
            distributions
                .entry("site.harvest_amplitude".into())
                .or_default()
                .push(curve.amplitude());
            println!(
                "SUBSTRATE harvest arm={arm} site={} basis=public_curve_reconstruction amplitude={} raw_samples={samples:?} normalized_shares={shares:?}",
                site.0,
                curve.amplitude()
            );
            *crops.entry(format!("{crop:?}")).or_default() += 1;
            *deposits
                .entry(format!("{:?}", deposit.as_ref().map(|d| d.commodity)))
                .or_default() += 1;
            for (name, value) in [
                ("site.base_capacity", base.at(site)),
                ("site.freshwater", inputs.get(site).freshwater),
                ("site.river_proximity", *river.get(site)),
                ("site.prospectivity", terrain.prospectivity_at(site)),
                ("site.mineral_supply", *supply.mineral.get(site)),
                ("site.detritus", *supply.detritus.get(site)),
                ("site.fertility_grain", fertility.grain_suit),
                ("site.fertility_moisture", fertility.moisture_suit),
                ("site.fertility_depth", fertility.depth_suit),
                ("site.soil_depth", material.soil_depth.get()),
            ] {
                distributions.entry(name.into()).or_default().push(value);
            }
            println!(
                "SUBSTRATE site arm={arm} site={} basis=present_reconstruction inputs={:?} base_capacity={} freshwater_delta={} coast_delta={} hostility_delta={} river={} mineral={} detritus={} forage={} prey={} marine={} chemosynthate={} insolation={} prospectivity={} material={material:?} soil={:?} fertility={fertility:?} crop={crop:?} deposit={deposit:?}",
                site.0,
                inputs.get(site),
                base.at(site),
                base.at(site) - no_freshwater.at(site),
                base.at(site) - no_coast.at(site),
                base.at(site) - no_hostility.at(site),
                river.get(site),
                supply.mineral.get(site),
                supply.detritus.get(site),
                forage.get(site),
                prey.get(site),
                supply.marine.get(site),
                supply.marine_chemosynthate.get(site),
                supply.insolation.get(site),
                terrain.prospectivity_at(site),
                soil.get(site)
            );
        }
        let mut modifiers_seen = BTreeSet::new();
        let niches = hornvale_species::environment_niche_registry();
        let mut seatings = BTreeMap::new();
        for row in records.values() {
            println!(
                "SUBSTRATE identity arm={arm} community={} site={} people={:?} founded={} ended={:?} peak_population={} lineage={}",
                row.community.0,
                row.core.site.0,
                row.core.people,
                row.core.founded,
                row.core.ended,
                row.core.peak_population,
                row.lineage.0
            );
            if !modifiers_seen.insert((row.core.people, row.core.site)) {
                continue;
            }
            let site = row.core.site;
            let bio = components
                .biosphere
                .get(&row.core.people)
                .expect("occupied people has biosphere");
            let realm = components
                .habitat_realm
                .get(&row.core.people)
                .copied()
                .unwrap_or(hornvale_species::HabitatRealm::Surface);
            let seating = seatings
                .entry(row.core.people)
                .or_insert_with(|| match realm {
                    hornvale_species::HabitatRealm::Surface => {
                        hornvale_worldgen::delve_seating::Seating::all_surface(geo)
                    }
                    hornvale_species::HabitatRealm::Subterranean => {
                        hornvale_worldgen::delve_seating::seating_for(
                            geo,
                            &terrain,
                            niches.get(&row.core.people),
                        )
                    }
                });
            println!(
                "SUBSTRATE seating arm={arm} people={:?} site={} basis=present_reconstruction realm={realm:?} rung={:?} multiplier={}",
                row.core.people,
                site.0,
                seating.rung.get(site),
                seating.multiplier.get(site)
            );
            let affinity = components
                .biome_affinity
                .get(&row.core.people)
                .map_or(1.0, |a| a.factor(climate.biome_map().get(site).name()));
            let per_axis = hornvale_worldgen::SUPPLY_AXIS_ORDER
                .into_iter()
                .zip([
                    base.at(site),
                    *forage.get(site),
                    *supply.mineral.get(site),
                    *supply.detritus.get(site),
                    *prey.get(site),
                    *supply.marine.get(site),
                    *supply.marine_chemosynthate.get(site),
                ])
                .collect::<Vec<_>>();
            let weighted = hornvale_worldgen::axis_supply(&bio.niche, &per_axis);
            let saturation = hornvale_worldgen::CAPACITY_V_MAX * weighted
                / (hornvale_worldgen::CAPACITY_K_M + weighted);
            let floor = hornvale_kernel::sovereignty_floor(bio.mass, bio.potency);
            let s = substrate.get(site);
            let cn = &bio.condition_niche;
            let tolerances = [
                cn.temperature.eval(s.temperature_c, floor),
                cn.moisture.eval(s.moisture, floor),
                cn.insolation.eval(s.insolation, floor),
                cn.elevation.eval(s.height_asl_m.get(), 0.0),
            ];
            let tolerance = hornvale_worldgen::tolerance_liebig(cn, s, floor);
            // A surface-reference diagnostic is explicitly NOT a subterranean
            // score or an era-resolved effective capacity.
            println!(
                "SUBSTRATE modifiers arm={arm} people={:?} site={} basis=present_surface_reference realm={realm:?} niche={:?} weighted_supply={weighted} saturated_headcount={saturation} sovereignty_floor={floor} tolerance_temperature_moisture_insolation_elevation={tolerances:?} tolerance_liebig={tolerance} affinity={affinity} surface_product={} subterranean_best_rung_score=GAP_in_witness era_ice=GAP_in_witness",
                row.core.people,
                site.0,
                bio.niche,
                saturation * tolerance * affinity
            );
            if realm == hornvale_species::HabitatRealm::Surface {
                for (name, value) in [
                    ("people_site.weighted_supply", weighted),
                    ("people_site.saturated_headcount", saturation),
                    ("people_site.tolerance", tolerance),
                    (
                        "people_site.surface_product",
                        saturation * tolerance * affinity,
                    ),
                ] {
                    distributions.entry(name.into()).or_default().push(value);
                }
            }
        }
        let witnesses = &built.history.diagnostic_portfolio_windows;
        let mut episodes = BTreeMap::new();
        let mut window_counts = BTreeMap::<u16, (usize, usize, usize, usize)>::new();
        let mut repeated = 0usize;
        let mut debt = 0usize;
        for witness in witnesses {
            let record = records[&witness.community];
            assert_eq!(record.core.site, witness.site);
            let counts = window_counts.entry(witness.window).or_default();
            counts.0 += 1;
            counts.1 += usize::from(witness.opportunity.productive_capacity > 0.0);
            counts.2 += usize::from(witness.opportunity.eligible_exchange_partners > 0);
            counts.3 += usize::from(witness.phases.is_empty());
            for (name, value) in [
                ("window.population", witness.opportunity.population),
                (
                    "window.effective_capacity",
                    witness.opportunity.productive_capacity,
                ),
                (
                    "window.eligible_partners",
                    f64::from(witness.opportunity.eligible_exchange_partners),
                ),
            ] {
                distributions.entry(name.into()).or_default().push(value);
            }
            // Geometric neighbors are a separate read: the public graph
            // reconstruction uses default era config, not this custom bake.
            // Never substitute it for the observed eligibility count.
            let geometric_neighbors: Vec<_> = witnesses
                .iter()
                .filter(|candidate| {
                    candidate.window == witness.window
                        && geo.neighbors(witness.site).contains(&candidate.site)
                })
                .map(|candidate| (candidate.community.0, candidate.site.0))
                .collect();
            println!(
                "SUBSTRATE window arm={arm} window={} observation_time={} community={} site={} settlement_age={} prior_epochs={} population={} effective_capacity={} eligible_partners={} geometric_neighbors={geometric_neighbors:?} cumulative_complete={} debt={:?}",
                witness.window,
                witness.observation_time,
                witness.community.0,
                witness.site.0,
                witness.settlement_age,
                witness.opportunity.prior_epoch_count,
                witness.opportunity.population,
                witness.opportunity.productive_capacity,
                witness.opportunity.eligible_exchange_partners,
                witness.phases.len(),
                witness.incomplete_phases
            );
            debt += witness.incomplete_phases.len();
            let mut occurrences = BTreeMap::<u16, usize>::new();
            for phase in &witness.phases {
                let occurrence = occurrences.entry(phase.phase).or_default();
                let key = (witness.community, phase.phase, *occurrence);
                *occurrence += 1;
                if let Some((_, old)) = episodes.get(&key) {
                    assert_eq!(
                        *old, phase,
                        "a complete cumulative observation is immutable"
                    );
                    repeated += 1;
                } else {
                    episodes.insert(key, (witness, phase));
                }
            }
        }
        let mut attempts = 0usize;
        let mut positive_attempts = 0usize;
        let mut active_phases = 0usize;
        let mut directions = BTreeMap::<String, usize>::new();
        let mut reasons = BTreeMap::<&str, usize>::new();
        let mut edges = BTreeMap::<(BakeId, BakeId, SubsistenceResource), (usize, f64)>::new();
        let mut phase_totals = [0.0; 4];
        let mut zero_output_by_harvest = BTreeMap::<&str, usize>::new();
        for ((community, label, occurrence), (witness, phase)) in &episodes {
            let values = phase.portfolio;
            let total = values.realized_output.iter().sum::<f64>();
            let share = (total > 0.0).then(|| values.realized_output[0] / total);
            let harvest_share = harvests[&witness.site][usize::from(*label)];
            if total == 0.0 {
                *zero_output_by_harvest
                    .entry(if harvest_share == 0.0 {
                        "dormant_curve"
                    } else {
                        "positive_curve_zero_output"
                    })
                    .or_default() += 1;
            }
            let direction = match values.realized_output[0].total_cmp(&values.realized_output[1]) {
                std::cmp::Ordering::Less => "B_greater",
                std::cmp::Ordering::Equal => "equal",
                std::cmp::Ordering::Greater => "A_greater",
            };
            *directions.entry(direction.into()).or_default() += 1;
            active_phases += usize::from(
                values
                    .imports
                    .iter()
                    .chain(values.voluntary_exchange.iter())
                    .any(|x| *x > 0.0),
            );
            for (name, value) in [
                ("phase.output_total", total),
                ("phase.output_a", values.realized_output[0]),
                ("phase.output_b", values.realized_output[1]),
                ("phase.shortfall_a_ratio", values.shortfall[0]),
                ("phase.shortfall_b_ratio", values.shortfall[1]),
                ("phase.import_a", values.imports[0]),
                ("phase.import_b", values.imports[1]),
            ] {
                distributions.entry(name.into()).or_default().push(value);
            }
            if let Some(share) = share {
                distributions
                    .entry("phase.a_share".into())
                    .or_default()
                    .push(share);
            }
            println!(
                "SUBSTRATE phase arm={arm} community={} site={} phase={label} occurrence={occurrence} first_window={} observed_by={} epoch_time=GAP opening_stock=GAP demand_quantity=GAP reconstructed_harvest_share={harvest_share} output={:?} a_share={share:?} imports={:?} exports={:?} shortfall_ratio={:?} mechanisms={:?}",
                community.0,
                witness.site.0,
                witness.window,
                witness.observation_time,
                values.realized_output,
                values.imports,
                values.voluntary_exchange,
                values.shortfall,
                phase.mechanism_availability
            );
            let mut incoming = [0.0; 2];
            for attempt in &phase.exchange_attempts {
                attempts += 1;
                assert_eq!(attempt.requester, *community);
                assert!(attempt.requested.is_finite() && attempt.requested > 0.0);
                assert!(attempt.delivered.is_finite() && attempt.delivered >= 0.0);
                let source = attempt.counterparty.map(|id| records[&id]);
                let reason = if attempt.statuses.contains(&ExchangeStatus::Impossible) {
                    "no_traversable_direct_counterparty"
                } else if attempt.statuses.contains(&ExchangeStatus::Refused) && source.is_none() {
                    "neighbors_exist_but_no_usable_typed_proposal"
                } else if attempt.statuses.contains(&ExchangeStatus::Refused) {
                    "selected_proposal_zero_funding"
                } else {
                    "positive_delivery"
                };
                *reasons.entry(reason).or_default() += 1;
                println!(
                    "SUBSTRATE attempt arm={arm} destination={} destination_site={} phase={label} occurrence={occurrence} first_window={} source={:?} source_site={:?} resource={:?} requested={} delivered={} statuses={:?} reason={reason}",
                    community.0,
                    witness.site.0,
                    witness.window,
                    attempt.counterparty.map(|id| id.0),
                    source.map(|r| r.core.site.0),
                    attempt.resource,
                    attempt.requested,
                    attempt.delivered,
                    attempt.statuses
                );
                if attempt.delivered > 0.0 {
                    assert!(attempt.statuses.contains(&ExchangeStatus::Proposed));
                    assert!(attempt.statuses.contains(&ExchangeStatus::Accepted));
                    let source = source.expect("delivery has a source identity");
                    assert_ne!(source.community, *community);
                    incoming[resource_index(attempt.resource)] += attempt.delivered;
                    positive_attempts += 1;
                    let edge = edges
                        .entry((source.community, *community, attempt.resource))
                        .or_default();
                    edge.0 += 1;
                    edge.1 += attempt.delivered;
                    println!(
                        "SUBSTRATE delivery arm={arm} from={} from_site={} to={} to_site={} resource={:?} quantity={} destination_phase={label} destination_occurrence={occurrence} first_window={} source_epoch_join=GAP",
                        source.community.0,
                        source.core.site.0,
                        community.0,
                        witness.site.0,
                        attempt.resource,
                        attempt.delivered,
                        witness.window
                    );
                }
            }
            // Public request receipts must explain this phase's imports. Do
            // not assert closed-system conservation across survivor windows.
            for index in 0..2 {
                let tolerance = f64::EPSILON
                    * (phase.exchange_attempts.len() + 1) as f64
                    * incoming[index].max(values.imports[index]).max(1.0)
                    * 8.0;
                assert!(
                    (incoming[index] - values.imports[index]).abs() <= tolerance,
                    "request receipts equal observed imports"
                );
                phase_totals[index] += values.imports[index];
                phase_totals[index + 2] += values.voluntary_exchange[index];
            }
        }
        for ((source, destination, resource), (count, quantity)) in &edges {
            println!(
                "SUBSTRATE edge arm={arm} from={} from_site={} to={} to_site={} resource={resource:?} records={count} quantity={quantity}",
                source.0,
                records[source].core.site.0,
                destination.0,
                records[destination].core.site.0
            );
        }
        let c = built.exchange;
        assert_eq!(c.conservation_residuals, [0.0; 2]);
        assert!(c.funded_proposals <= c.declared_proposals);
        assert!(c.positive_deliveries == 0 || c.funded_proposals > 0);
        let directional = c.positive_capacities
            + c.capacity_blocked_by_surplus
            + c.capacity_blocked_by_shortfall
            + c.capacity_blocked_by_both;
        println!(
            "SUBSTRATE whole_bake arm={arm} directional_candidates={directional} census={c:?}"
        );
        println!("SUBSTRATE zero_production arm={arm} classes={zero_output_by_harvest:?}");
        println!(
            "SUBSTRATE boundary arm={arm} occupied_identities={} occupied_sites={} captured_identities={} window_rows={} window_counts_alive_positive_capacity_with_partner_empty={window_counts:?} unique_complete_phases={} repeated_captures_removed={repeated} debt_captures={debt} active_phases={active_phases} observed_attempts={attempts} observed_positive_deliveries={positive_attempts} whole_bake_positive_deliveries={} retained_typed_edges={} imports_a_b_exports_a_b={phase_totals:?} output_directions={directions:?} reasons={reasons:?} crop_site_counts={crops:?} deposit_site_counts={deposits:?}",
            records.len(),
            sites.len(),
            witnesses
                .iter()
                .map(|w| w.community)
                .collect::<BTreeSet<_>>()
                .len(),
            witnesses.len(),
            episodes.len(),
            c.positive_deliveries,
            edges.len()
        );
        for (name, samples) in distributions {
            substrate_distribution(arm, &name, samples);
        }
        println!(
            "SUBSTRATE gaps arm={arm} present_fields_not_historical=true species_surface_modifiers_not_underworld=true era_capacity_map_ice_and_seating_not_captured=true phase_opening_and_closing_inventory_demand_population_missing=true harvest_share_reconstructed_not_captured=true phase_occurrence_not_global_epoch=true eligible_neighbor_ids_and_typed_capacity_components_not_retained=true source_export_epoch_join_missing=true pre_window_deaths_have_no_portfolio=true whole_bake_counters_not_survivor_denominators=true attempted_Proposed_status_not_mutual_declared_proposal=true coercive_and_protection_typed_flows_unavailable=true"
        );
    }
}
