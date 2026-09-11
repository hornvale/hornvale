//! Per-seed D5 comparative-apex probe.
#![allow(clippy::disallowed_methods)]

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
    raw.inbound_distinct_source_count = source_sets.iter().flatten().count();
    provenance.voluntary.inbound_source_counts = raw.inbound_source_counts;
    provenance.voluntary.inbound_distinct_source_count = raw.inbound_distinct_source_count;
    raw.inbound_availability = [D5ObservationAvailability::Available; 2];
    raw.outbound_availability = [D5ObservationAvailability::Available; 2];
    provenance.voluntary.inbound_availability = raw.inbound_availability;
    provenance.coercive.inbound_availability = raw.inbound_availability;
    provenance.protection.inbound_availability = raw.inbound_availability;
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

/// Aggregate every complete phase observed for one identity across all of its
/// windows. This is a readout-only counterfactual: it asks whether the
/// schedule is splitting a genuinely recurring flow into too many one-phase
/// observations.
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
    for witness in witnesses {
        for phase in &witness.phases {
            let (phase_raw, phase_provenance) = flow_from_phase(witness.community, phase);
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
        phase_records.extend(witness.incomplete_phases.iter().map(|debt| D5PhaseRecord {
            phase: debt.phase,
            window: u32::from(witness.window),
            raw: D5FlowVector::zero(),
            completeness: D5PhaseCompleteness::Incomplete,
        }));
        if witness.phases.is_empty() && witness.incomplete_phases.is_empty() {
            // An empty capture is missing evidence, not a fully observed
            // no-episode phase; later activity must not erase this window.
            phase_records.push(D5PhaseRecord {
                phase: 0,
                window: u32::from(witness.window),
                raw: D5FlowVector::zero(),
                completeness: D5PhaseCompleteness::Incomplete,
            });
        }
    }
    if phase_records.is_empty() {
        return None;
    }
    raw.inbound_source_counts = [source_sets[0].len(), source_sets[1].len()];
    raw.inbound_distinct_source_count = source_sets.iter().flatten().count();
    raw.inbound_availability = [D5ObservationAvailability::Available; 2];
    raw.outbound_availability = [D5ObservationAvailability::Available; 2];
    provenance.voluntary.inbound_source_counts = raw.inbound_source_counts;
    provenance.voluntary.inbound_distinct_source_count = raw.inbound_distinct_source_count;
    provenance.voluntary.inbound_availability = raw.inbound_availability;
    provenance.coercive.inbound_availability = raw.inbound_availability;
    provenance.protection.inbound_availability = raw.inbound_availability;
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
    assert_eq!(report.verdict, D5ApexVerdict::QualifiedFailure);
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
    assert_eq!(report.verdict, D5ApexVerdict::QualifiedFailure);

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
