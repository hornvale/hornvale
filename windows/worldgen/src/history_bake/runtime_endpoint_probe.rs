//! Ignored runtime audit. The parent includes this module and its four hooks
//! only under cfg(test). Hooks borrow Bake; counterfactual clearing never
//! reaches apply_subsistence_deliveries or consumes a stream.

use super::*;
use std::cell::RefCell;

#[derive(Clone, Copy, Debug)]
struct Key {
    seed: u64,
    epoch_year: f64,
    phase: usize,
    era_index: usize,
}

#[derive(Clone, Debug)]
struct Opening {
    index: usize,
    snapshot: ExchangeCommunitySnapshot,
    capacity: f64,
    ice_factor: f64,
    effective: f64,
    harvest_share: f64,
    occurrence: usize,
}

struct Pending {
    key: Key,
    opening: BTreeMap<BakeId, Opening>,
    clearing: Option<ExchangeClearing>,
    selected: BTreeSet<BakeId>,
}

#[derive(Default)]
struct Trace {
    year: Option<f64>,
    pending: Option<Pending>,
    counts: BTreeMap<&'static str, usize>,
    cases: BTreeSet<&'static str>,
    lines: Vec<String>,
    occurrences: BTreeMap<(BakeId, usize), usize>,
    receipts: Vec<(Key, usize, SubsistenceDelivery)>,
}

thread_local! {
    static TRACE: RefCell<Option<Trace>> = const { RefCell::new(None) };
}

fn count(trace: &mut Trace, name: &'static str, value: usize) {
    *trace.counts.entry(name).or_default() += value;
}

fn with_trace(run: impl FnOnce(&mut Trace)) {
    TRACE.with(|slot| {
        if let Some(trace) = slot.borrow_mut().as_mut() {
            run(trace);
        }
    });
}

pub(super) fn epoch(year: f64) {
    with_trace(|trace| trace.year = Some(year));
}

pub(super) fn before_production(
    bake: &Bake<'_>,
    snapshot: &[usize],
    era: &EraClimate,
    shares: &[[f64; PHASES_PER_YEAR]],
    phase: usize,
) {
    with_trace(|trace| {
        assert!(trace.pending.is_none(), "previous phase completed");
        let opening = snapshot
            .iter()
            .copied()
            .filter(|&i| bake.communities[i].alive)
            .map(|index| {
                let c = &bake.communities[index];
                let occurrence = trace.occurrences.entry((c.id, phase)).or_default();
                let row = Opening {
                    index,
                    snapshot: ExchangeCommunitySnapshot {
                        id: c.id,
                        site: c.site,
                        projected_population: c.population,
                        opening_stock: c.subsistence,
                    },
                    capacity: bake.caps_now()[c.people_idx].at(c.site),
                    ice_factor: Bake::factor(era, c.site),
                    effective: bake.eff_capacity(era, c.site, c.people_idx),
                    harvest_share: shares[index][phase],
                    occurrence: *occurrence,
                };
                *occurrence += 1;
                (c.id, row)
            })
            .collect();
        trace.pending = Some(Pending {
            key: Key {
                seed: bake.seed.0,
                epoch_year: trace.year.expect("actual run_epoch key"),
                phase,
                era_index: bake.cur_graph,
            },
            opening,
            clearing: None,
            selected: BTreeSet::new(),
        });
        count(trace, "phases", 1);
    });
}

fn capacities(snapshot: &ExchangeCommunitySnapshot) -> [ExchangeCapacityComponents; 2] {
    [SubsistenceResource::A, SubsistenceResource::B]
        .map(|r| exchange_capacity_components(snapshot, r))
}

fn complementary(
    a: [ExchangeCapacityComponents; 2],
    b: [ExchangeCapacityComponents; 2],
    raw: bool,
) -> bool {
    let value = |c: ExchangeCapacityComponents| if raw { c.raw_capacity } else { c.capacity };
    (value(a[0]) > 0.0 && value(b[1]) > 0.0) || (value(a[1]) > 0.0 && value(b[0]) > 0.0)
}

pub(super) fn at_clearing(
    bake: &Bake<'_>,
    phase: usize,
    snapshots: &[ExchangeCommunitySnapshot],
    actual: &ExchangeClearing,
) {
    with_trace(|trace| {
        let mut pending = trace.pending.take().expect("production opening captured");
        assert_eq!(pending.key.phase, phase);
        assert_eq!(pending.key.seed, bake.seed.0);
        assert_eq!(pending.key.epoch_year, trace.year.unwrap());
        assert_eq!(pending.key.era_index, bake.cur_graph);
        let mut snapshots = snapshots.to_vec();
        snapshots.sort_by_key(|s| s.id);
        let adjacency = local_exchange_adjacency(bake.cur(), &snapshots);
        let caps: Vec<_> = snapshots.iter().map(capacities).collect();
        assert_eq!(pending.opening.len(), snapshots.len());
        for (i, s) in snapshots.iter().enumerate() {
            let before = &pending.opening[&s.id];
            let live = &bake.communities[before.index];
            let production = bake.portfolio_diagnostics[before.index]
                .phases
                .last()
                .unwrap()
                .1
                .portfolio
                .realized_output;
            assert_eq!(live.id, before.snapshot.id);
            assert_eq!(s.site, before.snapshot.site);
            assert_eq!(s.projected_population, before.snapshot.projected_population);
            assert_eq!(s.opening_stock.quantities, live.subsistence.quantities);
            assert_eq!(
                s.opening_stock.quantities,
                std::array::from_fn(|r| before.snapshot.opening_stock.quantities[r] + production[r]),
                "matching receives post-production stock"
            );
            count(trace, "post_production_snapshots_verified", 1);
            for c in caps[i] {
                count(trace, "directional_candidates", 1);
                count(
                    trace,
                    "raw_positive_capacity",
                    usize::from(c.raw_capacity > 0.0),
                );
                count(
                    trace,
                    "reserved_positive_capacity",
                    usize::from(c.capacity > 0.0),
                );
                count(
                    trace,
                    "reservation_eliminates_capacity",
                    usize::from(c.raw_capacity > 0.0 && c.capacity == 0.0),
                );
                count(
                    trace,
                    "positive_capacity_with_neighbor",
                    usize::from(c.capacity > 0.0 && !adjacency[i].is_empty()),
                );
                count(
                    trace,
                    "capacity_missing_surplus",
                    usize::from(c.capacity == 0.0 && c.shortfall > 0.0),
                );
                count(
                    trace,
                    "capacity_missing_opposite_shortfall",
                    usize::from(c.capacity == 0.0 && c.surplus > 0.0),
                );
            }
            for j in 0..snapshots.len() {
                if i == j {
                    continue;
                }
                let eligible = adjacency[i].contains(&j);
                let reserved_match = complementary(caps[i], caps[j], false);
                let raw_match = complementary(caps[i], caps[j], true);
                count(trace, "ordered_alive_pairs", 1);
                count(trace, "eligible_ordered_pairs", usize::from(eligible));
                count(
                    trace,
                    "global_raw_complementary_pairs",
                    usize::from(raw_match),
                );
                count(
                    trace,
                    "global_reserved_complementary_pairs",
                    usize::from(reserved_match),
                );
                count(
                    trace,
                    "eligible_raw_complementary_pairs",
                    usize::from(raw_match && eligible),
                );
                count(
                    trace,
                    "eligible_reserved_complementary_pairs",
                    usize::from(reserved_match && eligible),
                );
                count(
                    trace,
                    "topology_blocks_reserved_pair",
                    usize::from(reserved_match && !eligible),
                );
                if eligible
                    && raw_match
                    && !reserved_match
                    && trace.cases.insert("first_reservation_lost_pair")
                {
                    select_pair(
                        trace,
                        &mut pending,
                        bake,
                        &snapshots,
                        i,
                        j,
                        "first_reservation_lost_pair",
                    );
                }
                if eligible
                    && caps[i].iter().any(|c| c.capacity > 0.0)
                    && !reserved_match
                    && trace.cases.insert("first_zero_match_neighbor")
                {
                    select_pair(
                        trace,
                        &mut pending,
                        bake,
                        &snapshots,
                        i,
                        j,
                        "first_zero_match_neighbor",
                    );
                }
            }
        }
        // Both pure clearings see the IDENTICAL actual snapshot and graph.
        // Replay the active mode too, asserting it equals the real result.
        let standard =
            clear_local_exchange_with_treatment(bake.cur(), &snapshots, ExchangeTreatment::Enabled);
        let independent = clear_local_exchange_with_treatment(
            bake.cur(),
            &snapshots,
            ExchangeTreatment::EnabledIndependentImports,
        );
        assert_eq!(
            actual,
            if bake.exchange_treatment.uses_independent_imports() {
                &independent
            } else {
                &standard
            }
        );
        assert_eq!(actual.conservation_residuals, [0.0; 2]);
        count(trace, "actual_declarations", actual.declared_proposals);
        count(trace, "actual_funded", actual.funded_proposals);
        count(trace, "actual_deliveries", actual.deliveries.len());
        count(
            trace,
            "same_snapshot_standard_deliveries",
            standard.deliveries.len(),
        );
        count(
            trace,
            "same_snapshot_independent_deliveries",
            independent.deliveries.len(),
        );
        for (name, clearing) in [
            ("first_actual_delivery", actual),
            ("first_same_snapshot_independent_delivery", &independent),
            ("first_same_snapshot_standard_delivery", &standard),
        ] {
            if let Some(d) = clearing.deliveries.first()
                && trace.cases.insert(name)
            {
                let i = snapshots.iter().position(|s| s.id == d.from).unwrap();
                let j = snapshots.iter().position(|s| s.id == d.to).unwrap();
                select_pair(trace, &mut pending, bake, &snapshots, i, j, name);
            }
        }
        if !pending.selected.is_empty() {
            let (proposals, requests) = generated_direct_exchange_proposals(&snapshots, &adjacency);
            let funded = fund_declared_exchange_paths(&snapshots, &proposals);
            let allocations: Vec<_> = independent
                .attempts
                .iter()
                .filter(|a| {
                    pending.selected.contains(&a.requester)
                        || a.counterparty
                            .is_some_and(|id| pending.selected.contains(&id))
                })
                .collect();
            trace.lines.push(format!("ENDPOINT clearing key={:?} active_mode={:?} alive={} standard_directional_requests={requests} standard_proposals={proposals:?} standard_funding_allocation={funded:?} standard_deliveries={:?} independent_declared={} independent_funded={} selected_endpoint_independent_allocations={allocations:?} active_deliveries={:?} residual={:?}", pending.key, bake.exchange_treatment, snapshots.len(), standard.deliveries, independent.declared_proposals, independent.funded_proposals, actual.deliveries, actual.conservation_residuals));
        }
        for d in &actual.deliveries {
            let i = snapshots
                .iter()
                .position(|s| s.id == d.from)
                .expect("source in snapshot");
            let j = snapshots
                .iter()
                .position(|s| s.id == d.to)
                .expect("destination in snapshot");
            assert_ne!(d.from, d.to);
            assert!(
                adjacency[i].contains(&j),
                "delivery crosses an eligible edge"
            );
            assert!(actual.funded_proposals > 0 && actual.declared_proposals > 0);
            assert!(
                actual.attempts.iter().any(|a| a.requester == d.to
                    && a.counterparty == Some(d.from)
                    && a.resource == d.resource
                    && a.delivered == d.quantity
                    && a.statuses.contains(&ExchangeStatus::Proposed)
                    && a.statuses.contains(&ExchangeStatus::Accepted)),
                "every delivery has a funded request receipt"
            );
            trace
                .receipts
                .push((pending.key, pending.opening[&d.to].occurrence, d.clone()));
        }
        for a in &actual.attempts {
            let i = snapshots.iter().position(|s| s.id == a.requester).unwrap();
            if a.counterparty.is_none() {
                assert_eq!(a.delivered, 0.0);
                assert_eq!(
                    a.statuses.contains(&ExchangeStatus::Impossible),
                    adjacency[i].is_empty()
                );
                assert_eq!(
                    a.statuses.contains(&ExchangeStatus::Refused),
                    !adjacency[i].is_empty()
                );
            }
            count(
                trace,
                "actual_refused",
                usize::from(a.statuses.contains(&ExchangeStatus::Refused)),
            );
            count(
                trace,
                "actual_impossible",
                usize::from(a.statuses.contains(&ExchangeStatus::Impossible)),
            );
        }
        pending.clearing = Some(actual.clone());
        trace.pending = Some(pending);
    });
}

fn select_pair(
    trace: &mut Trace,
    pending: &mut Pending,
    bake: &Bake<'_>,
    snapshots: &[ExchangeCommunitySnapshot],
    i: usize,
    j: usize,
    reason: &str,
) {
    let a = &snapshots[i];
    let b = &snapshots[j];
    pending.selected.extend([a.id, b.id]);
    let conductance: Vec<_> = bake
        .cur()
        .edges(a.site)
        .iter()
        .filter(|edge| edge.to == b.site)
        .map(|edge| (edge.conductance, edge.kind))
        .collect();
    trace.lines.push(format!("ENDPOINT pair reason={reason} key={:?} source={:?} source_site={:?} destination={:?} destination_site={:?} conductance_and_kind={conductance:?} source_capacity_a_b={:?} destination_capacity_a_b={:?}", pending.key, a.id, a.site, b.id, b.site, capacities(a), capacities(b)));
    for s in [a, b] {
        let before = &pending.opening[&s.id];
        let production = bake.portfolio_diagnostics[before.index]
            .phases
            .last()
            .unwrap()
            .1
            .portfolio
            .realized_output;
        let demand = subsistence_basket_demand(s.projected_population);
        let reservation = std::array::from_fn::<_, 2, _>(|r| {
            demand.quantities[r].min(s.opening_stock.quantities[r])
        });
        let neighbors = local_exchange_adjacency(bake.cur(), snapshots)
            [if s.id == a.id { i } else { j }]
        .iter()
        .map(|&n| (snapshots[n].id, snapshots[n].site))
        .collect::<Vec<_>>();
        trace.lines.push(format!("ENDPOINT input key={:?} community={:?} site={:?} occurrence={} opening_before_production={:?} capacity_before_ice={} ice_factor={} effective_capacity={} epoch_start_population={} harvest_share={} output={production:?} stock_entering_clearing={:?} demand={:?} reserved_available={reservation:?} reservation_is_budget_not_stock_debit=true offer_a_b={:?} eligible_neighbors={neighbors:?}", pending.key, s.id, s.site, before.occurrence, before.snapshot.opening_stock.quantities, before.capacity, before.ice_factor, before.effective, s.projected_population, before.harvest_share, s.opening_stock.quantities, demand.quantities, capacities(s)));
    }
}

pub(super) fn after_consumption(bake: &Bake<'_>, phase: usize) {
    with_trace(|trace| {
        let pending = trace.pending.take().expect("clearing observed");
        let clearing = pending.clearing.expect("actual clearing retained");
        assert_eq!(pending.key.phase, phase);
        for (&id, before) in &pending.opening {
            let c = &bake.communities[before.index];
            let (label, diagnostic) = bake.portfolio_diagnostics[before.index]
                .phases
                .last()
                .unwrap();
            assert_eq!(usize::from(*label), phase);
            assert_eq!(
                (c.id, c.site, c.population),
                (
                    id,
                    before.snapshot.site,
                    before.snapshot.projected_population
                )
            );
            let mut incoming = [0.0; 2];
            let mut outgoing = [0.0; 2];
            for d in &clearing.deliveries {
                let r = subsistence_resource_index(d.resource);
                if d.to == id {
                    incoming[r] += d.quantity;
                }
                if d.from == id {
                    outgoing[r] += d.quantity;
                }
            }
            let available = std::array::from_fn::<_, 2, _>(|r| {
                before.snapshot.opening_stock.quantities[r]
                    + diagnostic.portfolio.realized_output[r]
                    + incoming[r]
                    - outgoing[r]
            });
            let demand = subsistence_basket_demand(c.population);
            let (closing, shortfall) = consume_subsistence(
                SubsistenceInventory {
                    quantities: available,
                },
                demand,
            );
            assert_eq!(
                c.subsistence, closing,
                "opening + production + imports - exports - consumption conserves stocks"
            );
            assert_eq!(diagnostic.portfolio.imports, incoming);
            assert_eq!(diagnostic.portfolio.voluntary_exchange, outgoing);
            assert_eq!(
                diagnostic.portfolio.shortfall,
                typed_subsistence_ratios(shortfall, demand).1
            );
            assert!(
                diagnostic.production_observed
                    && diagnostic.exchange_observed
                    && diagnostic.shortfall_observed
            );
            count(trace, "endpoint_stock_and_d4_checks", 1);
            if pending.selected.contains(&id) {
                let consumed =
                    std::array::from_fn::<_, 2, _>(|r| available[r].min(demand.quantities[r]));
                trace.lines.push(format!("ENDPOINT close key={:?} community={id:?} site={:?} imports={incoming:?} exports={outgoing:?} stock_after_clearing={available:?} consumed={consumed:?} shortfall_quantity={:?} closing={:?} d4={:?} d4_attempts={:?} complete=true", pending.key, c.site, shortfall.quantities, closing.quantities, diagnostic.portfolio, diagnostic.exchange_attempts));
            }
        }
    });
}

fn capture(
    run: impl FnOnce() -> crate::ExchangeTreatmentBuild,
) -> (crate::ExchangeTreatmentBuild, Trace) {
    struct Reset;
    impl Drop for Reset {
        fn drop(&mut self) {
            TRACE.with(|slot| *slot.borrow_mut() = None);
        }
    }
    TRACE.with(|slot| {
        assert!(slot.borrow().is_none(), "runtime capture must not nest");
        *slot.borrow_mut() = Some(Trace::default());
    });
    let _reset = Reset;
    let built = run();
    let trace = TRACE.with(|slot| slot.borrow_mut().take().unwrap());
    assert!(trace.pending.is_none());
    (built, trace)
}

#[test]
#[ignore = "probe: seed-5 shared endpoint runtime witness, no production changes"]
fn shared_endpoint_runtime_readout() {
    for (arm, treatment, composition) in [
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
        let components = crate::WorldComponents::assemble().expect("components assemble");
        let build = || {
            crate::build_world_with_exchange_treatment_and_years_and_genesis_scale_and_composition(
                Seed(5),
                &hornvale_astronomy::SkyPins::default(),
                &hornvale_terrain::TerrainPins::default(),
                &crate::SettlementPins::default(),
                &components,
                treatment,
                -2000.0,
                0.0,
                8.0,
                composition,
            )
            .expect("seed-5 D5B world builds")
        };
        let (built, trace) = capture(build);
        let unobserved = build();
        assert_eq!(built.history.records, unobserved.history.records);
        assert_eq!(
            built.history.diagnostic_portfolio_windows,
            unobserved.history.diagnostic_portfolio_windows
        );
        assert_eq!(built.exchange, unobserved.exchange);
        assert_eq!(
            serde_json::to_vec(&built.world.ledger).unwrap(),
            serde_json::to_vec(&unobserved.world.ledger).unwrap(),
            "trace is save-inert"
        );
        assert!(
            trace.cases.contains("first_zero_match_neighbor"),
            "selected live neighboring capacity witness is non-vacuous"
        );
        println!(
            "ENDPOINT config arm={arm} seed=5 years=-2000..0 genesis_scale=8 composition={composition:?} counts={:?} cases={:?} trace_inert=true",
            trace.counts, trace.cases
        );
        for line in &trace.lines {
            println!("arm={arm} {line}");
        }
        let mut retained = BTreeSet::new();
        for window in &built.history.diagnostic_portfolio_windows {
            let mut occurrences = BTreeMap::<usize, usize>::new();
            for phase in &window.phases {
                let occurrence = occurrences.entry(usize::from(phase.phase)).or_default();
                for a in &phase.exchange_attempts {
                    if a.delivered > 0.0 {
                        retained.insert((
                            a.requester,
                            usize::from(phase.phase),
                            *occurrence,
                            a.counterparty.unwrap(),
                            a.resource,
                            a.delivered.to_bits(),
                        ));
                    }
                }
                *occurrence += 1;
            }
        }
        let mut observed = 0;
        let mut missing = Vec::new();
        for (key, occurrence, d) in &trace.receipts {
            if retained.contains(&(
                d.to,
                key.phase,
                *occurrence,
                d.from,
                d.resource,
                d.quantity.to_bits(),
            )) {
                observed += 1;
            } else {
                missing.push((key, d));
            }
        }
        assert_eq!(
            observed,
            retained.len(),
            "every late-window receipt has a runtime delivery"
        );
        assert_eq!(
            trace.receipts.len() as u64,
            built.exchange.positive_deliveries
        );
        println!(
            "ENDPOINT observation arm={arm} runtime_receipts={} retained_receipts={observed} missing_receipts={} first_missing={:?}",
            trace.receipts.len(),
            missing.len(),
            missing.first()
        );
        let first_window = built
            .history
            .diagnostic_portfolio_windows
            .first()
            .unwrap()
            .observation_time;
        let missing_destinations: BTreeSet<_> = missing.iter().map(|(_, d)| d.to).collect();
        let missing_destination_ends: Vec<_> = built
            .history
            .records
            .iter()
            .filter(|r| missing_destinations.contains(&r.community))
            .map(|r| (r.community, r.core.site, r.core.ended))
            .collect();
        let ended_before_window = missing
            .iter()
            .filter(|(_, d)| {
                built.history.records.iter().any(|r| {
                    r.community == d.to && r.core.ended.is_some_and(|year| year < first_window)
                })
            })
            .count();
        println!(
            "ENDPOINT observation_loss arm={arm} first_window={first_window} receipts_to_destinations_ended_before_window={ended_before_window} missing_destination_ends={missing_destination_ends:?}"
        );
        println!(
            "ENDPOINT gaps arm={arm} species_capacity_internal_factors_not_in_Bake=true standard_augmenting_paths_not_retained=true epoch_tribute_not_a_typed_phase_deduction=true unobserved_counterfactual_not_applied=true"
        );
    }
}
