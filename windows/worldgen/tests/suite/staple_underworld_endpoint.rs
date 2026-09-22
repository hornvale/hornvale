//! Public-API underground endpoint join for The Staple D5B.
#![allow(clippy::disallowed_methods)]

use super::*;
use hornvale_kernel::{Band, Seed};
use hornvale_worldgen as wg;

fn build(arm: &str) -> wg::ExchangeTreatmentBuild {
    let components = WorldComponents::assemble().expect("components");
    let (exchange, composition) = match arm {
        "legacy" => (
            ExchangeTreatment::Enabled,
            SubsistenceCompositionTreatment::Legacy,
        ),
        "pulse_independent" => (
            ExchangeTreatment::EnabledIndependentImports,
            SubsistenceCompositionTreatment::CommunityPulseMix,
        ),
        _ => panic!("unknown arm {arm}"),
    };
    wg::build_world_with_exchange_treatment_and_years_and_genesis_scale_and_composition(
        Seed(5),
        &hornvale_astronomy::SkyPins::default(),
        &hornvale_terrain::TerrainPins::default(),
        &SettlementPins::default(),
        &components,
        exchange,
        -2000.0,
        0.0,
        8.0,
        composition,
    )
    .expect("seed-5 D5B world builds")
}

fn endpoint_lines(arm: &str, built: &wg::ExchangeTreatmentBuild) -> Vec<String> {
    let terrain = wg::terrain_of(&built.world).expect("terrain reconstructs");
    let climate = wg::climate_from(&built.world, &terrain).expect("climate reconstructs");
    let geo = terrain.geosphere();
    let components = WorldComponents::assemble().expect("components");
    let niches = hornvale_species::environment_niche_registry();
    let sky = wg::sky_of(&built.world).expect("sky reconstructs");
    let system = sky.system();
    let regime = match system.anchor.rotation {
        hornvale_astronomy::Rotation::Spinning { day, .. } => {
            hornvale_climate::RotationRegime::Spinning {
                day_std: day.as_std_days(),
            }
        }
        hornvale_astronomy::Rotation::Locked => hornvale_climate::RotationRegime::Locked,
    };
    let supply = wg::EraInvariantSupply::build(
        geo,
        &terrain,
        &climate,
        system.anchor.obliquity.get(),
        hornvale_astronomy::insolation_rel(&system.star, &system.anchor),
        &regime,
    );
    let adjust = wg::EraAdjust::present(&terrain);
    let surface = wg::substrate_field_at(geo, &terrain, &climate, &supply.insolation, &adjust);
    let underground = wg::subterranean_substrate_field_per_rung(geo, &terrain, &surface);
    let energy = wg::energy::subterranean_energy_field_per_rung(geo, &terrain, &underground);
    let base = hornvale_demography::carrying_capacity(
        geo,
        &wg::carrying_inputs_at(
            geo,
            &terrain,
            &climate,
            &adjust,
            wg::ablation::ChannelMask::NONE,
        ),
    );
    let forage = wg::forage_supply_field(geo, base.as_vertex_map());
    let prey = wg::prey_supply_field(geo, &forage);
    let records: BTreeMap<_, _> = built
        .history
        .records
        .iter()
        .map(|record| (record.community, record))
        .collect();
    let mut lines = Vec::new();

    for witness in &built.history.diagnostic_portfolios {
        let record = records
            .get(&witness.community)
            .expect("portfolio community has an occupation record");
        let people = record.core.people;
        let realm = components
            .habitat_realm
            .get(&people)
            .copied()
            .unwrap_or(hornvale_species::HabitatRealm::SURFACE);
        if realm != hornvale_species::HabitatRealm::Subterranean {
            continue;
        }
        let bio = components
            .biosphere
            .get(&people)
            .expect("underground people has biosphere traits");
        let affinity = components.biome_affinity.get(&people).cloned();
        let seating = wg::delve_seating::seating_for(geo, &terrain, niches.get(&people));
        let maps = wg::per_species_capacity_at(
            geo,
            &terrain,
            &climate,
            &supply,
            &adjust,
            &[bio],
            &[realm],
            std::slice::from_ref(&affinity),
        );
        let capacity = &maps[0].1;
        let site = witness.site;
        let floor = hornvale_kernel::sovereignty_floor(bio.mass, bio.potency);
        let niche_weight = bio.niche.weight(hornvale_kernel::CHEMOSYNTHATE);
        let best = Band::habitation()
            .iter()
            .filter_map(|&rung| {
                let substrate = underground.get(site)[rung as usize]?;
                let chem = energy.get(site)[rung as usize]?;
                let sources = [
                    base.at(site),
                    *forage.get(site),
                    *supply.mineral.get(site),
                    *supply.detritus.get(site),
                    *prey.get(site),
                    *supply.marine.get(site),
                    chem,
                ];
                let per_axis: Vec<_> = wg::SUPPLY_AXIS_ORDER.into_iter().zip(sources).collect();
                let weighted = wg::axis_supply(&bio.niche, &per_axis);
                let headcount = wg::CAPACITY_V_MAX * weighted / (wg::CAPACITY_K_M + weighted);
                let tolerance = wg::tolerance_liebig(&bio.condition_niche, &substrate, floor);
                let affinity_factor = affinity
                    .as_ref()
                    .map_or(1.0, |a| a.factor(climate.biome_map().get(site).name()));
                Some((
                    rung,
                    headcount * tolerance * affinity_factor,
                    weighted,
                    tolerance,
                    substrate,
                    chem,
                ))
            })
            .max_by(|a, b| a.1.total_cmp(&b.1).then(a.0.cmp(&b.0)));
        let Some((best_rung, best_score, weighted, local_tolerance, substrate, _)) = best else {
            continue;
        };
        let fixed_tolerance = bio
            .condition_niche
            .moisture
            .eval(climate.moisture_at(site), floor)
            .min(
                bio.condition_niche
                    .insolation
                    .eval(*supply.insolation.get(site), floor),
            );
        let seated_rung = *seating.rung.get(site);
        let seated_multiplier = *seating.multiplier.get(site);
        let output: [f64; 2] = witness.phases.iter().fold([0.0; 2], |mut total, phase| {
            total[0] += phase.portfolio.realized_output[0];
            total[1] += phase.portfolio.realized_output[1];
            total
        });
        let chem_values: Vec<_> = Band::habitation()
            .iter()
            .filter_map(|&rung| energy.get(site)[rung as usize].map(|v| (rung, v)))
            .collect();
        let dominant: Vec<_> = Band::habitation()
            .iter()
            .filter_map(|&rung| {
                let cave = terrain.cave_at(site)?;
                let depth = hornvale_terrain::delve::rung_evaluation_depth_m(
                    rung,
                    terrain.geothermal_gradient_at(site),
                    cave.depth_reach_m,
                )?;
                Some((
                    rung,
                    wg::energy::dominant_source(
                        &terrain.material_at(site),
                        terrain.geothermal_gradient_at(site),
                        depth,
                        underground.get(site)[rung as usize]?.moisture,
                        terrain.drainage_at(site),
                    ),
                ))
            })
            .collect();
        assert!(best_score.is_finite() && weighted.is_finite());
        lines.push(format!(
            "UNDERWORLD endpoint arm={arm} community={} people={} site={} best_rung={best_rung:?} best_capacity={best_score} final_capacity={} seated_rung={seated_rung:?} seated_multiplier={seated_multiplier} weighted_supply={weighted} chem_weight={niche_weight} fixed_moisture_insolation_tolerance={fixed_tolerance} best_local_tolerance={local_tolerance} best_substrate_temperature={} best_substrate_moisture={} best_substrate_insolation={} energy={chem_values:?} dominant={dominant:?} phase_count={} output={output:?}",
            witness.community.0,
            people.0,
            site.0,
            capacity.at(site) * seated_multiplier,
            substrate.temperature_c,
            substrate.moisture,
            substrate.insolation,
            witness.phases.len(),
        ));
    }
    lines.sort();
    lines
}

#[test]
#[ignore = "probe: seed-5 underground endpoint join, public APIs only"]
fn staple_d5b_underground_endpoint_join_readout() {
    for arm in ["legacy", "pulse_independent"] {
        let first = build(arm);
        let first_lines = endpoint_lines(arm, &first);
        let second = build(arm);
        let second_lines = endpoint_lines(arm, &second);
        assert_eq!(first_lines, second_lines, "deterministic endpoint summary");
        assert_eq!(first.history.records, second.history.records);
        assert!(
            !first_lines.is_empty(),
            "underground endpoint cohort is non-vacuous"
        );
        for line in first_lines {
            println!("{line}");
        }
    }
}
