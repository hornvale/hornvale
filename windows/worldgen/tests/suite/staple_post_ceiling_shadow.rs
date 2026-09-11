//! Test-only post-Ceiling capacity shadow diagnostic.
//!
//! This deliberately varies only Xorn's copied niche. It does not alter the
//! registry or invoke settlement placement, production, exchange, or trade.
#![allow(clippy::disallowed_methods)]

use hornvale_astronomy::SkyPins;
use hornvale_kernel::ecology::CapacityMap;
use hornvale_kernel::{
    Band, CHEMOSYNTHATE, Geosphere, KindId, MINERAL, ResourceVector, Seed, VertexMap,
};
use hornvale_species::{BiosphereTraits, HabitatRealm};
use hornvale_terrain::{GeneratedTerrain, TerrainPins};
use hornvale_worldgen::energy::{EnergySource, dominant_source};
use hornvale_worldgen::{
    BuildDepth, CAPACITY_K_M, CAPACITY_V_MAX, EraAdjust, EraInvariantSupply, SUPPLY_AXIS_ORDER,
    SettlementPins, Substrate, WorldComponents, axis_supply_with, build_world_to_with_artifacts,
    carrying_inputs_of, climate_of, forage_supply_field, per_species_capacity_at,
    prey_supply_field, sky_of, substrate_field_at, subterranean_substrate_field_per_rung,
};

const SEEDS: [u64; 12] = [1, 7, 42, 99, 123, 256, 512, 777, 1024, 1234, 4096, 9001];
const FULL_CHEMOSYNTHATE_WEIGHTS: [f64; 3] = [0.51, 0.65, 0.80];

#[derive(Clone, Debug)]
struct Profile {
    pair_chem_weight: f64,
    kind: &'static str,
    chem_weight: f64,
    mineral_weight: f64,
    niche: ResourceVector,
}

#[derive(Clone, Debug, PartialEq)]
struct Summary {
    seed: u64,
    pair_chem_weight: f64,
    kind: &'static str,
    chem_weight: f64,
    mineral_weight: f64,
    total_capacity: f64,
    positive_vertices: usize,
    maximum_capacity: f64,
    winning_rungs: [usize; 5],
    source_means: [f64; 7],
    dominant_sources: [usize; 7],
    capacity_bits: Vec<u64>,
}

struct SharedFields<'a> {
    geo: &'a Geosphere,
    terrain: &'a GeneratedTerrain,
    climate: &'a hornvale_worldgen::GeneratedClimate,
    hoisted: &'a EraInvariantSupply,
    adjust: &'a EraAdjust,
    surface: &'a VertexMap<Substrate>,
    subterranean_per_rung: &'a VertexMap<[Option<Substrate>; 6]>,
    chemosynthate_per_rung: &'a VertexMap<[Option<f64>; 6]>,
    base_carrying: &'a CapacityMap,
    forage: &'a VertexMap<f64>,
    prey: &'a VertexMap<f64>,
    detritus: &'a VertexMap<f64>,
}

fn profiles() -> Vec<Profile> {
    FULL_CHEMOSYNTHATE_WEIGHTS
        .into_iter()
        .flat_map(|chem_weight| {
            assert!(chem_weight > 0.5);
            let full_niche =
                ResourceVector::new(&[(MINERAL, 1.0 - chem_weight), (CHEMOSYNTHATE, chem_weight)])
                    .expect("full shadow niche is valid");
            let ablated_niche =
                ResourceVector::new(&[(MINERAL, 1.0)]).expect("ablated shadow niche is valid");
            [
                Profile {
                    pair_chem_weight: chem_weight,
                    kind: "full",
                    chem_weight,
                    mineral_weight: 1.0 - chem_weight,
                    niche: full_niche,
                },
                Profile {
                    pair_chem_weight: chem_weight,
                    kind: "ablated",
                    chem_weight: 0.0,
                    mineral_weight: 1.0,
                    niche: ablated_niche,
                },
            ]
        })
        .collect()
}

fn source_label(source: EnergySource) -> &'static str {
    match source {
        EnergySource::Serpentinization => "serpentinization",
        EnergySource::IronReduction => "iron_reduction",
        EnergySource::Radiolysis => "radiolysis",
        EnergySource::SulphideOxidation => "sulphide_oxidation",
        EnergySource::Methanogenesis => "methanogenesis",
        EnergySource::Geothermal => "geothermal",
        EnergySource::DetritalImport => "detrital_import",
    }
}

fn source_index(source: EnergySource) -> usize {
    EnergySource::ALL
        .iter()
        .position(|candidate| *candidate == source)
        .expect("source is in EnergySource::ALL")
}

fn tolerance_liebig_with_fixed(
    condition_niche: &hornvale_species::ConditionNiche,
    substrate: &Substrate,
    floor_buf: f64,
    fixed_tolerance: f64,
) -> f64 {
    let elevation = condition_niche
        .elevation
        .eval(substrate.height_asl_m.get(), 0.0);
    if elevation <= floor_buf {
        return elevation;
    }
    condition_niche
        .temperature
        .eval(substrate.temperature_c, floor_buf)
        .min(fixed_tolerance)
        .min(elevation)
}

fn capacity_score(
    shared: &SharedFields<'_>,
    profile: &Profile,
    bio: &BiosphereTraits,
    vertex: hornvale_kernel::Vertex,
    substrate: &Substrate,
    chemosynthate: f64,
    fixed_tolerance: f64,
) -> f64 {
    let per_axis = [
        (
            hornvale_kernel::PHOTOSYNTHATE,
            *shared.base_carrying.as_vertex_map().get(vertex),
        ),
        (hornvale_kernel::PLANT_FORAGE, *shared.forage.get(vertex)),
        (MINERAL, *shared.hoisted.mineral.get(vertex)),
        (hornvale_kernel::DETRITUS, *shared.detritus.get(vertex)),
        (hornvale_kernel::ANIMAL_PREY, *shared.prey.get(vertex)),
        (
            hornvale_kernel::MARINE_FORAGE,
            *shared.hoisted.marine.get(vertex),
        ),
        (CHEMOSYNTHATE, chemosynthate),
    ];
    let weights = SUPPLY_AXIS_ORDER.map(|axis| profile.niche.weight(axis));
    let supply = axis_supply_with(&weights, &per_axis);
    let floor_buf = hornvale_kernel::sovereignty_floor(bio.mass, bio.potency);
    let tolerance =
        tolerance_liebig_with_fixed(&bio.condition_niche, substrate, floor_buf, fixed_tolerance);
    CAPACITY_V_MAX * supply / (CAPACITY_K_M + supply) * tolerance
}

fn measure_profile(
    shared: &SharedFields<'_>,
    wc: &WorldComponents,
    seed: u64,
    profile: &Profile,
) -> Summary {
    let canonical_xorn = wc
        .biosphere
        .get(&KindId("xorn"))
        .expect("canonical registry contains xorn");
    let xorn = BiosphereTraits {
        niche: profile.niche.clone(),
        ..canonical_xorn.clone()
    };
    let capacities = per_species_capacity_at(
        shared.geo,
        shared.terrain,
        shared.climate,
        shared.hoisted,
        shared.adjust,
        &[&xorn],
        &[HabitatRealm::Subterranean],
        &[None],
    );
    let (tag, capacity) = capacities
        .into_iter()
        .next()
        .expect("one profile produces one capacity map");
    assert_eq!(tag, 0);

    let surface_fixed = VertexMap::from_fn(shared.geo, |vertex| {
        let floor_buf = hornvale_kernel::sovereignty_floor(xorn.mass, xorn.potency);
        xorn.condition_niche
            .moisture
            .eval(shared.surface.get(vertex).moisture, floor_buf)
            .min(
                xorn.condition_niche
                    .insolation
                    .eval(shared.surface.get(vertex).insolation, floor_buf),
            )
    });
    let mut total_capacity = 0.0;
    let mut positive_vertices = 0;
    let mut maximum_capacity: f64 = 0.0;
    let mut winning_rungs = [0usize; 5];
    let mut source_sums = [0.0f64; 7];
    let mut dominant_sources = [0usize; 7];
    let mut capacity_bits = Vec::with_capacity(capacity.len());

    for (vertex, value) in capacity.as_vertex_map().iter() {
        assert!(
            value.is_finite(),
            "seed {seed} has non-finite capacity at {vertex:?}"
        );
        capacity_bits.push(value.to_bits());
        total_capacity += value;
        maximum_capacity = maximum_capacity.max(*value);

        let fixed_tolerance = *surface_fixed.get(vertex);
        let mut best = 0.0;
        let mut winner = None;
        for &rung in Band::habitation() {
            let index = rung as usize;
            let Some(substrate) = shared.subterranean_per_rung.get(vertex)[index] else {
                continue;
            };
            let Some(chemosynthate) = shared.chemosynthate_per_rung.get(vertex)[index] else {
                continue;
            };
            let score = capacity_score(
                shared,
                profile,
                &xorn,
                vertex,
                &substrate,
                chemosynthate,
                fixed_tolerance,
            );
            if score > best {
                best = score;
                winner = Some(rung);
            }
        }
        assert_eq!(
            value.to_bits(),
            best.to_bits(),
            "rung recomputation drifted at {vertex:?}"
        );

        if *value > 0.0 {
            positive_vertices += 1;
            let rung = winner.expect("positive subterranean capacity has a winning rung");
            winning_rungs[rung.rank().expect("habitation rung has a rank") as usize] += 1;
            let cave = shared
                .terrain
                .cave_at(vertex)
                .expect("a positive subterranean vertex has a cave");
            let gradient = shared.terrain.geothermal_gradient_at(vertex);
            let material = shared.terrain.material_at(vertex);
            let depth_m = hornvale_terrain::delve::rung_evaluation_depth_m(
                rung,
                gradient,
                cave.depth_reach_m,
            )
            .expect("winning rung has an evaluation depth");
            let substrate = shared.subterranean_per_rung.get(vertex)[rung as usize]
                .expect("winning rung has substrate");
            let drainage = shared.terrain.drainage_at(vertex);
            for (index, source) in EnergySource::ALL.into_iter().enumerate() {
                source_sums[index] +=
                    source.yield_at(&material, gradient, depth_m, substrate.moisture, drainage);
            }
            let dominant =
                dominant_source(&material, gradient, depth_m, substrate.moisture, drainage);
            dominant_sources[source_index(dominant)] += 1;
        }
    }

    let source_means = if positive_vertices == 0 {
        [0.0; 7]
    } else {
        source_sums.map(|sum| sum / positive_vertices as f64)
    };
    for value in source_means {
        assert!(
            value.is_finite(),
            "seed {seed} has non-finite source provenance"
        );
    }
    assert!(total_capacity.is_finite());
    assert!(maximum_capacity.is_finite());

    Summary {
        seed,
        pair_chem_weight: profile.pair_chem_weight,
        kind: profile.kind,
        chem_weight: profile.chem_weight,
        mineral_weight: profile.mineral_weight,
        total_capacity,
        positive_vertices,
        maximum_capacity,
        winning_rungs,
        source_means,
        dominant_sources,
        capacity_bits,
    }
}

fn measure_build(seed: u64, wc: &WorldComponents) -> Vec<Summary> {
    let artifacts = build_world_to_with_artifacts(
        Seed(seed),
        &SkyPins::default(),
        &TerrainPins::default(),
        &SettlementPins::default(),
        wc,
        BuildDepth::Terrain,
    )
    .expect("probe seed builds to Terrain");
    let terrain = artifacts
        .terrain
        .expect("terrain is present at Terrain depth");
    let world = artifacts.world;
    let climate = climate_of(&world).expect("climate reconstructs at Terrain depth");
    let sky = sky_of(&world).expect("sky reconstructs");
    let system = sky.generated().system();
    let insolation_scalar = hornvale_astronomy::insolation_rel(&system.star, &system.anchor);
    let obliquity_deg = system.anchor.obliquity.get();
    let regime = match system.anchor.rotation {
        hornvale_astronomy::Rotation::Spinning { day, .. } => {
            hornvale_climate::RotationRegime::Spinning {
                day_std: day.as_std_days(),
            }
        }
        hornvale_astronomy::Rotation::Locked => hornvale_climate::RotationRegime::Locked,
    };

    let geo = terrain.geosphere();
    let hoisted = EraInvariantSupply::build(
        geo,
        &terrain,
        &climate,
        obliquity_deg,
        insolation_scalar,
        &regime,
    );
    let adjust = EraAdjust::present(&terrain);
    let surface = substrate_field_at(geo, &terrain, &climate, &hoisted.insolation, &adjust);
    let subterranean_per_rung = subterranean_substrate_field_per_rung(geo, &terrain, &surface);
    let chemosynthate_per_rung = hornvale_worldgen::energy::subterranean_energy_field_per_rung(
        geo,
        &terrain,
        &subterranean_per_rung,
    );
    let base_inputs = carrying_inputs_of(geo, &terrain, &climate);
    let base_carrying = hornvale_demography::carrying_capacity(geo, &base_inputs);
    let forage = forage_supply_field(geo, base_carrying.as_vertex_map());
    let prey = prey_supply_field(geo, &forage);
    let detritus = hornvale_worldgen::detritus_supply_field(geo, &terrain);
    let shared = SharedFields {
        geo,
        terrain: &terrain,
        climate: &climate,
        hoisted: &hoisted,
        adjust: &adjust,
        surface: &surface,
        subterranean_per_rung: &subterranean_per_rung,
        chemosynthate_per_rung: &chemosynthate_per_rung,
        base_carrying: &base_carrying,
        forage: &forage,
        prey: &prey,
        detritus: &detritus,
    };

    profiles()
        .iter()
        .map(|profile| measure_profile(&shared, wc, seed, profile))
        .collect()
}

fn format_summary(summary: &Summary) -> String {
    let rungs = Band::habitation()
        .iter()
        .enumerate()
        .map(|(index, rung)| format!("{rung:?}:{}", summary.winning_rungs[index]))
        .collect::<Vec<_>>()
        .join(",");
    let sources = EnergySource::ALL
        .iter()
        .enumerate()
        .map(|(index, source)| {
            format!(
                "{}:{:.9}/{}",
                source_label(*source),
                summary.source_means[index],
                summary.dominant_sources[index]
            )
        })
        .collect::<Vec<_>>()
        .join(",");
    format!(
        "seed={} pair_chem={:.2} profile={} chem={:.2} mineral={:.2} total={:.9} positive_vertices={} maximum={:.9} winning_rungs=[{}] source_mean/dominant=[{}]\n",
        summary.seed,
        summary.pair_chem_weight,
        summary.kind,
        summary.chem_weight,
        summary.mineral_weight,
        summary.total_capacity,
        summary.positive_vertices,
        summary.maximum_capacity,
        rungs,
        sources,
    )
}

fn run_shadow_probe() -> String {
    let wc = WorldComponents::assemble().expect("canonical registries are well-formed");
    let mut summaries = Vec::new();
    for seed in SEEDS {
        let first = measure_build(seed, &wc);
        let second = measure_build(seed, &wc);
        assert_eq!(
            first, second,
            "seed {seed} capacity shadow is not deterministic"
        );
        summaries.extend(first);
    }

    let mut readout = String::from(
        "capacity_shadow=true evidence=capacity_only settlement=false production=false exchange=false trade=false d6_ready=false\n",
    );
    for summary in &summaries {
        readout.push_str(&format_summary(summary));
    }
    for chem_weight in FULL_CHEMOSYNTHATE_WEIGHTS {
        let differing_seeds = SEEDS
            .into_iter()
            .filter(|seed| {
                let full = summaries
                    .iter()
                    .find(|summary| {
                        summary.pair_chem_weight == chem_weight
                            && summary.kind == "full"
                            && summary.seed == *seed
                    })
                    .expect("full summary exists");
                let ablated = summaries
                    .iter()
                    .find(|summary| {
                        summary.pair_chem_weight == chem_weight
                            && summary.kind == "ablated"
                            && summary.seed == *seed
                    })
                    .expect("ablated summary exists");
                let differs = full.total_capacity.to_bits() != ablated.total_capacity.to_bits()
                    || full.positive_vertices != ablated.positive_vertices
                    || full.maximum_capacity.to_bits() != ablated.maximum_capacity.to_bits()
                    || full.winning_rungs != ablated.winning_rungs;
                assert!(
                    differs,
                    "niche ablation must change at least one capacity statistic for CHEMOSYNTHATE weight {chem_weight:.2} at seed {seed}"
                );
                differs
            })
            .count();
        assert_eq!(differing_seeds, SEEDS.len());
        readout.push_str(&format!(
            "comparison pair_chem={chem_weight:.2} differing_seeds={differing_seeds}/{}\n",
            SEEDS.len()
        ));
    }
    print!("{readout}");
    readout
}

/// claim: readout(off-gate, prints the full-versus-ablated capacity table and
/// asserts only determinism, finiteness, and sensitivity to the niche toggle)
#[ignore = "probe: post-Ceiling parameterized capacity shadow; run explicitly with --ignored"]
#[test]
fn staple_post_ceiling_shadow_capacity_readout() {
    assert!(
        FULL_CHEMOSYNTHATE_WEIGHTS
            .iter()
            .all(|weight| *weight > 0.5)
    );
    let readout = run_shadow_probe();
    assert!(readout.contains("profile=full"));
    assert!(readout.contains("profile=ablated"));
    assert!(
        SEEDS
            .iter()
            .all(|seed| readout.contains(&format!("seed={seed}")))
    );
}
