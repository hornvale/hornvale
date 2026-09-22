//! Public-API upstream audit. Present reference fields are never passed into
//! the bake, and candidate cohorts are not claimed to be historical draw pools.
use super::*;
use hornvale_kernel::{Band, VertexMap};
use hornvale_worldgen as wg;

#[derive(Default)]
struct Distribution {
    fields: BTreeMap<&'static str, Vec<f64>>,
}

impl Distribution {
    fn add(&mut self, values: &[(&'static str, f64)]) {
        for &(name, value) in values {
            assert!(value.is_finite(), "finite public measurement: {name}");
            self.fields.entry(name).or_default().push(value);
        }
    }

    fn report(&self, arm: &str, cohort: &str, pairs: &[(&str, &str)]) {
        for (field, values) in &self.fields {
            let mut sorted = values.clone();
            sorted.sort_by(f64::total_cmp);
            let n = sorted.len();
            if n == 0 {
                continue;
            }
            let mean = if sorted[0] == sorted[n - 1] {
                sorted[0]
            } else {
                values.iter().sum::<f64>() / n as f64
            };
            let sd = (values.iter().map(|v| (v - mean).powi(2)).sum::<f64>() / n as f64).sqrt();
            let q = [0, 25, 50, 75, 100].map(|p| sorted[(n - 1) * p / 100]);
            let distinct = sorted
                .iter()
                .map(|v| v.to_bits())
                .collect::<BTreeSet<_>>()
                .len();
            println!(
                "FUNNEL dist arm={arm} cohort={cohort} field={field} n={n} positive={} distinct={distinct} mean={mean} sd={sd} cv={:?} min_p25_p50_p75_max={q:?}",
                values.iter().filter(|v| **v > 0.0).count(),
                (mean != 0.0).then(|| sd / mean.abs())
            );
        }
        for &(x, y) in pairs {
            if let (Some(xs), Some(ys)) = (self.fields.get(x), self.fields.get(y)) {
                assert_eq!(xs.len(), ys.len(), "correlations use paired rows");
                println!(
                    "FUNNEL corr arm={arm} cohort={cohort} x={x} y={y} n={} pearson={:?} spearman={:?}",
                    xs.len(),
                    correlation(xs, ys),
                    correlation(&ranks(xs), &ranks(ys))
                );
            }
        }
    }
}

// Average ranks for EXACT ties; zero-variance correlations are absent, not 0.
fn ranks(values: &[f64]) -> Vec<f64> {
    let mut order: Vec<_> = (0..values.len()).collect();
    order.sort_by(|&a, &b| values[a].total_cmp(&values[b]).then(a.cmp(&b)));
    let mut result = vec![0.0; values.len()];
    let mut start = 0;
    while start < order.len() {
        let mut end = start + 1;
        while end < order.len() && values[order[end]] == values[order[start]] {
            end += 1;
        }
        for &index in &order[start..end] {
            result[index] = (start + end - 1) as f64 / 2.0;
        }
        start = end;
    }
    result
}

fn correlation(x: &[f64], y: &[f64]) -> Option<f64> {
    if x.is_empty() {
        return None;
    }
    let mx = x.iter().sum::<f64>() / x.len() as f64;
    let my = y.iter().sum::<f64>() / y.len() as f64;
    let (mut xx, mut yy, mut xy) = (0.0, 0.0, 0.0);
    for (&x, &y) in x.iter().zip(y) {
        xx += (x - mx).powi(2);
        yy += (y - my).powi(2);
        xy += (x - mx) * (y - my);
    }
    // Test exact constancy too: summation rounding can leave a tiny nonzero
    // centered sum of squares for a repeated non-binary-exact value.
    if x.iter().all(|v| *v == x[0]) || y.iter().all(|v| *v == y[0]) {
        None
    } else {
        Some(xy / (xx * yy).sqrt())
    }
}

#[test]
#[ignore = "probe: seed-5 public upstream variance funnel; no endpoint trace"]
fn staple_d5b_upstream_variance_funnel_readout() {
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
            "FUNNEL config arm={arm} seed=5 years=-2000..0 genesis_scale=8 pins=default now={} reconstruction=present candidate_basis=positive_present_seated_capacity",
            built.history.now
        );
        let terrain = wg::terrain_of(&built.world).expect("terrain reconstructs");
        let climate = wg::climate_from(&built.world, &terrain).expect("climate reconstructs");
        let geo = terrain.geosphere();
        let input = wg::carrying_inputs_of(geo, &terrain, &climate);
        let base = hornvale_demography::carrying_capacity(geo, &input);
        let neutral_npp = hornvale_demography::carrying_capacity(
            geo,
            &VertexMap::from_fn(geo, |v| hornvale_demography::CarryingInput {
                freshwater: 0.0,
                coastal: false,
                hostility: 0.0,
                ..*input.get(v)
            }),
        );
        let no_water = hornvale_demography::carrying_capacity(
            geo,
            &VertexMap::from_fn(geo, |v| hornvale_demography::CarryingInput {
                freshwater: 0.0,
                ..*input.get(v)
            }),
        );
        let no_coast = hornvale_demography::carrying_capacity(
            geo,
            &VertexMap::from_fn(geo, |v| hornvale_demography::CarryingInput {
                coastal: false,
                ..*input.get(v)
            }),
        );
        let no_hostility = hornvale_demography::carrying_capacity(
            geo,
            &VertexMap::from_fn(geo, |v| hornvale_demography::CarryingInput {
                hostility: 0.0,
                ..*input.get(v)
            }),
        );
        let water = VertexMap::from_fn(geo, |v| terrain.water_kind_at(v));
        let river = hornvale_terrain::river_proximity(geo, &water, hornvale_terrain::RIVER_REACH);
        let soil = wg::soil_of(&terrain, &climate, geo);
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
        let underground_energy =
            wg::energy::subterranean_energy_field_per_rung(geo, &terrain, &underground);
        let forage = wg::forage_supply_field(geo, base.as_vertex_map());
        let prey = wg::prey_supply_field(geo, &forage);
        let records: BTreeMap<_, _> = built
            .history
            .records
            .iter()
            .map(|r| (r.community, r))
            .collect();
        assert_eq!(
            records.len(),
            built.history.records.len(),
            "unique occupation identity"
        );
        let occupied: BTreeSet<_> = records.values().map(|r| r.core.site).collect();
        let mut physical = BTreeMap::<&str, Distribution>::new();
        let mut categories = BTreeMap::<(&str, &str, String), usize>::new();
        let site_values = VertexMap::from_fn(geo, |v| {
            let i = input.get(v);
            let m = terrain.material_at(v);
            let f = hornvale_terrain::fertility(*soil.get(v), &m.soil_depth);
            let crop = hornvale_climate::crop_at(
                climate.biome_expr_at(v).formation,
                climate.mean_temperature_at(v),
                climate.moisture_at(v),
            );
            let deposit = wg::deposit_of(&terrain, &climate, geo, v);
            let curve = wg::harvest::Curve::new(
                wg::harvest::LatDeg::new(geo.coord(v).latitude).expect("latitude"),
                wg::biome_class(climate.biome_at(v)),
            );
            let values = vec![
                ("temperature", i.temperature_c),
                ("precipitation", i.precip_mm_yr),
                ("moisture", climate.moisture_at(v)),
                ("drainage", terrain.drainage_at(v)),
                ("freshwater", i.freshwater),
                ("river", *river.get(v)),
                ("land", f64::from(i.is_land)),
                ("coastal", f64::from(i.coastal)),
                ("height_asl", surface.get(v).height_asl_m.get()),
                ("hostility", i.hostility),
                ("silica", m.silica),
                ("grain", m.grain),
                ("carbonate", m.carbonate),
                ("porosity", m.porosity),
                ("soil_depth", m.soil_depth.get()),
                ("fertility_grain", f.grain_suit),
                ("fertility_moisture", f.moisture_suit),
                ("fertility_depth", f.depth_suit),
                ("prospectivity", terrain.prospectivity_at(v)),
                ("deposit_present", f64::from(deposit.is_some())),
                ("neutral_npp", neutral_npp.at(v)),
                ("base_capacity", base.at(v)),
                ("freshwater_delta", base.at(v) - no_water.at(v)),
                ("coast_delta", base.at(v) - no_coast.at(v)),
                ("hostility_delta", base.at(v) - no_hostility.at(v)),
                ("forage", *forage.get(v)),
                ("prey", *prey.get(v)),
                ("mineral", *supply.mineral.get(v)),
                ("detritus", *supply.detritus.get(v)),
                ("marine", *supply.marine.get(v)),
                ("chemosynthate_surface", *supply.marine_chemosynthate.get(v)),
                ("insolation", *supply.insolation.get(v)),
                ("legacy_a_share", curve.amplitude()),
            ];
            for (cohort, include) in [
                ("all_vertices", true),
                ("land_vertices", i.is_land),
                ("occupied_sites", occupied.contains(&v)),
            ] {
                if include {
                    physical.entry(cohort).or_default().add(&values);
                    for (field, category) in [
                        ("rock", format!("{:?}", terrain.rock_at(v))),
                        ("crop", format!("{crop:?}")),
                        (
                            "deposit",
                            format!("{:?}", deposit.as_ref().map(|d| d.commodity)),
                        ),
                        (
                            "biome",
                            format!("{:?}", wg::biome_class(climate.biome_at(v))),
                        ),
                    ] {
                        *categories.entry((cohort, field, category)).or_default() += 1;
                    }
                }
            }
            if occupied.contains(&v) {
                println!(
                    "FUNNEL site arm={arm} site={} basis=present values={values:?} water={:?} rock={:?} material={m:?} soil={:?} crop={crop:?} deposit={deposit:?}",
                    v.0,
                    water.get(v),
                    terrain.rock_at(v),
                    soil.get(v)
                );
            }
            values
        });
        for (cohort, dist) in &physical {
            dist.report(
                arm,
                cohort,
                &[
                    ("temperature", "neutral_npp"),
                    ("precipitation", "neutral_npp"),
                    ("neutral_npp", "base_capacity"),
                    ("drainage", "freshwater"),
                    ("mineral", "legacy_a_share"),
                    ("fertility_depth", "legacy_a_share"),
                ],
            );
        }
        println!("FUNNEL categories arm={arm} counts={categories:?}");
        let components = WorldComponents::assemble().expect("components");
        let niches = hornvale_species::environment_niche_registry();
        let peoples: BTreeSet<_> = records.values().map(|r| r.core.people).collect();
        let mut seated_caps = BTreeMap::new();
        for people in peoples {
            let bio = components
                .biosphere
                .get(&people)
                .expect("occupied people biosphere");
            let realm = components
                .habitat_realm
                .get(&people)
                .copied()
                .unwrap_or(hornvale_species::HabitatRealm::Surface);
            let affinity = components.biome_affinity.get(&people).cloned();
            let seating = match realm {
                hornvale_species::HabitatRealm::Surface => {
                    wg::delve_seating::Seating::all_surface(geo)
                }
                hornvale_species::HabitatRealm::Subterranean => {
                    wg::delve_seating::seating_for(geo, &terrain, niches.get(&people))
                }
            };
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
            let own_sites: BTreeSet<_> = records
                .values()
                .filter(|r| r.core.people == people)
                .map(|r| r.core.site)
                .collect();
            let mut candidates = Distribution::default();
            let mut selected = Distribution::default();
            let mut rank_values = Vec::new();
            let mut binding_axes = BTreeMap::<&str, usize>::new();
            let floor = hornvale_kernel::sovereignty_floor(bio.mass, bio.potency);
            let cap = VertexMap::from_fn(geo, |v| capacity.at(v) * seating.multiplier.get(v));
            for v in geo.vertices() {
                if cap.get(v) > &0.0 {
                    rank_values.push(*cap.get(v));
                }
                if *cap.get(v) <= 0.0 && !own_sites.contains(&v) {
                    continue;
                }
                let score = |s: &wg::Substrate, chem: f64| {
                    let sources = [
                        base.at(v),
                        *forage.get(v),
                        *supply.mineral.get(v),
                        *supply.detritus.get(v),
                        *prey.get(v),
                        *supply.marine.get(v),
                        chem,
                    ];
                    let per_axis: Vec<_> = wg::SUPPLY_AXIS_ORDER.into_iter().zip(sources).collect();
                    let weighted = wg::axis_supply(&bio.niche, &per_axis);
                    let saturated = wg::CAPACITY_V_MAX * weighted / (wg::CAPACITY_K_M + weighted);
                    let cn = &bio.condition_niche;
                    let tolerances = [
                        cn.temperature.eval(s.temperature_c, floor),
                        cn.moisture.eval(s.moisture, floor),
                        cn.insolation.eval(s.insolation, floor),
                        cn.elevation.eval(s.height_asl_m.get(), 0.0),
                    ];
                    let tolerance = wg::tolerance_liebig(cn, s, floor);
                    (weighted, saturated, tolerance, tolerances, sources)
                };
                let best = match realm {
                    hornvale_species::HabitatRealm::Surface => Some((
                        Band::Surface,
                        score(surface.get(v), *supply.marine_chemosynthate.get(v)),
                    )),
                    hornvale_species::HabitatRealm::Subterranean => Band::habitation()
                        .iter()
                        .filter_map(|&rung| {
                            let s = underground.get(v)[rung as usize]?;
                            let chem = underground_energy.get(v)[rung as usize]?;
                            Some((rung, score(&s, chem)))
                        })
                        .max_by(|a, b| (a.1.1 * a.1.2).total_cmp(&(b.1.1 * b.1.2))),
                };
                // Missing chambers have no public per-rung components; don't
                // replace those terms by zeros. The final capacity is public.
                let Some((best_rung, (weighted, saturated, tolerance, tolerances, sources))) = best
                else {
                    println!(
                        "FUNNEL gap arm={arm} people={people:?} site={} reason=no_available_subterranean_rung final_present_capacity={}",
                        v.0,
                        cap.get(v)
                    );
                    continue;
                };
                let a = affinity
                    .as_ref()
                    .map_or(1.0, |a| a.factor(climate.biome_map().get(v).name()));
                let mut values = site_values.get(v).clone();
                values.extend([
                    ("weighted_supply", weighted),
                    ("saturated_headcount", saturated),
                    (
                        "saturation_elasticity",
                        wg::CAPACITY_K_M / (wg::CAPACITY_K_M + weighted),
                    ),
                    ("tolerance", tolerance),
                    ("tolerance_temperature", tolerances[0]),
                    ("tolerance_moisture", tolerances[1]),
                    ("tolerance_insolation", tolerances[2]),
                    ("tolerance_elevation", tolerances[3]),
                    ("affinity", a),
                    ("realm_capacity", capacity.at(v)),
                    ("seating", *seating.multiplier.get(v)),
                    ("seated_capacity", *cap.get(v)),
                    (
                        "component_reconstruction_error",
                        saturated * tolerance * a * seating.multiplier.get(v) - cap.get(v),
                    ),
                ]);
                if *cap.get(v) > 0.0 {
                    candidates.add(&values);
                }
                if own_sites.contains(&v) {
                    selected.add(&values);
                    for (axis, value) in ["temperature", "moisture", "insolation", "elevation"]
                        .into_iter()
                        .zip(tolerances)
                    {
                        if value == tolerance {
                            *binding_axes.entry(axis).or_default() += 1;
                        }
                    }
                    let weighted_terms: Vec<_> = wg::SUPPLY_AXIS_ORDER
                        .into_iter()
                        .zip(sources)
                        .map(|(axis, s)| {
                            (axis, s, bio.niche.weight(axis), s * bio.niche.weight(axis))
                        })
                        .collect();
                    println!(
                        "FUNNEL species_site arm={arm} people={people:?} site={} basis=present realm={realm:?} best_capacity_rung={best_rung:?} seating_rung={:?} floor={floor} weighted_terms={weighted_terms:?} values={values:?}",
                        v.0,
                        seating.rung.get(v)
                    );
                }
            }
            rank_values.sort_by(f64::total_cmp);
            for v in own_sites {
                let percentile = (!rank_values.is_empty()).then(|| {
                    rank_values.partition_point(|x| *x <= *cap.get(v)) as f64
                        / rank_values.len() as f64
                });
                println!(
                    "FUNNEL candidate_rank arm={arm} people={people:?} site={} positive_present_candidates={} present_seated_capacity={} inclusive_percentile={percentile:?} historical_draw_rank=GAP",
                    v.0,
                    rank_values.len(),
                    cap.get(v)
                );
            }
            let pairs = [
                ("base_capacity", "weighted_supply"),
                ("mineral", "weighted_supply"),
                ("weighted_supply", "saturated_headcount"),
                ("saturated_headcount", "seated_capacity"),
                ("tolerance", "seated_capacity"),
                ("seated_capacity", "legacy_a_share"),
            ];
            candidates.report(arm, &format!("positive_candidates:{}", people.0), &pairs);
            selected.report(arm, &format!("occupied_people_sites:{}", people.0), &pairs);
            println!(
                "FUNNEL binding_axes arm={arm} people={people:?} occupied_exact_minima={binding_axes:?} ties_count_all=true"
            );
            seated_caps.insert(people, cap);
        }
        let mut identity_dist = Distribution::default();
        for r in records.values() {
            let genesis_population = matches!(
                r.founded_from,
                hornvale_history::record::Founding::Genesis(_)
            )
            .then_some(wg::GENESIS_POP * 8.0);
            println!(
                "FUNNEL identity arm={arm} community={} lineage={} people={:?} site={} founded={} founded_from={:?} ended={:?} peak_population={} genesis_population_from_config={genesis_population:?} present_seated_capacity={}",
                r.community.0,
                r.lineage.0,
                r.core.people,
                r.core.site.0,
                r.core.founded,
                r.founded_from,
                r.core.ended,
                r.core.peak_population,
                seated_caps[&r.core.people].get(r.core.site)
            );
            identity_dist.add(&[
                ("peak_population", f64::from(r.core.peak_population)),
                (
                    "present_seated_capacity",
                    *seated_caps[&r.core.people].get(r.core.site),
                ),
            ]);
        }
        identity_dist.report(
            arm,
            "historical_identities",
            &[("present_seated_capacity", "peak_population")],
        );
        let mut windows = BTreeMap::<u16, Distribution>::new();
        let mut episodes = BTreeMap::new();
        let mut captured = BTreeSet::new();
        for w in &built.history.diagnostic_portfolio_windows {
            let r = records[&w.community];
            assert_eq!(w.site, r.core.site);
            captured.insert(w.community);
            let values = [
                ("observed_capacity", w.opportunity.productive_capacity),
                ("population", w.opportunity.population),
                (
                    "observed_minus_present_capacity",
                    w.opportunity.productive_capacity - seated_caps[&r.core.people].get(w.site),
                ),
                (
                    "present_seated_capacity",
                    *seated_caps[&r.core.people].get(w.site),
                ),
            ];
            windows.entry(w.window).or_default().add(&values);
            println!(
                "FUNNEL window arm={arm} window={} time={} community={} people={:?} site={} values={values:?}",
                w.window, w.observation_time, w.community.0, r.core.people, w.site.0
            );
            let mut occurrences = BTreeMap::<u16, usize>::new();
            for p in &w.phases {
                let occurrence = occurrences.entry(p.phase).or_default();
                let key = (w.community, p.phase, *occurrence);
                *occurrence += 1;
                if let Some(old) = episodes.insert(key, p) {
                    assert_eq!(old, p, "recaptured complete phase is immutable");
                }
            }
        }
        for (window, dist) in windows {
            dist.report(
                arm,
                &format!("observed_window:{window}"),
                &[
                    ("present_seated_capacity", "observed_capacity"),
                    ("observed_capacity", "population"),
                ],
            );
        }
        let mut phases = Distribution::default();
        let mut positive_phases = Distribution::default();
        let mut grouped = BTreeMap::<(BakeId, u16), Distribution>::new();
        let mut compositions = BTreeMap::<(String, String, String), BTreeSet<i64>>::new();
        let mut biome_composition = BTreeMap::<String, Distribution>::new();
        let mut share_bins = BTreeMap::<i64, usize>::new();
        let mut dormant = 0;
        let mut positive_curve_zero = 0;
        for ((community, phase, _), p) in &episodes {
            let r = records[community];
            let v = r.core.site;
            let output = p.portfolio.realized_output;
            let total = output.iter().sum::<f64>();
            let curve = wg::harvest::Curve::new(
                wg::harvest::LatDeg::new(geo.coord(v).latitude).expect("latitude"),
                wg::biome_class(climate.biome_at(v)),
            );
            let raw = std::array::from_fn::<_, 12, _>(|i| {
                curve.at(i as f64 * (hornvale_kernel::units::Years::DAYS_PER_YEAR / 12.0))
            });
            let sum = raw.iter().sum::<f64>();
            let share = if sum > 0.0 {
                raw[usize::from(*phase)] / sum
            } else {
                1.0 / 12.0
            };
            if total == 0.0 {
                if share == 0.0 {
                    dormant += 1;
                } else {
                    positive_curve_zero += 1;
                }
            }
            let values = [
                ("output_total", total),
                ("output_a", output[0]),
                ("output_b", output[1]),
                ("harvest_share", share),
            ];
            phases.add(&values);
            grouped
                .entry((*community, *phase))
                .or_default()
                .add(&values);
            if total > 0.0 {
                let a_share = output[0] / total;
                let expected_share = match composition {
                    SubsistenceCompositionTreatment::Legacy => curve.amplitude(),
                    SubsistenceCompositionTreatment::CommunityPulseMix => f64::from(
                        community
                            .0
                            .wrapping_add(u64::from(*phase))
                            .is_multiple_of(2),
                    ),
                    _ => unreachable!("the two readout arms are explicit"),
                };
                // Bins are only a reporting view, to keep last-bit division
                // noise from masquerading as extra production compositions.
                let bin = (a_share * 1_000_000.0).round() as i64;
                let mut values = site_values.get(v).clone();
                values.extend([
                    ("output_total", total),
                    ("observed_a_share", a_share),
                    ("a_share_bin_per_million", bin as f64),
                    (
                        "composition_rule_absolute_error",
                        (a_share - expected_share).abs(),
                    ),
                    ("recovered_phase_capacity", total / (12.0 * share)),
                    (
                        "recovered_minus_present_capacity",
                        total / (12.0 * share) - seated_caps[&r.core.people].get(v),
                    ),
                ]);
                positive_phases.add(&values);
                biome_composition
                    .entry(format!("{:?}", wg::biome_class(climate.biome_at(v))))
                    .or_default()
                    .add(&values);
                *share_bins.entry(bin).or_default() += 1;
                grouped.entry((*community, *phase)).or_default().add(&[
                    ("observed_a_share", a_share),
                    ("recovered_phase_capacity", total / (12.0 * share)),
                ]);
                // Display bins only, never compute-path quantization. Exact
                // floating distributions above preserve arithmetic residuals.
                let crop = hornvale_climate::crop_at(
                    climate.biome_expr_at(v).formation,
                    climate.mean_temperature_at(v),
                    climate.moisture_at(v),
                );
                compositions
                    .entry((
                        format!("{:?}", wg::biome_class(climate.biome_at(v))),
                        format!("{:?}", terrain.rock_at(v)),
                        format!("{crop:?}"),
                    ))
                    .or_default()
                    .insert(bin);
            }
        }
        phases.report(arm, "unique_retained_phases", &[]);
        positive_phases.report(
            arm,
            "positive_retained_phases",
            &[
                ("legacy_a_share", "observed_a_share"),
                ("mineral", "observed_a_share"),
                ("fertility_depth", "observed_a_share"),
                ("base_capacity", "recovered_phase_capacity"),
            ],
        );
        for (biome, dist) in biome_composition {
            dist.report(
                arm,
                &format!("positive_phases_biome:{biome}"),
                &[
                    ("mineral", "a_share_bin_per_million"),
                    ("fertility_depth", "a_share_bin_per_million"),
                ],
            );
        }
        println!("FUNNEL share_bins arm={arm} positive_phase_counts_per_million={share_bins:?}");
        for ((community, phase), dist) in grouped {
            dist.report(
                arm,
                &format!(
                    "community:{}:site:{}:phase:{phase}",
                    community.0, records[&community].core.site.0
                ),
                &[],
            );
        }
        println!(
            "FUNNEL composition_categories arm={arm} key=biome_rock_crop a_share_bins_per_million={compositions:?}"
        );
        println!(
            "FUNNEL boundary arm={arm} historical_identities={} occupied_sites={} captured_identities={} unique_retained_phases={} dormant_zero={dormant} positive_curve_zero={positive_curve_zero}",
            records.len(),
            occupied.len(),
            captured.len(),
            episodes.len()
        );
        println!(
            "FUNNEL gaps arm={arm} private_NPP_temperature_and_precipitation_terms=true neutral_npp_is_public_input_ablation=true candidate_pool_is_present_not_historical=true private_custom_era_masks_and_genesis_vacancy_draw_ranks=true historical_phase_population_not_retained=true recovered_phase_capacity_is_algebraic_not_independent_measurement=true prewindow_deaths_not_in_phase_cohort=true present_best_rung_not_historical_rung=true no_endpoint_clearing_trace=true"
        );
    }
}
