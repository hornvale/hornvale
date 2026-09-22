//! Ignored, test-only observation of actual selection. No accessor, draw, or
//! candidate list here feeds the bake. Physical fields are joined by era/site;
//! capacities, masks, ordering, draw indices and occupancy come from the bake.
use super::*;
use std::cell::RefCell;

const FIELDS: [&str; 8] = [
    "freshwater",
    "mineral",
    "fertility_depth",
    "fertility_grain",
    "fertility_moisture",
    "temperature",
    "precipitation",
    "land",
];

struct Trace {
    year: f64,
    physical: Vec<VertexMap<[f64; 8]>>,
    seatings: BTreeMap<KindId, crate::delve_seating::Seating>,
    lines: Vec<String>,
    distributions: BTreeMap<(String, String, String), Vec<f64>>,
    categories: BTreeMap<(String, String, String), usize>,
    counts: BTreeMap<String, usize>,
    opened: BTreeSet<BakeId>,
    unique_sites: BTreeSet<Vertex>,
    unique_people_sites: BTreeSet<(KindId, Vertex)>,
    genesis_ranks: BTreeMap<(usize, Vertex), usize>,
    scan_id: usize,
    ring_winner: Option<Vertex>,
    refuge_choices: BTreeMap<BakeId, Vertex>,
}

thread_local! {
    static TRACE: RefCell<Option<Trace>> = const { RefCell::new(None) };
}

fn observe(f: impl FnOnce(&mut Trace)) {
    TRACE.with(|slot| {
        if let Some(trace) = slot.borrow_mut().as_mut() {
            f(trace);
        }
    });
}

fn count(t: &mut Trace, key: impl Into<String>) {
    *t.counts.entry(key.into()).or_default() += 1;
}

fn cohort(t: &mut Trace, bake: &Bake<'_>, pidx: usize, site: Vertex, name: &str) {
    let people = bake.peoples[pidx].0.to_owned();
    let physical = *t.physical[bake.cur_graph].get(site);
    for (field, value) in FIELDS.into_iter().zip(physical).chain([
        ("capacity", bake.caps_now()[pidx].at(site)),
        ("river", *bake.river_prox.get(site)),
        (
            "score",
            bake.caps_now()[pidx].at(site) * river_factor(*bake.river_prox.get(site)),
        ),
    ]) {
        assert!(value.is_finite());
        t.distributions
            .entry((name.to_owned(), people.clone(), field.to_owned()))
            .or_default()
            .push(value);
    }
    *t.categories
        .entry((
            name.to_owned(),
            people,
            format!("{:?}", bake.biomes.get(site)),
        ))
        .or_default() += 1;
}

fn row(bake: &Bake<'_>, era: &EraClimate, pidx: usize, site: Vertex) -> String {
    let rung = bake.rung_for(pidx, site);
    let holder = bake
        .node_index
        .get(&(site, rung))
        .map(|&i| bake.communities[i].id);
    format!(
        "people={} site={} rung={rung:?} capacity={} ice={} habitable_diagnostic={} holder={holder:?} river={} score={} prospectivity={} biome={:?} refugium={}",
        bake.peoples[pidx].0,
        site.0,
        bake.caps_now()[pidx].at(site),
        era.ice.get(site),
        era.habitable.get(site),
        bake.river_prox.get(site),
        bake.caps_now()[pidx].at(site) * river_factor(*bake.river_prox.get(site)),
        bake.prospectivity.get(site),
        bake.biomes.get(site),
        bake.refugia.get(site)
    )
}

pub(super) fn start(bake: &Bake<'_>, cfg: &BakeConfig, eras: &[EraClimate], years: &[f64]) {
    observe(|t| {
        t.year = cfg.start_year;
        assert_eq!(eras.len(), t.physical.len());
        t.lines.push(format!("SELECT config seed={:?} cfg={cfg:?} peoples={:?} top={GENESIS_TOP_VERTICES} river_weight={RIVER_SITE_WEIGHT} score_tie=lowest_vertex draw=uniform_index_swap_remove", bake.seed, bake.peoples));
        for (i, (era, year)) in eras.iter().zip(years).enumerate() {
            let ice = bake.geo.vertices().filter(|&v| *era.ice.get(v)).count();
            let habitable = bake
                .geo
                .vertices()
                .filter(|&v| *era.habitable.get(v))
                .count();
            let changed_caps = bake.caps_by_era[i]
                .iter()
                .zip(&bake.caps_by_era[0])
                .map(|(a, b)| bake.geo.vertices().filter(|&v| a.at(v) != b.at(v)).count())
                .sum::<usize>();
            t.lines.push(format!("SELECT era index={i} bake_year={year} absolute_day={:?} sea_level={:?} ice={ice} habitable_diagnostic={habitable} capacity_cells_changed_from_genesis={changed_caps}", era.day, era.sea_level));
        }
    });
}

pub(super) fn genesis_pool(
    bake: &Bake<'_>,
    era: &EraClimate,
    pidx: usize,
    requested: u32,
    pool: &[Vertex],
) {
    observe(|t| {
        let ranks: BTreeMap<_, _> = pool.iter().enumerate().map(|(i, &v)| (v, i)).collect();
        for (rank, &v) in pool.iter().enumerate() {
            t.genesis_ranks.insert((pidx, v), rank);
        }
        let mut reasons = BTreeMap::<&str, usize>::new();
        let mut ties = 0;
        for pair in pool.windows(2) {
            let score = |v| bake.caps_now()[pidx].at(v) * river_factor(*bake.river_prox.get(v));
            assert!(
                score(pair[0]) > score(pair[1])
                    || (score(pair[0]) == score(pair[1]) && pair[0] < pair[1])
            );
            ties += usize::from(score(pair[0]) == score(pair[1]));
        }
        for v in bake.geo.vertices() {
            assert_eq!(
                bake.rung_for(pidx, v),
                *t.seatings[&bake.peoples[pidx]].rung.get(v),
                "reference seating joins the actual species/site"
            );
            let cap = bake.caps_now()[pidx].at(v);
            let occupied = bake.node_index.contains_key(&(v, bake.rung_for(pidx, v)));
            let reason = if *era.ice.get(v) {
                "ice"
            } else if cap <= 0.0 {
                "zero_capacity"
            } else if occupied {
                "occupied_rung"
            } else {
                "eligible"
            };
            *reasons.entry(reason).or_default() += 1;
            assert_eq!(ranks.contains_key(&v), reason == "eligible");
            cohort(t, bake, pidx, v, "all");
            if cap > 0.0 && Bake::factor(era, v) > 0.0 {
                cohort(t, bake, pidx, v, "positive_before_vacancy");
            }
            if reason == "eligible" {
                cohort(t, bake, pidx, v, "vacant_before_rank");
            }
            if ranks.get(&v).is_some_and(|&r| r < GENESIS_TOP_VERTICES) {
                cohort(t, bake, pidx, v, "top64");
            }
            t.lines.push(format!("SELECT candidate year={} era={} path=genesis {} reason={reason} rank={:?} seating_multiplier={} physical={:?}", t.year,bake.cur_graph,row(bake,era,pidx,v),ranks.get(&v),t.seatings[&bake.peoples[pidx]].multiplier.get(v),t.physical[bake.cur_graph].get(v)));
        }
        // Read-only ablation of the SAME eligible pool. Never a second bake or
        // a claim about the downstream world under another selection policy.
        let mut capacity_only = pool.to_vec();
        capacity_only.sort_by(|a, b| {
            bake.caps_now()[pidx]
                .at(*b)
                .total_cmp(&bake.caps_now()[pidx].at(*a))
                .then(a.cmp(b))
        });
        let overlap = capacity_only
            .iter()
            .take(GENESIS_TOP_VERTICES)
            .filter(|v| ranks[v] < GENESIS_TOP_VERTICES)
            .count();
        for &v in capacity_only.iter().take(GENESIS_TOP_VERTICES) {
            cohort(t, bake, pidx, v, "capacity_only_top64");
        }
        t.lines.push(format!("SELECT pool year={} people={} requested={requested} reasons={reasons:?} eligible={} top={} adjacent_score_ties={ties} capacity_only_top64_overlap={overlap}",t.year,bake.peoples[pidx].0,pool.len(),pool.len().min(GENESIS_TOP_VERTICES)));
    });
}

pub(super) fn draw(bake: &Bake<'_>, pidx: usize, ordinal: u32, pick: usize, pool: &[Vertex]) {
    observe(|t| {
        let v = pool[pick];
        assert!(!bake.node_index.contains_key(&(v, bake.rung_for(pidx, v))));
        cohort(t, bake, pidx, v, "genesis_selected");
        t.lines.push(format!("SELECT draw year={} people={} ordinal={ordinal} pool_len={} index={pick} site={} original_rank={} next_community={:?}",t.year,bake.peoples[pidx].0,pool.len(),v.0,t.genesis_ranks[&(pidx,v)],BakeId(bake.next_id)));
    });
}

pub(super) fn epoch(bake: &Bake<'_>, year: f64, era: &EraClimate) {
    observe(|t| {
        t.year = year;
        let occupied: Vec<_> = bake
            .node_index
            .iter()
            .map(|(place, &i)| (place, bake.communities[i].id))
            .collect();
        t.lines.push(format!(
            "SELECT epoch year={year} era={} day={:?} occupied={occupied:?}",
            bake.cur_graph, era.day
        ));
    });
}

#[allow(clippy::too_many_arguments)]
pub(super) fn scan(
    bake: &Bake<'_>,
    era: &EraClimate,
    path: &str,
    from: Vertex,
    pidx: usize,
    ring: &[Vertex],
    roller: Option<(f64, bool)>,
) {
    observe(|t| {
        t.scan_id += 1;
        count(t, format!("scan_{path}"));
        let sources: Vec<_> = bake
            .records
            .iter()
            .filter(|r| {
                r.core.site == from
                    && r.core.people == bake.peoples[pidx]
                    && (r.core.ended.is_none() || r.core.ended == Some(t.year))
            })
            .map(|r| r.community)
            .collect();
        let mut eligible = Vec::new();
        for &v in ring {
            let holder = bake.node_index.get(&(v, bake.rung_for(pidx, v))).copied();
            let mut score = bake.eff_capacity(era, v, pidx);
            let mut defender = 0.0;
            let reason = if Bake::factor(era, v) == 0.0 {
                "ice"
            } else if score <= 0.0 {
                "zero_capacity"
            } else if let Some((strength, may_take)) = roller {
                if let Some(h) = holder {
                    defender = bake.strength(h);
                    if !may_take {
                        "held_inhibited"
                    } else if strength
                        <= defender * defensibility(bake.cur(), from, v) * RAID_MARGIN
                    {
                        "held_too_strong"
                    } else if !bake.has_spoils(era, h) {
                        "held_no_spoils"
                    } else {
                        score *= 1.0 + SETTLED_PREMIUM;
                        "eligible"
                    }
                } else {
                    "eligible"
                }
            } else if holder.is_some() {
                "occupied_rung"
            } else if path == "working" && *bake.prospectivity.get(v) < ORE_CUT {
                "below_ore_cut"
            } else {
                "eligible"
            };
            count(t, format!("{path}_{reason}"));
            if path == "daughter" {
                score *= river_factor(*bake.river_prox.get(v));
            }
            if path == "working" {
                score = *bake.prospectivity.get(v);
            }
            if reason == "eligible" {
                eligible.push((v, score, defender));
                cohort(t, bake, pidx, v, &format!("{path}_eligible_occurrences"));
            }
            t.lines.push(format!("SELECT scan id={} year={} era={} path={path} from={} source_candidates={sources:?} {} reason={reason} objective_score={score} defender={defender} roller={roller:?} physical={:?}",t.scan_id,t.year,bake.cur_graph,from.0,row(bake,era,pidx,v),t.physical[bake.cur_graph].get(v)));
        }
        eligible.sort_by(|a, b| {
            if path == "refuge" {
                bake.refugia
                    .get(b.0)
                    .cmp(bake.refugia.get(a.0))
                    .then(bake.river_prox.get(b.0).total_cmp(bake.river_prox.get(a.0)))
                    .then(a.0.cmp(&b.0))
            } else {
                b.1.total_cmp(&a.1)
                    .then(a.2.total_cmp(&b.2))
                    .then(a.0.cmp(&b.0))
            }
        });
        if let Some(&(v, _, _)) = eligible.first() {
            cohort(t, bake, pidx, v, &format!("{path}_ring_winner_occurrences"));
        }
        t.ring_winner = eligible.first().map(|x| x.0);
        t.lines.push(format!(
            "SELECT ranked id={} path={path} from={} ordered={eligible:?}",
            t.scan_id, from.0
        ));
    });
}

pub(super) fn opened(bake: &Bake<'_>, idx: usize) {
    observe(|t| {
        let c = &bake.communities[idx];
        let r = &bake.records[c.record];
        if let Founding::From(predecessor) = r.founded_from
            && let Some(&selected) = t.refuge_choices.get(&predecessor)
        {
            assert_eq!(
                selected, c.site,
                "actual refuge choice is the newly opened endpoint"
            );
            count(t, "refuge_choice_open_checks");
        }
        assert!(t.opened.insert(c.id), "occupation handles never reused");
        let previous = bake
            .node_index
            .get(&(c.site, c.rung))
            .map(|&i| bake.communities[i].id);
        cohort(t, bake, c.people_idx, c.site, "all_openings");
        if t.unique_people_sites.insert((r.core.people, c.site)) {
            cohort(
                t,
                bake,
                c.people_idx,
                c.site,
                "unique_occupied_people_sites",
            );
        }
        if t.unique_sites.insert(c.site) {
            count(t, "unique_sites");
            for (field, value) in FIELDS
                .into_iter()
                .zip(*t.physical[bake.cur_graph].get(c.site))
            {
                t.distributions
                    .entry((
                        "unique_sites".to_owned(),
                        "all_peoples".to_owned(),
                        field.to_owned(),
                    ))
                    .or_default()
                    .push(value);
            }
        }
        count(
            t,
            if matches!(r.founded_from, Founding::Genesis(_)) {
                "genesis_openings"
            } else {
                "later_openings"
            },
        );
        t.lines.push(format!("SELECT open year={} era={} community={:?} lineage={:?} from={:?} people={} site={} rung={:?} population={} capacity={} pressure={} replaced={previous:?} physical={:?}",r.core.founded,bake.cur_graph,c.id,c.lineage,r.founded_from,r.core.people.0,c.site.0,c.rung,c.population,bake.caps_now()[c.people_idx].at(c.site),c.population/bake.caps_now()[c.people_idx].at(c.site),t.physical[bake.cur_graph].get(c.site)));
    });
}

pub(super) fn refuge_choice(bake: &Bake<'_>, from: Vertex, pidx: usize, site: Vertex) {
    observe(|t| {
        assert_eq!(
            t.ring_winner,
            Some(site),
            "observed actual winner agrees with the disclosed ordering"
        );
        let source = bake
            .node_index
            .get(&(from, bake.rung_for(pidx, from)))
            .map(|&i| bake.communities[i].id);
        if let Some(id) = source {
            t.refuge_choices.insert(id, site);
        }
        count(t, "refuge_choices");
        t.lines.push(format!("SELECT choice year={} era={} scan={} source={source:?} from={} people={} destination={} destination_rung={:?}",t.year,bake.cur_graph,t.scan_id,from.0,bake.peoples[pidx].0,site.0,bake.rung_for(pidx,site)));
    });
}

pub(super) fn pressure(
    bake: &Bake<'_>,
    era: &EraClimate,
    idx: usize,
    shortfall: f64,
    effective: f64,
) {
    observe(|t| {
        let c = &bake.communities[idx];
        let action = if effective >= COLLAPSE_PRESSURE {
            "migrate"
        } else if effective < DAUGHTER_MAX_PRESSURE {
            "daughter_draw_eligible"
        } else {
            "grow_no_daughter"
        };
        count(t, format!("pressure_{action}"));
        t.lines.push(format!("SELECT pressure year={} era={} community={:?} site={} rung={:?} population={} capacity={} base_pressure={} shortfall={shortfall} adapted_pressure={effective} collapse_threshold={COLLAPSE_PRESSURE} daughter_threshold={DAUGHTER_MAX_PRESSURE} action={action}",t.year,bake.cur_graph,c.id,c.site.0,c.rung,c.population,bake.eff_capacity(era,c.site,c.people_idx),bake.pressure_of(idx,era)));
    });
}

pub(super) fn closed(
    bake: &Bake<'_>,
    idx: usize,
    year: f64,
    cause: &CauseOfEnd,
    ended_by: &Ended<BakeId>,
) {
    observe(|t| {
        let c = &bake.communities[idx];
        let frees = bake.node_index.get(&(c.site, c.rung)) == Some(&idx);
        count(
            t,
            if frees {
                "close_frees_rung"
            } else {
                "close_preserves_replacement"
            },
        );
        t.lines.push(format!("SELECT close year={year} era={} community={:?} site={} rung={:?} cause={cause:?} ended_by={ended_by:?} frees_rung={frees}",bake.cur_graph,c.id,c.site.0,c.rung));
    });
}

fn report(t: Trace, arm: &str) {
    for line in t.lines {
        println!("SELECT arm={arm} {line}");
    }
    for ((cohort, people, field), values) in t.distributions {
        let n = values.len();
        let mean = values.iter().sum::<f64>() / n as f64;
        let sd = (values.iter().map(|v| (v - mean).powi(2)).sum::<f64>() / n as f64).sqrt();
        let mut sorted = values;
        sorted.sort_by(f64::total_cmp);
        let distinct = sorted
            .iter()
            .map(|v| v.to_bits())
            .collect::<BTreeSet<_>>()
            .len();
        let quantiles = [0, 25, 50, 75, 100].map(|p| sorted[(n - 1) * p / 100]);
        println!(
            "SELECT dist arm={arm} cohort={cohort} people={people} field={field} n={n} distinct={distinct} mean={mean} cv={:?} quantiles={quantiles:?}",
            (mean != 0.0).then(|| sd / mean.abs())
        );
    }
    for ((cohort, people, biome), n) in t.categories {
        println!("SELECT biome arm={arm} cohort={cohort} people={people} biome={biome} n={n}");
    }
    println!(
        "SELECT summary arm={arm} counts={:?} openings={} unique_people_sites={} trace_inert=true",
        t.counts,
        t.opened.len(),
        t.unique_people_sites.len()
    );
}

#[test]
#[ignore = "probe: seed-5 historical selection funnel, no production or census changes"]
#[allow(clippy::disallowed_methods)] // Decision 0092: named diagnostic construction site, once per arm.
fn historical_settlement_selection_readout() {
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
        let components = crate::WorldComponents::assemble().unwrap();
        let build = || {
            crate::build_world_with_exchange_treatment_and_years_and_genesis_scale_and_composition(
                Seed(5),
                &hornvale_astronomy::SkyPins::default(),
                &hornvale_terrain::TerrainPins::default(),
                &crate::SettlementPins::default(),
                &components,
                exchange,
                -2000.0,
                0.0,
                8.0,
                composition,
            )
            .unwrap()
        };
        let unobserved = build();
        let terrain = crate::terrain_of(&unobserved.world).unwrap();
        let climate = crate::climate_from(&unobserved.world, &terrain).unwrap();
        let geo = terrain.geosphere();
        let cfg = BakeConfig {
            start_year: -2000.0,
            end_year: 0.0,
            genesis_population_scale: 8.0,
            ..BakeConfig::default_millennia()
        };
        let (_, adjusts, _) = crate::bake_eras(&unobserved.world, &terrain, &cfg).unwrap();
        let mineral = crate::mineral_supply_field(geo, &terrain, crate::MINERAL_SUPPLY_SCALE);
        let soil = crate::soil_of(&terrain, &climate, geo);
        let niches = hornvale_species::environment_niche_registry();
        let peoples: BTreeSet<_> = unobserved
            .history
            .records
            .iter()
            .map(|r| r.core.people)
            .collect();
        let seatings = peoples.into_iter().map(|people| {
            let realm = components.habitat_realm.get(&people).copied().unwrap_or(hornvale_species::HabitatRealm::Surface);
            println!("SELECT species arm={arm} people={} realm={realm:?} biosphere={:?} biome_affinity={:?} environment_niche={:?}",people.0,components.biosphere.get(&people),components.biome_affinity.get(&people),niches.get(&people));
            let seating = match realm {
                hornvale_species::HabitatRealm::Surface => crate::delve_seating::Seating::all_surface(geo),
                hornvale_species::HabitatRealm::Subterranean => crate::delve_seating::seating_for(geo,&terrain,niches.get(&people)),
            };
            (people,seating)
        }).collect();
        let physical = adjusts
            .iter()
            .map(|adjust| {
                let inputs = crate::carrying_inputs_at(
                    geo,
                    &terrain,
                    &climate,
                    adjust,
                    crate::ablation::ChannelMask::NONE,
                );
                VertexMap::from_fn(geo, |v| {
                    let i = inputs.get(v);
                    let f = hornvale_terrain::fertility(
                        *soil.get(v),
                        &terrain.material_at(v).soil_depth,
                    );
                    [
                        i.freshwater,
                        *mineral.get(v),
                        f.depth_suit,
                        f.grain_suit,
                        f.moisture_suit,
                        i.temperature_c,
                        i.precip_mm_yr,
                        f64::from(i.is_land),
                    ]
                })
            })
            .collect();
        struct Reset;
        impl Drop for Reset {
            fn drop(&mut self) {
                TRACE.with(|s| *s.borrow_mut() = None);
            }
        }
        let _reset = Reset;
        TRACE.with(|s| {
            assert!(s.borrow().is_none());
            *s.borrow_mut() = Some(Trace {
                year: cfg.start_year,
                physical,
                seatings,
                lines: Vec::new(),
                distributions: BTreeMap::new(),
                categories: BTreeMap::new(),
                counts: BTreeMap::new(),
                opened: BTreeSet::new(),
                unique_sites: BTreeSet::new(),
                unique_people_sites: BTreeSet::new(),
                genesis_ranks: BTreeMap::new(),
                scan_id: 0,
                ring_winner: None,
                refuge_choices: BTreeMap::new(),
            });
        });
        let observed = build();
        let t = TRACE.with(|s| s.borrow_mut().take().unwrap());
        assert_eq!(observed.history.records, unobserved.history.records);
        assert_eq!(
            observed.history.diagnostic_portfolio_windows,
            unobserved.history.diagnostic_portfolio_windows
        );
        assert_eq!(observed.exchange, unobserved.exchange);
        assert_eq!(
            serde_json::to_vec(&observed.world.ledger).unwrap(),
            serde_json::to_vec(&unobserved.world.ledger).unwrap(),
            "capture is save-inert"
        );
        assert_eq!(
            t.opened,
            observed
                .history
                .records
                .iter()
                .map(|r| r.community)
                .collect()
        );
        println!(
            "SELECT fields arm={arm} physical={FIELDS:?} freshwater_temperature_precip_land=historical_era mineral_fertility=era_invariant_surface_context capacity=actual_seated_species biome=actual_bake_input"
        );
        report(t, arm);
    }
}
