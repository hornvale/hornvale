//! The REPL window: interrogate a world line by line. Generic over
//! input/output so tests drive it with buffers.

use hornvale_kernel::{EntityId, Value, Vertex, World, WorldTime};
use hornvale_worldgen as world_builder;
use std::io::{BufRead, Write};

const HELP: &str = "\
commands:
  sky [day]        what the sky looks like (default day 0)
  climate          local climate
  map              ASCII elevation map of the globe
  biomes           biome map of the globe
  land <lat> <lon> the terrain at a coordinate (degrees)
  biome <lat> <lon> the biome at a coordinate (degrees)
  calendar         the world's cycles
  places           known places
  settlements      every settlement: name, population, biome
  settlement <lat> <lon> the settlement nearest a coordinate (degrees)
  village          the settlement
  castes           the settlement's castes
  beliefs          recorded beliefs
  why <id>         recount how an entity came to be (ids from beliefs/places);
                   an errand is named once, rolled up over its steps
  why <id> --steps one line per step, each under its covering errand
  word <concept>   every species' word for a concept, or its reasoned gap
  phenomena [day] [--as <species>] — salient phenomena, optionally through a species' eyes
  facts <id>       every fact about entity id
  possess          walk the world as its flagship settler ('release' returns)
  quit             leave
";

/// Run the REPL over a world until `quit` or EOF.
// Named construction site (decision 0092): a CLI handler — each command
// arm sculpts/fits its own reconstruction to render its answer.
#[allow(clippy::disallowed_methods)]
pub fn run(world: &World, input: impl BufRead, mut output: impl Write) -> std::io::Result<()> {
    writeln!(
        output,
        "hornvale repl — world of seed {} ('help' for commands)",
        world.seed.0
    )?;
    let mut lines = input.lines();
    while let Some(line) = lines.next() {
        let line = line?;
        let mut parts = line.split_whitespace();
        let command = parts.next().unwrap_or("");
        let argument = parts.next();
        match command {
            "" => {}
            "quit" | "exit" => break,
            "help" => write!(output, "{HELP}")?,
            "sky" => {
                let day = argument.and_then(|a| a.parse().ok()).unwrap_or(0.0);
                match WorldTime::from_std_days(day) {
                    Ok(time) => match world_builder::sky_report(world, time) {
                        Ok(report) => writeln!(output, "{}", report.description)?,
                        Err(e) => writeln!(output, "error: {e}")?,
                    },
                    // A non-finite day is user-typed input from repl stdin
                    // (`sky inf`, `sky nan` — `f64::from_str` accepts both),
                    // so it must fail through the same `error: {e}` path
                    // every other bad-input arm uses, not `.expect()`. See
                    // The Ell's Task 1 fix round: this arm used to panic.
                    Err(e) => writeln!(output, "error: {e}")?,
                }
            }
            "climate" => {
                let report = world_builder::climate_report(world);
                writeln!(
                    output,
                    "{} ({:.0}°C)",
                    report.description, report.temperature_c
                )?;
            }
            "map" => match world_builder::terrain_of(world) {
                Ok(terrain) => write!(
                    output,
                    "{}",
                    hornvale_terrain::render::elevation_ascii(terrain.geosphere(), terrain.globe())
                )?,
                Err(e) => writeln!(output, "error: {e}")?,
            },
            "land" => {
                let coords = argument
                    .and_then(|lat| Some((lat, parts.next()?)))
                    .and_then(|(lat, lon)| {
                        Some((lat.parse::<f64>().ok()?, lon.parse::<f64>().ok()?))
                    });
                match coords {
                    None => writeln!(output, "usage: land <latitude> <longitude>")?,
                    Some((lat, lon)) => match world_builder::terrain_of(world) {
                        Ok(terrain) => {
                            let vertex = terrain.nearest_vertex(lat, lon);
                            let relative = terrain.elevation_at(vertex) - terrain.sea_level();
                            let surface = if terrain.is_ocean(vertex) {
                                format!("ocean, {:.0} m deep", -relative)
                            } else {
                                format!("land, {relative:.0} m above the sea")
                            };
                            // lexicon: rendered REPL prose, kept "cell" (windows/almanac precedent)
                            writeln!(
                                output,
                                "vertex {}: {surface}; plate {}; unrest {:.2}",
                                vertex.0,
                                terrain.plate_of(vertex),
                                terrain.unrest_at(vertex)
                            )?;
                        }
                        Err(e) => writeln!(output, "error: {e}")?,
                    },
                }
            }
            "biomes" => match world_builder::climate_of(world) {
                Ok(climate) => write!(
                    output,
                    "{}",
                    hornvale_climate::render::biome_ascii(
                        climate.geosphere(),
                        &climate.biome_map()
                    )
                )?,
                Err(e) => writeln!(output, "error: {e}")?,
            },
            "biome" => {
                let coords = argument
                    .and_then(|lat| Some((lat, parts.next()?)))
                    .and_then(|(lat, lon)| {
                        Some((lat.parse::<f64>().ok()?, lon.parse::<f64>().ok()?))
                    });
                match coords {
                    None => writeln!(output, "usage: biome <latitude> <longitude>")?,
                    Some((lat, lon)) => match world_builder::terrain_of(world) {
                        Ok(terrain) => match world_builder::climate_from(world, &terrain) {
                            Ok(climate) => {
                                let vertex = terrain.nearest_vertex(lat, lon);
                                writeln!(
                                    output,
                                    "vertex {}: biome {} — {:.0}°C, moisture {:.2}",
                                    vertex.0,
                                    climate.biome_at(vertex).name(),
                                    climate.mean_temperature_at(vertex).get(),
                                    climate.moisture_at(vertex)
                                )?;
                            }
                            Err(e) => writeln!(output, "error: {e}")?,
                        },
                        Err(e) => writeln!(output, "error: {e}")?,
                    },
                }
            }
            "calendar" => match world_builder::calendar_lines(world) {
                Ok(lines) => {
                    for line in lines {
                        writeln!(output, "{line}")?;
                    }
                }
                Err(e) => writeln!(output, "error: {e}")?,
            },
            "places" => {
                for place in hornvale_terrain::places(world) {
                    writeln!(
                        output,
                        "{} — {} (entity {})",
                        place.name, place.biome, place.id.0
                    )?;
                }
            }
            "settlements" => {
                // Unlike `places`/`settlement`, this listing prints no entity
                // id, so two settlements sharing a name, a population and a
                // biome would render as byte-identical lines (six such groups
                // at seed 42). Decision 0024's remedy: qualify from the
                // entities' own site facts, and only where the whole line
                // coincides -- population and biome already separate most
                // colliding names here, and `for_lines` is told so.
                let rows: Vec<(hornvale_terrain::PlaceInfo, u32, Option<Vertex>)> =
                    hornvale_terrain::places(world)
                        .into_iter()
                        .map(|place| {
                            let population = match world
                                .ledger
                                .value_of(place.id, hornvale_settlement::POPULATION)
                            {
                                Some(Value::Number(n)) => *n as u32,
                                _ => 0,
                            };
                            let vertex = match world
                                .ledger
                                .value_of(place.id, hornvale_settlement::VERTEX_ID)
                            {
                                Some(Value::Number(n)) => Some(Vertex(*n as u32)),
                                _ => None,
                            };
                            (place, population, vertex)
                        })
                        .collect();
                let lines: Vec<(Vertex, String)> = rows
                    .iter()
                    .filter_map(|(place, population, vertex)| {
                        Some(((*vertex)?, format!("{population} — {}", place.biome)))
                    })
                    .collect();
                let labels = hornvale_almanac::qualify::SiteLabels::for_lines(world, &lines);
                let mut labelled = std::collections::BTreeSet::new();
                for (place, population, vertex) in &rows {
                    let label = match vertex {
                        Some(vertex) if labelled.insert(*vertex) => labels.label(*vertex),
                        None => place.name.clone(),
                        Some(_) => place.name.clone(),
                    };
                    writeln!(
                        output,
                        "{label} — population {population} — {}",
                        place.biome
                    )?;
                }
            }
            "settlement" => {
                let coords = argument
                    .and_then(|lat| Some((lat, parts.next()?)))
                    .and_then(|(lat, lon)| {
                        Some((lat.parse::<f64>().ok()?, lon.parse::<f64>().ok()?))
                    });
                match coords {
                    None => writeln!(output, "usage: settlement <latitude> <longitude>")?,
                    Some((lat, lon)) => match world_builder::terrain_of(world) {
                        Ok(terrain) => {
                            let vertex = terrain.nearest_vertex(lat, lon);
                            let found = hornvale_terrain::places(world).into_iter().find(|p| {
                                matches!(
                                    world.ledger.value_of(p.id, hornvale_settlement::VERTEX_ID),
                                    Some(Value::Number(n)) if *n as u32 == vertex.0
                                )
                            });
                            match found {
                                Some(place) => writeln!(
                                    output,
                                    "{} — {} (entity {})",
                                    place.name, place.biome, place.id.0
                                )?,
                                None => writeln!(output, "no settlement on this vertex")?,
                            }
                        }
                        Err(e) => writeln!(output, "error: {e}")?,
                    },
                }
            }
            "village" => match hornvale_settlement::village_info(world) {
                Some(v) => writeln!(
                    output,
                    "{} — population {} (entity {})",
                    v.name, v.population, v.id.0
                )?,
                None => writeln!(output, "no settlement is known")?,
            },
            "castes" => match hornvale_settlement::village_info(world) {
                Some(v) => {
                    let castes = hornvale_culture::castes_of(world, v.id);
                    writeln!(output, "{}", castes.join(", "))?;
                }
                None => writeln!(output, "no settlement is known")?,
            },
            "beliefs" => match world_builder::rendered_beliefs(world) {
                Ok(rendered) => {
                    if rendered.is_empty() {
                        writeln!(output, "no beliefs are recorded")?;
                    }
                    // Each tenet is rendered through the content→render seam
                    // (spec §6): `hornvale_language::render_line` voiced by
                    // the holding species' psychology-derived `VoiceParams`.
                    for (i, (belief, tenet)) in rendered.iter().enumerate() {
                        writeln!(output, "{}. [{}] {}", i + 1, belief.id.0, tenet)?;
                    }
                }
                Err(e) => writeln!(output, "error: {e}")?,
            },
            "why" => {
                // `why <id>` and `why <id> --steps` (in either order). The
                // flag is filtered out of the token stream rather than parsed
                // positionally, so the bare id form is untouched.
                const STEPS_FLAG: &str = "--steps";
                let tokens: Vec<&str> = argument.into_iter().chain(parts).collect();
                let steps = tokens.contains(&STEPS_FLAG);
                let id = tokens
                    .iter()
                    .find(|t| **t != STEPS_FLAG)
                    .and_then(|t| t.parse::<u64>().ok());
                match id {
                    // ONE view chooser, used by the top-level recount and by
                    // the nested species recount below. Two call sites reading
                    // the same flag independently is how the nested one came
                    // to ignore `--steps` in the first place.
                    Some(id) => match EntityId::new(id).and_then(|target| {
                        recount_view(world, target, steps).map(|text| (target, text))
                    }) {
                        Some((target, text)) => {
                            write!(output, "{text}")?;
                            // A belief recounts onward to the eyes that ranked
                            // its phenomenon: held-by → settlement → peopled-by
                            // → the species entity's authored vector.
                            if let Some(Value::Entity(community)) =
                                world.ledger.value_of(target, hornvale_religion::HELD_BY)
                                && let Some(species) =
                                    hornvale_species::species_of(world, *community)
                                && let Some(entity) =
                                    hornvale_species::species_entity(world, &species)
                                && let Some(text) = recount_view(world, entity, steps)
                            {
                                writeln!(output, "Seen through {species} eyes:")?;
                                write!(output, "{text}")?;
                            }
                            // A generated proper name carries a `name-gloss`
                            // fact (Task 9 of The Words) when its site had a
                            // true story to tell; recount it too.
                            if let Some(gloss) =
                                world.ledger.text_of(target, hornvale_kernel::NAME_GLOSS)
                            {
                                writeln!(
                                    output,
                                    "named for: {gloss} ({})",
                                    site_facts_of(world, gloss)
                                )?;
                            }
                        }
                        None => writeln!(output, "nothing is recorded about entity {id}")?,
                    },
                    None => writeln!(
                        output,
                        "usage: why <entity-id> [--steps] (ids from `beliefs`, `places`)"
                    )?,
                }
            }
            "phenomena" => {
                // `argument` already popped one token from `parts`; the rest
                // of the line (e.g. the species name after `--as`) is still
                // sitting in `parts`, so both must be chained together.
                let tokens: Vec<&str> = argument.into_iter().chain(parts).collect();
                let species = tokens
                    .iter()
                    .position(|t| *t == "--as")
                    .and_then(|i| tokens.get(i + 1).copied());
                let result = match species {
                    Some(s) => world_builder::observed_phenomena_as(world, s),
                    None => {
                        let day = tokens.first().and_then(|a| a.parse().ok()).unwrap_or(0.0);
                        world_builder::observed_phenomena(world, day)
                    }
                };
                match result {
                    Ok(phenomena) => {
                        // A phenomenon carries no text, so its words are
                        // realized here, through the SAME renderer the almanac
                        // uses. The REPL has no speaker — it interrogates a
                        // world from outside it — so the register is Common.
                        let vocab = world_builder::common_vocabulary(&world.registry);
                        for p in phenomena {
                            writeln!(
                                output,
                                "[{:.2}] {} — {}",
                                p.salience,
                                p.kind,
                                hornvale_almanac::phenomenon_line(&p, None, &vocab)
                            )?;
                        }
                    }
                    Err(e) => writeln!(output, "error: {e}")?,
                }
            }
            "word" => match argument {
                Some(concept) => {
                    if world.registry.concept(concept).is_none() {
                        writeln!(output, "unknown concept '{concept}'")?;
                    } else {
                        // Speaker-only: plain fauna never speaks, so
                        // `lexicon_from` is undefined for it; the articulation
                        // registry is keyed by exactly the speakers — the four
                        // peoples and, since The Solitary Tongue, the three
                        // dragons. Sculpt terrain/climate once for the whole
                        // command rather than once per species.
                        match world_builder::terrain_of(world).and_then(|terrain| {
                            world_builder::climate_from(world, &terrain)
                                .map(|climate| (terrain, climate))
                        }) {
                            Ok((terrain, climate)) => {
                                for species in hornvale_language::articulation_registry()
                                    .ids()
                                    .map(|k| k.0)
                                {
                                    match world_builder::lexicon_from(
                                        world, species, &terrain, &climate,
                                    ) {
                                        Ok(lexicon) => match lexicon.entry(concept) {
                                            Some(entry) => writeln!(
                                                output,
                                                "{species}: {}",
                                                crate::dictionary::word_line(entry)
                                            )?,
                                            None => writeln!(
                                                output,
                                                "{species}: no entry for '{concept}'"
                                            )?,
                                        },
                                        Err(e) => writeln!(output, "{species}: error: {e}")?,
                                    }
                                }
                            }
                            Err(e) => writeln!(output, "error: {e}")?,
                        }
                    }
                }
                None => writeln!(output, "usage: word <concept>")?,
            },
            "facts" => {
                let id = argument
                    .and_then(|a| a.parse::<u64>().ok())
                    .and_then(EntityId::new);
                match id {
                    Some(id) => {
                        for f in world.ledger.facts_about(id) {
                            writeln!(
                                output,
                                "{} = {} ({})",
                                f.predicate,
                                render_value(&f.object),
                                f.provenance
                            )?;
                        }
                    }
                    None => writeln!(output, "usage: facts <entity-id>")?,
                }
            }
            "possess" => {
                let opts = hornvale_vessel::PossessOpts {
                    day: WorldTime::GENESIS,
                    echo: false,
                    wild_agents: true,
                    eyes: hornvale_vessel::eyes::Eyes::Own,
                    // Unlensed, deliberately. The repl writes into a caller's
                    // `output`, which a script or a test may be capturing, and
                    // the presentation lens is screen-only (The Lantern, spec
                    // §7). `hornvale possess --lens lantern` is the documented
                    // way to ask for it.
                    lens: hornvale_vessel::lens::Lens::Off,
                    ..hornvale_vessel::PossessOpts::default()
                };
                match hornvale_vessel::Session::start(world, &opts) {
                    Err(e) => writeln!(output, "error: {e}")?,
                    Ok((mut session, opening)) => {
                        writeln!(output, "{opening}")?;
                        for inner in lines.by_ref() {
                            let inner = inner?;
                            match session.handle(&inner) {
                                hornvale_vessel::Turn::Out(s) => {
                                    if !s.is_empty() {
                                        writeln!(output, "{s}")?;
                                    }
                                }
                                hornvale_vessel::Turn::Released(s) => {
                                    writeln!(output, "{s}")?;
                                    break;
                                }
                            }
                        }
                    }
                }
            }
            other => writeln!(output, "unknown command '{other}' — try 'help'")?,
        }
    }
    Ok(())
}

/// Decompose a `name-gloss` fact's value back into the registered concept
/// id(s) that produced it — [`hornvale_language::Namer::glossed_name`]
/// always joins exactly the 1-2 chosen site concepts with `"-"` (see
/// `naming.rs`). Concept ids may themselves contain a hyphen, so the gloss
/// text alone can be ambiguous: today's registry really does hold `sea`,
/// `ice`, AND `sea-ice`, making the gloss "sea-ice" readable as either the
/// one biome concept or a sea+ice join. The rule: collect every
/// interpretation ([`interpretations_of`]) and render the decomposition
/// only when exactly one exists; zero (a save whose registry no longer
/// holds a concept the gloss once named) or several (ambiguity) echo the
/// raw gloss unchanged — a fallback, never a guess.
fn site_facts_of(world: &World, gloss: &str) -> String {
    let names: Vec<&str> = world.registry.concepts().map(|c| c.name.as_str()).collect();
    let mut found = interpretations_of(&names, gloss);
    match found.len() {
        1 => found.remove(0),
        _ => gloss.to_string(),
    }
}

/// Every reading of `gloss` as 1-2 registered concept ids: the whole gloss
/// as one concept (rendered as itself), plus every ordered two-concept pair
/// whose `"-"`-join reproduces it (rendered `"a, b"`), in `names` order.
/// [`site_facts_of`] renders a decomposition only when this returns exactly
/// one entry.
fn interpretations_of(names: &[&str], gloss: &str) -> Vec<String> {
    let mut found = Vec::new();
    if names.contains(&gloss) {
        found.push(gloss.to_string());
    }
    for &a in names {
        for &b in names {
            if format!("{a}-{b}") == gloss {
                found.push(format!("{a}, {b}"));
            }
        }
    }
    found
}

/// One entity's recount, in whichever view `steps` names: the rolled-up
/// default, or one line per step (The Warrant, spec §5).
///
/// It exists so that `why`'s two recount call sites — the entity the reader
/// asked for, and the species entity a belief recounts onward through — cannot
/// disagree about which view the reader asked for. They did: the nested one
/// called `recount` unconditionally, so `why <belief> --steps` rendered the
/// belief per-step and the species rolled up. Harmless in practice, because a
/// species entity commits no errands and its two views are identical today —
/// which is exactly why nothing would have caught it.
fn recount_view(world: &World, entity: EntityId, steps: bool) -> Option<String> {
    if steps {
        hornvale_historiography::recount_steps(world, entity)
    } else {
        hornvale_historiography::recount(world, entity)
    }
}

fn render_value(value: &Value) -> String {
    match value {
        Value::Text(t) => t.clone(),
        Value::Number(n) => n.to_string(),
        Value::Flag(b) => b.to_string(),
        Value::Entity(e) => format!("entity {}", e.0),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use hornvale_astronomy::SkyPins;
    use hornvale_kernel::Seed;
    use world_builder::build_world;

    /// Seed 42 at default pins, read from the committed fixture rather than
    /// built (decision 0607) — a file read against a full genesis. This was
    /// a constant-sky build until The Zenith; the tier was never this
    /// helper's subject, only how it got a world cheaply.
    fn seed_42() -> World {
        world_builder::fixture::seed_42_world()
    }

    fn drive(commands: &str) -> String {
        let world = seed_42();
        let mut out = Vec::new();
        run(&world, commands.as_bytes(), &mut out).unwrap();
        String::from_utf8(out).unwrap()
    }

    /// Decision 0024's remedy on the one listing that prints no entity id:
    /// no two `settlements` lines may be byte-identical, and the
    /// qualification must be spent only where the *whole line* coincides —
    /// name, population and biome together.
    ///
    /// Both halves are load-bearing. Without the first this test would pass
    /// on any world whose names happen not to collide, so it asserts against
    /// an independently computed count of what the *bare* listing would
    /// duplicate (12 lines in 6 groups at seed 0). Without the second it
    /// would pass on a name-scoped qualifier that spends a coordinate on all
    /// 110 name-colliding settlements.
    #[test]
    fn the_settlements_listing_qualifies_exactly_the_lines_that_would_repeat() {
        // SEED 0, not the module's usual 42, and that is the whole repair.
        //
        // This test needs a world whose bare listing actually REPEATS, or its
        // first half asserts nothing. The Tense left seed 42 with 122
        // settlements, every one of them a distinct (name, population, biome)
        // triple — so the anti-vacuity guard reddened, which is exactly its
        // job. Seed 0 is the earliest seed that still collides, which keeps
        // the choice reproducible rather than hand-picked.
        //
        // RE-MEASURED 2026-09-04 (The Zenith), on the GENERATED sky this test
        // now builds. Every figure below moved, and the sweep's own conclusion
        // moved with them, so none of it is a renumbering of the old note:
        //
        //   at seed 0   inherited pre-Zenith note   measured 2026-09-04
        //   settlements               180                        222
        //   repeated lines             18                         12
        //   colliding groups            9                          6
        //   name-colliding            101*                       110
        //
        // * The old note did not define its population, so 101 is provenance,
        //   not a like-for-like baseline. Only today's 110 has the definition
        //   below and carries this test's argument.
        //
        // "name-colliding" counts SETTLEMENTS whose name is shared with at
        // least one other, which is the population a name-scoped qualifier
        // would spend a coordinate on — the quantity the second half of this
        // test's own doc argues about.
        //
        // THE OLD NOTE ALSO SAID "swept 0..30 ... all thirty do", AND THAT IS
        // NO LONGER TRUE: re-swept 0..=30 on the generated sky, 29 of the 31
        // collide and **seeds 8 and 20 do not** (0 distinct-triple repeats
        // each). Anyone re-picking a seed off the old sentence would have had
        // a one-in-fifteen chance of landing on a vacuous one — which the
        // `would_repeat > 0` precondition below would have caught, loudly,
        // but only after the fact.
        let world = build_world(
            Seed(0),
            &SkyPins::default(),
            &hornvale_terrain::TerrainPins::default(),
            &world_builder::SettlementPins::default(),
        )
        .unwrap();
        let rendered: Vec<String> = {
            let mut out = Vec::new();
            run(&world, b"settlements\nquit\n" as &[u8], &mut out).unwrap();
            String::from_utf8(out)
                .unwrap()
                .lines()
                .filter(|l| l.contains(" — population "))
                .map(str::to_string)
                .collect()
        };

        // What the bare listing WOULD print, read straight off the ledger --
        // an independent route, sharing no code with `SiteLabels`. `vertex` is
        // carried alongside the triple (read the same way the real
        // `settlements` handler reads it, off `VERTEX_ID`) only for the
        // cross-identity-collision adjustment below -- the triple-based
        // repeat computation everywhere else stays exactly as it was.
        let bare: Vec<(String, u32, String, Option<Vertex>)> = hornvale_terrain::places(&world)
            .into_iter()
            .map(|place| {
                let population = match world
                    .ledger
                    .value_of(place.id, hornvale_settlement::POPULATION)
                {
                    Some(Value::Number(n)) => *n as u32,
                    _ => 0,
                };
                let vertex = match world
                    .ledger
                    .value_of(place.id, hornvale_settlement::VERTEX_ID)
                {
                    Some(Value::Number(n)) => Some(Vertex(*n as u32)),
                    _ => None,
                };
                (place.name, population, place.biome, vertex)
            })
            .collect();
        assert_eq!(rendered.len(), bare.len(), "one line per place");

        let triple =
            |row: &(String, u32, String, Option<Vertex>)| (row.0.clone(), row.1, row.2.clone());
        let distinct_bare: std::collections::BTreeSet<_> = bare.iter().map(triple).collect();
        let would_repeat = bare.len() - distinct_bare.len();
        assert!(
            would_repeat > 0,
            "precondition: the bare listing must actually repeat, or this \
             test proves nothing (got {} distinct of {})",
            distinct_bare.len(),
            bare.len()
        );

        let distinct_rendered: std::collections::BTreeSet<&String> = rendered.iter().collect();
        assert_eq!(
            distinct_rendered.len(),
            rendered.len(),
            "every rendered line is distinct; {would_repeat} would have repeated bare"
        );

        // Lazily: only the lines that would have repeated are qualified.
        // Every other name -- including the settlements whose NAME collides
        // but whose population or biome already separates them -- is printed
        // bare. Detected by comparing each rendered line to the bare line it
        // replaced, not by looking for a bracket: the people rung
        // ("Roa of the kobolds") carries no bracket at all.
        let bare_line = |(name, population, biome, _): &(String, u32, String, Option<Vertex>)| {
            format!("{name} — population {population} — {biome}")
        };
        let qualified = rendered
            .iter()
            .zip(&bare)
            .filter(|(line, row)| **line != bare_line(row))
            .count();

        // THE TRENCHER, 2026-09-15: `in_a_repeating_group` moved from a pure
        // triple-collision count to one that also excludes a member whose
        // OWN VERTEX is not its alone -- read on for why this is a real
        // precondition of the renderer's data model, not a loosened claim.
        //
        // `SiteLabels` (`hornvale_almanac::qualify`) holds exactly one label
        // PER VERTEX; its own doc names two settlements sharing a vertex as a
        // possibility it defends against but "has not been observed in any
        // generated world sampled ... this is defence, not a path anything
        // walks." This world walks it: verified directly (a scratch
        // diagnostic, not committed) that seed 0 today has settlements at
        // colliding vertices -- e.g. vertex 21945 is shared by "Zhazha"
        // (a member of a 5-way name/population/biome collision) and an
        // unrelated settlement, "Kxataqoqoto". Calling `SiteLabels::label`
        // for BOTH returns the SAME string (`site_facts` resolves one
        // identity per vertex, first-ledger-commit-order per that module's
        // own doc) -- so a renderer that called it twice would print
        // "Kxataqoqoto"'s coordinates on Zhazha's line, an identity
        // corruption strictly worse than an unqualified name. `settlements`'s
        // `labelled: BTreeSet<Vertex>` guard exists precisely to refuse that
        // second call and fall back to the place's own bare name instead --
        // verified live: removing the guard for this diagnosis did print the
        // wrong settlement's name on every one of the four vertex-colliding
        // rows in this world. The guard is therefore not a bug to fix; it is
        // the only safe behaviour `SiteLabels`'s one-label-per-vertex data
        // model allows, and this test's independent ground truth must know
        // about the same constraint to ask an answerable question.
        //
        // So: a row counts toward `in_a_repeating_group` only if it is BOTH
        // (a) a member of a triple-collision group and (b) the first row, in
        // `hornvale_terrain::places`'s own iteration order, to claim its
        // vertex -- exactly the ownership rule `settlements`'s guard applies.
        // A later claimant of an already-claimed vertex cannot be qualified
        // by ANY renderer built on `SiteLabels` without misattributing
        // another settlement's identity, so it is not part of "the lines that
        // would repeat and can be told apart" -- it is printed bare, on
        // purpose, foregoing that one disambiguation to keep every name
        // correct. Of the 12 rows in a triple-collision group (would_repeat
        // above), this excludes exactly one -- the seed-0-today count this
        // paragraph is not itself a witness of (that is `qualified`'s job,
        // just below); the exclusion RULE is what is pinned here, not a
        // fresh literal.
        let mut vertex_claimed: std::collections::BTreeSet<Vertex> =
            std::collections::BTreeSet::new();
        let in_a_repeating_group = bare
            .iter()
            .filter(|row| {
                let in_group = bare
                    .iter()
                    .map(triple)
                    .filter(|t| *t == triple(row))
                    .count()
                    > 1;
                let owns_vertex = match row.3 {
                    Some(v) => vertex_claimed.insert(v),
                    None => true,
                };
                in_group && owns_vertex
            })
            .count();
        assert_eq!(
            qualified, in_a_repeating_group,
            "qualified exactly the lines that would have repeated AND can be told apart \
             without misattributing a vertex-colliding settlement's own identity, no more"
        );
    }

    #[test]
    fn possess_hands_off_and_release_returns_to_the_scholar_loop() {
        let world = seed_42();
        let input = b"possess\nlook\nrelease\nvillage\nquit\n" as &[u8];
        let mut output = Vec::new();
        run(&world, input, &mut output).unwrap();
        let text = String::from_utf8(output).unwrap();
        assert!(text.contains("in the lands of"), "possession opened");
        assert!(text.contains("You let go."), "release ended the possession");
        let released_at = text.find("You let go.").unwrap();
        let village_out = &text[released_at..];
        assert!(
            village_out.lines().count() > 1,
            "the scholar loop answered 'village' after release"
        );
    }

    #[test]
    fn site_facts_of_an_ambiguous_gloss_falls_back_to_the_raw_text() {
        // The triple that makes ambiguity real in today's registry: `sea`
        // (terrain), `ice` (climate), AND `sea-ice` (the biome) are all
        // registered, so the gloss "sea-ice" is readable as either the one
        // biome concept or a sea+ice join. Ambiguity must fall back to the
        // raw gloss — never a guess between the two readings.
        let world = seed_42();
        let names: Vec<&str> = world.registry.concepts().map(|c| c.name.as_str()).collect();
        for concept in ["sea", "ice", "sea-ice"] {
            assert!(
                names.contains(&concept),
                "precondition: {concept} must be registered for this test to bite"
            );
        }
        assert_eq!(
            interpretations_of(&names, "sea-ice").len(),
            2,
            "sea-ice must be seen as both a whole concept and a sea+ice join"
        );
        assert_eq!(
            site_facts_of(&world, "sea-ice"),
            "sea-ice",
            "an ambiguous gloss must echo itself, never guess a decomposition"
        );
    }

    #[test]
    fn site_facts_of_a_unique_join_gloss_names_its_two_concepts() {
        let world = seed_42();
        let names: Vec<&str> = world.registry.concepts().map(|c| c.name.as_str()).collect();
        assert!(
            !names.contains(&"ice-home"),
            "precondition: ice-home must not itself be a registered concept"
        );
        assert_eq!(site_facts_of(&world, "ice-home"), "ice, home");
    }

    #[test]
    fn site_facts_of_a_whole_concept_gloss_echoes_itself_across_the_entire_registry() {
        // The registry-wide decomposition regression the sea/ice/sea-ice
        // triple motivates: a gloss that IS a whole registered concept must
        // never render as a pair — either it is the unique interpretation
        // (rendered as itself) or it collides with a join (ambiguous →
        // fallback, also itself). Sweeping every registered concept keeps
        // this true as the inventory grows.
        let world = seed_42();
        for c in world.registry.concepts() {
            assert_eq!(
                site_facts_of(&world, &c.name),
                c.name,
                "whole-concept gloss {} must echo itself, not decompose",
                c.name
            );
        }
    }

    /// `f64::from_str` accepts `inf`/`-inf`/`nan`/`infinity`, which are not
    /// finite days — a value typed at repl stdin, not a bug in any caller.
    /// Before the fix round this reached `WorldTime::from_std_days(day).expect(...)`
    /// and panicked the process; it must instead fail through the same
    /// `error: {e}` path every other malformed-input arm uses.
    #[test]
    fn sky_reports_an_error_instead_of_panicking_on_a_non_finite_day() {
        let out = drive("sky inf\nquit\n");
        assert!(
            out.contains("error:"),
            "a non-finite day must report an error line, not panic: {out}"
        );
    }

    /// The `phenomena` arm (no `--as`) parses its day argument the same
    /// unguarded way `sky` does and hands it straight to
    /// `world_builder::observed_phenomena`, which used to `.expect()` a
    /// finite `WorldTime` internally — a second repl-reachable panic behind
    /// the same `f64::from_str` gap, caught by sweeping for `observed_
    /// phenomena`'s other production caller during the fix round.
    #[test]
    fn phenomena_reports_an_error_instead_of_panicking_on_a_non_finite_day() {
        let out = drive("phenomena inf\nquit\n");
        assert!(
            out.contains("error:"),
            "a non-finite day must report an error line, not panic: {out}"
        );
    }

    #[test]
    fn calendar_on_generated_world_reports_the_year() {
        let world = build_world(
            Seed(42),
            &SkyPins::default(),
            &hornvale_terrain::TerrainPins::default(),
            &world_builder::SettlementPins::default(),
        )
        .unwrap();
        let mut out = Vec::new();
        run(&world, "calendar\nquit\n".as_bytes(), &mut out).unwrap();
        let out = String::from_utf8(out).unwrap();
        assert!(out.contains("year is"));
    }

    #[test]
    fn village_and_castes_and_beliefs_report() {
        let out = drive("village\ncastes\nbeliefs\nquit\n");
        assert!(out.contains("population"));
        // Castes are emergent now (Campaign 4b): every settlement grows at
        // least a worker and a top rung (`structure`'s invariant), but which
        // higher roles appear depends on its actual environment. Re-pinned
        // under The Living Community epoch (history is the sole settlement
        // placer, this merge): the deep-history bake re-placed every world, so
        // the flagship (entity 2, village Shngooshshngoash...) is
        // now peopled by bugbear, and the roles reported here are bugbear's own
        // words — "forager, omen-reader, headman", the top rung "headman".
        //
        // **THE TIDEMARK re-pin: "headman" -> "hold-lord".** The repl's
        // `village` reads `village_info`, "the first `is-settlement` fact in
        // ledger order", and that is PRODUCTION rather than a fixture — the
        // campaign's ruling left it exactly as it was. Six marine peoples
        // reordered the ledger, so seed 42's flagship is now the abyssal-elf
        // hold Ṅooṅsroṅ and the rungs are that people's own words ("sifter,
        // deepward, hold-lord"). The assertion is unchanged in kind: it names
        // the flagship's TOP rung, whoever the flagship turns out to be.
        assert!(out.contains("hold-lord"));
        assert!(out.contains("1."));
    }

    #[test]
    fn why_explains_belief_one() {
        let world = seed_42();
        let beliefs = hornvale_religion::beliefs_of(&world);
        assert!(!beliefs.is_empty(), "test world has beliefs");
        let belief_id = beliefs[0].id.0;
        let mut out = Vec::new();
        run(
            &world,
            format!("why {belief_id}\nquit\n").as_bytes(),
            &mut out,
        )
        .unwrap();
        let out = String::from_utf8(out).unwrap();
        // The Tense (2026-08-05) re-aimed this at the STRUCTURE rather than at
        // one phenomenon. `beliefs[0]` used to mythologize a celestial body, so
        // the explanation happened to contain the string "celestial-body"; seed
        // 42's re-placement means belief one now mythologizes HEAT, and the
        // explanation is otherwise complete and correct — deity name, epithet,
        // sentiment, holder, cult form, gloss, and the species lens beneath it.
        //
        // Pinning one phenomenon kind was incidental to what this test is
        // named for. What `why` must actually do is render the derivation
        // chain, and the mythologized-phenomenon line is the link in it that
        // makes a belief explicable at all — so that is what is asserted, and
        // it holds whichever phenomenon the draw lands on.
        assert!(
            out.contains("phenomenon kind a belief mythologizes:"),
            "`why` must name the phenomenon the belief mythologizes: {out}"
        );
        assert!(
            out.contains("a belief's deity name (roman):"),
            "`why` must render the belief's own deity name: {out}"
        );
    }

    #[test]
    fn facts_lists_an_entity() {
        // The subject is LOOKED UP, not typed. Since The Signet an entity id
        // is derived from its lineage rather than being its position in mint
        // order, so there is no "entity 2" to ask about — this used to read
        // `facts 2` and lean on a comment about numbering shifts. Asking the
        // world which entity is a settlement is what the line always meant.
        let world = seed_42();
        let subject = world
            .ledger
            .find(hornvale_settlement::IS_SETTLEMENT)
            .map(|f| f.subject)
            .next()
            .expect("seed 42 places at least one settlement");
        let out = drive(&format!("facts {}\nquit\n", subject.get()));
        // Each fact line is tagged with the domain that asserted it. Under The
        // Living Community epoch the flagship settlement's
        // is-settlement/population/cell-id facts are committed by the
        // deep-history bake (tag "(history/bake/vN)" — The Contour bumped the
        // label to v2, The Granary to v3; decision 0006, an epoch suffix,
        // never a rename) rather than the settlement domain. Match the prefix
        // so the next epoch suffix doesn't repeat this edit.
        assert!(
            out.contains("(history/bake/") || out.contains("(terrain)"),
            "expected a domain-tagged fact line for {subject:?}: {out}"
        );
    }

    #[test]
    fn map_and_land_answer_terrain_queries() {
        let out = drive("map\nland 45 -30\nquit\n");
        assert!(out.contains('~'), "no ascii ocean");
        assert!(out.contains("plate"), "no per-vertex land report");
    }

    #[test]
    fn settlements_and_settlement_answer_queries() {
        let out = drive("settlements\nquit\n");
        assert!(out.contains("population"), "no settlements listing");

        let world = seed_42();
        let village = hornvale_settlement::village_info(&world).expect("a village exists");
        let lat = match world
            .ledger
            .value_of(village.id, hornvale_settlement::LATITUDE)
        {
            Some(Value::Number(n)) => *n,
            _ => panic!("village has no latitude"),
        };
        let lon = match world
            .ledger
            .value_of(village.id, hornvale_settlement::LONGITUDE)
        {
            Some(Value::Number(n)) => *n,
            _ => panic!("village has no longitude"),
        };
        let mut out = Vec::new();
        run(
            &world,
            format!("settlement {lat} {lon}\nquit\n").as_bytes(),
            &mut out,
        )
        .unwrap();
        let out = String::from_utf8(out).unwrap();
        assert!(
            out.contains(&village.name),
            "expected the settlement nearest ({lat}, {lon}) to be reported; got: {out}"
        );
    }

    #[test]
    fn settlement_without_coordinates_reports_usage() {
        assert!(drive("settlement\nquit\n").contains("usage: settlement"));
    }

    /// A sky-condition word from the shared `sky_phrase` vocabulary — what
    /// "the sky command answered" means on any world. These two read
    /// `contains("zenith")` until The Zenith, which was the constant sun's
    /// own wording and only ever stood in for "something came back".
    fn sky_answered(out: &str) -> bool {
        ["clear", "fair", "overcast", "rain", "storm"]
            .iter()
            .any(|w| out.contains(w))
    }

    #[test]
    fn unknown_commands_are_reported_not_fatal() {
        let out = drive("dance\nsky\nquit\n");
        assert!(out.contains("unknown command"));
        assert!(sky_answered(&out), "{out}");
    }

    #[test]
    fn eof_ends_the_loop_without_quit() {
        let out = drive("sky\n");
        assert!(sky_answered(&out), "{out}");
    }

    #[test]
    fn biomes_and_biome_answer_queries() {
        let world = build_world(
            Seed(42),
            &SkyPins::default(),
            &hornvale_terrain::TerrainPins::default(),
            &world_builder::SettlementPins::default(),
        )
        .unwrap();
        let mut out = Vec::new();
        run(&world, "biomes\nbiome 5 -40\nquit\n".as_bytes(), &mut out).unwrap();
        let out = String::from_utf8(out).unwrap();
        assert!(out.lines().count() > 24, "no ascii biome map");
        assert!(out.contains("biome"), "no per-vertex biome report");
    }

    fn drive_generated(commands: &str) -> String {
        let world = build_world(
            Seed(42),
            &SkyPins::default(),
            &hornvale_terrain::TerrainPins::default(),
            &world_builder::SettlementPins::default(),
        )
        .unwrap();
        let mut out = Vec::new();
        run(&world, commands.as_bytes(), &mut out).unwrap();
        String::from_utf8(out).unwrap()
    }

    #[test]
    fn phenomena_as_kobold_ranks_the_night_sky_first() {
        let out = drive_generated("phenomena --as kobold\n");
        // line 0 is the REPL's banner ("hornvale repl — world of seed …"),
        // printed unconditionally by `run`; the first *reported* phenomenon
        // is line 1.
        let first = out.lines().nth(1).unwrap();
        assert!(
            first.contains("moon") || first.contains("star"),
            "kobold-lensed ranking must be night-headed, got: {first}"
        );
    }

    #[test]
    fn phenomena_as_unknown_species_fails_loudly() {
        let out = drive_generated("phenomena --as elf\n");
        assert!(out.contains("unknown species 'elf'"));
        assert!(out.contains("goblin"), "the error lists known species");
    }

    #[test]
    fn word_reports_every_species_entry_for_a_steeped_concept() {
        // The universal stratum (Task 5) is Steeped for every species
        // unconditionally, so "water" always resolves to a root, never a
        // gap, on both shipped species.
        let out = drive_generated("word water\n");
        assert!(out.contains("goblin:"), "missing goblin's entry: {out}");
        assert!(out.contains("kobold:"), "missing kobold's entry: {out}");
        assert!(out.contains(" → "), "a root's line needs a derivation");
    }

    #[test]
    fn word_with_no_argument_reports_usage() {
        assert!(drive_generated("word\n").contains("usage: word"));
    }

    #[test]
    fn word_with_an_unregistered_concept_is_reported_not_fatal() {
        let out = drive_generated("word not-a-real-concept\ncalendar\n");
        assert!(out.contains("unknown concept 'not-a-real-concept'"));
        assert!(
            out.contains("year is"),
            "the REPL must keep running after: {out}"
        );
    }

    #[test]
    fn why_appends_named_for_when_a_name_gloss_fact_exists() {
        let world = build_world(
            Seed(42),
            &SkyPins::default(),
            &hornvale_terrain::TerrainPins::default(),
            &world_builder::SettlementPins::default(),
        )
        .unwrap();
        let glossed_id = world
            .ledger
            .find(hornvale_settlement::IS_SETTLEMENT)
            .find(|f| {
                world
                    .ledger
                    .text_of(f.subject, hornvale_kernel::NAME_GLOSS)
                    .is_some()
            })
            .map(|f| f.subject.0)
            .expect("seed 42 glosses at least one settlement");
        let gloss = world
            .ledger
            .text_of(EntityId(glossed_id), hornvale_kernel::NAME_GLOSS)
            .unwrap()
            .to_string();
        let mut out = Vec::new();
        run(
            &world,
            format!("why {glossed_id}\nquit\n").as_bytes(),
            &mut out,
        )
        .unwrap();
        let out = String::from_utf8(out).unwrap();
        assert!(
            out.contains(&format!("named for: {gloss} (")),
            "missing the name-gloss recount line: {out}"
        );
    }

    #[test]
    fn why_a_belief_recounts_through_the_species_eyes() {
        let out = drive_generated("beliefs\n");
        // line 0 is the REPL's banner; the first listed belief is line 1.
        let first_id: u64 = out
            .lines()
            .nth(1)
            .and_then(|l| l.split(['[', ']']).nth(1))
            .and_then(|s| s.parse().ok())
            .expect("beliefs lists at least one id");
        let recounted = drive_generated(&format!("why {first_id}\n"));
        // The first pantheon in `beliefs`' listing is the one worldgen commits
        // first; the recount hops from that belief's holding community to the
        // species that peoples it. Re-pinned under The Living Community epoch
        // (history is the sole settlement placer, this merge): the deep-history
        // bake re-placed every world and changed which people commits the
        // generated seed-42 world's first pantheon — it is bugbear now, so the
        // recount hops through bugbear's eyes.
        //
        // **THE TIDEMARK re-pin: bugbear -> abyssal-elf**, from the same
        // cause as the caste re-pin above: the six marine peoples reorder the
        // ledger, so the community holding the first pantheon is the
        // abyssal-elf hold. What this test asserts — that the recount HOPS
        // from a belief to the species of the community holding it — is
        // untouched; only which species it lands on moved.
        assert!(
            recounted.contains("Seen through abyssal-elf eyes:"),
            "the species hop is missing: {recounted}"
        );
        assert!(recounted.contains("night-sky acuity"));
    }

    #[test]
    fn why_recounts_any_entity_by_id() {
        let world = build_world(
            Seed(42),
            &SkyPins::default(),
            &hornvale_terrain::TerrainPins::default(),
            &world_builder::SettlementPins::default(),
        )
        .unwrap();
        // The flagship belief entities are listed with ids by `beliefs`.
        let listing = {
            let mut o = Vec::new();
            run(&world, "beliefs\nquit\n".as_bytes(), &mut o).unwrap();
            String::from_utf8(o).unwrap()
        };
        assert!(
            listing.contains('['),
            "beliefs lists entity ids in brackets"
        );
        // Recount the flagship settlement (entity from village_info).
        let id = hornvale_settlement::village_info(&world).unwrap().id.0;
        let mut out = Vec::new();
        run(&world, format!("why {id}\nquit\n").as_bytes(), &mut out).unwrap();
        let out = String::from_utf8(out).unwrap();
        assert!(out.contains("asserted by"), "recount names provenance");
        // An unknown entity is reported, not fatal.
        let mut out2 = Vec::new();
        run(&world, "why 99999\nquit\n".as_bytes(), &mut out2).unwrap();
        assert!(
            String::from_utf8(out2)
                .unwrap()
                .contains("nothing is recorded")
        );
    }
}
