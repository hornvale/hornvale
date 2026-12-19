//! The `hornvale scene eclipses` subcommand exposes the v3 observer query.
use std::process::{Command, Output};
use std::sync::OnceLock;

fn run(args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_hornvale"))
        .args(args)
        .output()
        .expect("run hornvale")
}

fn world_path() -> &'static str {
    static WORLD: OnceLock<String> = OnceLock::new();
    WORLD.get_or_init(|| {
        // A static is never dropped, so a per-process file here could never
        // be cleaned up: one was left in the system temp dir per test process
        // (per TEST under nextest). Build to a per-process name, then rename
        // onto ONE fixed name in cargo's per-target scratch dir. The rename is
        // atomic and every writer builds the same seed-42 world from the same
        // binary, so a concurrent process's rename replaces it with identical
        // bytes; at most one file persists, beside the build that made it.
        let dir = std::path::Path::new(env!("CARGO_TARGET_TMPDIR"));
        let building = dir.join(format!(
            "hv-scene-eclipses-cli-test-{}.json",
            std::process::id()
        ));
        let output = run(&[
            "new",
            "--seed",
            "42",
            "--out",
            building.to_str().expect("temp path is UTF-8"),
        ]);
        assert!(
            output.status.success(),
            "new failed: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        let path = dir.join("hv-scene-eclipses-cli-world-seed-42.json");
        std::fs::rename(&building, &path).expect("publish the built world");
        path.into_os_string()
            .into_string()
            .expect("temp path is UTF-8")
    })
}

fn eclipses(extra: &[&str]) -> Output {
    let mut args = vec![
        "scene",
        "eclipses",
        "--world",
        world_path(),
        "--from",
        "0",
        "--until",
        "2000",
    ];
    args.extend_from_slice(extra);
    run(&args)
}

fn json(output: &Output) -> serde_json::Value {
    assert!(
        output.status.success(),
        "scene eclipses failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    serde_json::from_slice(&output.stdout).expect("scene eclipses emits JSON")
}

#[test]
fn scene_eclipses_without_observer_omits_observer_results() {
    let document = json(&eclipses(&[]));

    assert_eq!(document["schema"], "scene/eclipses/v3");
    assert!(
        document["coincidence_days"].is_u64(),
        "CLI must expose the window's structured multi-moon coincidence count"
    );
    assert!(
        document["recurrences"]
            .as_array()
            .unwrap()
            .iter()
            .all(|record| {
                record["exeligmos_node_slip_deg"].is_number()
                    && record["exeligmos_surface_longitude_shift_deg"].is_number()
            })
    );
    assert!(document.get("observer").is_none());
    let events = document["events"].as_array().expect("events array");
    assert!(!events.is_empty());
    assert!(events.iter().all(|event| event.get("observer").is_none()));
    for track in events.iter().filter_map(|event| event["track"].as_object()) {
        assert!(track["sweep_deg"].is_number());
        assert!(track["global_coverage"].is_boolean());
    }
}

#[test]
fn scene_eclipses_observer_is_normalized_and_keeps_unseen_results() {
    let document = json(&eclipses(&["--latitude", "0", "--longitude", "540"]));

    assert_eq!(document["observer"]["latitude_deg"], 0.0);
    assert_eq!(document["observer"]["longitude_deg"], -180.0);
    let events = document["events"].as_array().expect("events array");
    assert!(events.iter().all(|event| event["observer"].is_object()));
    assert!(
        events
            .iter()
            .any(|event| event["observer"]["visibility"] == "unseen"),
        "a supplied observer's unseen result must remain distinct from omission"
    );
}

#[test]
fn scene_eclipses_rejects_incomplete_observer_pairs() {
    for args in [
        &["--latitude"][..],
        &["--longitude"][..],
        &["--latitude", "0"][..],
        &["--longitude", "0"][..],
    ] {
        let output = eclipses(args);
        let error = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success(),
            "incomplete pair was accepted: {args:?}"
        );
        assert!(
            error.contains("--latitude and --longitude must be supplied together"),
            "unexpected error for {args:?}: {error}"
        );
    }
}

#[test]
fn scene_eclipses_rejects_invalid_observer_coordinates() {
    for (flag, value, message) in [
        ("--latitude", "90.000001", "observer latitude"),
        ("--latitude", "-90.000001", "observer latitude"),
        ("--latitude", "north", "--latitude must be a number"),
        ("--latitude", "NaN", "observer latitude"),
        ("--latitude", "inf", "observer latitude"),
        ("--latitude", "-inf", "observer latitude"),
        ("--longitude", "east", "--longitude must be a number"),
        ("--longitude", "NaN", "observer longitude"),
        ("--longitude", "inf", "observer longitude"),
        ("--longitude", "-inf", "observer longitude"),
    ] {
        let mut observer = ["--latitude", "0", "--longitude", "0"];
        let offset = if flag == "--latitude" { 1 } else { 3 };
        observer[offset] = value;
        let output = eclipses(&observer);
        let error = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success(),
            "invalid {flag}={value} was accepted"
        );
        assert!(
            error.contains(message),
            "unexpected error for {flag}={value}: {error}"
        );
    }
}

#[test]
fn scene_eclipses_missing_from_names_the_v3_contract_and_flag() {
    let output = run(&[
        "scene",
        "eclipses",
        "--world",
        world_path(),
        "--until",
        "2000",
    ]);
    let error = String::from_utf8_lossy(&output.stderr);

    assert!(!output.status.success(), "missing --from was accepted");
    assert!(
        error.contains("scene/eclipses/v3") && error.contains("--from"),
        "missing --from error lacks v3 context or flag: {error}"
    );
}

#[test]
fn scene_eclipses_missing_until_names_the_v3_contract_and_flag() {
    let output = run(&["scene", "eclipses", "--world", world_path(), "--from", "0"]);
    let error = String::from_utf8_lossy(&output.stderr);

    assert!(!output.status.success(), "missing --until was accepted");
    assert!(
        error.contains("scene/eclipses/v3") && error.contains("--until"),
        "missing --until error lacks v3 context or flag: {error}"
    );
}

#[test]
fn help_names_the_v3_observer_query() {
    let output = run(&["help"]);
    let help = String::from_utf8_lossy(&output.stdout);

    assert!(output.status.success());
    assert!(
        help.contains("scene/eclipses/v3"),
        "stale schema help: {help}"
    );
    assert!(help.contains("--latitude LAT --longitude LON"));
}
