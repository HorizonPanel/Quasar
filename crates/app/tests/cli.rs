//! CLI queries never need a panel. Only explicit widget modes may take a pipe.
use std::process::Command;

fn quasar() -> Command {
    Command::new(env!("CARGO_BIN_EXE_quasar"))
}

#[test]
fn cli_solves_without_widget() {
    let output = quasar().args(["--solve", "sum(i^2,i,1,10)", "--json"]).output().unwrap();
    assert!(output.status.success());
    let result: serde_json::Value = serde_json::from_slice(&output.stdout).unwrap();
    assert_eq!(result["value"], "385");
    assert_eq!(result["invalid"], false);
}

#[test]
fn reject_implicit_or_conflicting_connections() {
    for args in [&["--pipe", r"\\.\pipe\unused"][..], &["--solve", "2+2", "--horizon"], &["--horizon", "--widget-only"], &["--widget-only", "--json"]] {
        let response = quasar().args(args).output().unwrap();
        assert_eq!(response.status.code(), Some(1), "{args:?}");
    }
}

#[cfg(not(feature = "horizon"))]
#[test]
fn widget_flags_require_the_sdk() {
    for flag in ["--horizon", "--widget-only"] {
        let response = quasar().arg(flag).output().unwrap();
        assert_eq!(response.status.code(), Some(1));
        assert!(String::from_utf8_lossy(&response.stderr).contains("without Horizon support"));
    }
}
