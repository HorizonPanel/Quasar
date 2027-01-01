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

#[test]
fn extension_commands_are_explicit_and_isolated() {
    let dir = std::env::temp_dir().join(format!("Quasar тест {}-{}", std::process::id(), std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).unwrap().as_nanos()));
    let file = dir.join("extensions/quasar.json");
    std::fs::create_dir(&dir).unwrap();
    let run = |args: &[&str]| quasar().env("HORIZON_HOME", &dir).args(args).output().unwrap();
    let output = run(&["--version"]);
    assert!(output.status.success());
    assert_eq!(String::from_utf8(output.stdout).unwrap().trim(), concat!("Quasar ", env!("CARGO_PKG_VERSION")));
    assert!(!file.exists());
    for args in [
        &["--register-horizon", "--version"][..],
        &["--exe", "file.exe"][..],
        &["--register-horizon", "--unregister-horizon"],
        &["--register-horizon", "--horizon"],
        &["--unregister-horizon", "--exe", "file.exe"],
        &["--register-horizon", "--widget-only"],
        &["--register-horizon", "--solve", "x=1"],
        &["--register-horizon", "--pipe", r"\\.\pipe\unused"],
        &["--register-horizon", "--json"],
    ] {
        assert_eq!(run(args).status.code(), Some(1), "{args:?}");
    }
    assert!(run(&["--solve", "1+1"]).status.success());
    assert!(!file.exists());
    #[cfg(feature = "horizon")]
    {
        let response = run(&["--register-horizon"]);
        assert!(response.status.success(), "{:?}", response);
        let read = || std::fs::read(&file).unwrap();
        let data = read();
        let v: serde_json::Value = serde_json::from_slice(&data).unwrap();
        assert_eq!(
            v,
            serde_json::json!({"schema":1,"id":"quasar","name":"Quasar","version":env!("CARGO_PKG_VERSION"),"icon":"∑","api":1,"executable":env!("CARGO_BIN_EXE_quasar"),"args":["--widget-only"],"updates":{"provider":"github","repository":"HorizonPanel/Quasar","asset":"quasar.exe","channel":"stable"},"widgets":[{"id":"horizon.solver","title":"Quasar","actions":["open","solve"]}]})
        );
        assert!(run(&["--register-horizon"]).status.success());
        assert_eq!(read(), data);
        let fake = dir.join("not-quasar.exe");
        std::fs::write(&fake, "not an executable").unwrap();
        for path in ["quasar.exe", r"\\server\share\quasar.exe", r"\\?\C:\quasar.exe", r"C:quasar.exe", file.to_str().unwrap(), fake.to_str().unwrap(), dir.join("absent.exe").to_str().unwrap()] {
            assert!(!run(&["--register-horizon", "--exe", path]).status.success(), "{path}");
            assert_eq!(read(), data);
        }
        let installed = dir.join("Quasar.exe");
        std::fs::copy(env!("CARGO_BIN_EXE_quasar"), &installed).unwrap();
        let before = std::fs::read(&installed).unwrap();
        assert!(run(&["--register-horizon", "--exe", installed.to_str().unwrap()]).status.success());
        assert_eq!(before, std::fs::read(&installed).unwrap());
        let v: serde_json::Value = serde_json::from_slice(&read()).unwrap();
        assert_eq!(v["executable"], installed.to_str().unwrap());
    }
    #[cfg(not(feature = "horizon"))]
    assert!(!run(&["--register-horizon"]).status.success());
    std::fs::create_dir_all(file.parent().unwrap()).unwrap();
    let other = file.with_file_name("other.json");
    std::fs::write(&other, "{}").unwrap();
    for _ in 0..2 {
        assert!(run(&["--unregister-horizon"]).status.success());
        assert!(!file.exists());
    }
    assert_eq!(std::fs::read_to_string(other).unwrap(), "{}");
    std::fs::remove_dir_all(dir).unwrap();
}
