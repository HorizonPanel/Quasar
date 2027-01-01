#![cfg(feature = "horizon")]
//! Exercise the actual standalone provider without touching the user's running shell.
use horizon_widgets::host::{Entry, Host};
use std::io;
use std::os::windows::process::CommandExt;
use std::process::{Child, Command};
use std::time::{Duration, Instant};

struct Solver(Child);
impl Drop for Solver {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}

fn wait_for(host: &Host, predicate: impl Fn(&Entry) -> bool) -> Entry {
    let deadline = Instant::now() + Duration::from_secs(8);
    loop {
        if let Some(entry) = host.snapshot().into_iter().find(&predicate) {
            return entry;
        }
        assert!(Instant::now() < deadline, "provider timeout: {:?}", host.snapshot());
        std::thread::sleep(Duration::from_millis(20));
    }
}

#[test]
fn separate_process_solves_and_reconnects_without_inheriting_consent() -> io::Result<()> {
    let pipe = format!(r"\\.\pipe\Horizon.Solver.Test.{}", std::process::id());
    let host = Host::start_at(&pipe)?;
    let child = Solver(Command::new(env!("CARGO_BIN_EXE_quasar")).args(["--widget-only", "--pipe", &pipe]).creation_flags(0x08000000).spawn()?);
    let initial = wait_for(&host, |e| e.pid == child.0.id());
    let key = initial.key;
    assert!(!initial.approved);
    assert!(!host.send(key, "solve", "2+2"));
    assert!(host.approve(key));
    assert_eq!(host.snapshot()[0].widget.id, "horizon.solver");
    assert!(host.send(key, "solve", "x^2=49"));
    let answer = wait_for(&host, |e| e.widget.value.contains("-7") && e.widget.value.contains(", 7"));
    assert!(answer.widget.body.contains("49"));
    if let Some(dir) = std::env::var_os("HORIZON_WIDGET_SNAPSHOTS") {
        let dir = std::path::PathBuf::from(dir);
        std::fs::create_dir_all(&dir)?;
        std::fs::write(dir.join("solver-widget.json"), serde_json::to_vec(&answer.widget)?)?;
    }
    assert!(host.send(key, "solve", "lim(sin(x)/x,x,0)"));
    wait_for(&host, |e| e.widget.value == "1");
    drop(host);
    let next = Host::start_at(&pipe)?;
    let again = wait_for(&next, |e| e.pid == child.0.id());
    assert!(!again.approved);
    assert_ne!(again.key, key);
    assert!(!next.send(key, "solve", "2+2"));
    assert!(next.reject(again.key));
    Ok(())
}
