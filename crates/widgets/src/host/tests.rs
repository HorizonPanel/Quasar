use super::*;
use crate::{Button, Client, VERSION};
use std::fs::OpenOptions;

fn path() -> String {
    static I: AtomicU64 = AtomicU64::new(0);
    format!(r"\\.\pipe\Horizon.Widgets.Test.{}.{}", std::process::id(), I.fetch_add(1, Ordering::Relaxed))
}
fn widget(id: &str) -> Widget {
    Widget {
        id: id.into(), title: "Проверка".into(), value: "42".into(), input: Some("текст".into()), buttons: vec![Button { id: "go".into(), label: "Вперёд".into() }], ..Default::default()
    }
}
fn until(mut condition: impl FnMut() -> bool) {
    let deadline = Instant::now() + Duration::from_secs(3);
    while !condition() {
        assert!(Instant::now() < deadline, "timeout");
        thread::sleep(Duration::from_millis(10));
    }
}

#[test]
fn consent_and_events_are_connection_scoped() -> io::Result<()> {
    let name = path();
    let host = Host::start_at(&name)?;
    assert!(Host::start_at(&name).is_err());
    let mut w = widget("demo");
    let mut c = Client::connect_to(&name, &w)?;
    let e = host.snapshot().pop().unwrap();
    assert_eq!(e.pid, std::process::id());
    assert_eq!(std::path::Path::new(&e.executable), std::env::current_exe()?);
    assert!(!e.approved);
    assert_eq!(e.widget, Widget { title: w.title.clone(), ..Default::default() });
    assert!(!host.send(e.key, "go", "hidden"));
    let rev = host.revision();
    assert!(host.approve(e.key));
    assert!(host.revision() > rev);
    assert_eq!(host.snapshot()[0].widget, w);
    assert!(!host.send(e.key, "bogus", ""));
    assert!(!host.send(e.key, "go", &"я".repeat(MAX_INPUT + 1)));
    assert!(host.send(e.key, "go", "Привет"));
    let mut got = None;
    until(|| {
        got = c.try_recv().unwrap();
        got.is_some()
    });
    assert_eq!(got, Some(ServerMessage::Event { action: "go".into(), text: "Привет".into() }));
    let err = Client::connect_to(&name, &w).unwrap_err();
    assert!(err.to_string().contains("duplicate_id"), "{err}");
    w.value = "43".into();
    c.update(&w)?;
    until(|| host.snapshot()[0].widget == w);
    c.unregister()?;
    until(|| host.snapshot().is_empty());
    let mut second = Client::connect_to(&name, &w)?;
    let other = host.snapshot().pop().unwrap();
    assert_ne!(other.key, e.key);
    assert!(!host.approve(e.key));
    assert!(!host.send(other.key, "go", ""));
    assert!(host.reject(other.key));
    until(|| match second.try_recv().expect("expected denied before EOF") {
        Some(ServerMessage::Error { code, .. }) => {
            assert_eq!(code, "denied");
            true
        }
        None => false,
        other => panic!("unexpected message {other:?}"),
    });
    until(|| second.try_recv().is_err());
    assert!(host.snapshot().is_empty());
    drop(second);
    drop(host);
    let _again = Host::start_at(&name)?;
    Ok(())
}

#[test]
fn fragmented_registration_and_invalid_frames_are_isolated() -> io::Result<()> {
    let name = path();
    let host = Host::start_at(&name)?;
    let open = || OpenOptions::new().read(true).write(true).open(&name);
    let mut slow = open()?;
    let frame = encode(&ClientMessage::Register { version: VERSION, widget: widget("slow") })?;
    slow.write_all(&frame[..10])?;
    let other = Client::connect_to(&name, &widget("other"))?;
    assert_eq!(host.snapshot().len(), 1);
    slow.write_all(&frame[10..])?;
    until(|| host.snapshot().len() == 2);
    slow.write_all(&encode(&ClientMessage::Update { widget: widget("changed") })?)?;
    until(|| host.snapshot().len() == 1);
    let mut bad = open()?;
    bad.write_all(&vec![b'a'; MAX_FRAME])?;
    let mut error = String::new();
    bad.read_to_string(&mut error)?;
    assert!(error.contains("frame too long"), "{error}");
    assert_eq!(host.snapshot().len(), 1);
    drop(other);
    until(|| host.snapshot().is_empty());
    Ok(())
}

#[test]
fn dropping_host_disconnects_even_idle_peers() -> io::Result<()> {
    let name = path();
    let host = Host::start_at(&name)?;
    let mut c = Client::connect_to(&name, &widget("idle"))?;
    let _slow = OpenOptions::new().read(true).write(true).open(&name)?;
    drop(host);
    assert!(c.try_recv().is_err());
    let replacement = Host::start_at(&name)?;
    assert!(replacement.snapshot().is_empty());
    Ok(())
}

#[test]
fn stalled_reader_has_bounded_backpressure_and_does_not_block_others() -> io::Result<()> {
    let name = path();
    let host = Host::start_at(&name)?;
    let stalled = Client::connect_to(&name, &widget("stalled"))?;
    let key = host.snapshot()[0].key;
    assert!(host.approve(key));
    let payload = "x".repeat(MAX_INPUT);
    assert!((0..100).any(|_| !host.send(key, "go", &payload)));
    let second = Client::connect_to(&name, &widget("second"))?;
    let mut third = Client::connect_to(&name, &widget("third"))?;
    let third_key = host.snapshot().last().unwrap().key;
    assert!(host.approve(third_key));
    assert!(host.send(third_key, "go", "ok"));
    until(|| matches!(third.try_recv(), Ok(Some(ServerMessage::Event { text, .. })) if text == "ok"));
    drop((stalled, second, third));
    until(|| host.snapshot().is_empty());
    Ok(())
}
