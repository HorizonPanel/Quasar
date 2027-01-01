//! The widget has its own request history. Never publish desktop editor text.
use super::*;
use horizon_widgets::{Button, Client, ServerMessage, Widget};

fn limit(text: &str, n: usize, multiline: bool) -> String {
    let mut chars = text.chars().map(|c| match c {
        '\n' if multiline => c,
        '\u{202a}'..='\u{202e}' | '\u{2066}'..='\u{2069}' => ' ',
        _ if c.is_control() => ' ',
        _ => c,
    });
    let mut s = chars.by_ref().take(n).collect::<String>();
    if chars.next().is_some() {
        s.pop();
        s.push('…')
    }
    s
}
fn card(answer: Option<&Answer>) -> Widget {
    let (value, body) = if let Some(a) = answer {
        let title = limit(&a.value, 80, false);
        let text = if title == a.value { format!("{}\n\n{}", a.query, a.text) } else { format!("{}\n{}\n\n{}", a.query, a.value, a.text) };
        (title, limit(&text, 4096, true))
    } else {
        ("Решатель".into(), "Введите выражение или уравнение.\nНапример, x^2=9 или lim(sin(x)/x,x,0).".into())
    };
    Widget {
        id: "horizon.solver".into(),
        title: "Quasar".into(),
        icon: "∑".into(),
        value,
        body,
        color: Some("#6399EF".into()),
        input: Some("Задача, например x^2=9".into()),
        buttons: [("solve", "Решить"), ("open", "Открыть приложение")].map(|(id, label)| Button { id: id.into(), label: label.into() }).into(),
        ..Default::default()
    }
}
pub fn run(pipe: &str, stop: Arc<AtomicBool>, tx: mpsc::SyncSender<Notice>) {
    let mut delay = 250;
    while !stop.load(Ordering::Relaxed) {
        let connected = Client::connect_to(pipe, &card(None));
        if connected.as_ref().is_err_and(|e| e.kind() == io::ErrorKind::InvalidData) {
            let _ = tx.try_send(Notice::Connection("Виджет отключён до следующего запуска"));
            return;
        }
        if let Ok(mut client) = connected {
            delay = 250;
            let _ = tx.try_send(Notice::Connection("Виджет подключён · доступ подтверждается в Horizon"));
            let mut last = None;
            loop {
                if stop.load(Ordering::Relaxed) {
                    let _ = client.unregister();
                    return;
                }
                match client.try_recv() {
                    Ok(Some(ServerMessage::Error { .. })) => {
                        let _ = tx.try_send(Notice::Connection("Виджет отключён до следующего запуска"));
                        return;
                    }
                    Ok(None) => thread::sleep(Duration::from_millis(40)),
                    Ok(Some(ServerMessage::Event { action, text })) => match action.as_str() {
                        "solve" => {
                            let answer = Arc::new(solve(&text, Domain::Auto, stop.clone()));
                            if !stop.load(Ordering::Relaxed) && client.update(&card(Some(&answer))).is_err() {
                                break;
                            }
                            last = Some(answer);
                        }
                        "open" => {
                            let _ = tx.try_send(Notice::Open(last.clone()));
                        }
                        _ => {}
                    },
                    _ => break,
                }
            }
        }
        let _ = tx.try_send(Notice::Connection("Автономный режим · ожидаем Horizon"));
        for _ in 0..delay / 50 {
            if stop.load(Ordering::Relaxed) {
                return;
            }
            thread::sleep(Duration::from_millis(50))
        }
        delay = (delay * 2).min(5000);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use horizon_widgets::host::Host;
    #[test]
    fn bounded_unicode() {
        let a = Answer::error("a\u{202e}\n", &"🙃".repeat(5000));
        let w = card(Some(&a));
        w.validate().unwrap();
        assert_eq!(w.value.chars().count(), 80);
        assert_eq!(w.body.chars().count(), 4096);
    }
    fn wait<T>(mut f: impl FnMut() -> Option<T>) -> T {
        let start = std::time::Instant::now();
        loop {
            if let Some(v) = f() {
                return v;
            }
            assert!(start.elapsed() < Duration::from_secs(12));
            thread::sleep(Duration::from_millis(25))
        }
    }
    #[test]
    fn rejection_ends_session() {
        let pipe = format!(r"\\.\pipe\Horizon.Solver.Reject.{}", std::process::id());
        let addr = pipe.clone();
        let host = Host::start_at(&pipe).unwrap();
        let (tx, _rx) = mpsc::sync_channel(8);
        let stop = Arc::new(AtomicBool::new(false));
        let flag = stop.clone();
        let task = worker("denied", move || run(&addr, flag, tx)).unwrap();
        let entry = wait(|| host.snapshot().into_iter().next());
        assert!(host.reject(entry.key));
        wait(|| task.is_finished().then_some(()));
        assert!(host.snapshot().is_empty());
        task.join().unwrap()
    }
    #[test]
    fn consent_solve_open_reconnect_shutdown() {
        let pipe = format!(r"\\.\pipe\Horizon.Solver.Test.{}", std::process::id());
        let addr = pipe.clone();
        let (tx, rx) = mpsc::sync_channel(8);
        let stop = Arc::new(AtomicBool::new(false));
        let flag = stop.clone();
        let thread = worker("test widget", move || run(&addr, flag, tx)).unwrap();
        for n in 0..2 {
            let host = Host::start_at(&pipe).unwrap();
            let entry = wait(|| host.snapshot().into_iter().next());
            assert!(!host.send(entry.key, "solve", "1+1"));
            assert!(host.approve(entry.key));
            assert!(host.send(entry.key, "solve", "sum(i^2,i,1,10)"));
            let report = wait(|| host.snapshot().into_iter().find(|e| e.widget.value == "385"));
            assert!(report.widget.body.contains("1."));
            assert!(host.send(entry.key, "open", ""));
            let answer = wait(|| match rx.try_recv() {
                Ok(Notice::Open(a)) => a,
                _ => None,
            });
            assert_eq!(answer.value, "385");
            if n == 1 {
                stop.store(true, Ordering::Relaxed);
                wait(|| host.snapshot().is_empty().then_some(()));
            }
        }
        thread.join().unwrap()
    }
}
