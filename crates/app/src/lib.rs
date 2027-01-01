mod app;
mod calculator;
mod input;
mod state;
mod ui;
mod views;

mod gui;
mod manifest;
#[cfg(feature = "horizon")]
mod provider;

use horizon_core::{
    config::Lang,
    i18n::{set_language, tr},
    solver::worked::{query, Domain, Status},
};
#[cfg(feature = "horizon")]
use std::time::Duration;
use std::{
    io::{self, Write},
    sync::{
        atomic::{AtomicBool, Ordering},
        mpsc, Arc,
    },
    thread,
};

struct Answer {
    query: String,
    value: String,
    text: String,
    tex: String,
    invalid: bool,
    approximate: bool,
}
impl Answer {
    fn error(source: &str, message: &str) -> Self {
        Self { query: source.into(), value: message.into(), text: message.into(), tex: String::new(), invalid: true, approximate: false }
    }
}
fn solve(source: &str, domain: Domain, stop: Arc<AtomicBool>) -> Answer {
    let source = source.trim();
    if source.is_empty() {
        return Answer::error(source, "Введите задачу");
    }
    if source.chars().count() > 4096 || source.contains('\0') {
        return Answer::error("", "Проверьте ввод. Допускается до 4096 символов");
    }
    std::panic::catch_unwind(|| {
        let r = query::solve([source, "", "", "-10", "10"], domain, None, stop);
        let value = if matches!(r.status, Status::Unknown | Status::Invalid) || r.value.is_empty() { tr(r.answer).into() } else { r.value.clone() };
        let mut text = String::new();
        for (i, s) in r.steps.iter().flat_map(|s| std::iter::once(s).chain(s.children.iter())).enumerate() {
            text.push_str(&format!("{}. {}\n{}\n\n", i + 1, tr(s.rule), s.formula().plain()));
        }
        text.push_str(&format!("{}\n{}", tr(r.answer), r.value));
        Answer { query: source.into(), value, text, tex: r.copy(true), invalid: r.status == Status::Invalid, approximate: r.approximate }
    })
    .unwrap_or_else(|_| Answer::error(source, "Не удалось обработать задачу"))
}
fn worker<T: Send + 'static>(name: &str, f: impl FnOnce() -> T + Send + 'static) -> io::Result<thread::JoinHandle<T>> {
    thread::Builder::new().name(name.into()).stack_size(8 * 1024 * 1024).spawn(f)
}
enum Notice {
    #[cfg_attr(not(feature = "horizon"), allow(dead_code))]
    Open(Option<Arc<Answer>>),
    Connection(&'static str),
}

static QUIT: AtomicBool = AtomicBool::new(false);
unsafe extern "system" fn ctrl(event: u32) -> windows::core::BOOL {
    use windows::Win32::System::Console::*;
    if matches!(event, CTRL_C_EVENT | CTRL_BREAK_EVENT) {
        QUIT.store(true, Ordering::Relaxed);
        true.into()
    } else {
        false.into()
    }
}
fn standalone() -> io::Result<()> {
    let (tx, rx) = mpsc::sync_channel(1);
    let _ = tx.send(Notice::Connection("Автономный режим"));
    gui::run(rx, None).map_err(io::Error::other)
}

#[cfg(feature = "horizon")]
fn start(pipe: String, hidden: bool) -> io::Result<()> {
    let stop = Arc::new(AtomicBool::new(false));
    let token = stop.clone();
    let (tx, rx) = mpsc::sync_channel(8);
    let task = worker("widgets", move || provider::run(&pipe, token, tx))?;
    let result = (|| {
        let initial = if hidden {
            loop {
                if QUIT.load(Ordering::Relaxed) {
                    return Ok(());
                }
                match rx.recv_timeout(Duration::from_millis(100)) {
                    Ok(Notice::Open(answer)) => break answer,
                    Err(mpsc::RecvTimeoutError::Disconnected) => return Ok(()),
                    _ => {}
                }
            }
        } else {
            None
        };
        gui::run(rx, initial).map_err(io::Error::other)
    })();
    stop.store(true, Ordering::Relaxed);
    // Opening a pipe and waiting for approval can block inside the SDK.
    // Never hold the window open indefinitely on an unavailable host.
    for _ in 0..50 {
        if task.is_finished() {
            let _ = task.join();
            break;
        }
        thread::sleep(Duration::from_millis(10))
    }
    result
}
fn entry() -> io::Result<()> {
    set_language(Lang::Ru);
    if std::env::args_os().skip(1).eq(["--version"]) {
        return writeln!(io::stdout(), "Quasar {}", env!("CARGO_PKG_VERSION"));
    }
    let mut args = std::env::args().skip(1);
    let mut registration = None;
    let mut exe = None;
    let mut pipe = None;
    let mut connect = false;
    let mut hidden = false;
    let mut source = None;
    let mut json = false;
    let bad = || {
        io::Error::new(io::ErrorKind::InvalidInput, "quasar [--horizon | --widget-only] [--pipe PATH] | --solve QUERY [--json] | --register-horizon [--exe PATH] | --unregister-horizon | --version")
    };
    while let Some(key) = args.next() {
        match key.as_str() {
            "--register-horizon" | "--unregister-horizon" if registration.is_none() => registration = Some(key == "--register-horizon"),
            "--exe" if exe.is_none() => exe = Some(args.next().ok_or_else(bad)?),
            "--horizon" => connect = true,
            "--widget-only" => hidden = true,
            "--pipe" => pipe = Some(args.next().ok_or_else(bad)?),
            "--solve" => source = Some(args.next().ok_or_else(bad)?),
            "--json" => json = true,
            "--help" | "-h" => return writeln!(io::stdout(), "{}", bad()),
            _ => return Err(bad()),
        }
    }
    if let Some(register) = registration {
        if hidden || connect || pipe.is_some() || source.is_some() || json || (!register && exe.is_some()) {
            return Err(bad());
        }
        let path = if register {
            #[cfg(feature = "horizon")]
            {
                manifest::register(exe)?
            }
            #[cfg(not(feature = "horizon"))]
            {
                return Err(io::Error::new(io::ErrorKind::Unsupported, "Quasar built without Horizon support"));
            }
        } else {
            manifest::unregister()?
        };
        return writeln!(io::stdout(), "{}", path.display());
    }
    if exe.is_some() {
        return Err(bad());
    }
    if let Some(q) = source {
        if hidden || connect || pipe.is_some() {
            return Err(bad());
        }
        let a = worker("cli", move || solve(&q, Domain::Auto, Default::default()))?.join().map_err(|_| io::Error::other("Solver failed"))?;
        if json {
            writeln!(io::stdout(), "{}", serde_json::json!({"query":a.query,"value":a.value,"steps":a.text,"tex":a.tex,"approximate":a.approximate,"invalid":a.invalid}))?;
        } else {
            writeln!(io::stdout(), "{}", a.text)?
        }
        if a.invalid {
            std::process::exit(2)
        }
        return Ok(());
    }
    if json || (connect && hidden) || (pipe.is_some() && !connect && !hidden) {
        return Err(bad());
    }
    if !connect && !hidden {
        return standalone();
    }
    #[cfg(feature = "horizon")]
    {
        let pipe = pipe.unwrap_or_else(|| horizon_widgets::PIPE.to_string());
        if !pipe.starts_with(r"\\.\pipe\") || pipe.contains('\0') {
            return Err(bad());
        }
        start(pipe, hidden)
    }
    #[cfg(not(feature = "horizon"))]
    Err(io::Error::new(io::ErrorKind::Unsupported, "Quasar built without Horizon support"))
}
pub fn launch() {
    if std::env::args_os().len() > 1 {
        use windows::Win32::System::Console::*;
        unsafe {
            let _ = AttachConsole(ATTACH_PARENT_PROCESS);
            let _ = SetConsoleCtrlHandler(Some(ctrl), true);
        }
    }
    if let Err(e) = entry() {
        if std::env::args_os().len() == 1 {
            use windows::{
                core::{w, HSTRING},
                Win32::UI::WindowsAndMessaging::*,
            };
            unsafe {
                MessageBoxW(None, &HSTRING::from(e.to_string()), w!("Quasar"), MB_ICONERROR);
            }
        } else {
            let _ = writeln!(io::stderr(), "{e}");
        }
        std::process::exit(1)
    }
}
