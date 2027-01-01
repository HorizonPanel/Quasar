use horizon_widgets::{Button, Client, ServerMessage, Widget};
use std::{env, io};

fn main() -> io::Result<()> {
    let mut widget = Widget {
        id: "example.rust.counter".into(),
        title: "Счётчик Rust".into(),
        icon: "Rs".into(),
        color: Some("#E37B43".into()),
        value: "0 / 100".into(),
        progress: Some(0.0),
        body: "Цель — 100. График показывает последние 32 значения.".into(),
        buttons: [("inc", "+1"), ("dec", "−1"), ("reset", "Сброс"), ("close", "Закрыть")].into_iter().map(|(id, label)| Button { id: id.into(), label: label.into() }).collect(),
        chart: vec![0.0],
        ..Widget::default()
    };
    let args: Vec<_> = env::args().skip(1).collect();
    let mut client = match args.as_slice() {
        [] => Client::connect(&widget)?,
        [flag, path] if flag == "--pipe" && path.starts_with(r"\\.\pipe\") => Client::connect_to(path, &widget)?,
        _ => return Err(io::Error::new(io::ErrorKind::InvalidInput, r"Usage: counter [--pipe \\.\pipe\NAME]")),
    };
    println!("Registered. Allow the widget in Horizon to interact.");
    let mut count = 0_u32;
    loop {
        let action = match client.recv()? {
            ServerMessage::Event { action, .. } => action,
            ServerMessage::Error { code, message } => return Err(io::Error::other(format!("{code}: {message}"))),
            ServerMessage::Registered => return Err(io::Error::new(io::ErrorKind::InvalidData, "Duplicate registration")),
        };
        count = match action.as_str() {
            "inc" => (count + 1).min(100),
            "dec" => count.saturating_sub(1),
            "reset" => 0,
            "close" => return client.unregister(),
            _ => continue,
        };
        widget.value = format!("{count} / 100");
        widget.progress = Some(f64::from(count) / 100.0);
        widget.chart.push(f64::from(count));
        if widget.chart.len() > 32 {
            widget.chart.remove(0);
        }
        client.update(&widget)?;
    }
}
