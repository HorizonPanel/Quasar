use crate::state::*;
use crate::ui::*;
use horizon_core::{i18n::tr, rect, Rect};
pub mod calculator;
pub mod topic {
    pub const VIEW: u32 = 1;
    pub const EDIT: u32 = 2;
}
pub fn calculator_panel(ui: &mut Ui, mut a: Rect) {
    if calculator::modes(ui, &mut a) {
        return;
    }
    let (calc, c) = (&ui.st.calculator, ui.c);
    let mut header = a.cut_top(28.0);
    let result = calc.result();
    if let Some(value) = &result {
        ui.icon_button(header.cut_right(30.0), g::COPY, tr("Copy"), Act::Copy(value.clone())).tip = Some(tr("Copy").into());
    }
    ui.text(tr("Basic"), header, 14.0, 500, c.dim);
    let mut expression = calc.expression.as_str();
    while !expression.is_empty() && ui.p.measure(expression, 15.0, 400) > a.w - 20.0 {
        expression = &expression[expression.chars().next().unwrap().len_utf8()..];
    }
    let line = a.cut_top(26.0);
    if expression.len() < calc.expression.len() {
        ui.text("…", line, 15.0, 400, c.dim);
    }
    ui.right(expression, line, 15.0, 400, c.dim);
    let display = a.cut_top(44.0);
    let answer = match result.as_deref() {
        Some(value) => value,
        None if calc.submitted => tr("Invalid expression"),
        None if expression.is_empty() => "0",
        None => "",
    };
    let size = (31.0 * display.w / ui.p.measure(answer, 31.0, 600).max(1.0)).clamp(14.0, 31.0);
    ui.right(answer, display, size, 600, c.text);
    a.cut_top(10.0);
    let (w, h) = ((a.w + 6.0) / 4.0, (a.h + 6.0) / 6.0);
    for (row, keys) in ["C()⌫", "%^÷×", "789−", "456+", "123=", "0."].iter().enumerate() {
        for (col, key) in keys.chars().enumerate() {
            let wide = row == 5 && col == 0;
            let x = if row == 5 && col == 1 { 2 } else { col };
            let r = rect(a.x + x as f32 * w, a.y + row as f32 * h, if wide { 2.0 * w } else { w } - 6.0, if key == '=' { 2.0 * h } else { h } - 6.0);
            let (bg, fg) = match key {
                '=' => (c.accent, c.on_accent),
                '0'..='9' | '.' => (c.card, c.text),
                _ => (c.track, c.accent),
            };
            ui.p.fill(r, 12.0, bg);
            let text = key.to_string();
            ui.center(&text, r, 19.0, 600, fg);
            let (label, action) = match key {
                'C' => (tr("Clear calculation"), 'C'),
                '⌫' => (tr("Delete last character"), '\x08'),
                '−' => ("−", '-'),
                _ => (text.as_str(), key),
            };
            ui.spot(r, label, 12.0, Act::Calculate(action));
        }
    }
}
