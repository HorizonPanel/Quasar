use super::*;
use crate::calculator::{
    analysis::{self, Command::*},
    transfer::{self, Plane},
};
use horizon_core::graph::Point;

fn colors(dark: bool) -> [Color; 4] {
    if dark {
        [rgb(0x55dcec), rgb(0xe499ff), rgb(0x46df9d), rgb(0xff985b)]
    } else {
        [rgb(0x007892), rgb(0x9b36bd), rgb(0x007845), rgb(0xc94308)]
    }
}
pub(super) fn controls(ui: &mut Ui, a: &mut Rect, p: &Plane) {
    let t = &ui.st.tools;
    let s = &t.analysis;
    let busy = s.busy();
    let shown = s.cycles && p.model.cycles.is_some();
    let mut row = a.cut_top(34.);
    row.cut_top(4.);
    let buttons = [
        ("Nullclines", Nullclines, s.nullclines),
        ("Separatrices", Separatrices, s.separatrices),
        if busy { ("Cancel", Cancel, true) } else { ("Cycles", Cycles, shown) },
        ("Search area", Region, s.region),
    ];
    for (r, (title, cmd, on)) in row.columns(4, 4.).into_iter().zip(buttons) {
        ui.button(r, None, tr(title), if on { Kind::Primary } else { Kind::Normal }, Act::Math(A::Phase(cmd)));
    }
    let names = &p.model.names;
    let x = usize::from(p.swap);
    if s.region {
        let mut r = a.cut_top(36.);
        r.cut_top(4.);
        ui.button(r.cut_right(74.), None, tr("Apply"), Kind::Normal, Act::Math(A::Phase(Apply)));
        for (i, mut col) in r.columns(2, 3.).into_iter().enumerate() {
            let w = (col.w - 30.) / 2.;
            ui.field(col.cut_left(w), analysis::field(2 * i), "−8", None, 13.);
            ui.center(&names[x ^ i], col.cut_left(30.), 13., 600, ui.c.text);
            ui.field(col, analysis::field(2 * i + 1), "8", None, 13.);
        }
    }
    if s.nullclines || s.separatrices {
        let pal = colors(ui.c.dark);
        let mut r = a.cut_top(23.);
        if s.nullclines {
            for i in 0..2 {
                ui.text(&format!("{}′ = 0", names[x ^ i]), r.cut_left(68.), 12., 600, pal[i])
            }
        }
        if s.separatrices {
            if p.model.branches.is_empty() {
                ui.text(tr("No saddle branches found"), r, 12., 500, ui.c.dim);
            } else {
                let w = r.w * 0.5;
                ui.text(tr("Stable branches"), r.cut_left(w), 12., 600, pal[2]);
                ui.text(tr("Unstable branches"), r, 12., 600, pal[3]);
            }
        }
    }
    if busy {
        ui.text(tr("Searching the phase plane…"), a.cut_top(24.), 13., 500, ui.c.dim)
    } else if let Some(cycles) = p.model.cycles.as_ref().filter(|_| shown) {
        let mut r = a.cut_top(30.);
        if cycles.is_empty() {
            ui.text(tr("No isolated cycle detected"), r, 13., 500, ui.c.dim)
        } else {
            let i = s.cycle % cycles.len();
            if cycles.len() > 1 {
                ui.button(r.cut_right(62.), None, &format!("{}/{} ›", i + 1, cycles.len()), Kind::Normal, Act::Math(A::Phase(NextCycle)));
            }
            let v = &cycles[i];
            let typ = if v.log_multiplier < 0. { "Attracting cycle" } else { "Repelling cycle" };
            let mu = if v.log_multiplier.abs() > 600. { format!("exp({:.2})", v.log_multiplier) } else { format!("{:.3e}", v.log_multiplier.exp()) };
            let text = format!("{}   T ≈ {:.5}   μ ≈ {mu}", tr(typ), v.period);
            ui.text(&text, r, 13., 600, ui.c.text);
            ui.spot(r, &text, 5., Act::Math(A::Phase(NextCycle))).tip = Some(format!("{}   |P(r) − r| ≈ {:.2e}", text, v.residual));
        }
    }
}

pub(super) fn draw(ui: &Ui, area: Rect, view: View, p: &Plane) {
    let s = &ui.st.tools.analysis;
    let colors = colors(ui.c.dark);
    if s.nullclines {
        s.draw_nullclines(p, view, |i, lines| ui.p.segments(area, lines, 1.9, colors[i], LineStyle::ShortDash))
    }
    let curve = |path: &[Point], color: Color, w: f32, style| {
        let plot = Plot::sampled(path.iter().map(|&z| p.axes(z)).collect::<Vec<_>>().into());
        let lines = plot.segments(view, [0.; 27], (0., 0.));
        ui.p.segments(area, &lines, w, color, style);
        ui.p.segments(area, &transfer::arrows(&lines), 1.9, color, LineStyle::Solid);
    };
    if s.separatrices {
        // Homoclinic branches can coincide. Keep both colors visible.
        for stable in [false, true] {
            for b in p.model.branches.iter().filter(|b| b.stable == stable) {
                curve(&b.points, colors[if stable { 2 } else { 3 }], 2.4, if stable { LineStyle::LongDash } else { LineStyle::Solid })
            }
        }
    }
    if let Some(cycles) = p.model.cycles.as_ref().filter(|_| s.cycles) {
        for (i, v) in cycles.iter().enumerate() {
            curve(&v.points, colors[if v.log_multiplier < 0. { 2 } else { 3 }], if s.cycle % cycles.len() == i { 3.5 } else { 1.8 }, LineStyle::Solid)
        }
    }
}
