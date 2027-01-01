//! An import is atomic: reserve every slot and every slider before
//! touching the window's drafts. Numeric coordinates are never reparsed.
use super::*;
use horizon_core::graph::Point;
use worked::{OdeData, OdeTrack};
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum Transfer {
    Time,
    Phase,
    Family,
}
#[derive(Clone)]
pub struct Imported {
    pub source: String,
    pub label: String,
    pub phase: bool,
    pub plane: Option<Plane>,
    pub samples: Option<Arc<[Point]>>,
    pub trail: Option<trail::Trail>,
    pub guard: Option<String>,
    pub limits: Option<Point>,
    pub range: Point,
}
impl Tools {
    pub fn imported(&self, i: usize, src: &str) -> Option<&Imported> {
        self.imports[i].as_ref().filter(|v| v.source == src && !self.paired[i])
    }
    pub fn axes(&self, n: usize) -> [usize; 2] {
        let [a, b] = self.axes;
        if a < n && b < n && a != b {
            [a, b]
        } else {
            [0, 1]
        }
    }
    pub fn cycle_axis(&mut self, axis: usize) {
        let Some(n) = self.solution.as_ref().and_then(|r| r.ode.as_ref()).map(|g| g.names.len()) else { return };
        if n < 2 {
            return;
        }
        let mut pair = self.axes(n);
        pair[axis] = (pair[axis] + 1) % n;
        if pair[axis] == pair[1 - axis] {
            if n == 2 {
                pair[1 - axis] = 1 - pair[axis]
            } else {
                pair[axis] = (pair[axis] + 1) % n
            }
        }
        self.axes = pair;
        self.transfer_error = None;
    }
}
struct Constants {
    used: u32,
    map: BTreeMap<String, char>,
}
impl Constants {
    fn convert(&mut self, src: &str, var: &str, time: &str) -> Option<String> {
        let mut chars = src.chars().peekable();
        let mut out = String::new();
        while let Some(c) = chars.next() {
            if c == 'C' {
                let mut key = String::from("C");
                if chars.peek() == Some(&'_') {
                    key.push(chars.next()?);
                    while chars.peek().is_some_and(char::is_ascii_digit) {
                        key.push(chars.next()?)
                    }
                }
                let ch = if let Some(v) = self.map.get(&key) {
                    *v
                } else {
                    let v = ('a'..='z').find(|v| !"eitxy".contains(*v) && self.used & (1 << (*v as u8 - b'a')) == 0)?;
                    self.used |= 1 << (v as u8 - b'a');
                    self.map.insert(key, v);
                    v
                };
                out.push(ch);
            } else if c.is_ascii_alphabetic() {
                let mut word = c.to_string();
                while chars.peek().is_some_and(char::is_ascii_alphabetic) {
                    word.push(chars.next()?)
                }
                out.push_str(if word == var { time } else { &word });
            } else {
                match c {
                    '·' => out.push('*'),
                    _ => out.push(c),
                }
            }
        }
        Some(out)
    }
}
fn prepare(g: &OdeData, kind: Transfer, pair: [usize; 2], used: u32) -> Option<(Vec<Imported>, Constants)> {
    let phase = kind != Transfer::Time;
    let [u, v] = pair;
    let (a, b) = g.interval;
    let mut constants = Constants { used, map: BTreeMap::new() };
    let mut result = vec![];
    let count = match kind {
        Transfer::Time => g.names.len(),
        Transfer::Phase => 1,
        Transfer::Family => g.tracks.len(),
    };
    for k in 0..count {
        let col = if phase { v } else { k };
        let name = if phase { format!("{} → {}", g.names.get(u)?, g.names.get(v)?) } else { format!("{}({})", g.names.get(col)?, g.variable) };
        let plane = g.phase.as_ref().filter(|_| phase).map(|p| Plane { model: p.clone(), swap: u == 1, duration: (b - a).abs() });
        let mut imported = Imported { trail: None, source: String::new(), plane, phase, label: name.clone(), range: (a, b), samples: None, guard: None, limits: g.bounded.then_some((a, b)) };
        if g.tracks.is_empty() && kind == Transfer::Phase && imported.plane.is_some() {
            imported.source = name;
            imported.samples = Some(Arc::from([]));
            result.push(imported);
            continue;
        }
        let track = g.tracks.get(if phase { k } else { 0 })?;
        if kind == Transfer::Family && !g.initial_labels[k].is_empty() {
            imported.label.push_str(&format!(" · {}", g.initial_labels[k]))
        }
        match track {
            OdeTrack::Samples(path, _) | OdeTrack::Adaptive { path, .. } => {
                let n = path.len().checked_sub(1)?;
                let mut points = Vec::with_capacity(n + 1);
                for (j, row) in path.iter().enumerate() {
                    let time = match track {
                        OdeTrack::Adaptive { times, .. } => *times.get(j)?,
                        _ => a + (b - a) * j as f64 / n as f64,
                    };
                    points.push((if phase { *row.get(u)? } else { time }, *row.get(col)?))
                }
                if phase {
                    let data = match track {
                        OdeTrack::Adaptive { times, cursor, .. } => Some((times.clone(), cursor)),
                        OdeTrack::Samples(_, Some(cursor)) => Some(((0..=n).map(|i| if i == n { b } else { a + (b - a) * i as f64 / n as f64 }).collect(), cursor)),
                        _ => None,
                    };
                    if let Some((times, cursor)) = data {
                        imported.trail = Some(trail::Trail::new(cursor.clone(), [u, v], times, &points))
                    }
                }
                if phase && a > b {
                    points.reverse()
                }
                imported.source = format!("≈ {name}  [{a}, {b}] · {}", points.len());
                imported.samples = Some(points.into());
            }
            OdeTrack::Exact(expr, denom) => {
                let parametric = phase || g.bounded || denom.is_some();
                let time = if parametric { "t" } else { "x" };
                let y = constants.convert(expr.get(col)?, &g.variable, time)?;
                imported.source = if parametric {
                    let x = if phase { constants.convert(expr.get(u)?, &g.variable, time)? } else { "t".into() };
                    format!("({x},{y})")
                } else {
                    format!("y={y}")
                };
                if let Some(d) = denom {
                    imported.guard = Some(constants.convert(d, &g.variable, time)?)
                }
                Plot::parse(&imported.source)?;
            }
        }
        result.push(imported);
    }
    if kind == Transfer::Family && count == 1 {
        let first = result.first()?;
        let &constant = constants.map.values().find(|&&c| first.source.contains(c))?;
        let mut siblings = vec![];
        for offset in ["-1", "+1"] {
            let mut item = first.clone();
            fn shift(src: &str, constant: char, offset: &str) -> String {
                let mut out = String::new();
                let mut word = String::new();
                for c in src.chars().chain([' ']) {
                    if c.is_ascii_alphabetic() {
                        word.push(c);
                        continue;
                    }
                    if word == constant.to_string() {
                        out.push_str(&format!("({constant}{offset})"))
                    } else {
                        out.push_str(&word)
                    }
                    word.clear();
                    out.push(c)
                }
                out.trim_end().to_owned()
            }
            item.source = shift(&item.source, constant, offset);
            item.guard = item.guard.as_deref().map(|d| shift(d, constant, offset));
            item.label.push_str(&format!(" · {constant}{offset}"));
            if item.source == first.source {
                return None;
            }
            Plot::parse(&item.source)?;
            siblings.push(item)
        }
        result.extend(siblings)
    }
    Some((result, constants))
}
pub(crate) fn import(st: &mut State, kind: Transfer) -> Result<(), &'static str> {
    let t = &st.tools;
    let g = t.solution.as_ref().and_then(|r| r.ode.as_ref()).ok_or("No plottable formula")?;
    let free = (0..SLOTS).filter(|&i| [Field::Formula(i), Field::CurveX(i), Field::CurveY(i)].iter().all(|&f| st.draft(f).is_empty())).collect::<Vec<_>>();
    let mut mask = t.running.map_or(0, |(i, _)| 1 << i);
    for (i, imported) in t.imports.iter().enumerate() {
        if imported.as_ref().is_some_and(|v| v.samples.is_some()) {
            continue;
        }
        for src in [st.draft(Field::Formula(i)), st.draft(Field::CurveX(i)), st.draft(Field::CurveY(i))] {
            if let Some(plot) = Plot::parse(src) {
                mask |= plot.params
            } else {
                for c in src.bytes().filter(u8::is_ascii_lowercase) {
                    mask |= 1 << (c - b'a')
                }
            }
        }
    }
    let (batch, constants) = prepare(g, kind, t.axes(g.names.len()), mask).ok_or("No plottable formula")?;
    if batch.is_empty() || batch.len() > free.len() {
        return Err("Not enough empty graph slots");
    }
    let adaptive = matches!(g.tracks.first(), Some(OdeTrack::Adaptive { .. }));
    let vars = st.plot_variables();
    let t = &mut st.tools;
    if free.len() == SLOTS {
        let mut min = (f64::INFINITY, f64::INFINITY);
        let mut max = (f64::NEG_INFINITY, f64::NEG_INFINITY);
        let mut add = |(x, y): Point| {
            min.0 = min.0.min(x);
            min.1 = min.1.min(y);
            max.0 = max.0.max(x);
            max.1 = max.1.max(y)
        };
        for item in &batch {
            if let Some(data) = &item.samples {
                for &p in data.iter() {
                    add(p)
                }
            } else if (item.phase || item.limits.is_some()) && item.guard.is_none() {
                let view = View { size: (512., 512.), center: (0., 0.), span: 1e6 };
                if let Some(plot) = Plot::parse(&item.source) {
                    for [p, _] in plot.segments(view, vars, item.range) {
                        add(view.world(p))
                    }
                }
            }
        }
        let span = ((max.0 - min.0) * 1.3).max((max.1 - min.1) * 2.5);
        if span.is_finite() && span > 0. {
            t.center = ((min.0 + max.0) / 2., (min.1 + max.1) / 2.);
            if adaptive {
                t.analysis.extent = Some((max.0 - min.0, max.1 - min.1));
                t.zoom = 0;
            } else {
                t.analysis.extent = None;
                t.zoom = ((span / 16.).log2().ceil() as i32).clamp(-16, 16);
            }
        }
    }
    t.selected = free[0];
    t.mode = Mode::Graph;
    t.running = None;
    t.transfer_error = None;
    t.eq_index = 0;
    t.phase_notice = None;
    t.gestures = false;
    for i in 0..SLOTS {
        st.drafts.entry(Field::Formula(i)).or_default();
        for end in [true, false] {
            st.drafts.entry(Field::Bound(i, end)).or_insert_with(|| TextBox::new(if end { "2π" } else { "0" }));
        }
    }
    for i in 0..26 {
        st.drafts.entry(Field::Parameter(i)).or_insert_with(|| TextBox::new("1"));
        for end in [true, false] {
            st.drafts.entry(Field::SliderEnd(i, end)).or_insert_with(|| TextBox::new(if end { "10" } else { "-10" }));
        }
    }
    let legend = constants.map.iter().map(|(k, c)| format!("{}={c}", k.replace('_', ""))).collect::<Vec<_>>().join(", ");
    if let Some(&v) = constants.map.values().next() {
        t.parameter = (v as u8 - b'a') as usize
    }
    for (i, mut item) in free.into_iter().zip(batch) {
        if !legend.is_empty() {
            item.label.push_str(&format!(" · {legend}"))
        }
        st.drafts.insert(Field::Formula(i), TextBox::new(&item.source));
        for (end, x) in [(false, item.range.0), (true, item.range.1)] {
            let text = if end && x == std::f64::consts::TAU { "2π".to_owned() } else { x.to_string() };
            st.drafts.insert(Field::Bound(i, end), TextBox::new(&text));
        }
        t.paired[i] = false;
        t.hidden[i] = false;
        t.cache[i].replace(None);
        t.imports[i] = Some(item);
    }
    Ok(())
}

pub fn arrows(lines: &[Segment]) -> Vec<Segment> {
    let mut arrows = vec![];
    let mut distance = 50.;
    let mut prev = None;
    for &[a, b] in lines {
        if prev.is_some_and(|p| p != a) {
            distance = 50.
        }
        prev = Some(b);
        let (x, y) = (b.0 - a.0, b.1 - a.1);
        let length = x.hypot(y);
        distance += length;
        if distance < 65. || length < 1e-8 {
            continue;
        }
        if arrows.iter().any(|line: &Segment| (line[0].0 - b.0).hypot(line[0].1 - b.1) < 35.) {
            continue;
        }
        if arrows.len() >= 200 {
            break;
        }
        distance = 0.;
        let (dx, dy) = (x / length, y / length);
        for sign in [-1., 1.] {
            arrows.push([b, (b.0 - 8. * dx + sign * 4. * dy, b.1 - 8. * dy - sign * 4. * dx)]);
        }
    }
    arrows
}

#[cfg(test)]
mod tests {
    use super::*;
    fn solve(s: &str) -> State {
        let look = horizon_platform::util::SystemLook { dark: true, transparency: true, animations: true, h24: true, language: horizon_core::config::Lang::En };
        let mut st = State::new(Default::default(), look);
        let r = worked::query::solve([s, "", "", "", ""], Domain::Auto, None, Default::default());
        assert!(r.ode.is_some(), "{s} {r:?}");
        st.tools.solution = Some(r);
        st
    }
    #[test]
    fn exact_constants_and_reservation() {
        let mut st = solve("y'-e^x=y");
        st.drafts.insert(Field::Formula(0), TextBox::new("a*x"));
        st.drafts.insert(Field::CurveY(1), TextBox::new("b"));
        import(&mut st, Transfer::Time).unwrap();
        assert_eq!(st.tools.selected, 2);
        assert_eq!(st.draft(Field::Formula(0)), "a*x");
        let s = st.graph_source(2);
        assert_eq!(Plot::parse(&s).unwrap().params, 4, "{s}");
        let mut st = solve("x'=y;y'=-x");
        for i in 0..SLOTS - 1 {
            st.drafts.insert(Field::Formula(i), TextBox::new("x"));
        }
        assert!(import(&mut st, Transfer::Time).is_err());
        assert_eq!(st.draft(Field::Formula(SLOTS - 1)), "");
    }
    #[test]
    fn numerical_grid_and_phase() {
        let mut st = solve("y'=y;y(0)=1;to=1");
        import(&mut st, Transfer::Time).unwrap();
        let data = st.tools.imports[0].as_ref().unwrap().samples.as_ref().unwrap();
        assert!(data.len() > 5);
        assert_eq!(data[0], (0., 1.));
        assert!((data.last().unwrap().1 - std::f64::consts::E).abs() < 1e-6);
        let mut st = solve("x'=y;y'=-x-y/3;x(0)=2;y(0)=0;to=8");
        import(&mut st, Transfer::Family).unwrap();
        let data = st.tools.imports[0].as_ref().unwrap().samples.as_ref().unwrap();
        assert_eq!(data[0], (2., 0.));
        assert!(data[1].1 < 0.);
        assert!(data.last().unwrap().0.abs() < 2.);
        assert_ne!(data[0], st.tools.imports[1].as_ref().unwrap().samples.as_ref().unwrap()[0]);
        let lines = Plot::sampled(data.clone()).segments(st.tools.view(500., 500.), [0.; 27], (0., 0.));
        assert!(!arrows(&lines).is_empty());
        assert!(Session::graph(&st).tools.imports[0].is_some());
    }
    #[test]
    fn resonant_polynomial_transfers_all_derivatives() {
        let mut st = solve("y′′′-y′′=x^2*e^x");
        import(&mut st, Transfer::Time).unwrap();
        for (i, mask) in [7, 6, 4].into_iter().enumerate() {
            let item = st.tools.imports[i].as_ref().unwrap();
            assert!(item.samples.is_none());
            assert_eq!(Plot::parse(&item.source).unwrap().params, mask, "{}", item.source);
        }
    }
    #[test]
    fn lorenz_times_and_xz() {
        let mut st = solve("x'=10*(y-x);y'=x*(28-z)-y;z'=x*y-8*z/3;x(0)=1;y(0)=1;z(0)=1;to=20");
        import(&mut st, Transfer::Time).unwrap();
        st.tools.cycle_axis(1);
        import(&mut st, Transfer::Phase).unwrap();
        let data = st.tools.solution.as_ref().unwrap().ode.as_ref().unwrap();
        let OdeTrack::Adaptive { times, path, .. } = &data.tracks[0] else { panic!("adaptive") };
        for i in 0..4 {
            let points = st.tools.imports[i].as_ref().unwrap().samples.as_ref().unwrap();
            assert_eq!(points.len(), times.len());
            for ((point, &time), row) in points.iter().zip(times).zip(path) {
                assert_eq!(*point, if i == 3 { (row[0], row[2]) } else { (time, row[i]) })
            }
            if i == 3 {
                assert!(points.iter().any(|&(x, z)| x < -12. && z > 25.) && points.iter().any(|&(x, z)| x > 12. && z > 25.));
            }
        }
    }
    #[test]
    fn lorenz_live_pause_resume_and_tail() {
        let mut st = solve("x'=10*(y-x);y'=x*(28-z)-y;z'=x*y-8*z/3;x(0)=1;y(0)=1;z(0)=1;to=20");
        st.tools.cycle_axis(1);
        import(&mut st, Transfer::Phase).unwrap();
        let initial = st.tools.imports[0].as_ref().unwrap().samples.clone().unwrap();
        assert!(!st.tools.trails_running());
        let tick = |tools: &mut Tools| {
            let start = std::time::Instant::now();
            while !tools.poll_solution() {
                assert!(start.elapsed().as_secs() < 5);
                std::thread::sleep(std::time::Duration::from_millis(2))
            }
        };
        let time = |t: &Tools| t.imports[0].as_ref().unwrap().trail.as_ref().unwrap().time();
        st.tools.toggle_trail();
        tick(&mut st.tools);
        let t = time(&st.tools);
        assert!(t > 20.);
        assert!(!Session::graph(&st).tools.trails_running());
        st.tools.toggle_trail();
        let full = st.tools.imports[0].as_ref().unwrap().samples.clone().unwrap();
        assert!(full.starts_with(&initial));
        assert!(!st.tools.poll_solution());
        assert_eq!(time(&st.tools), t);
        st.tools.slide_trail(0, 0.5);
        let item = st.tools.imports[0].as_ref().unwrap();
        assert_eq!(item.trail.as_ref().unwrap().duration(), t * 0.25);
        assert!(item.samples.as_ref().unwrap().len() < full.len());
        st.tools.slide_trail(0, 1.);
        assert_eq!(st.tools.imports[0].as_ref().unwrap().samples.as_ref().unwrap(), &full);
        st.tools.toggle_trail();
        tick(&mut st.tools);
        assert!(time(&st.tools) > t);
        assert!(st.tools.imports[0].as_ref().unwrap().samples.as_ref().unwrap().starts_with(&full));
        st.tools.imports[0] = None;
        assert!(!st.tools.trails_running());
    }
    #[test]
    fn refined_duffing_grid_reaches_both_time_plots() {
        for initial in ["0.1", "0.1001"] {
            let mut st = solve(&format!("y''+0.2*y'-y+y^3=0.3*cos(1.2*x);y(0)={initial};y'(0)=0;to=40"));
            import(&mut st, Transfer::Time).unwrap();
            let ode = st.tools.solution.as_ref().unwrap().ode.as_ref().unwrap();
            let OdeTrack::Samples(path, _) = &ode.tracks[0] else { panic!("missing trajectory") };
            for i in 0..2 {
                let data = st.tools.imports[i].as_ref().unwrap().samples.as_ref().unwrap();
                assert_eq!(data.len(), path.len());
                assert_eq!(data.last(), Some(&(40., path.last().unwrap()[i])));
                assert!(data.iter().zip(path).all(|(point, row)| point.1 == row[i]));
            }
        }
    }
    #[test]
    fn backward_phase_follows_increasing_time_with_swapped_axes() {
        let mut st = solve("x'=y;y'=-x;x(1)=2;y(1)=0;to=0;method=rk4");
        st.tools.cycle_axis(0);
        import(&mut st, Transfer::Phase).unwrap();
        let data = st.tools.imports[0].as_ref().unwrap().samples.as_ref().unwrap();
        assert!(data.len() > 5);
        assert_eq!(data.last(), Some(&(0., 2.)));
        for (i, &(y, x)) in data.iter().enumerate() {
            let angle = 1. - i as f64 / (data.len() - 1) as f64;
            assert!((x - 2. * angle.cos()).abs() < 1e-6);
            assert!((y - 2. * angle.sin()).abs() < 1e-6);
        }
    }

    #[test]
    fn phase_search_in_display_coordinates() {
        use analysis::Command::*;
        let mut st = solve("x'=x-12;y'=-2*y");
        st.tools.cycle_axis(0);
        import(&mut st, Transfer::Phase).unwrap();
        let other = Session::graph(&st);
        st.phase_command(Region);
        st.drafts.insert(analysis::field(0), TextBox::new("10"));
        st.phase_command(Apply);
        assert!(st.tools.phase_notice.is_some() && !st.tools.analysis.busy());
        for (i, s) in ["-3", "3", "9", "3*5"].into_iter().enumerate() {
            st.drafts.insert(analysis::field(i), TextBox::new(s));
        }
        st.phase_command(Apply);
        let start = std::time::Instant::now();
        while st.tools.analysis.busy() {
            st.tools.poll_solution();
            assert!(start.elapsed().as_secs() < 6);
            std::thread::sleep(std::time::Duration::from_millis(2))
        }
        let p = st.active_plane().unwrap();
        assert_eq!(analysis::display_bounds(p), [-3., 3., 9., 15.]);
        assert_eq!(p.model.roots.len(), 1);
        assert_eq!(st.tools.center, (0., 12.));
        assert!(other.tools.imports[0].as_ref().unwrap().plane.as_ref().unwrap().model.roots.is_empty());
        let v = st.tools.view(600., 200.);
        let mut count = 0;
        st.tools.analysis.draw_nullclines(p, v, |i, lines| {
            count += 1;
            assert!(!lines.is_empty());
            for &z in lines.iter().flatten() {
                let (x, y) = v.world(z);
                assert!(if i == 0 { x.abs() < 1e-8 } else { (y - 12.).abs() < 1e-8 });
            }
        });
        assert_eq!(count, 2);
        st.phase_command(Cycles);
        st.phase_command(Cancel);
        assert!(!st.tools.analysis.busy());
    }
    #[test]
    fn click_uses_display_axes_and_never_overwrites() {
        let mut st = solve("x'=y;y'=-x");
        st.tools.cycle_axis(0);
        import(&mut st, Transfer::Phase).unwrap();
        let original = st.draft(Field::Formula(0)).to_string();
        st.phase_click((0., 0.), 0.01);
        assert_eq!(st.tools.selected, 0);
        assert_eq!(st.active_plane().unwrap().velocity((2., 0.)), Some((0., 2.)));
        st.phase_click((2., 0.), 0.01);
        let sample = st.tools.imports[1].as_ref().unwrap().samples.as_ref().unwrap();
        assert_eq!(sample[0], (2., 0.));
        assert!(sample[1].1 > 0.);
        for k in 2..SLOTS {
            st.drafts.insert(Field::Formula(k), TextBox::new("x"));
        }
        st.phase_click((0., 1.), 0.01);
        assert!(st.tools.phase_notice.is_some());
        assert_eq!(st.draft(Field::Formula(0)), original);
        assert!(Session::graph(&st).tools.imports[1].as_ref().unwrap().plane.is_some());
    }
    #[test]
    fn harmonic_axes_and_domains() {
        let mut st = solve("y''+y=0;y(0)=1;y'(0)=0");
        st.tools.cycle_axis(0);
        import(&mut st, Transfer::Family).unwrap();
        assert_eq!(st.draft(Field::Formula(0)), "(-sin(t),cos(t))");
        assert!(st.tools.imports[2].is_some());
        let mut st = solve("x'=y;y'=-x");
        import(&mut st, Transfer::Family).unwrap();
        assert!(st.tools.imports[2].is_some());
        let mut st = solve("y'=1+y^2;y(0)=0");
        import(&mut st, Transfer::Time).unwrap();
        let guard = st.tools.imports[0].as_ref().unwrap().guard.as_ref().unwrap();
        assert!(Plot::branch(guard, 0., (-5., 5.), [0.; 27]).unwrap().1 < std::f64::consts::FRAC_PI_2);
        assert!(Plot::branch(guard, 0., (4., 7.), [0.; 27]).is_none());
    }
}

#[derive(Clone)]
pub struct Plane {
    pub model: Arc<worked::Phase>,
    pub swap: bool,
    pub duration: f64,
}
impl Plane {
    pub fn axes(&self, z: Point) -> Point {
        if self.swap {
            (z.1, z.0)
        } else {
            z
        }
    }
    pub fn velocity(&self, z: Point) -> Option<Point> {
        self.model.velocity(self.axes(z)).map(|v| self.axes(v))
    }
}
impl State {
    pub fn active_plane(&self) -> Option<&Plane> {
        let i = self.tools.selected;
        if self.tools.hidden[i] || self.tools.mode != Mode::Graph {
            return None;
        }
        self.tools.imported(i, &self.graph_source(i))?.plane.as_ref()
    }
    pub fn phase_click(&mut self, point: Point, scale: f64) {
        let Some(plane) = self.active_plane().cloned() else { return };
        self.tools.phase_notice = None;
        if !self.tools.no_roots {
            if let Some(i) = plane.model.roots.iter().position(|e| {
                let z = plane.axes(e.point);
                (point.0 - z.0).hypot(point.1 - z.1) <= scale * 7.
            }) {
                self.tools.eq_index = i;
                return;
            }
        }
        let Some(i) = (0..SLOTS).find(|&i| [Field::Formula(i), Field::CurveX(i), Field::CurveY(i)].iter().all(|&f| self.draft(f).is_empty())) else {
            self.tools.phase_notice = Some("Not enough empty graph slots");
            return;
        };
        let duration = if self.tools.imports[self.tools.selected].as_ref().is_some_and(|p| p.samples.is_none()) {
            self.plot_range(self.tools.selected).map_or(plane.duration, |(a, b)| b - a)
        } else {
            plane.duration
        };
        let Some((path, times, cursor)) = plane.model.preview(plane.axes(point), duration) else {
            self.tools.phase_notice = Some("No trajectory at this point");
            return;
        };
        let reached = cursor.time();
        if reached + 1e-9 < duration {
            self.tools.phase_notice = Some("Trajectory stopped early")
        }
        let samples = path.into_iter().map(|z| plane.axes(z)).collect::<Vec<_>>();
        let names = &plane.model.names;
        let j = usize::from(plane.swap);
        let source = format!("≈ ({}₀, {}₀) = ({:.4}, {:.4})", names[j], names[1 - j], point.0, point.1);
        let label = format!("{} → {} · {}", names[j], names[1 - j], samples.len());
        let data = Imported {
            trail: Some(trail::Trail::new(cursor, [j, 1 - j], times, &samples)),
            source: source.clone(),
            phase: true,
            plane: Some(Plane { duration, ..plane }),
            label,
            samples: Some(samples.into()),
            guard: None,
            limits: None,
            range: (0., reached),
        };
        self.drafts.insert(Field::Formula(i), TextBox::new(&source));
        self.tools.cache[i].replace(None);
        self.tools.imports[i] = Some(data);
        self.tools.selected = i;
        self.tools.paired[i] = false;
        self.tools.hidden[i] = false;
    }
}
