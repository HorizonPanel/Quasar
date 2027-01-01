//! Dormand–Prince 5(4) for real initial-value problems.
use super::*;

const ATOL: f64 = 1e-13;
const RTOL: f64 = 1e-11;
const MAX_ATTEMPTS: usize = 32768;
const MAX_STEPS: usize = 24576;

// Rows of the explicit tableau. The final row is the fifth-order solution.
const STAGES: [(f64, &[f64]); 7] = [
    (0., &[]),
    (1. / 5., &[1. / 5.]),
    (3. / 10., &[3. / 40., 9. / 40.]),
    (4. / 5., &[44. / 45., -56. / 15., 32. / 9.]),
    (8. / 9., &[19372. / 6561., -25360. / 2187., 64448. / 6561., -212. / 729.]),
    (1., &[9017. / 3168., -355. / 33., 46732. / 5247., 49. / 176., -5103. / 18656.]),
    (1., &[35. / 384., 0., 500. / 1113., 125. / 192., -2187. / 6784., 11. / 84.]),
];
const LOW: [f64; 7] = [5179. / 57600., 0., 7571. / 16695., 393. / 640., -92097. / 339200., 187. / 2100., 1. / 40.];

fn trial(flow: &Flow, t: f64, end: f64, y: &[f64]) -> Option<(Vector, f64)> {
    let h = end - t;
    let mut k = [[0.; 8]; 7];
    let mut state = y.to_vec();
    for (j, (c, row)) in STAGES.iter().enumerate() {
        let time = if *c == 1. { end } else { t + c * h };
        for (i, u) in state.iter_mut().enumerate() {
            *u = finite(y[i] + h * row.iter().enumerate().map(|(r, b)| b * k[r][i]).sum::<f64>())?;
        }
        for (i, f) in flow.field.iter().enumerate() {
            k[j][i] = f.eval(time, &state)?
        }
    }
    let mut error = 0_f64;
    for (i, &u) in state.iter().enumerate() {
        let difference = h * LOW.iter().enumerate().map(|(j, b)| (STAGES[6].1.get(j).copied().unwrap_or_default() - b) * k[j][i]).sum::<f64>();
        let scale = ATOL + RTOL * y[i].abs().max(u.abs());
        error = error.max(finite(difference / scale)?.abs());
    }
    Some((state, error))
}

pub(super) fn solve(flow: &Flow, jets: &[Jet], lines: &mut Vec<Line>) -> Option<Solution> {
    integrate(flow, jets, lines, MAX_ATTEMPTS)
}
fn integrate(flow: &Flow, jets: &[Jet], lines: &mut Vec<Line>, budget: usize) -> Option<Solution> {
    if !flow.free.is_empty() || flow.init.len() > 8 || stopped() {
        return None;
    }
    let span = finite(flow.b - flow.a)?;
    let dir = span.signum();
    let mut t = flow.a;
    let mut times = vec![t];
    let mut path = vec![flow.init.clone()];
    let mut h = span / 128.;
    let mut rejected = 0;
    let mut worst = 0_f64;
    let mut samples = vec![0];
    let mut checkpoint = 1;
    for _ in 0..budget {
        if stopped() || path.len() > MAX_STEPS {
            return None;
        }
        // Retain dyadic checkpoints to sample the report at exact times,
        // to limit growth on flat regions and to avoid jumping over poles.
        let goal = if checkpoint == 128 { flow.b } else { flow.a + span * (checkpoint as f64 / 128.) };
        let end = if (t + h - goal) * dir >= 0. { goal } else { t + h };
        if (end - t) * dir <= 0. || (end - t).abs() < 8. * f64::EPSILON * t.abs().max(end.abs()) && end != goal {
            return None;
        }
        let result = trial(flow, t, end, path.last()?);
        let err = result.as_ref().map_or(f64::INFINITY, |v| v.1);
        let factor = (0.9 * err.powf(-0.2)).clamp(0.1, 5.);
        let next = (end - t) * factor;
        if err > 1. {
            rejected += 1;
            h = next;
            continue;
        }
        worst = worst.max(err);
        t = end;
        times.push(t);
        path.push(result?.0);
        h = next;
        if t == goal {
            if checkpoint % 32 == 0 {
                samples.push(times.len() - 1)
            }
            checkpoint += 1;
            if t == flow.b {
                break;
            }
        }
    }
    if t != flow.b || samples.len() != 5 || stopped() {
        return None;
    }
    lines.push(("Dormand–Prince embedded pair", format!("RK 5(4), atol={}, rtol={}", fmt(ATOL), fmt(RTOL))));
    lines.push(("Control local error at each step", "E=max |Y_5-Y_4|/(atol+rtol·max(|Y|,|Y_5|)), E≤1".into()));
    lines.push(("Accepted and rejected steps", format!("N={}, R={rejected}, max E≈{}", times.len() - 1, fmt(worst))));
    lines.push(("Local error control does not bound global error", format!("t∈[{}, {}]", fmt(flow.a.min(flow.b)), fmt(flow.b.max(flow.a)))));
    for i in samples {
        lines.push(("Sample the numerical trajectory", format!("Y({})≈({})", fmt(times[i]), vector(&path[i]))))
    }
    let last = path.last()?;
    let answer = jets.iter().enumerate().map(|(i, &jet)| format!("{}({})≈{}", label(jet), fmt(t), fmt(last[i]))).collect::<Vec<_>>().join(", ");
    let cursor = Continuation::new(flow, last, h);
    Some(Solution { answer, track: Some(OdeTrack::Adaptive { times, path, cursor }) })
}
#[test]
fn insufficient_work_never_publishes_a_prefix() {
    let flow = Flow { field: vec![Expr::State(0)], a: 0., b: 1., init: vec![1.], right: vec![], free: vec![], method: "dp54".into() };
    assert!(integrate(&flow, &[('y', 0)], &mut vec![], 3).is_none());
}

// Only the terminal full state is needed after a projection is made.
// A worker advances a private copy and publishes complete accepted chunks.
#[derive(Clone, Debug)]
pub struct Continuation {
    flow: Arc<Flow>,
    time: f64,
    y: Vector,
    h: f64,
    cap: f64,
}
impl Continuation {
    pub(super) fn new(flow: &Flow, y: &[f64], h: f64) -> Self {
        Self { flow: Arc::new(flow.clone()), time: flow.b, y: y.to_owned(), h, cap: ((flow.b - flow.a).abs() / 128.).min(0.25) }
    }
    pub fn time(&self) -> f64 {
        self.time
    }
    pub fn state(&self) -> &[f64] {
        &self.y
    }
    pub fn advance(&mut self, axes: [usize; 2], cancel: &AtomicBool) -> Option<Vec<(f64, (f64, f64))>> {
        let mut points = Vec::new();
        let start = Instant::now();
        for _ in 0..192 {
            if cancel.load(Ordering::Relaxed) {
                return None;
            }
            if !points.is_empty() && (points.len() >= 64 || start.elapsed() >= Duration::from_millis(6)) {
                break;
            }
            let h = self.h.clamp(-self.cap, self.cap);
            let end = self.time + h;
            if !end.is_finite() || end == self.time || h.abs() < 8. * f64::EPSILON * self.time.abs() {
                return None;
            }
            let result = trial(&self.flow, self.time, end, &self.y);
            let err = result.as_ref().map_or(f64::INFINITY, |r| r.1);
            self.h = h * (0.9 * err.powf(-0.2)).clamp(0.1, 5.);
            if err > 1. {
                continue;
            }
            self.y = result?.0;
            self.time = end;
            points.push((end, (*self.y.get(axes[0])?, *self.y.get(axes[1])?)));
        }
        (!points.is_empty()).then_some(points)
    }
}
