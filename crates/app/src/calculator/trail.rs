//! Bounded phase history. The integration cursor is independent of the visible tail.
use super::*;
use horizon_core::graph::Point;
use std::collections::VecDeque;
use worked::Continuation;

type Node = (f64, Point);
const LIMIT: usize = 32768;
struct Worker {
    cancel: Arc<AtomicBool>,
    rx: mpsc::Receiver<(Continuation, Vec<Node>)>,
}
impl Drop for Worker {
    fn drop(&mut self) {
        self.cancel.store(true, Ordering::Relaxed)
    }
}
pub struct Trail {
    cursor: Continuation,
    axes: [usize; 2],
    history: VecDeque<Node>,
    backwards: bool,
    duration: Option<f64>,
    worker: Option<Worker>,
    pub failed: bool,
}
impl Clone for Trail {
    fn clone(&self) -> Self {
        Self { cursor: self.cursor.clone(), axes: self.axes, history: self.history.clone(), backwards: self.backwards, duration: self.duration, worker: None, failed: self.failed }
    }
}
impl Trail {
    pub fn new(cursor: Continuation, axes: [usize; 2], times: Vec<f64>, points: &[Point]) -> Self {
        let backwards = times[0] > cursor.time();
        Self { cursor, axes, history: times.into_iter().zip(points.iter().copied()).collect(), backwards, duration: None, worker: None, failed: false }
    }
    pub fn running(&self) -> bool {
        self.worker.is_some()
    }
    pub fn time(&self) -> f64 {
        self.cursor.time()
    }
    fn span(&self) -> f64 {
        (self.time() - self.history[0].0).abs()
    }
    pub fn duration(&self) -> f64 {
        self.duration.unwrap_or_else(|| self.span()).min(self.span())
    }
    pub fn fraction(&self) -> f32 {
        (self.duration() / self.span()).sqrt() as f32
    }
    fn visible(&self) -> Arc<[Point]> {
        let end = self.time();
        let width = self.duration();
        let index = self.history.partition_point(|(t, _)| (end - t).abs() > width);
        let mut points = Vec::with_capacity(self.history.len() - index + 1);
        if index > 0 {
            let (t, a) = self.history[index - 1];
            let (u, b) = self.history[index];
            let ratio = ((width - (end - u).abs()) / (t - u).abs()).clamp(0., 1.);
            if ratio > 0. {
                points.push((b.0 + ratio * (a.0 - b.0), b.1 + ratio * (a.1 - b.1)))
            }
        }
        points.extend(self.history.range(index..).map(|v| v.1));
        if self.backwards {
            points.reverse()
        }
        points.into()
    }
    fn toggle(&mut self) {
        if self.worker.take().is_some() {
            return;
        }
        self.failed = false;
        let mut cursor = self.cursor.clone();
        let axes = self.axes;
        let cancel = Arc::new(AtomicBool::new(false));
        let flag = cancel.clone();
        // Rendezvous provides backpressure if the UI is slow or suspended.
        let (tx, rx) = mpsc::sync_channel(0);
        let result = std::thread::Builder::new().name("phase-trail".into()).stack_size(4 * 1024 * 1024).spawn(move || {
            while let Some(points) = cursor.advance(axes, &flag) {
                if tx.send((cursor.clone(), points)).is_err() {
                    break;
                }
                std::thread::sleep(std::time::Duration::from_millis(120))
            }
        });
        if result.is_ok() {
            self.worker = Some(Worker { cancel, rx })
        } else {
            self.failed = true
        }
    }
    fn extend(&mut self, points: Vec<Node>) {
        self.history.extend(points);
        self.history.drain(..self.history.len().saturating_sub(LIMIT));
    }
    fn poll(&mut self) -> bool {
        let Some(worker) = &self.worker else { return false };
        match worker.rx.try_recv() {
            Ok((cursor, points)) => {
                self.cursor = cursor;
                self.extend(points);
            }
            Err(mpsc::TryRecvError::Empty) => return false,
            Err(mpsc::TryRecvError::Disconnected) => {
                self.worker = None;
                self.failed = true
            }
        }
        true
    }
}
impl Tools {
    pub fn pause_trails(&mut self) {
        for v in self.imports.iter_mut().flatten().filter_map(|v| v.trail.as_mut()) {
            v.worker = None
        }
    }
    pub fn trails_running(&self) -> bool {
        self.imports.iter().flatten().any(|v| v.trail.as_ref().is_some_and(Trail::running))
    }
    pub fn toggle_trail(&mut self) {
        if let Some(v) = self.imports[self.selected].as_mut().and_then(|v| v.trail.as_mut()) {
            v.toggle()
        }
    }
    pub fn slide_trail(&mut self, i: usize, fraction: f32) {
        let Some(item) = self.imports[i].as_mut() else { return };
        let Some(v) = item.trail.as_mut() else { return };
        v.duration = (fraction < 1.).then(|| v.span() * (fraction.max(0.01) as f64).powi(2));
        item.samples = Some(v.visible());
        self.cache[i].replace(None);
    }
    pub(super) fn poll_trails(&mut self) -> bool {
        let mut changed = false;
        for (i, item) in self.imports.iter_mut().enumerate() {
            let Some(item) = item else { continue };
            let Some(v) = item.trail.as_mut() else { continue };
            if v.poll() {
                item.samples = Some(v.visible());
                self.cache[i].replace(None);
                changed = true
            }
        }
        changed
    }
}

#[test]
fn reverse_time_and_bounded_history() {
    let r = worked::query::solve(["x'=1;y'=t;x(0)=0;y(0)=0;to=-1", "", "", "", ""], Domain::Auto, None, Default::default());
    let data = r.ode.unwrap();
    let worked::OdeTrack::Samples(_, Some(cursor)) = &data.tracks[0] else { panic!("fixed grid expected") };
    let mut trace = Trail::new(cursor.clone(), [0, 1], vec![0., -0.1, -1.], &[(0., 0.), (-0.1, 0.005), (-1., 0.5)]);
    trace.duration = Some(0.25);
    let slice = trace.visible();
    assert_eq!(slice[0], (-1., 0.5));
    assert!((slice[1].0 + 0.75).abs() < 1e-10);
    let points = trace.cursor.advance([0, 1], &AtomicBool::new(false)).unwrap();
    assert!(points[0].0 < -1.);
    for &(t, (x, y)) in &points {
        assert!((x - t).abs() < 1e-9 && (y - t * t / 2.).abs() < 1e-9)
    }
    trace.extend((1..=LIMIT + 20).map(|i| (-(i as f64), (0., 0.))).collect());
    assert_eq!(trace.history.len(), LIMIT);
    assert_eq!(trace.history[0].0, -21.);
    assert!(trace.cursor.advance([0, 1], &AtomicBool::new(true)).is_none());
}

#[test]
fn stops_at_a_pole_without_joining_across_it() {
    let r = worked::query::solve(["x'=1;y'=1/(2-t);x(0)=0;y(0)=0;to=1;method=dp54", "", "", "", ""], Domain::Auto, None, Default::default());
    let data = r.ode.unwrap();
    let worked::OdeTrack::Adaptive { cursor, .. } = &data.tracks[0] else { panic!("adaptive") };
    let mut trace = Trail::new(cursor.clone(), [0, 1], vec![0., 1.], &[(0., 0.), (1., std::f64::consts::LN_2)]);
    trace.toggle();
    let start = std::time::Instant::now();
    while trace.running() {
        trace.poll();
        assert!(trace.time() < 2.);
        assert!(start.elapsed().as_secs() < 8);
        std::thread::sleep(std::time::Duration::from_millis(3));
    }
    assert!(trace.failed);
}
