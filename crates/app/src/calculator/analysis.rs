//! Per-window phase overlays and cancellable searches.
use super::*;
use horizon_core::graph::Point;
use transfer::Plane;
use worked::Phase;

#[derive(Clone, Copy)]
pub enum Command {
    Nullclines,
    Separatrices,
    Cycles,
    NextCycle,
    Region,
    Apply,
    Cancel,
}
#[derive(Default)]
pub struct Analysis {
    pub nullclines: bool,
    pub separatrices: bool,
    pub cycles: bool,
    pub cycle: usize,
    pub region: bool,
    pub(super) extent: Option<Point>,
    pub(super) job: Option<Search>,
    cache: RefCell<Option<Cache>>,
}
struct Cache {
    model: Arc<Phase>,
    swap: bool,
    view: View,
    lines: [Vec<Segment>; 2],
}
pub(super) struct Search {
    old: Arc<Phase>,
    cancel: Arc<AtomicBool>,
    rx: mpsc::Receiver<Option<Phase>>,
    fit: bool,
}
impl Drop for Search {
    fn drop(&mut self) {
        self.cancel.store(true, Ordering::Relaxed)
    }
}
impl Analysis {
    pub fn busy(&self) -> bool {
        self.job.is_some()
    }
    pub(super) fn copy(&self) -> Self {
        Self { nullclines: self.nullclines, separatrices: self.separatrices, cycles: self.cycles, cycle: self.cycle, extent: self.extent, ..Default::default() }
    }
    pub fn draw_nullclines(&self, p: &Plane, view: View, mut draw: impl FnMut(usize, &[Segment])) {
        let mut cache = self.cache.borrow_mut();
        if cache.as_ref().is_none_or(|v| v.view != view || v.swap != p.swap || !Arc::ptr_eq(&v.model, &p.model)) {
            let lines = std::array::from_fn(|i| horizon_core::graph::contours(view, |z| p.velocity(z).map_or(f64::NAN, |v| if i == 0 { v.0 } else { v.1 })));
            *cache = Some(Cache { lines, view, swap: p.swap, model: p.model.clone() })
        }
        for (i, lines) in cache.as_ref().unwrap().lines.iter().enumerate() {
            draw(i, lines)
        }
    }
}
// Bound fields after the graph slots form two independent range editors.
pub fn field(i: usize) -> Field {
    Field::Bound(SLOTS + i / 2, i % 2 == 1)
}
pub fn display_bounds(p: &Plane) -> [f64; 4] {
    let mut b = p.model.bounds;
    if p.swap {
        b.rotate_left(2)
    }
    b
}
impl State {
    pub fn phase_command(&mut self, cmd: Command) {
        let Some(p) = self.active_plane().cloned() else { return };
        let running = self.tools.analysis.busy();
        let mut bounds = display_bounds(&p);
        let a = &mut self.tools.analysis;
        self.tools.phase_notice = None;
        match cmd {
            Command::Nullclines => a.nullclines = !a.nullclines,
            Command::Separatrices => a.separatrices = !a.separatrices,
            Command::NextCycle => a.cycle = a.cycle.wrapping_add(1),
            Command::Region => {
                a.region = !a.region;
                if a.region {
                    for (i, v) in bounds.iter().enumerate() {
                        self.drafts.insert(field(i), TextBox::new(&v.to_string()));
                    }
                }
            }
            Command::Cancel => a.job = None,
            Command::Cycles if p.model.cycles.is_some() => a.cycles = !a.cycles,
            Command::Cycles | Command::Apply if !running => {
                let fit = matches!(cmd, Command::Apply);
                if fit {
                    for (i, z) in bounds.iter_mut().enumerate() {
                        let Some(value) = self.drafts.get(&field(i)).and_then(|b| scalar(&b.text, false, None)) else {
                            self.tools.phase_notice = Some("Invalid range");
                            return;
                        };
                        *z = value
                    }
                    if !bounds.iter().all(|z| z.is_finite() && z.abs() <= 1e9) || bounds[1] - bounds[0] < 1e-8 || bounds[3] - bounds[2] < 1e-8 {
                        self.tools.phase_notice = Some("Invalid range");
                        return;
                    }
                }
                if p.swap {
                    bounds.rotate_left(2)
                }
                let cycles = !fit || a.cycles;
                let cancel = Arc::new(AtomicBool::new(false));
                let (tx, rx) = mpsc::channel();
                let model = p.model.clone();
                a.job = Some(Search { old: p.model, cancel: cancel.clone(), rx, fit });
                let _ = std::thread::Builder::new().name("phase-analysis".into()).stack_size(8 * 1024 * 1024).spawn(move || {
                    let _ = tx.send(model.explore(bounds, cycles, cancel));
                });
            }
            _ => {}
        }
    }
}
impl Tools {
    pub(super) fn poll_phase(&mut self) -> bool {
        let Some(job) = &self.analysis.job else { return false };
        let next = match job.rx.try_recv() {
            Err(mpsc::TryRecvError::Empty) => return false,
            Ok(Some(model)) => Arc::new(model),
            _ => {
                self.phase_notice = Some("Phase search failed");
                self.analysis.job = None;
                return true;
            }
        };
        let job = self.analysis.job.take().unwrap();
        let mut active = false;
        for (i, item) in self.imports.iter_mut().enumerate() {
            if let Some(p) = item.as_mut().and_then(|item| item.plane.as_mut()) {
                if Arc::ptr_eq(&job.old, &p.model) {
                    p.model = next.clone();
                    if self.selected == i {
                        active = true;
                        let mut bounds = display_bounds(p);
                        let mut fit = job.fit;
                        if let Some(paths) = next.cycles.as_ref().filter(|v| !job.fit && !v.is_empty()) {
                            bounds = [f64::INFINITY, f64::NEG_INFINITY, f64::INFINITY, f64::NEG_INFINITY];
                            for (x, y) in paths.iter().flat_map(|v| v.points.iter()).map(|&z| p.axes(z)) {
                                bounds = [bounds[0].min(x), bounds[1].max(x), bounds[2].min(y), bounds[3].max(y)];
                            }
                            fit = true;
                        }
                        if fit {
                            let [a, b, c, d] = bounds;
                            self.center = ((a + b) / 2., (c + d) / 2.);
                            self.analysis.extent = Some((b - a, d - c));
                            self.zoom = 0;
                        }
                    }
                }
            }
        }
        if active {
            self.analysis.region = false;
            self.analysis.cycles = next.cycles.is_some();
            self.analysis.cycle = 0;
            self.no_roots = false;
            self.eq_index = 0;
            self.phase_notice = None;
        }
        true
    }
}
