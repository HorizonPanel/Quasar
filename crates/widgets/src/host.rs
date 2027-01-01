//! Local widget host. Each pipe instance owns one session and one consent key.
//! Registration acknowledges the protocol, not user approval. Pending snapshots
//! expose only the title and OS identity. No consent survives a disconnect.
//!
//! The worker polls nonblocking handles and never performs I/O under the registry
//! lock. Limits: 16 peers, 5 seconds to register, 16 queued events per peer.
//! Callers can poll revision before taking a fresh snapshot.
mod pipe;
#[cfg(test)]
mod tests;
use crate::{decode_client, encode, ClientMessage, ServerMessage, Widget, MAX_FRAME, MAX_INPUT, PIPE};
use std::{
    collections::{BTreeMap, VecDeque},
    fs::File,
    io::{self, Read, Write},
    sync::{
        atomic::{AtomicBool, AtomicU64, Ordering},
        mpsc, Arc, Mutex,
    },
    thread,
    time::{Duration, Instant},
};

const LIMIT: usize = 16;
const QUEUE: usize = 16;
static NEXT: AtomicU64 = AtomicU64::new(1);

#[derive(Clone, Debug)]
pub struct Entry {
    pub key: u64,
    pub widget: Widget,
    pub approved: bool,
    pub pid: u32,
    pub executable: String,
}
struct Session {
    entry: Entry,
    events: VecDeque<Vec<u8>>,
}
#[derive(Default)]
struct Registry {
    entries: Mutex<BTreeMap<u64, Session>>,
    revision: AtomicU64,
    stop: AtomicBool,
}
impl Registry {
    fn changed(&self) {
        self.revision.fetch_add(1, Ordering::Release);
    }
    fn remove(&self, key: u64) -> bool {
        if self.entries.lock().unwrap().remove(&key).is_some() {
            self.changed();
            true
        } else {
            false
        }
    }
}
pub struct Host {
    registry: Arc<Registry>,
    worker: Option<thread::JoinHandle<()>>,
}
impl Host {
    pub fn start() -> io::Result<Self> {
        Self::start_at(PIPE)
    }
    pub fn start_at(path: &str) -> io::Result<Self> {
        let registry = Arc::new(Registry::default());
        let state = registry.clone();
        let name = path.to_owned();
        let (tx, rx) = mpsc::sync_channel(1);
        let worker = thread::Builder::new().name("widget-host".into()).spawn(move || {
            let init = pipe::Factory::new(&name).and_then(|factory| {
                let slots = (0..2).map(|i| factory.create(i == 0).map(Slot::new)).collect::<io::Result<Vec<_>>>()?;
                Ok((factory, slots))
            });
            let (factory, mut slots) = match init {
                Ok(v) => v,
                Err(e) => {
                    let _ = tx.send(Err(e));
                    return;
                }
            };
            if tx.send(Ok(())).is_err() {
                return;
            }
            while !state.stop.load(Ordering::Acquire) {
                let mut active = 0;
                for slot in &mut slots {
                    if slot.tick(&factory, &state).is_err() {
                        if let Some(peer) = slot.peer.take() {
                            state.remove(peer.key);
                        }
                        // Close without DisconnectNamedPipe: the client can still
                        // read a final buffered protocol error before EOF.
                        slot.file = factory.create(false).ok();
                    }
                    active += usize::from(slot.peer.is_some());
                }
                // Grow only on demand. A listening handle may already have a
                // connected client by the time we finish scanning, so keep it.
                while slots.len() < LIMIT.min(active + 2) {
                    let Ok(file) = factory.create(false) else { break };
                    slots.push(Slot::new(file));
                }
                thread::park_timeout(Duration::from_millis(if active > 0 { 16 } else { 60 }));
            }
        })?;
        rx.recv().map_err(|_| io::Error::other("widget host startup failed"))??;
        Ok(Self { registry, worker: Some(worker) })
    }
    /// Changes only when a UI-visible snapshot may have changed.
    pub fn revision(&self) -> u64 {
        self.registry.revision.load(Ordering::Acquire)
    }
    /// In registration order. A pending entry's widget contains only its title.
    pub fn snapshot(&self) -> Vec<Entry> {
        self.registry
            .entries
            .lock()
            .unwrap()
            .values()
            .map(|s| {
                let e = &s.entry;
                if e.approved {
                    e.clone()
                } else {
                    Entry { key: e.key, pid: e.pid, executable: e.executable.clone(), approved: false, widget: Widget { title: e.widget.title.clone(), ..Default::default() } }
                }
            })
            .collect()
    }
    /// Allow the current connection to display its contents and receive events.
    pub fn approve(&self, key: u64) -> bool {
        let mut entries = self.registry.entries.lock().unwrap();
        let Some(s) = entries.get_mut(&key) else { return false };
        if !s.entry.approved {
            s.entry.approved = true;
            self.registry.changed();
        }
        true
    }
    /// Remove the entry immediately and let the worker close its transport.
    pub fn reject(&self, key: u64) -> bool {
        let removed = self.registry.remove(key);
        if removed {
            self.wake();
        }
        removed
    }
    /// True means the event was queued, not that the provider processed it.
    pub fn send(&self, key: u64, action: &str, text: &str) -> bool {
        if !crate::valid_id(action) || text.len() > MAX_INPUT * 4 || !crate::text(text, MAX_INPUT, true) {
            return false;
        }
        let mut entries = self.registry.entries.lock().unwrap();
        let Some(s) = entries.get_mut(&key) else { return false };
        let w = &s.entry.widget;
        if !s.entry.approved || s.events.len() >= QUEUE || (!text.is_empty() && w.input.is_none()) || !w.buttons.iter().any(|b| b.id == action) {
            return false;
        }
        let Ok(frame) = encode(&ServerMessage::Event { action: action.into(), text: text.into() }) else { return false };
        s.events.push_back(frame);
        self.wake();
        true
    }
    fn wake(&self) {
        if let Some(t) = &self.worker {
            t.thread().unpark();
        }
    }
}
impl Drop for Host {
    fn drop(&mut self) {
        self.registry.stop.store(true, Ordering::Release);
        self.wake();
        if let Some(t) = self.worker.take() {
            let _ = t.join();
        }
    }
}

struct Slot {
    file: Option<File>,
    peer: Option<Peer>,
}
impl Slot {
    fn new(file: File) -> Self {
        Self { file: Some(file), peer: None }
    }
    fn tick(&mut self, factory: &pipe::Factory, state: &Registry) -> io::Result<()> {
        if self.file.is_none() {
            self.file = Some(factory.create(false)?);
        }
        let file = self.file.as_mut().unwrap();
        if self.peer.is_none() {
            let Some(identity) = factory.accept(file)? else { return Ok(()) };
            self.peer = Some(Peer { identity, key: NEXT.fetch_add(1, Ordering::Relaxed), registered: false, created: Instant::now(), input: vec![], output: vec![] });
        }
        let peer = self.peer.as_mut().unwrap();
        let count = peer.identity.available(file)?;
        if peer.registered {
            let mut entries = state.entries.lock().unwrap();
            let Some(session) = entries.get_mut(&peer.key) else {
                drop(entries);
                return peer.error(file, denied());
            };
            if peer.output.is_empty() {
                peer.output = session.events.pop_front().unwrap_or_default();
            }
        } else if peer.created.elapsed() > Duration::from_secs(5) {
            return Err(io::ErrorKind::TimedOut.into());
        }
        if count > 0 {
            let mut buf = [0; 8192];
            let n = file.read(&mut buf[..count.min(8192)])?;
            for &byte in &buf[..n] {
                peer.input.push(byte);
                if byte == b'\n' {
                    match peer.frame(state) {
                        Ok(true) => peer.input.clear(),
                        Ok(false) => return Err(io::ErrorKind::ConnectionAborted.into()),
                        Err(e) => return peer.error(file, e),
                    }
                } else if peer.input.len() >= MAX_FRAME {
                    return peer.error(file, crate::invalid("frame too long"));
                }
            }
        }
        if !peer.output.is_empty() {
            let sent = file.write(&peer.output)?;
            peer.output.drain(..sent);
        }
        Ok(())
    }
}
struct Peer {
    identity: pipe::Identity,
    key: u64,
    registered: bool,
    created: Instant,
    input: Vec<u8>,
    output: Vec<u8>,
}
fn denied() -> io::Error {
    io::Error::new(io::ErrorKind::PermissionDenied, "User denied widget access")
}
impl Peer {
    fn error(&self, file: &mut File, err: io::Error) -> io::Result<()> {
        let message = err.to_string();
        let code = match err.kind() {
            io::ErrorKind::PermissionDenied => "denied",
            io::ErrorKind::AlreadyExists => "duplicate_id",
            _ => "invalid_request",
        };
        if let Ok(frame) = encode(&ServerMessage::Error { code: code.into(), message }) {
            let _ = file.write(&frame);
        }
        Err(err)
    }
    fn frame(&mut self, state: &Registry) -> io::Result<bool> {
        let msg = decode_client(&self.input)?;
        let mut entries = state.entries.lock().unwrap();
        match msg {
            ClientMessage::Register { widget, .. } if !self.registered => {
                if entries.values().any(|s| s.entry.widget.id == widget.id) {
                    return Err(io::Error::new(io::ErrorKind::AlreadyExists, "duplicate widget id"));
                }
                self.output = encode(&ServerMessage::Registered)?;
                let entry = Entry { key: self.key, pid: self.identity.pid, executable: self.identity.executable.clone(), widget, approved: false };
                entries.insert(self.key, Session { entry, events: VecDeque::new() });
                self.registered = true;
                state.changed();
            }
            ClientMessage::Update { widget } if self.registered => {
                let session = entries.get_mut(&self.key).ok_or_else(denied)?;
                if widget.id != session.entry.widget.id {
                    return Err(crate::invalid("widget id cannot change"));
                }
                if session.entry.widget != widget {
                    let visible = session.entry.approved || session.entry.widget.title != widget.title;
                    session.entry.widget = widget;
                    if visible {
                        state.changed();
                    }
                }
            }
            ClientMessage::Unregister if self.registered => return Ok(false),
            _ => return Err(crate::invalid("expected one register before updates")),
        }
        Ok(true)
    }
}
