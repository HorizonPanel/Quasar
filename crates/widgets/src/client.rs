use super::*;
use std::fs::{File, OpenOptions};
use std::io::{Read, Write};
use std::os::windows::{fs::OpenOptionsExt, io::AsRawHandle};
use std::time::{Duration, Instant};
use windows::Win32::{Foundation::HANDLE, Storage::FileSystem::SECURITY_IDENTIFICATION, System::Pipes::PeekNamedPipe};

/// Blocking client for a provider's worker thread. Drop disconnects the widget.
#[derive(Debug)]
pub struct Client {
    file: File,
    id: String,
    pending: Vec<u8>,
}

impl Client {
    pub fn connect(widget: &Widget) -> io::Result<Self> {
        Self::connect_to(PIPE, widget)
    }

    /// Use a different local pipe for isolated hosts and integration tests.
    pub fn connect_to(path: &str, widget: &Widget) -> io::Result<Self> {
        widget.validate()?;
        if !path.starts_with(r"\\.\pipe\") {
            return Err(invalid("expected a local named pipe"));
        }
        let deadline = Instant::now() + Duration::from_secs(3);
        let file = loop {
            let opened = OpenOptions::new().read(true).write(true).security_qos_flags(SECURITY_IDENTIFICATION.0).open(path);
            match opened {
                Ok(f) => break f,
                Err(e) if e.raw_os_error() == Some(231) && Instant::now() < deadline => std::thread::sleep(Duration::from_millis(20)),
                Err(e) => return Err(e),
            }
        };
        let mut client = Self { file, id: widget.id.clone(), pending: Vec::new() };
        client.write(&ClientMessage::Register { version: VERSION, widget: widget.clone() })?;
        loop {
            match client.try_recv()? {
                Some(ServerMessage::Registered) => return Ok(client),
                Some(ServerMessage::Error { code, message }) => return Err(invalid(format!("{code}: {message}"))),
                Some(_) => return Err(invalid("unexpected registration response")),
                None if Instant::now() >= deadline => return Err(io::Error::new(io::ErrorKind::TimedOut, "widget registration timed out")),
                None => std::thread::sleep(Duration::from_millis(10)),
            }
        }
    }

    fn write(&mut self, msg: &ClientMessage) -> io::Result<()> {
        self.file.write_all(&encode(msg)?)
    }

    /// Replace the entire widget. Its id cannot change during a connection.
    pub fn update(&mut self, widget: &Widget) -> io::Result<()> {
        if self.id != widget.id {
            return Err(invalid("widget id changed"));
        }
        widget.validate()?;
        self.write(&ClientMessage::Update { widget: widget.clone() })
    }

    pub fn unregister(mut self) -> io::Result<()> {
        self.write(&ClientMessage::Unregister)
    }

    pub fn recv(&mut self) -> io::Result<ServerMessage> {
        loop {
            if let Some(msg) = self.next_frame()? {
                return Ok(msg);
            }
            self.read_chunk(8192)?;
        }
    }

    /// Return None if no complete message is available yet. EOF is an error.
    pub fn try_recv(&mut self) -> io::Result<Option<ServerMessage>> {
        if let Some(msg) = self.next_frame()? {
            return Ok(Some(msg));
        }
        let mut available = 0;
        // SAFETY: the owned file outlives this call and available is writable.
        unsafe { PeekNamedPipe(HANDLE(self.file.as_raw_handle()), None, 0, None, Some(&mut available), None) }.map_err(|e| io::Error::new(io::ErrorKind::BrokenPipe, e.to_string()))?;
        if available == 0 {
            return Ok(None);
        }
        self.read_chunk(available as usize)?;
        self.next_frame()
    }

    fn read_chunk(&mut self, available: usize) -> io::Result<()> {
        let mut buf = [0; 8192];
        let size = buf.len().min(available).min(MAX_FRAME - self.pending.len());
        let count = self.file.read(&mut buf[..size])?;
        if count == 0 {
            return Err(io::ErrorKind::UnexpectedEof.into());
        }
        self.pending.extend_from_slice(&buf[..count]);
        Ok(())
    }

    fn next_frame(&mut self) -> io::Result<Option<ServerMessage>> {
        let Some(end) = self.pending.iter().position(|&b| b == b'\n') else {
            if self.pending.len() >= MAX_FRAME {
                return Err(invalid("unterminated server message"));
            }
            return Ok(None);
        };
        let msg = decode(&self.pending[..=end])?;
        self.pending.drain(..=end);
        Ok(Some(msg))
    }
}
