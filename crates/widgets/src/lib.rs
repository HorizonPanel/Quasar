//! Horizon Widgets API v1. One widget per local connection.
//! Local SDK snapshot. See the Horizon repository for the Widgets API guide.
use serde::{Deserialize, Serialize};
use std::io;

mod client;
pub mod host;
pub use client::Client;

pub const PIPE: &str = r"\\.\pipe\Horizon.Widgets.v1";
pub const VERSION: u32 = 1;
pub const MAX_FRAME: usize = 65536;
pub const MAX_INPUT: usize = 4096;

/// Presentation only. No provider identity or additional permissions.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Format {
    #[default]
    Text,
    Math,
}
impl Format {
    fn is_text(&self) -> bool {
        *self == Self::Text
    }
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Widget {
    pub id: String,
    pub title: String,
    #[serde(default, skip_serializing_if = "Format::is_text")]
    pub format: Format,
    #[serde(default)]
    pub value: String,
    #[serde(default)]
    pub icon: String,
    #[serde(default)]
    pub color: Option<String>,
    #[serde(default)]
    pub progress: Option<f64>,
    #[serde(default)]
    pub body: String,
    #[serde(default)]
    pub input: Option<String>,
    #[serde(default)]
    pub buttons: Vec<Button>,
    #[serde(default)]
    pub chart: Vec<f64>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct Button {
    pub id: String,
    pub label: String,
}

#[derive(Clone, Debug, PartialEq, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case", deny_unknown_fields)]
pub enum ClientMessage {
    Register { version: u32, widget: Widget },
    Update { widget: Widget },
    Unregister,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case", deny_unknown_fields)]
pub enum ServerMessage {
    Registered,
    Event { action: String, text: String },
    Error { code: String, message: String },
}

fn invalid(reason: impl Into<String>) -> io::Error {
    io::Error::new(io::ErrorKind::InvalidData, reason.into())
}

fn valid_id(id: &str) -> bool {
    (1..=64).contains(&id.len()) && id.bytes().all(|b| b.is_ascii_alphanumeric() || b"._-".contains(&b))
}

fn text(s: &str, max: usize, multiline: bool) -> bool {
    s.chars().count() <= max && !s.chars().any(|c| (c.is_control() && !(multiline && matches!(c, '\r' | '\n' | '\t'))) || matches!(c, '\u{202a}'..='\u{202e}' | '\u{2066}'..='\u{2069}'))
}

impl Widget {
    pub fn validate(&self) -> io::Result<()> {
        if !valid_id(&self.id) {
            return Err(invalid("invalid widget id"));
        }
        if self.title.trim().is_empty() || !text(&self.title, 64, false) || !text(&self.value, 80, false) || !text(&self.icon, 8, false) {
            return Err(invalid("invalid title, value or icon"));
        }
        if !text(&self.body, 4096, true) || self.input.as_ref().is_some_and(|s| !text(s, 120, false)) {
            return Err(invalid("invalid body or input hint"));
        }
        if self.color.as_ref().is_some_and(|s| s.len() != 7 || !s.starts_with('#') || !s[1..].bytes().all(|b| b.is_ascii_hexdigit())) {
            return Err(invalid("expected #RRGGBB"));
        }
        if self.progress.is_some_and(|p| !(0.0..=1.0).contains(&p)) {
            return Err(invalid("progress must be in [0,1]"));
        }
        if self.chart.len() > 1024 || self.chart.iter().any(|v| !v.is_finite()) {
            return Err(invalid("expected up to 1024 finite samples"));
        }
        if self.buttons.len() > 4 {
            return Err(invalid("too many buttons"));
        }
        for (i, b) in self.buttons.iter().enumerate() {
            if !valid_id(&b.id) || b.label.trim().is_empty() || !text(&b.label, 32, false) || self.buttons[..i].iter().any(|p| p.id == b.id) {
                return Err(invalid("invalid or duplicate button"));
            }
        }
        Ok(())
    }
}

pub fn encode<T: Serialize>(value: &T) -> io::Result<Vec<u8>> {
    let mut bytes = serde_json::to_vec(value)?;
    if bytes.len() >= MAX_FRAME {
        return Err(invalid("frame too long"));
    }
    bytes.push(b'\n');
    Ok(bytes)
}

fn decode<T: serde::de::DeserializeOwned>(line: &[u8]) -> io::Result<T> {
    let Some(data) = line.strip_suffix(b"\n") else { return Err(invalid("missing LF")) };
    if line.len() > MAX_FRAME || data.contains(&b'\n') {
        return Err(invalid("invalid frame length or embedded LF"));
    }
    serde_json::from_slice(data).map_err(|e| invalid(e.to_string()))
}

pub fn decode_client(line: &[u8]) -> io::Result<ClientMessage> {
    let message: ClientMessage = decode(line)?;
    match &message {
        ClientMessage::Register { version, .. } if *version != VERSION => return Err(invalid("unsupported protocol version")),
        ClientMessage::Register { widget, .. } | ClientMessage::Update { widget } => widget.validate()?,
        ClientMessage::Unregister => {}
    }
    Ok(message)
}
