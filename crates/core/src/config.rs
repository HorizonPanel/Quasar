use serde::{Deserialize, Serialize};
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Lang {
    #[default]
    Auto,
    En,
    Pl,
    Ru,
}
#[derive(Clone, Copy, Debug, Default, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum LineGesture {
    DoubleTap,
    LongPress,
    #[default]
    Both,
}
#[derive(Clone, Debug, Default)]
pub struct Graphs {
    pub line_gesture: LineGesture,
}
#[derive(Clone, Debug)]
pub struct Look {
    pub tint: f32,
}
impl Default for Look {
    fn default() -> Self {
        Self { tint: 0.62 }
    }
}
#[derive(Clone, Debug, Default)]
pub struct Config {
    pub graphs: Graphs,
    pub look: Look,
}
