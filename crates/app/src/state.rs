use horizon_core::{
    color::{rgb, Color, Palette},
    config::Config,
    edit::TextBox,
};
use std::collections::BTreeMap;
#[derive(Clone, Copy, Debug, Eq, PartialEq, PartialOrd, Ord)]
pub enum Field {
    Problem(horizon_core::solver::Task, u8),
    Scientific,
    Formula(usize),
    CurveX(usize),
    CurveY(usize),
    Bound(usize, bool),
    Parameter(usize),
    SliderEnd(usize, bool),
    #[cfg(test)]
    Search,
}
#[derive(Clone)]
pub enum Act {
    None,
    Open(What),
    Math(crate::calculator::Action),
    Field(Field),
    Slide(Slide),
    Copy(String),
    Calculate(char),
    CopyGraph,
    New,
    Theme,
}
#[derive(Clone, Copy)]
pub enum What {
    Menu(Menu),
}
#[derive(Clone, Copy)]
pub enum Menu {
    Curve(usize),
}
#[derive(Clone, Copy)]
pub enum Slide {
    Trail(usize),
    Parameter(usize),
}
pub struct State {
    pub tools: crate::calculator::Tools,
    pub calculator: horizon_core::calc::Calculator,
    pub drafts: BTreeMap<Field, TextBox>,
    pub field: Option<Field>,
    pub pal: Palette,
    pub accent: Color,
    pub cfg: Config,
}
impl State {
    pub fn new(cfg: Config, look: horizon_platform::util::SystemLook) -> Self {
        let accent = rgb(0x779BFF);
        Self { pal: Palette::new(look.dark, accent, cfg.look.tint), cfg, accent, tools: Default::default(), calculator: Default::default(), drafts: BTreeMap::new(), field: None }
    }
    pub fn draft(&self, f: Field) -> &str {
        self.drafts.get(&f).map_or("", |t| &t.text)
    }
}
