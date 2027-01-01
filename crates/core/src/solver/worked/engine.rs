//! Shared best-first frontier. A goal includes all remaining domain and
//! substitution obligations, so deduplication never merges different tasks.
use super::{stopped, Term};
use std::collections::HashSet;
use std::hash::Hash;
pub(super) type Line = (&'static str, String);
pub(super) const STATES: usize = 32;
pub(super) const DEPTH: usize = 6;
pub(super) const SIZE: usize = 160;

pub(super) fn size(t: &Term) -> usize {
    match t {
        Term::Bin(_, a, b) => 1 + size(a) + size(b),
        Term::Fun(_, v) => 1 + size(v),
        _ => 1,
    }
}
pub(super) trait Measure: Clone + Eq + Hash {
    fn weight(&self) -> (usize, usize);
}
#[derive(Clone)]
pub(super) struct Node<G> {
    pub goal: G,
    pub lines: Vec<Line>,
    pub depth: usize,
    pub score: usize,
    pub deferred: bool,
}
pub(super) struct Queue<G> {
    pub seen: HashSet<G>,
    pub pending: Vec<Node<G>>,
    #[cfg(test)]
    pub tried: usize,
}
impl<G> Default for Queue<G> {
    fn default() -> Self {
        Self {
            seen: HashSet::new(),
            pending: Vec::new(),
            #[cfg(test)]
            tried: 0,
        }
    }
}
impl<G: Measure> Queue<G> {
    pub fn push(&mut self, goal: G, parent: Option<&Node<G>>, steps: Vec<Line>, penalty: usize) {
        let depth = parent.map_or(0, |p| p.depth + 1);
        if depth > DEPTH || self.seen.len() >= STATES || stopped() {
            return;
        }
        let (len, bytes) = goal.weight();
        if len > SIZE || bytes > 1024 || !self.seen.insert(goal.clone()) {
            return;
        }
        let mut lines = parent.map_or_else(Vec::new, |p| p.lines.clone());
        lines.extend(steps);
        let score = depth * 4 + len + penalty;
        self.pending.push(Node { goal, lines, depth, score, deferred: false });
    }
    pub fn next(&mut self) -> Option<Node<G>> {
        if stopped() {
            return None;
        }
        let i = self.pending.iter().enumerate().min_by_key(|(_, p)| p.score)?.0;
        #[cfg(test)]
        {
            self.tried += 1;
        }
        Some(self.pending.swap_remove(i))
    }
}
