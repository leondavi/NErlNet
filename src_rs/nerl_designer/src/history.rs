//! Snapshot based undo/redo.
//!
//! The project is compared with the last committed snapshot every frame; a
//! change is committed once the user has stopped editing for a short while
//! (so typing a word is one undo step, not one per character).

use nerl_model::Project;
use std::time::{Duration, Instant};

const SETTLE: Duration = Duration::from_millis(450);
const MAX_STEPS: usize = 200;

pub struct History {
    undo: Vec<Project>,
    redo: Vec<Project>,
    committed: Project,
    changed_at: Option<Instant>,
}

impl History {
    pub fn new(initial: &Project) -> History {
        History { undo: Vec::new(), redo: Vec::new(), committed: initial.clone(), changed_at: None }
    }

    /// Forget all history (after opening another project).
    pub fn reset(&mut self, p: &Project) {
        *self = History::new(p);
    }

    /// Call once per frame after the UI ran. `busy` = pointer held down.
    pub fn track(&mut self, current: &Project, busy: bool) {
        if *current == self.committed {
            self.changed_at = None;
            return;
        }
        let now = Instant::now();
        let t = *self.changed_at.get_or_insert(now);
        if !busy && now.duration_since(t) >= SETTLE {
            self.commit(current);
        }
    }

    /// Commit immediately (used before structural edits like delete).
    pub fn commit(&mut self, current: &Project) {
        if *current == self.committed {
            return;
        }
        let prev = std::mem::replace(&mut self.committed, current.clone());
        self.undo.push(prev);
        if self.undo.len() > MAX_STEPS {
            self.undo.remove(0);
        }
        self.redo.clear();
        self.changed_at = None;
    }

    pub fn can_undo(&self) -> bool {
        !self.undo.is_empty()
    }

    pub fn can_redo(&self) -> bool {
        !self.redo.is_empty()
    }

    pub fn undo(&mut self, current: &mut Project) {
        self.commit(current);
        if let Some(p) = self.undo.pop() {
            self.redo.push(std::mem::replace(&mut self.committed, p.clone()));
            *current = p;
        }
    }

    pub fn redo(&mut self, current: &mut Project) {
        self.commit(current);
        if let Some(p) = self.redo.pop() {
            self.undo.push(std::mem::replace(&mut self.committed, p.clone()));
            *current = p;
        }
    }

    /// Pending (uncommitted) edits need repaints so they settle.
    pub fn pending(&self) -> bool {
        self.changed_at.is_some()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn undo_redo() {
        let mut p = Project::new_default("a");
        let mut h = History::new(&p);
        p.dc_file = "dc_b.json".into();
        h.commit(&p);
        assert!(h.can_undo());
        h.undo(&mut p);
        assert_eq!(p.dc_file, "dc_a.json");
        h.redo(&mut p);
        assert_eq!(p.dc_file, "dc_b.json");
    }
}
