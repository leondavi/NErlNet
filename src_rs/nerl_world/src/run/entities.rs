//! Live status of every Nerlnet entity during a run, derived from the
//! bridge's step events (the cluster does not stream per-entity state).

use crate::bridge::StepState;
use crate::results::model::PhaseResults;
use nerl_model::{DistributedConfig, Experiment};
use serde_json::Value;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum EntityState {
    Idle,
    Configured,
    LoadingData,
    DataReady,
    Casting,
    Training,
    Predicting,
    Done,
    Failed,
}

impl EntityState {
    pub fn label(self) -> &'static str {
        match self {
            EntityState::Idle => "idle",
            EntityState::Configured => "configured",
            EntityState::LoadingData => "receiving data",
            EntityState::DataReady => "data ready",
            EntityState::Casting => "casting",
            EntityState::Training => "training",
            EntityState::Predicting => "predicting",
            EntityState::Done => "done",
            EntityState::Failed => "failed",
        }
    }

    /// Active states pulse in the UI.
    pub fn is_active(self) -> bool {
        matches!(
            self,
            EntityState::LoadingData
                | EntityState::Casting
                | EntityState::Training
                | EntityState::Predicting
        )
    }
}

/// Entity role, in display order.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
pub enum Role {
    MainServer,
    Router,
    Source,
    Client,
    Worker,
}

impl Role {
    pub fn label(self) -> &'static str {
        match self {
            Role::MainServer => "main server",
            Role::Router => "router",
            Role::Source => "source",
            Role::Client => "client",
            Role::Worker => "worker",
        }
    }
}

/// One row of the entity board.
#[derive(Clone, Debug)]
pub struct EntityRow {
    pub name: String,
    pub role: Role,
    pub device: String,
    pub state: EntityState,
    /// Short live counters, e.g. "200 batches · 0 dropped".
    pub detail: String,
}

#[derive(Clone, Debug, Default)]
struct PhaseMembers {
    sources: Vec<String>,
    workers: Vec<String>,
    training: bool,
}

/// All entities and their states.
#[derive(Clone, Debug, Default)]
pub struct EntityBoard {
    pub rows: Vec<EntityRow>,
    phases: Vec<PhaseMembers>,
}

impl EntityBoard {
    pub fn build(dc: &DistributedConfig, exp: &Experiment) -> EntityBoard {
        let device_of = |e: &str| {
            dc.device_of(e)
                .and_then(|i| dc.devices.get(i))
                .map(|d| d.name.clone())
                .unwrap_or_default()
        };
        let mut rows = vec![EntityRow {
            name: "mainServer".into(),
            role: Role::MainServer,
            device: device_of("mainServer"),
            state: EntityState::Idle,
            detail: String::new(),
        }];
        let mut push = |name: &str, role: Role, device: String| {
            rows.push(EntityRow {
                name: name.into(),
                role,
                device,
                state: EntityState::Idle,
                detail: String::new(),
            })
        };
        for r in &dc.routers {
            push(&r.name, Role::Router, device_of(&r.name));
        }
        for s in &dc.sources {
            push(&s.name, Role::Source, device_of(&s.name));
        }
        for c in &dc.clients {
            push(&c.name, Role::Client, device_of(&c.name));
            for w in &c.workers {
                push(w, Role::Worker, device_of(&c.name));
            }
        }
        let phases = exp
            .phases
            .iter()
            .map(|p| {
                let mut m = PhaseMembers {
                    training: p.phase_type == "training",
                    ..Default::default()
                };
                for piece in &p.pieces {
                    m.sources.push(piece.source_name.clone());
                    m.workers.extend(piece.worker_list());
                }
                m.workers.sort();
                m.workers.dedup();
                m
            })
            .collect();
        EntityBoard { rows, phases }
    }

    fn set(&mut self, names: &[String], state: EntityState) {
        for r in &mut self.rows {
            if names.contains(&r.name) {
                r.state = state;
            }
        }
    }

    fn set_role(&mut self, role: Role, state: EntityState) {
        for r in &mut self.rows {
            if r.role == role {
                r.state = state;
            }
        }
    }

    /// React to a bridge `step` event.
    pub fn on_step(&mut self, step: &str, phase: Option<usize>, state: StepState) {
        if state == StepState::Failed {
            for r in &mut self.rows {
                if r.state.is_active() {
                    r.state = EntityState::Failed;
                }
            }
            return;
        }
        if step == "send_jsons" && state == StepState::Done {
            for r in &mut self.rows {
                r.state = EntityState::Configured;
            }
            return;
        }
        let Some(m) = phase.and_then(|i| self.phases.get(i)).cloned() else {
            return;
        };
        match (step, state) {
            ("send_data", StepState::Started) => self.set(&m.sources, EntityState::LoadingData),
            ("send_data", StepState::Done) | ("set_phase", _) => {
                self.set(&m.sources, EntityState::DataReady)
            }
            ("casting", StepState::Started) => {
                self.set(&m.sources, EntityState::Casting);
                self.set(
                    &m.workers,
                    if m.training {
                        EntityState::Training
                    } else {
                        EntityState::Predicting
                    },
                );
                self.set_role(Role::MainServer, EntityState::Casting);
            }
            ("processing", StepState::Started) | ("casting", StepState::Done) => {
                self.set(&m.sources, EntityState::Done);
                self.set(&m.workers, EntityState::Done);
                self.set_role(Role::MainServer, EntityState::Configured);
            }
            _ => {}
        }
    }

    /// Fill live counters from a phase's statistics.
    pub fn on_phase_results(&mut self, r: &PhaseResults) {
        let num = |v: Option<&Value>| v.and_then(Value::as_f64).unwrap_or(0.0);
        for row in &mut self.rows {
            match row.role {
                Role::Worker => {
                    if let Some(b) = r.batches.iter().find(|b| b.worker == row.name) {
                        row.detail = format!("{} batches · {} dropped", b.received, b.dropped);
                    }
                }
                Role::Source => {
                    if let Some(Some(f)) = r.frequencies.get(&row.name) {
                        row.detail = format!("{f:.1} batches/s");
                    }
                }
                Role::Router | Role::Client | Role::MainServer => {
                    let group = match row.role {
                        Role::Router => "routers",
                        Role::Client => "clients",
                        _ => "main_server",
                    };
                    if let Some((_, stats)) = r
                        .comm_rows(group)
                        .into_iter()
                        .find(|(n, _)| row.role == Role::MainServer || *n == row.name)
                    {
                        row.detail = format!(
                            "{:.0} msgs in · {:.0} out",
                            num(stats.get("messages_received")),
                            num(stats.get("messages_sent"))
                        );
                    }
                }
            }
        }
    }

    pub fn count_active(&self) -> usize {
        self.rows.iter().filter(|r| r.state.is_active()).count()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::tests::example_set;
    use crate::results::model::BatchCount;

    #[test]
    fn states_follow_the_phase() {
        let set = example_set();
        let mut b = EntityBoard::build(&set.dc.unwrap().value, &set.exp.unwrap().value);
        let get = |b: &EntityBoard, n: &str| b.rows.iter().find(|r| r.name == n).unwrap().state;
        assert_eq!(get(&b, "w1"), EntityState::Idle);
        b.on_step("send_jsons", None, StepState::Done);
        assert_eq!(get(&b, "s1"), EntityState::Configured);
        b.on_step("send_data", Some(0), StepState::Started);
        assert_eq!(get(&b, "s1"), EntityState::LoadingData);
        b.on_step("casting", Some(0), StepState::Started);
        assert_eq!(
            (get(&b, "s1"), get(&b, "w3")),
            (EntityState::Casting, EntityState::Training)
        );
        assert_eq!(b.count_active(), 6); // s1, 4 workers, main server
        b.on_step("casting", Some(1), StepState::Started);
        assert_eq!(get(&b, "w3"), EntityState::Predicting);
        b.on_step("processing", Some(1), StepState::Started);
        assert_eq!(get(&b, "w3"), EntityState::Done);
        b.on_phase_results(&PhaseResults {
            batches: vec![BatchCount {
                worker: "w1".into(),
                received: 200,
                dropped: 2,
            }],
            ..Default::default()
        });
        assert_eq!(
            b.rows.iter().find(|r| r.name == "w1").unwrap().detail,
            "200 batches · 2 dropped"
        );
    }
}
