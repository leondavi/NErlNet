//! The step timeline of a run (what the Run view draws on the left).
//!
//! Steps mirror the ApiServer flow: start ApiServer → send configs → for each
//! phase (ship data → set phase → stream batches → collect results →
//! communication statistics → metrics) → export.

use crate::bridge::StepState;
use nerl_model::Experiment;
use std::time::{Duration, Instant};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StepStatus {
    Pending,
    Running,
    Done,
    Failed,
    Skipped,
}

/// One row of the timeline.
#[derive(Clone, Debug)]
pub struct TimelineStep {
    /// Bridge step name ("send_jsons", "casting", ...).
    pub step: String,
    pub phase: Option<usize>,
    pub title: String,
    pub detail: String,
    pub status: StepStatus,
    pub started: Option<Instant>,
    pub ended: Option<Instant>,
    pub progress: Option<f32>,
}

impl TimelineStep {
    fn new(step: &str, phase: Option<usize>, title: &str, detail: &str) -> TimelineStep {
        TimelineStep {
            step: step.into(),
            phase,
            title: title.into(),
            detail: detail.into(),
            status: StepStatus::Pending,
            started: None,
            ended: None,
            progress: None,
        }
    }

    /// Time spent in the step so far (or in total once finished).
    pub fn elapsed(&self) -> Option<Duration> {
        let start = self.started?;
        Some(
            self.ended
                .unwrap_or_else(Instant::now)
                .saturating_duration_since(start),
        )
    }
}

/// Phase header information for grouping.
#[derive(Clone, Debug, PartialEq)]
pub struct PhaseInfo {
    pub name: String,
    pub phase_type: String,
}

/// Ordered steps of a run.
#[derive(Clone, Debug, Default)]
pub struct Timeline {
    pub steps: Vec<TimelineStep>,
    pub phases: Vec<PhaseInfo>,
}

/// Steps of one experiment phase, in execution order.
pub const PHASE_STEPS: &[(&str, &str, &str)] = &[
    (
        "send_data",
        "Ship data to sources",
        "CSV slices are compressed and sent through the main server",
    ),
    (
        "set_phase",
        "Set phase on clients",
        "Workers switch to training / prediction",
    ),
    (
        "casting",
        "Stream batches",
        "Sources cast batches to their workers",
    ),
    (
        "processing",
        "Collect results",
        "Loss values / predictions decoded from the main server",
    ),
    (
        "statistics",
        "Communication statistics",
        "Message, byte and batch counters from every entity",
    ),
    (
        "results",
        "Compute metrics",
        "Loss curves, confusion matrices, model performance",
    ),
];

impl Timeline {
    /// Build the timeline for an experiment.
    pub fn build(exp: &Experiment) -> Timeline {
        let mut steps = vec![
            TimelineStep::new(
                "init",
                None,
                "Start ApiServer",
                "Parse the JSON files and open the results receiver",
            ),
            TimelineStep::new(
                "send_jsons",
                None,
                "Send configs to devices",
                "DC + connection map (+ torch models) via the main server",
            ),
        ];
        let mut phases = Vec::new();
        for (i, p) in exp.phases.iter().enumerate() {
            phases.push(PhaseInfo {
                name: p.name.clone(),
                phase_type: p.phase_type.clone(),
            });
            for (step, title, detail) in PHASE_STEPS {
                steps.push(TimelineStep::new(step, Some(i), title, detail));
            }
        }
        steps.push(TimelineStep::new(
            "export",
            None,
            "Export results",
            "results.json, CSV files, plots and manifest",
        ));
        Timeline { steps, phases }
    }

    fn find(&mut self, step: &str, phase: Option<usize>) -> Option<&mut TimelineStep> {
        self.steps
            .iter_mut()
            .find(|s| s.step == step && s.phase == phase)
    }

    /// Apply a `step` event from the bridge.
    pub fn on_step(&mut self, step: &str, phase: Option<usize>, state: StepState) {
        let now = Instant::now();
        // A step starting means every earlier step is over: pending ones were
        // skipped (implicit), running ones finished.
        if state == StepState::Started {
            if let Some(idx) = self
                .steps
                .iter()
                .position(|s| s.step == step && s.phase == phase)
            {
                for s in &mut self.steps[..idx] {
                    match s.status {
                        StepStatus::Pending => s.status = StepStatus::Skipped,
                        StepStatus::Running => {
                            s.status = StepStatus::Done;
                            s.ended = Some(now);
                            s.progress = None;
                        }
                        _ => {}
                    }
                }
            }
        }
        let Some(s) = self.find(step, phase) else {
            return;
        };
        match state {
            StepState::Started => {
                s.status = StepStatus::Running;
                s.started = Some(now);
                s.ended = None;
            }
            StepState::Done => {
                s.status = StepStatus::Done;
                s.started.get_or_insert(now);
                s.ended = Some(now);
                s.progress = None;
            }
            StepState::Failed => {
                s.status = StepStatus::Failed;
                s.ended = Some(now);
            }
        }
    }

    pub fn on_progress(&mut self, step: &str, phase: Option<usize>, fraction: f32) {
        if let Some(s) = self.find(step, phase) {
            s.progress = Some(fraction.clamp(0.0, 1.0));
        }
    }

    /// Mark whatever is running as failed (bridge died, run cancelled).
    pub fn fail_running(&mut self) {
        let now = Instant::now();
        for s in &mut self.steps {
            if s.status == StepStatus::Running {
                s.status = StepStatus::Failed;
                s.ended = Some(now);
            }
        }
    }

    /// Fraction of finished (done or skipped) steps.
    pub fn fraction(&self) -> f32 {
        if self.steps.is_empty() {
            return 0.0;
        }
        let done: f32 = self
            .steps
            .iter()
            .map(|s| match s.status {
                StepStatus::Done | StepStatus::Skipped => 1.0,
                StepStatus::Running => s.progress.unwrap_or(0.3),
                _ => 0.0,
            })
            .sum();
        done / self.steps.len() as f32
    }

    /// The step currently running (last one if several).
    pub fn current(&self) -> Option<&TimelineStep> {
        self.steps
            .iter()
            .rev()
            .find(|s| s.status == StepStatus::Running)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::tests::example_set;

    #[test]
    fn follows_bridge_steps() {
        let exp = example_set().exp.unwrap().value;
        let mut t = Timeline::build(&exp);
        assert_eq!(t.steps.len(), 2 + 2 * PHASE_STEPS.len() + 1);
        t.on_step("init", None, StepState::Started);
        t.on_step("init", None, StepState::Done);
        t.on_step("send_jsons", None, StepState::Started);
        assert_eq!(t.current().unwrap().step, "send_jsons");
        t.on_step("send_jsons", None, StepState::Done);
        t.on_step("send_data", Some(0), StepState::Started);
        t.on_progress("send_data", Some(0), 0.5);
        assert_eq!(t.current().unwrap().progress, Some(0.5));
        // Jumping ahead marks skipped steps.
        t.on_step("casting", Some(0), StepState::Started);
        assert_eq!(t.steps[2].status, StepStatus::Done);
        assert_eq!(t.steps[3].status, StepStatus::Skipped);
        t.fail_running();
        assert!(t.current().is_none());
        assert!(t.fraction() > 0.0 && t.fraction() < 1.0);
    }
}
