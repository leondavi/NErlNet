//! Running experiments: preparing run folders, driving the bridge, tracking
//! progress and chaining sweep variants.

pub mod controller;
pub mod entities;
pub mod prepare;
pub mod sweep;
pub mod timeline;

pub use controller::{Outcome, RunController, RunNotice, RunState};
