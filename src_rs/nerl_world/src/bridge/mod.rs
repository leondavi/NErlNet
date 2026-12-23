//! The bridge to the Python ApiServer.
//!
//! NerlWorld never re-implements the Nerlnet experiment protocol. It starts
//! `src_py/nerlWorldBridge/bridge.py` inside the Nerlnet virtualenv and drives
//! the maintained ApiServer through newline-delimited JSON on stdin/stdout,
//! which keeps it in lock-step with what the notebooks do.

pub mod client;
pub mod protocol;

pub use client::{BridgeClient, BridgeMsg, BridgeSpec};
pub use protocol::{BridgeError, BridgeEvent, StepState};
