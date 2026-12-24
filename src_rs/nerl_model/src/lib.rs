//! # nerl_model
//!
//! The Nerlnet configuration data model shared by the Rust tools
//! (NerlDesigner, NerlWorld).
//!
//! | File          | Type                               | Load / save                                                   |
//! |---------------|------------------------------------|---------------------------------------------------------------|
//! | `dc_*.json`   | [`DistributedConfig`]              | [`DistributedConfig::from_json_str`] / [`DistributedConfig::to_json_string`] |
//! | `conn_*.json` | [`ConnectionMap`]                  | [`ConnectionMap::from_json_str`] / [`ConnectionMap::to_json_string`] |
//! | `exp_*.json`  | [`Experiment`]                     | [`Experiment::from_json_str`] / [`Experiment::to_json_string`] |
//! | `worker_*.json` / `model_sha` entries | [`Worker`] | [`Worker::from_json_str`] / [`Worker::to_json_string`] |
//!
//! [`Project`] bundles the four documents of a folder
//! ([`Project::open_dir`], [`Project::save_to_dir`], [`Project::validate`]).
//!
//! Output is byte-compatible with NerlPlanner (`json.dumps(indent=4)`), and
//! `model_sha` keys are computed exactly like `Worker.get_sha()`. Unknown keys
//! are preserved everywhere, and unchanged workers are written back verbatim.

pub mod collab;
pub mod conn;
pub mod data_path;
pub mod dc;
pub mod defs;
pub mod discovery;
pub mod exp;
pub mod experiment_plan;
pub mod generate;
pub mod install;
pub mod labels;
pub mod layers;
pub mod legacy;
pub mod links;
pub mod nerl_settings;
pub mod onnx_info;
pub mod presets;
pub mod project;
pub mod pyjson;
pub mod routing;
pub mod sensor;
pub mod tiles;
pub mod torch_spec;
pub mod user_dirs;
pub mod validate;
pub mod worker;

pub use collab::Collaboration;
pub use conn::ConnectionMap;
pub use dc::{display_name, Client, DcWorker, Device, DistributedConfig, EntityKind, PortConflict, Router, ServerCfg, Settings, Source};
pub use exp::{Experiment, Phase, Scalar, SourcePiece};
pub use install::{find_nerlnet_home, is_nerlnet_root, read_install_conf, InstallConf};
pub use project::{detect_kind, DocKind, Project, WorkerDoc};
pub use validate::{Doc, Issue, Loc, Severity};
pub use worker::{Layer, OnnxArtifacts, TorchMeta, Worker};

/// Errors raised while reading or writing Nerlnet documents.
#[derive(Debug, thiserror::Error)]
pub enum ModelError {
    #[error("invalid JSON: {0}")]
    Json(#[from] serde_json::Error),
    #[error("I/O error: {0}")]
    Io(#[from] std::io::Error),
    #[error("{0}")]
    Format(String),
}
