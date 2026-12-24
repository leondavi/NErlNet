//! UI pages and shared widgets. Each page module exposes `show(app, ui)`.

pub mod about;
pub mod charts;
pub mod cluster;
pub mod compare;
pub mod console;
pub mod doctor;
pub mod export;
pub mod federated;
pub mod home;
pub mod hosts;
pub mod hud;
pub mod led;
pub mod machines;
pub mod monitor;
pub mod network;
pub mod plan;
pub mod results;
pub mod run;
pub mod runs;
pub mod setup;
pub mod shell;
pub mod toasts;
pub mod widgets;

/// Small bits of per-page UI state that do not belong to the domain model.
#[derive(Default)]
pub struct UiState {
    pub setup_tab: setup::Tab,
    pub cluster_selected: Option<String>,
    pub run_console_filter: String,
    pub run_console_errors_only: bool,
    pub new_workspace_name: String,
    pub doctor_filter_problems: bool,
    pub preview_kind: Option<crate::config::Kind>,
    pub monitor: monitor::MonitorUi,
    pub machines_tab: machines::Tab,
    pub hosts: hosts::HostsUi,
    pub network: network::NetworkUi,
}
