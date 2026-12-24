//! The single source of truth for how Nerlnet roles look (icon + colour), so
//! NerlDesigner and NerlWorld can never drift apart.

use crate::icons;
use crate::palette::role;
use egui::Color32;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Role {
    MainServer,
    /// The main server's API endpoint (drawn as part of the main server).
    ApiServer,
    Router,
    Source,
    Client,
    Worker,
    Device,
    FedServer,
    FedClient,
    Aggregator,
}

impl Role {
    pub const ALL: [Role; 10] = [
        Role::MainServer,
        Role::ApiServer,
        Role::Router,
        Role::Source,
        Role::Client,
        Role::Worker,
        Role::Device,
        Role::FedServer,
        Role::FedClient,
        Role::Aggregator,
    ];

    /// Phosphor icon of the role (the main server is a stack of server units).
    pub fn icon(self) -> &'static str {
        match self {
            Role::MainServer => icons::HARD_DRIVES,
            Role::ApiServer => icons::PLUGS_CONNECTED,
            Role::Router => icons::SHARE_NETWORK,
            Role::Source => icons::BROADCAST,
            Role::Client => icons::CPU,
            Role::Worker => icons::BRAIN,
            Role::Device => icons::DESKTOP_TOWER,
            Role::FedServer => icons::TREE_STRUCTURE,
            Role::FedClient => icons::BRAIN,
            Role::Aggregator => icons::STACK,
        }
    }

    pub fn color(self) -> Color32 {
        match self {
            Role::MainServer => role::MAIN_SERVER,
            Role::ApiServer => role::API_SERVER,
            Role::Router => role::ROUTER,
            Role::Source => role::SOURCE,
            Role::Client => role::CLIENT,
            Role::Worker => role::WORKER,
            Role::Device => role::DEVICE,
            Role::FedServer => role::FED_SERVER,
            Role::FedClient => role::FED_CLIENT,
            Role::Aggregator => role::AGGREGATOR,
        }
    }

    /// Base colour of the role's sphere on cluster diagrams: the main server
    /// is the official Nerlnet crimson; every worker is amber (federated
    /// roles are drawn as violet rings, not hues).
    pub fn sphere_color(self) -> Color32 {
        match self {
            Role::MainServer => crate::palette::CRIMSON,
            Role::Client => crate::palette::role::CLIENT_SPHERE,
            Role::FedServer | Role::FedClient | Role::Aggregator => crate::palette::role::WORKER,
            r => r.color(),
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            Role::MainServer => "Main Server",
            Role::ApiServer => "Main Server API",
            Role::Router => "Router",
            Role::Source => "Source",
            Role::Client => "Client",
            Role::Worker => "Worker",
            Role::Device => "Device",
            Role::FedServer => "FL server",
            Role::FedClient => "FL client",
            Role::Aggregator => "Aggregator",
        }
    }

    /// Parse a role from labels such as `mainServer`, `main server`, `Main Server`.
    pub fn from_label(s: &str) -> Option<Role> {
        let k: String = s.chars().filter(|c| c.is_ascii_alphanumeric()).collect::<String>().to_ascii_lowercase();
        Some(match k.as_str() {
            "mainserver" => Role::MainServer,
            "apiserver" | "mainserverapi" | "apiendpoint" => Role::ApiServer,
            "router" => Role::Router,
            "source" => Role::Source,
            "client" => Role::Client,
            "worker" => Role::Worker,
            "device" => Role::Device,
            "flserver" | "fedserver" | "server" | "fuser" => Role::FedServer,
            "flclient" | "fedclient" | "peer" | "member" => Role::FedClient,
            "aggregator" => Role::Aggregator,
            _ => return None,
        })
    }
}

/// Icon for a role label (unknown labels get the device icon).
pub fn role_icon(label: &str) -> &'static str {
    Role::from_label(label).unwrap_or(Role::Device).icon()
}

/// Colour for a role label (unknown labels get the device colour).
pub fn role_color(label: &str) -> Color32 {
    Role::from_label(label).unwrap_or(Role::Device).color()
}

/// The sphere colour for a role's UI colour (callers that only hold the
/// colour of [`Role::color`]): the main server's glow becomes the official
/// crimson, the client blue deepens, federated roles become workers.
pub fn sphere_color_of(ui_color: Color32) -> Color32 {
    Role::ALL.iter().find(|r| r.color() == ui_color).map_or(ui_color, |r| r.sphere_color())
}

/// Sphere colour for a role label (see [`Role::sphere_color`]).
pub fn role_sphere_color(label: &str) -> Color32 {
    Role::from_label(label).unwrap_or(Role::Device).sphere_color()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn labels_and_main_server_icon() {
        assert_eq!(Role::from_label("main server"), Some(Role::MainServer));
        assert_eq!(Role::from_label("mainServer"), Some(Role::MainServer));
        assert_eq!(role_icon("mainServer"), icons::HARD_DRIVES);
        assert_ne!(role_icon("mainServer"), icons::CROWN);
        assert_eq!(role_icon("unknown"), Role::Device.icon());
        assert_eq!(role_sphere_color("mainServer"), crate::palette::CRIMSON);
        assert_eq!(role_sphere_color("router"), crate::palette::role::ROUTER);
        assert_eq!(role_sphere_color("client"), crate::palette::role::CLIENT_SPHERE);
        assert_eq!(sphere_color_of(crate::palette::role::CLIENT), crate::palette::role::CLIENT_SPHERE);
        assert_eq!(sphere_color_of(crate::palette::SUCCESS), crate::palette::SUCCESS);
        for r in Role::ALL {
            assert_eq!(Role::from_label(r.label()), Some(r), "{r:?}");
        }
    }
}
