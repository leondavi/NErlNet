//! # nerl_theme
//!
//! The shared Nerlnet look used by NerlDesigner and NerlWorld — a dark,
//! "mission control" aesthetic built on the Nerlnet crimson.
//!
//! * [`palette`] – brand colours, neon accents (cyan data flow, violet sync,
//!   amber warnings) and role colours;
//! * [`fonts`] – bundled Inter, JetBrains Mono and the Phosphor icon font;
//! * [`visuals`] – [`apply`] installs spacing, typography and egui visuals;
//! * [`paint`] – energy-capsule nodes, glows, Bézier edges with flowing
//!   particles, glass panels, HUD brackets, gauges, sparklines, space background;
//! * [`sphere`] – lit 3D entity spheres, halos, the main server's API
//!   satellite and link tubes bent around spheres in their way;
//! * [`anim`] – pulses / phases / hover easing with a global reduce-motion switch;
//! * [`widgets`] – glass cards, HUD tiles, badges, buttons, headers;
//! * [`roles`] – the role → icon / colour mapping shared by both apps;
//! * [`code`] – JSON / torch-DSL syntax highlighting and a code view widget;
//! * [`launch`] – find and start NerlDesigner / NerlWorld from each other;
//! * [`assets`] – embedded logo, brand mark and app icon;
//! * [`icons`] – Phosphor icon codepoints (e.g. `icons::GRAPH`).
//!
//! ```ignore
//! nerl_theme::install(&ctx);                 // once: fonts + image loaders
//! nerl_theme::apply(&ctx, ThemeMode::Dark);  // whenever the mode changes
//! ```

pub mod anim;
pub mod assets;
pub mod code;
pub mod fonts;
pub mod launch;
pub mod logo;
pub mod paint;
pub mod palette;
pub mod roles;
pub mod sphere;
pub mod text;
pub mod visuals;
pub mod widgets;

pub use egui_phosphor::regular as icons;
pub use palette::{colors, Colors, ThemeMode};
pub use roles::{role_color, role_icon, role_sphere_color, Role};
pub use visuals::{apply, install};
