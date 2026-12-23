//! Source driver arguments (`args` of a DC source):
//! `driver=udp;port=5555;shape=1x5x1`.
//!
//! The driver catalogue mirrors the parameters read by
//! `src_cpp/source/drivers/*.cpp`. Unknown keys are preserved.

use indexmap::IndexMap;

/// One configurable driver field: `(key, default, help)`.
pub type FieldDef = (&'static str, &'static str, &'static str);

pub struct DriverDef {
    pub name: &'static str,
    pub title: &'static str,
    pub help: &'static str,
    pub fields: &'static [FieldDef],
}

pub const COMMON_FIELDS: &[FieldDef] = &[
    ("shape", "", "Sample shape, e.g. 1x5x1 (features x rows x channels)"),
    ("dtype", "float", "Nerltensor element type: float | double | int32 | int16 | uint8"),
];

pub const DRIVERS: &[DriverDef] = &[
    DriverDef {
        name: "csv",
        title: "CSV file",
        help: "Streams rows of a local CSV file",
        fields: &[
            ("file", "", "Path to the CSV file on the source device"),
            ("delimiter", ",", "Column delimiter"),
            ("skip_header", "0", "Skip the first row"),
            ("start_row", "0", "First row to stream"),
            ("rows", "0", "Rows to stream (0 = all)"),
            ("loop", "0", "Restart from the beginning at EOF"),
            ("sample_size", "0", "Values per sample (0 = row width)"),
        ],
    },
    DriverDef {
        name: "synthetic",
        title: "Synthetic generator",
        help: "Generates labelled synthetic samples (also camDummy)",
        fields: &[
            ("features", "5", "Features per sample"),
            ("classes", "3", "Number of classes"),
            ("pattern", "gaussian", "gaussian | sine | ramp | uniform"),
            ("noise", "0.05", "Noise amplitude"),
            ("spread", "1.0", "Distance between class centres"),
            ("seed", "42", "Random seed"),
            ("count", "0", "Samples to generate (0 = endless)"),
            ("rate_hz", "100.0", "Generation rate"),
            ("labels", "1", "Append one-hot labels"),
        ],
    },
    DriverDef {
        name: "udp",
        title: "UDP stream",
        help: "Robots/sensors push framed samples over UDP",
        fields: &[("port", "5555", "UDP port to listen on"), ("bind", "0.0.0.0", "Bind address")],
    },
    DriverDef {
        name: "tcp",
        title: "TCP stream",
        help: "Robots/sensors push framed samples over TCP",
        fields: &[
            ("port", "5556", "TCP port to listen on"),
            ("bind", "0.0.0.0", "Bind address"),
            ("max_clients", "16", "Concurrent producers"),
            ("max_frame_mb", "64", "Largest accepted frame (MiB)"),
        ],
    },
    DriverDef {
        name: "push",
        title: "Push inbox (HTTP/API)",
        help: "Samples pushed through the source API into an in-memory inbox",
        fields: &[("inbox", "4096", "Inbox capacity (samples)"), ("overflow", "drop_oldest", "drop_oldest | drop_newest | block")],
    },
    DriverDef {
        name: "camera",
        title: "Camera (OpenCV)",
        help: "Captures frames from a camera device",
        fields: &[
            ("device", "0", "Camera index or URL"),
            ("width", "64", "Frame width"),
            ("height", "64", "Frame height"),
            ("gray", "0", "Convert to grayscale"),
            ("flip", "0", "Mirror horizontally"),
            ("normalize", "1", "Scale pixels to [0,1]"),
            ("layout", "chw", "chw | hwc"),
            ("rate_hz", "0.0", "Capture rate (0 = camera rate)"),
        ],
    },
    DriverDef {
        name: "plugin",
        title: "Custom plugin (.so/.dylib)",
        help: "Loads a user sensor library implementing nerlnet_sensor.h",
        fields: &[("path", "", "Path to the plugin shared library")],
    },
];

pub fn driver(name: &str) -> Option<&'static DriverDef> {
    let n = name.to_ascii_lowercase();
    let n = match n.as_str() {
        "camdummy" | "dummy" => "synthetic",
        "opencv" => "camera",
        "http" => "push",
        other => other,
    };
    DRIVERS.iter().find(|d| d.name == n)
}

/// Parsed `key=value;...` arguments; order and unknown keys preserved.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct SourceArgs {
    pub values: IndexMap<String, String>,
}

impl SourceArgs {
    pub fn parse(s: &str) -> SourceArgs {
        let mut values = IndexMap::new();
        for part in s.split(';').map(str::trim).filter(|p| !p.is_empty()) {
            match part.split_once('=') {
                Some((k, v)) => values.insert(k.trim().to_string(), v.trim().to_string()),
                None => values.insert(part.to_string(), String::new()),
            };
        }
        SourceArgs { values }
    }

    pub fn format(&self) -> String {
        self.values.iter().filter(|(_, v)| !v.is_empty()).map(|(k, v)| format!("{k}={v}")).collect::<Vec<_>>().join(";")
    }

    pub fn driver(&self) -> Option<&str> {
        self.values.get("driver").map(String::as_str).filter(|s| !s.is_empty())
    }

    pub fn get(&self, k: &str) -> &str {
        self.values.get(k).map(String::as_str).unwrap_or("")
    }

    pub fn set(&mut self, k: &str, v: &str) {
        if k == "driver" {
            self.values.shift_insert(0, k.to_string(), v.to_string());
        } else {
            self.values.insert(k.to_string(), v.to_string());
        }
    }

    /// Problems with the arguments (empty = fine).
    pub fn problems(&self) -> Vec<String> {
        let mut out = Vec::new();
        match self.driver() {
            None => out.push("sensor source needs a 'driver' (csv, synthetic, udp, tcp, push, camera, plugin)".into()),
            Some(d) => match driver(d) {
                None => out.push(format!("unknown driver '{d}'")),
                Some(def) => {
                    if def.name == "plugin" && self.get("path").is_empty() && self.get("plugin").is_empty() {
                        out.push("plugin driver needs 'path'".into());
                    }
                    if def.name == "csv" && self.get("file").is_empty() && self.get("path").is_empty() {
                        out.push("csv driver needs 'file'".into());
                    }
                    if matches!(def.name, "udp" | "tcp" | "push" | "plugin") && self.get("shape").is_empty() {
                        out.push(format!("{} driver needs 'shape' (e.g. 1x5x1)", def.name));
                    }
                    if !self.get("port").is_empty() && self.get("port").parse::<u16>().map(|p| p == 0).unwrap_or(true) {
                        out.push(format!("invalid port '{}'", self.get("port")));
                    }
                }
            },
        }
        let shape = self.get("shape");
        if !shape.is_empty() && !shape.split('x').all(|p| p.parse::<u64>().map(|n| n > 0).unwrap_or(false)) {
            out.push(format!("invalid shape '{shape}' (use e.g. 1x5x1)"));
        }
        out
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn roundtrip_and_unknown_keys() {
        let a = SourceArgs::parse("driver=udp; port=5555;shape=1x5x1;custom=7");
        assert_eq!(a.format(), "driver=udp;port=5555;shape=1x5x1;custom=7");
        assert!(a.problems().is_empty());
        assert!(!SourceArgs::parse("driver=plugin").problems().is_empty());
        assert!(!SourceArgs::parse("port=1").problems().is_empty());
        assert_eq!(driver("camDummy").unwrap().name, "synthetic");
    }
}
