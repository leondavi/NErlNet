//! Worker backends: libtorch (primary) and ONNX Runtime.
//!
//! `infraType` is "torch"/"2" or "onnx"/"3". Older files with "0" are loaded
//! by Nerlnet as libtorch workers, so they are shown as libtorch here too.

use nerl_model::Worker;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Backend {
    Torch,
    Onnx,
}

impl Backend {
    pub fn of(w: &Worker) -> Backend {
        match w.infra_type.trim().to_ascii_lowercase().as_str() {
            "onnx" | "3" => Backend::Onnx,
            _ => Backend::Torch,
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            Backend::Torch => "libtorch",
            Backend::Onnx => "ONNX Runtime",
        }
    }
}

/// ONNX execution provider (`auto` when not set).
pub fn onnx_provider(w: &Worker) -> String {
    for key in ["execution_provider", "onnx_execution_provider", "provider"] {
        let v = w.train_param_str(key);
        if !v.is_empty() {
            return v;
        }
        if let Some(s) = w.extras.get(key).and_then(|v| v.as_str()) {
            return s.to_string();
        }
    }
    "auto".into()
}

/// Whether an ONNX worker only runs inference (no training phase updates).
pub fn onnx_inference_only(w: &Worker) -> bool {
    let flag = |s: &str| matches!(s.trim().to_ascii_lowercase().as_str(), "true" | "1" | "yes");
    for key in ["inference_only", "onnx_inference_only"] {
        let v = w.train_param_str(key);
        if !v.is_empty() {
            return flag(&v);
        }
        if let Some(v) = w.extras.get(key) {
            return v.as_bool().unwrap_or_else(|| v.as_str().is_some_and(flag));
        }
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn detects_backends_and_onnx_options() {
        let mut w = Worker::new_torch_default();
        assert_eq!(Backend::of(&w), Backend::Torch);
        w.infra_type = "3".into();
        assert_eq!(Backend::of(&w), Backend::Onnx);
        assert_eq!(onnx_provider(&w), "auto");
        w.train_params
            .insert("execution_provider".into(), json!("coreml"));
        w.train_params
            .insert("inference_only".into(), json!("true"));
        assert_eq!(onnx_provider(&w), "coreml");
        assert!(onnx_inference_only(&w));
        w.infra_type = "0".into();
        assert_eq!(Backend::of(&w), Backend::Torch);
    }
}
