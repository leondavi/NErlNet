//! Regression tests for review findings (each failed before its fix).

use nerl_model::torch_spec;
use nerl_model::validate::{validate_conn, validate_dc, validate_worker, Severity};
use nerl_model::{DistributedConfig, Worker};

/// Specs the C++ parser accepts ('#' comments, arguments over several lines)
/// parse, and formatting them keeps every layer (the torch editor used to
/// write back `format(parse(spec).unwrap_or_default())`, i.e. "").
#[test]
fn f1_cpp_valid_specs_parse_and_survive_the_editor() {
    let specs = [
        ("# mlp\nLinear(IN=4, out=2); # hidden\n ReLU;", 2), // torch_bridge_tests.cpp input
        ("linear(in=5,\n       out=3); relu()", 2),
        ("linear(in=5,out=3) # first layer\nrelu()", 2),
    ];
    for (spec, n) in specs {
        let layers = torch_spec::parse(spec).unwrap_or_else(|e| panic!("{spec:?}: {e}"));
        assert_eq!(layers.len(), n, "{spec:?}");
        assert!(!torch_spec::format(&layers).is_empty());
        let w =
            Worker { infra_type: "torch".into(), distributed_system_type: "0".into(), torch_model_spec: spec.into(), ..Default::default() };
        let spec_errors: Vec<String> = validate_worker(&w)
            .into_iter()
            .filter(|i| i.severity == Severity::Error && i.message.to_lowercase().contains("layer"))
            .map(|i| i.message)
            .collect();
        assert!(!spec_errors.iter().any(|m| m.contains("line ")), "{spec:?}: {spec_errors:?}");
    }
}

/// Specs the C++ parser rejects are rejected (duplicate keys, a stray ')'
/// inside a value / a missing ';').
#[test]
fn f3_cpp_invalid_specs_are_rejected() {
    assert!(torch_spec::parse("linear(in=5,in=7,out=3)").unwrap_err().message.contains("duplicate key 'in'"));
    assert!(torch_spec::parse("linear(in=5,out=3) relu()").is_err());
    assert!(torch_spec::parse("linear(in=,out=3)").unwrap_err().message.contains("missing value"));
}

const SHARED_KEY_DC: &str = r#"{
    "nerlnetSettings": {"frequency": "100", "batchSize": "50"},
    "mainServer": {"port": "8081", "args": ""},
    "apiServer": {"port": "8082", "args": ""},
    "devices": [{"name": "pc1", "ipv4": "127.0.0.1", "entities": "c1,mainServer,apiServer"}],
    "routers": [], "sources": [],
    "clients": [{"name": "c1", "port": "8083", "workers": "w1,w2"}],
    "workers": [{"name": "w1", "model_sha": "torch_v1"}, {"name": "w2", "model_sha": "torch_v1"}],
    "model_sha": {"torch_v1": {"infraType": "torch", "distributedSystemType": "0",
        "distributedSystemArgs": "", "distributedSystemToken": "none",
        "torch_model_spec": "linear(in=5,out=3)", "train_params": {"lr": "0.001"}}}
}"#;

/// Editing one worker of a shared custom key never changes the other
/// worker's model on save: the unchanged model keeps the key, the edited one
/// gets its own.
#[test]
fn f2_shared_custom_key_is_not_merged_on_save() {
    let (mut dc, w) = DistributedConfig::from_json_str(SHARED_KEY_DC).unwrap();
    assert!(w.is_empty());
    dc.workers[0].model.train_params.insert("lr".into(), "0.5".into());
    let saved = dc.to_json_string(true);
    let (dc2, _) = DistributedConfig::from_json_str(&saved).unwrap();
    assert_eq!(dc2.workers[0].model.train_param_str("lr"), "0.5");
    assert_eq!(dc2.workers[1].model.train_param_str("lr"), "0.001");
    let v: serde_json::Value = serde_json::from_str(&saved).unwrap();
    assert_eq!(v["workers"][1]["model_sha"], "torch_v1", "the unchanged model keeps the custom key");
    assert_ne!(v["workers"][0]["model_sha"], "torch_v1");
    assert_eq!(v["model_sha"].as_object().unwrap().len(), 2);
    assert!(validate_dc(&dc).iter().any(|i| i.severity == Severity::Warning && i.message.contains("saved under its own key")));
    // editing both alike keeps one shared key
    let (mut dc, _) = DistributedConfig::from_json_str(SHARED_KEY_DC).unwrap();
    for w in &mut dc.workers {
        w.model.train_params.insert("lr".into(), "0.5".into());
    }
    let v: serde_json::Value = serde_json::from_str(&dc.to_json_string(true)).unwrap();
    assert_eq!(v["workers"][0]["model_sha"], v["workers"][1]["model_sha"]);
    assert_eq!(v["model_sha"].as_object().unwrap().len(), 1);
}

/// A worker whose model is missing or unreadable keeps its reference (and
/// the unreadable entry) verbatim, is reported as an error, and no OpenNN
/// model is invented.
#[test]
fn f4_missing_model_is_kept_and_reported() {
    let text = r#"{
        "nerlnetSettings": {"frequency": "100", "batchSize": "50"},
        "mainServer": {"port": "8081", "args": ""}, "apiServer": {"port": "8082", "args": ""},
        "devices": [], "routers": [], "sources": [], "clients": [],
        "workers": [{"name": "w1", "model_sha": "typo_key"}, {"name": "w2", "model_sha": "broken"}],
        "model_sha": {"torch_v1": {"infraType": "torch", "torch_model_spec": "linear(in=5,out=3)"},
                      "broken": {"no": "model keys"}}
    }"#;
    let (dc, warnings) = DistributedConfig::from_json_str(text).unwrap();
    assert_eq!(warnings.len(), 2, "{warnings:?}");
    let out: serde_json::Value = serde_json::from_str(&dc.to_json_string(false)).unwrap();
    assert_eq!(out["workers"][0]["model_sha"], "typo_key");
    assert_eq!(out["workers"][1]["model_sha"], "broken");
    assert!(out["model_sha"].get("typo_key").is_none());
    assert_eq!(out["model_sha"]["broken"], serde_json::json!({"no": "model keys"}));
    assert!(out["model_sha"].as_object().unwrap().values().all(|m| m["infraType"] != "0"), "no invented OpenNN model");
    let errors: Vec<String> = validate_dc(&dc).into_iter().filter(|i| i.severity == Severity::Error).map(|i| i.message).collect();
    assert!(errors.iter().any(|m| m.contains("'typo_key' is missing")), "{errors:?}");
    assert!(errors.iter().any(|m| m.contains("'broken' cannot be read")), "{errors:?}");
    // picking a real model clears it
    let (mut dc, _) = DistributedConfig::from_json_str(text).unwrap();
    dc.workers[0].model = Worker::new_torch_default();
    let out: serde_json::Value = serde_json::from_str(&dc.to_json_string(false)).unwrap();
    assert_ne!(out["workers"][0]["model_sha"], "typo_key");
}

/// Renaming or removing an entity updates `linksProperties` too, and
/// validation catches entries whose endpoints are not adjacent.
#[test]
fn f5_rename_updates_links_properties() {
    use nerl_model::project::Project;
    let mut p = Project::new_default("demo");
    let mut conn_v = p.conn.as_ref().unwrap().to_value();
    conn_v["linksProperties"] = serde_json::json!({"router_1->client_1": {"latencyMs": 20}});
    p.conn = Some(nerl_model::ConnectionMap::from_value(&conn_v).unwrap());
    p.rename("client_1", "client_a");
    let out = p.conn.as_ref().unwrap().to_value();
    assert!(out["connectionsMap"]["router_1"].as_array().unwrap().iter().any(|e| e == "client_a"));
    assert!(out["linksProperties"].get("router_1->client_1").is_none());
    assert_eq!(out["linksProperties"]["router_1->client_a"]["latencyMs"], 20);
    assert!(validate_conn(p.conn.as_ref().unwrap(), p.dc.as_ref().unwrap()).iter().all(|i| i.severity != Severity::Error));
    p.remove_entity("client_a");
    assert!(p.conn.as_ref().unwrap().to_value().get("linksProperties").is_none());
    // a stale key written by hand is an error
    let mut conn_v = Project::new_default("demo").conn.unwrap().to_value();
    conn_v["linksProperties"] = serde_json::json!({"router_1->ghost": {"latencyMs": 20}});
    let cm = nerl_model::ConnectionMap::from_value(&conn_v).unwrap();
    let dc = DistributedConfig::new_default();
    assert!(validate_conn(&cm, &dc).iter().any(|i| i.severity == Severity::Error && i.message.contains("unknown entity ghost")));
}
