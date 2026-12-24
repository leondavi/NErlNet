//! Generate a complete collaborative cluster (DC + connection map +
//! experiment) from a high-level [`ClusterSpec`] — the engine behind the
//! federated / collaborative cluster wizard.

use crate::collab::Collaboration;
use crate::conn::ConnectionMap;
use crate::dc::{Client, DcWorker, Device, DistributedConfig, Router, ServerCfg, Settings, Source};
use crate::defs;
use crate::exp::{Experiment, Phase, Scalar, SourcePiece};
use crate::project::Project;
use crate::worker::Worker;
use indexmap::IndexMap;
use serde_json::Value;
use std::net::Ipv4Addr;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum RouterTopology {
    /// One router linked to everything.
    Star,
    /// A root router on the first device and one router per other device.
    Tree,
}

#[derive(Clone, Debug, PartialEq)]
pub struct ClusterSpec {
    pub name: String,
    pub paradigm: String,
    pub strategy: String,
    pub strategy_params: IndexMap<String, Value>,
    /// Collaboration sections (`round`, `participation`, `privacy`, …).
    pub sections: IndexMap<String, IndexMap<String, Value>>,
    /// Number of client entities that host training workers.
    pub clients: usize,
    pub workers_per_client: usize,
    /// Hierarchical only: number of regional aggregators.
    pub aggregators: usize,
    pub devices: usize,
    /// IP of the first device; others increment the last octet.
    pub ip_base: String,
    pub topology: RouterTopology,
    pub base_port: u16,
    /// The single model shared by every member.
    pub model: Worker,
    pub batch_size: String,
    pub frequency: String,
    pub batches_per_source: String,
    pub csv_file_path: String,
    pub num_of_features: String,
    pub num_of_labels: String,
    /// Experiment `partitioning` section.
    pub partitioning: IndexMap<String, Value>,
}

impl Default for ClusterSpec {
    fn default() -> Self {
        ClusterSpec {
            name: "fed".into(),
            paradigm: "federated".into(),
            strategy: "fedavg".into(),
            strategy_params: IndexMap::new(),
            sections: IndexMap::from([("round".to_string(), IndexMap::from([("local_steps".to_string(), Value::from(50))]))]),
            clients: 4,
            workers_per_client: 1,
            aggregators: 2,
            devices: 1,
            ip_base: "127.0.0.1".into(),
            topology: RouterTopology::Star,
            base_port: 8081,
            model: Worker::new_torch_default(),
            batch_size: "50".into(),
            frequency: "100".into(),
            batches_per_source: "200".into(),
            csv_file_path: String::new(),
            num_of_features: "5".into(),
            num_of_labels: "3".into(),
            partitioning: IndexMap::from([("method".to_string(), Value::from("iid")), ("seed".to_string(), Value::from(7))]),
        }
    }
}

fn device_ip(base: &str, i: usize) -> String {
    match base.parse::<Ipv4Addr>() {
        Ok(ip) if i > 0 => {
            let o = ip.octets();
            let last = (o[3] as usize + i).min(254) as u8;
            Ipv4Addr::new(o[0], o[1], o[2], last).to_string()
        }
        _ => base.to_string(),
    }
}

/// Build the whole project.
pub fn generate(spec: &ClusterSpec) -> Project {
    let n_dev = spec.devices.max(1);
    let n_cli = spec.clients.max(1);
    let wpc = spec.workers_per_client.max(1);
    let mut port = spec.base_port;
    let mut next_port = || {
        let p = port.to_string();
        port = port.saturating_add(1);
        p
    };
    let mut dc = DistributedConfig {
        settings: Settings { frequency: spec.frequency.clone(), batch_size: spec.batch_size.clone(), ..Default::default() },
        main_server: ServerCfg { port: next_port(), ..Default::default() },
        api_server: ServerCfg { port: next_port(), ..Default::default() },
        ..Default::default()
    };
    for d in 0..n_dev {
        dc.devices.push(Device { name: format!("device_{}", d + 1), ipv4: device_ip(&spec.ip_base, d), ..Default::default() });
    }
    dc.devices[0].entities.extend([defs::MAIN_SERVER.to_string(), defs::API_SERVER.to_string()]);

    // routers
    let mut cm = ConnectionMap::default();
    dc.routers.push(Router { name: "router_1".into(), port: next_port(), policy: "0".into(), ..Default::default() });
    dc.devices[0].entities.push("router_1".into());
    cm.routers.insert("router_1".into(), vec![defs::MAIN_SERVER.into()]);
    let router_of_device =
        |d: usize| if spec.topology == RouterTopology::Tree && d > 0 { format!("router_{}", d + 1) } else { "router_1".to_string() };
    if spec.topology == RouterTopology::Tree {
        for d in 1..n_dev {
            let name = format!("router_{}", d + 1);
            dc.routers.push(Router { name: name.clone(), port: next_port(), policy: "0".into(), ..Default::default() });
            dc.devices[d].entities.push(name.clone());
            cm.routers.get_mut("router_1").expect("root").push(name.clone());
            cm.routers.insert(name, Vec::new());
        }
    }
    let link = |cm: &mut ConnectionMap, device: usize, entity: &str| {
        cm.routers.entry(router_of_device(device)).or_default().push(entity.to_string());
    };

    let mut model = spec.model.clone();
    model.distributed_system_type = "0".into();
    model.distributed_system_token = "none".into();
    model.distributed_system_args = String::new();
    let add_worker = |dc: &mut DistributedConfig, name: &str| {
        dc.workers.push(DcWorker { name: name.into(), model: model.clone(), ..Default::default() })
    };

    // coordinator worker (server / global / fuser) on its own client on device 0
    let coordinator = match spec.paradigm.as_str() {
        "federated" => Some("fed_server"),
        "hierarchical" => Some("global_server"),
        "fusion" => Some("fuser"),
        _ => None,
    };
    if let Some(cw) = coordinator {
        dc.clients.push(Client { name: "server_client".into(), port: next_port(), workers: vec![cw.into()], ..Default::default() });
        dc.devices[0].entities.push("server_client".into());
        link(&mut cm, 0, "server_client");
        add_worker(&mut dc, cw);
    }

    // training clients, one source each
    let client_device = |i: usize| if n_dev > 1 { 1 + i % (n_dev - 1) } else { 0 };
    let mut client_workers: Vec<Vec<String>> = Vec::new();
    for i in 0..n_cli {
        let cname = format!("client_{}", i + 1);
        let workers: Vec<String> =
            if wpc == 1 { vec![format!("worker_{}", i + 1)] } else { (1..=wpc).map(|j| format!("worker_{}_{j}", i + 1)).collect() };
        for w in &workers {
            add_worker(&mut dc, w);
        }
        dc.clients.push(Client { name: cname.clone(), port: next_port(), workers: workers.clone(), ..Default::default() });
        let d = client_device(i);
        dc.devices[d].entities.push(cname.clone());
        link(&mut cm, d, &cname);
        let sname = format!("source_{}", i + 1);
        dc.sources.push(Source {
            name: sname.clone(),
            port: next_port(),
            frequency: spec.frequency.clone(),
            policy: "0".into(),
            epochs: "1".into(),
            source_type: "0".into(),
            ..Default::default()
        });
        dc.devices[d].entities.push(sname.clone());
        link(&mut cm, d, &sname);
        client_workers.push(workers);
    }
    let trainers: Vec<String> = client_workers.iter().flatten().cloned().collect();

    // aggregators (hierarchical): one client per region
    let mut aggregators: IndexMap<String, Vec<String>> = IndexMap::new();
    if spec.paradigm == "hierarchical" {
        let k = spec.aggregators.clamp(1, n_cli);
        let per = n_cli.div_ceil(k);
        for g in 0..k {
            let members: Vec<String> = client_workers.iter().skip(g * per).take(per).flatten().cloned().collect();
            if members.is_empty() {
                continue;
            }
            let agg = format!("aggregator_{}", g + 1);
            let host = format!("aggregator_client_{}", g + 1);
            let d = client_device(g * per);
            add_worker(&mut dc, &agg);
            dc.clients.push(Client { name: host.clone(), port: next_port(), workers: vec![agg.clone()], ..Default::default() });
            dc.devices[d].entities.push(host.clone());
            link(&mut cm, d, &host);
            aggregators.insert(agg, members);
        }
    }

    // collaboration
    let mut c = Collaboration::new(&spec.name, &spec.paradigm);
    match spec.paradigm.as_str() {
        "federated" => {
            c.roles.server = Some(vec!["fed_server".into()]);
            c.roles.clients = Some(trainers.clone());
        }
        "hierarchical" => {
            c.roles.server = Some(vec!["global_server".into()]);
            c.roles.aggregators = Some(aggregators);
        }
        "gossip" => c.roles.peers = Some(trainers.clone()),
        "fusion" => {
            c.roles.members = Some(trainers.clone());
            c.roles.fuser = Some(vec!["fuser".into()]);
        }
        _ => {}
    }
    if !spec.strategy.is_empty() && matches!(spec.paradigm.as_str(), "federated" | "hierarchical") {
        c.strategy =
            Some(crate::collab::Strategy { name: spec.strategy.clone(), params: spec.strategy_params.clone(), ..Default::default() });
    }
    for (k, v) in &spec.sections {
        c.sections.insert(k.clone(), v.clone());
    }
    dc.collaborations.push(c);

    // experiment: each source feeds the workers of its client
    let batch: u64 = spec.batch_size.parse().unwrap_or(50);
    let nb: u64 = spec.batches_per_source.parse().unwrap_or(100);
    let span = batch * nb;
    let pieces = |offset: u64| -> Vec<SourcePiece> {
        client_workers
            .iter()
            .enumerate()
            .map(|(i, ws)| SourcePiece {
                source_name: format!("source_{}", i + 1),
                starting_sample: (offset + i as u64 * span).to_string(),
                num_of_batches: spec.batches_per_source.clone(),
                workers: ws.join(","),
                nerltensor_type: Some("float".into()),
                ..Default::default()
            })
            .collect()
    };
    let exp = Experiment {
        name: spec.name.clone(),
        experiment_type: "classification".into(),
        has_experiment_type: true,
        batch_size: Scalar::number(&spec.batch_size),
        csv_file_path: spec.csv_file_path.clone(),
        num_of_features: spec.num_of_features.clone(),
        num_of_labels: spec.num_of_labels.clone(),
        phases: vec![
            Phase { name: "training_phase".into(), phase_type: "training".into(), pieces: pieces(0), ..Default::default() },
            Phase {
                name: "prediction_phase".into(),
                phase_type: "prediction".into(),
                pieces: pieces(span * n_cli as u64),
                ..Default::default()
            },
        ],
        partitioning: if spec.partitioning.is_empty() { None } else { Some(spec.partitioning.clone()) },
        ..Default::default()
    };
    Project {
        dc_file: format!("dc_{}.json", spec.name),
        conn_file: format!("conn_{}.json", spec.name),
        exp_file: format!("exp_{}.json", spec.name),
        dc: Some(dc),
        conn: Some(cm),
        exp: Some(exp),
        workers: Vec::new(),
    }
}

/// A ready-made collaborative cluster recipe.
pub struct CollabPreset {
    pub name: &'static str,
    pub description: &'static str,
    pub build: fn() -> ClusterSpec,
}

fn sec(pairs: &[(&str, &[(&str, Value)])]) -> IndexMap<String, IndexMap<String, Value>> {
    pairs.iter().map(|(s, kv)| (s.to_string(), kv.iter().map(|(k, v)| (k.to_string(), v.clone())).collect())).collect()
}

pub const COLLAB_PRESETS: &[CollabPreset] = &[
    CollabPreset {
        name: "FedAvg · 4 clients",
        description: "Classic federated averaging: one server, four clients, IID data.",
        build: || ClusterSpec { name: "fedavg4".into(), ..Default::default() },
    },
    CollabPreset {
        name: "FedAdam · non-IID",
        description: "Server-side Adam for heterogeneous clients; Dirichlet(α=0.3) label skew.",
        build: || ClusterSpec {
            name: "fedadam_noniid".into(),
            strategy: "fedadam".into(),
            strategy_params: IndexMap::from([
                ("server_lr".to_string(), Value::from(0.01)),
                ("beta1".to_string(), Value::from(0.9)),
                ("beta2".to_string(), Value::from(0.99)),
                ("tau".to_string(), Value::from(0.001)),
            ]),
            clients: 6,
            partitioning: IndexMap::from([
                ("method".to_string(), Value::from("dirichlet")),
                ("alpha".to_string(), Value::from(0.3)),
                ("seed".to_string(), Value::from(7)),
            ]),
            ..Default::default()
        },
    },
    CollabPreset {
        name: "Robust · median",
        description: "Coordinate-wise median aggregation: tolerates Byzantine clients while fewer than half are faulty.",
        build: || ClusterSpec { name: "robust_median".into(), strategy: "median".into(), clients: 7, ..Default::default() },
    },
    CollabPreset {
        name: "DP-FedAvg",
        description: "Central differential privacy: clipped updates + Gaussian noise, 50% client sampling.",
        build: || ClusterSpec {
            name: "dp_fedavg".into(),
            clients: 8,
            sections: sec(&[
                ("round", &[("local_steps", Value::from(50))]),
                (
                    "participation",
                    &[
                        ("fraction", Value::from(0.5)),
                        ("min_clients", Value::from(2)),
                        ("deadline_ms", Value::from(30000)),
                        ("seed", Value::from(7)),
                    ],
                ),
                ("privacy", &[("mode", Value::from("central")), ("clip_norm", Value::from(1.0)), ("noise_multiplier", Value::from(1.1))]),
            ]),
            ..Default::default()
        },
    },
    CollabPreset {
        name: "Hierarchical · edge → cloud",
        description: "Eight edge clients, two regional aggregators, one global server over a two-level router tree.",
        build: || ClusterSpec {
            name: "edge_cloud".into(),
            paradigm: "hierarchical".into(),
            clients: 8,
            aggregators: 2,
            devices: 3,
            ip_base: "192.168.1.100".into(),
            topology: RouterTopology::Tree,
            ..Default::default()
        },
    },
    CollabPreset {
        name: "Gossip · ring",
        description: "Serverless decentralised averaging between neighbours on a ring.",
        build: || ClusterSpec {
            name: "gossip_ring".into(),
            paradigm: "gossip".into(),
            strategy: String::new(),
            clients: 6,
            sections: sec(&[
                ("round", &[("local_steps", Value::from(20))]),
                ("topology", &[("graph", Value::from("ring")), ("degree", Value::from(2)), ("mix_every_steps", Value::from(20))]),
            ]),
            ..Default::default()
        },
    },
    CollabPreset {
        name: "Fusion · ensemble",
        description: "Members train on their own slices; a fuser combines them (generalises tiles).",
        build: || ClusterSpec {
            name: "fusion_ens".into(),
            paradigm: "fusion".into(),
            strategy: String::new(),
            clients: 4,
            ..Default::default()
        },
    },
];

#[cfg(test)]
mod tests {
    use super::*;
    use crate::validate::Severity;

    #[test]
    fn presets_generate_valid_projects() {
        for p in COLLAB_PRESETS {
            let proj = generate(&(p.build)());
            let errors: Vec<_> = proj.validate().into_iter().filter(|i| i.severity == Severity::Error).collect();
            assert!(errors.is_empty(), "{}: {errors:#?}", p.name);
            // ports are unique cluster-wide
            let dc = proj.dc.as_ref().unwrap();
            let mut ports: Vec<String> = dc.entity_names().iter().filter_map(|e| dc.entity_port(e)).collect();
            let n = ports.len();
            ports.sort();
            ports.dedup();
            assert_eq!(ports.len(), n, "{}", p.name);
            // all members share one model
            assert_eq!(dc.models().len(), 1, "{}", p.name);
        }
    }

    #[test]
    fn hierarchical_shape() {
        let p = generate(&(COLLAB_PRESETS[4].build)());
        let dc = p.dc.unwrap();
        let c = &dc.collaborations[0];
        assert_eq!(c.roles.aggregators.as_ref().unwrap().len(), 2);
        assert_eq!(dc.routers.len(), 3);
        assert!(p.conn.unwrap().unreachable_from_main(&dc).is_empty());
    }

    #[test]
    fn generated_names_are_self_explanatory() {
        let fed = generate(&(COLLAB_PRESETS[0].build)());
        let dc = fed.dc.expect("dc");
        assert_eq!(dc.devices[0].name, "device_1");
        assert_eq!(dc.routers[0].name, "router_1");
        assert!(dc.clients.iter().any(|c| c.name == "client_1"));
        assert!(dc.sources.iter().any(|s| s.name == "source_1"));
        assert!(dc.workers.iter().any(|w| w.name == "worker_1"));
        assert!(dc.workers.iter().any(|w| w.name == "fed_server"));
        assert!(dc.clients.iter().any(|c| c.name == "server_client" && c.workers == ["fed_server"]));
        let exp = fed.exp.expect("exp");
        assert!(exp.phases[0].pieces.iter().all(|p| p.source_name.starts_with("source_")));
        for p in COLLAB_PRESETS {
            let g = generate(&(p.build)());
            let dc = g.dc.expect("dc");
            for n in dc.all_names() {
                assert!(n.contains('_') || n == "mainServer" || n == "apiServer" || n == "fuser", "{}: short name {n}", p.name);
            }
        }
    }
}
