//! Distributed configuration (`dc_*.json`), compatible with
//! `JsonDistributedConfig.export_dc_json()` in NerlPlanner.
//!
//! # The main server and its API endpoint
//!
//! The file keeps a top-level `apiServer` section (port, args) and lists
//! `apiServer` among a device's entities, and the Python ApiServer still runs
//! as its own process on its own port. It is, however, the way to talk to the
//! main server, so the model treats it as **part of the main server**: placing,
//! moving or removing either one moves both ([`DistributedConfig::set_main_server_device`]),
//! new configurations always put them on one device, and the UIs show a
//! single "Main Server" node with an API endpoint. A loaded file that places
//! them on different devices is kept exactly as written; validation warns and
//! offers [`DistributedConfig::colocate_api_with_main_server`] as the fix.

use crate::collab::Collaboration;
use crate::defs;
use crate::pyjson::{self, scalar_to_string};
use crate::worker::Worker;
use crate::ModelError;
use indexmap::IndexMap;
use serde_json::{Map, Value};

pub type Extras = IndexMap<String, Value>;

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Settings {
    pub frequency: String,
    pub batch_size: String,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct ServerCfg {
    pub port: String,
    pub args: String,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Device {
    pub name: String,
    pub ipv4: String,
    pub entities: Vec<String>,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Router {
    pub name: String,
    pub port: String,
    pub policy: String,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Source {
    pub name: String,
    pub port: String,
    pub frequency: String,
    pub policy: String,
    pub epochs: String,
    pub source_type: String,
    /// Driver spec for sensor sources (`driver=udp;port=5555;...`), optional.
    pub args: String,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct Client {
    pub name: String,
    pub port: String,
    pub workers: Vec<String>,
    pub extras: Extras,
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct DcWorker {
    pub name: String,
    pub model: Worker,
    pub extras: Extras,
    /// The `model_sha` key this worker named when its model was missing or
    /// unreadable. While `model` is still the placeholder
    /// ([`DcWorker::placeholder_model`]) the key is written back unchanged and
    /// no model is invented; replacing the model clears the problem.
    pub unresolved_model: Option<String>,
}

impl DcWorker {
    /// Stand-in model shown for a worker whose model could not be loaded.
    pub fn placeholder_model() -> Worker {
        Worker::new_default()
    }

    /// The original key, while the model is still the placeholder.
    pub fn unresolved_key(&self) -> Option<&str> {
        self.unresolved_model.as_deref().filter(|_| self.model == Self::placeholder_model())
    }
}

/// Entities of one device listening on the same port.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PortConflict {
    pub port: String,
    pub entities: Vec<String>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum EntityKind {
    MainServer,
    ApiServer,
    Router,
    Source,
    Client,
}

impl EntityKind {
    pub fn label(self) -> &'static str {
        match self {
            EntityKind::MainServer => "Main Server",
            EntityKind::ApiServer => "Main Server API",
            EntityKind::Router => "Router",
            EntityKind::Source => "Source",
            EntityKind::Client => "Client",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Default)]
pub struct DistributedConfig {
    pub settings: Settings,
    pub main_server: ServerCfg,
    /// The main server's API endpoint (`apiServer` in the file). Prefer
    /// [`DistributedConfig::api_endpoint`] / [`DistributedConfig::set_api_port`].
    pub api_server: ServerCfg,
    pub devices: Vec<Device>,
    pub routers: Vec<Router>,
    pub sources: Vec<Source>,
    pub clients: Vec<Client>,
    pub workers: Vec<DcWorker>,
    /// `model_sha` entries that no worker references (kept on export).
    pub unreferenced_models: IndexMap<String, Worker>,
    /// Federated / hierarchical / gossip / fusion groups (optional section).
    pub collaborations: Vec<Collaboration>,
    /// `model_sha` entries that could not be read, kept verbatim on export.
    pub invalid_models: IndexMap<String, Value>,
    pub extras: Extras,
}

/// How messages name an entity: `apiServer` reads as the main server's API
/// endpoint (it is part of the main server), every other name as written.
pub fn display_name(name: &str) -> String {
    if name == defs::API_SERVER {
        "the main server's API endpoint".to_string()
    } else {
        name.to_string()
    }
}

const TOP_KEYS: &[&str] =
    &["nerlnetSettings", "mainServer", "apiServer", "devices", "routers", "sources", "clients", "workers", "model_sha", "collaborations"];

fn take_extras(obj: &Map<String, Value>, known: &[&str]) -> Extras {
    obj.iter().filter(|(k, _)| !known.contains(&k.as_str())).map(|(k, v)| (k.clone(), v.clone())).collect()
}

fn field(obj: &Map<String, Value>, key: &str) -> String {
    obj.get(key).map(scalar_to_string).unwrap_or_default()
}

fn split_list(s: &str) -> Vec<String> {
    s.split(',').map(|x| x.trim().to_string()).filter(|x| !x.is_empty()).collect()
}

fn objects<'a>(top: &'a Map<String, Value>, key: &str) -> Vec<&'a Map<String, Value>> {
    top.get(key).and_then(Value::as_array).map(|a| a.iter().filter_map(Value::as_object).collect()).unwrap_or_default()
}

fn extend(m: &mut Map<String, Value>, extras: &Extras) {
    for (k, v) in extras {
        if !m.contains_key(k) {
            m.insert(k.clone(), v.clone());
        }
    }
}

impl DistributedConfig {
    /// A minimal, valid single-device cluster.
    /// A single-machine cluster with readable names: device_1 on 127.0.0.1
    /// with the main server, router_1, source_1 and client_1 hosting worker_1.
    pub fn new_default() -> DistributedConfig {
        DistributedConfig {
            settings: Settings { frequency: "100".into(), batch_size: "50".into(), ..Default::default() },
            main_server: ServerCfg { port: "8081".into(), ..Default::default() },
            api_server: ServerCfg { port: "8082".into(), ..Default::default() },
            devices: vec![Device {
                name: "device_1".into(),
                ipv4: "127.0.0.1".into(),
                entities: ["client_1", "router_1", "source_1", defs::API_SERVER, defs::MAIN_SERVER].iter().map(|s| s.to_string()).collect(),
                ..Default::default()
            }],
            routers: vec![Router { name: "router_1".into(), port: "8086".into(), policy: "0".into(), ..Default::default() }],
            sources: vec![Source {
                name: "source_1".into(),
                port: "8085".into(),
                frequency: "100".into(),
                policy: "0".into(),
                epochs: "1".into(),
                source_type: "0".into(),
                ..Default::default()
            }],
            clients: vec![Client { name: "client_1".into(), port: "8083".into(), workers: vec!["worker_1".into()], ..Default::default() }],
            workers: vec![DcWorker { name: "worker_1".into(), model: Worker::new_torch_default(), ..Default::default() }],
            ..Default::default()
        }
    }

    pub fn from_json_str(text: &str) -> Result<(DistributedConfig, Vec<String>), ModelError> {
        let v: Value = serde_json::from_str(text)?;
        DistributedConfig::from_value(&v)
    }

    /// Parse a DC. Recoverable problems are returned as warnings.
    pub fn from_value(v: &Value) -> Result<(DistributedConfig, Vec<String>), ModelError> {
        let top = v.as_object().ok_or_else(|| ModelError::Format("DC must be a JSON object".into()))?;
        if !top.contains_key("nerlnetSettings") && !top.contains_key("devices") {
            return Err(ModelError::Format("not a distributed config (no nerlnetSettings/devices)".into()));
        }
        let mut warnings = Vec::new();
        let mut dc = DistributedConfig { extras: take_extras(top, TOP_KEYS), ..Default::default() };
        if let Some(s) = top.get("nerlnetSettings").and_then(Value::as_object) {
            dc.settings = Settings {
                frequency: field(s, "frequency"),
                batch_size: field(s, "batchSize"),
                extras: take_extras(s, &["frequency", "batchSize"]),
            };
        } else {
            warnings.push("missing nerlnetSettings".into());
        }
        for (key, slot) in [("mainServer", &mut dc.main_server), ("apiServer", &mut dc.api_server)] {
            match top.get(key).and_then(Value::as_object) {
                Some(s) => *slot = ServerCfg { port: field(s, "port"), args: field(s, "args"), extras: take_extras(s, &["port", "args"]) },
                None => warnings.push(format!("missing {key}")),
            }
        }
        for d in objects(top, "devices") {
            dc.devices.push(Device {
                name: field(d, "name"),
                ipv4: field(d, "ipv4"),
                entities: split_list(&field(d, "entities")),
                extras: take_extras(d, &["name", "ipv4", "entities"]),
            });
        }
        for r in objects(top, "routers") {
            dc.routers.push(Router {
                name: field(r, "name"),
                port: field(r, "port"),
                policy: field(r, "policy"),
                extras: take_extras(r, &["name", "port", "policy"]),
            });
        }
        for s in objects(top, "sources") {
            dc.sources.push(Source {
                name: field(s, "name"),
                port: field(s, "port"),
                frequency: field(s, "frequency"),
                policy: field(s, "policy"),
                epochs: field(s, "epochs"),
                source_type: field(s, "type"),
                args: field(s, "args"),
                extras: take_extras(s, &["name", "port", "frequency", "policy", "epochs", "type", "args"]),
            });
        }
        for c in objects(top, "clients") {
            dc.clients.push(Client {
                name: field(c, "name"),
                port: field(c, "port"),
                workers: split_list(&field(c, "workers")),
                extras: take_extras(c, &["name", "port", "workers"]),
            });
        }
        let models = top.get("model_sha").and_then(Value::as_object).cloned().unwrap_or_default();
        let mut referenced = std::collections::HashSet::new();
        for w in objects(top, "workers") {
            let name = field(w, "name");
            let sha = field(w, "model_sha");
            referenced.insert(sha.clone());
            let (model, unresolved_model) = match models.get(&sha) {
                Some(m) => match Worker::from_value_with_sha(m, Some(&sha)) {
                    Ok(model) => (model, None),
                    Err(e) => {
                        warnings.push(format!("worker '{name}': model {sha} is invalid ({e}); it is kept as written"));
                        dc.invalid_models.insert(sha.clone(), m.clone());
                        (DcWorker::placeholder_model(), Some(sha.clone()))
                    }
                },
                None => {
                    warnings.push(format!("worker '{name}': model_sha '{sha}' not found; the reference is kept as written"));
                    (DcWorker::placeholder_model(), Some(sha.clone()))
                }
            };
            dc.workers.push(DcWorker { name, model, extras: take_extras(w, &["name", "model_sha"]), unresolved_model });
        }
        for (sha, m) in &models {
            if !referenced.contains(sha) {
                match Worker::from_value_with_sha(m, Some(sha)) {
                    Ok(model) => {
                        dc.unreferenced_models.insert(sha.clone(), model);
                    }
                    Err(e) => {
                        warnings.push(format!("model_sha '{sha}' is invalid ({e}); it is kept as written"));
                        dc.invalid_models.insert(sha.clone(), m.clone());
                    }
                }
            }
        }
        if let Some(list) = top.get("collaborations").and_then(Value::as_array) {
            for (i, c) in list.iter().enumerate() {
                match Collaboration::from_value(c) {
                    Some(mut c) => {
                        // parameter names of NerlDesigner < 1.7.3 the runtime never read
                        let name = c.name.clone();
                        if let Some(s) = c.strategy.as_mut() {
                            warnings.extend(crate::collab::migrate_strategy_params(&name, s));
                        }
                        dc.collaborations.push(c)
                    }
                    None => warnings.push(format!("collaborations[{i}] is not an object and was dropped")),
                }
            }
        }
        Ok((dc, warnings))
    }

    /// Serialise in NerlPlanner's exact key order.
    pub fn to_value(&self, documentation: bool) -> Value {
        let s = |x: &str| Value::String(x.to_string());
        let mut top = Map::new();
        let mut settings = Map::new();
        settings.insert("frequency".into(), s(&self.settings.frequency));
        settings.insert("batchSize".into(), s(&self.settings.batch_size));
        extend(&mut settings, &self.settings.extras);
        top.insert("nerlnetSettings".into(), Value::Object(settings));
        for (key, srv) in [("mainServer", &self.main_server), ("apiServer", &self.api_server)] {
            let mut m = Map::new();
            m.insert("port".into(), s(&srv.port));
            m.insert("args".into(), s(&srv.args));
            extend(&mut m, &srv.extras);
            top.insert(key.into(), Value::Object(m));
        }
        let arr = |items: Vec<Map<String, Value>>| Value::Array(items.into_iter().map(Value::Object).collect());
        top.insert(
            "devices".into(),
            arr(self
                .devices
                .iter()
                .map(|d| {
                    let mut m = Map::new();
                    m.insert("name".into(), s(&d.name));
                    m.insert("ipv4".into(), s(&d.ipv4));
                    m.insert("entities".into(), s(&d.entities.join(",")));
                    extend(&mut m, &d.extras);
                    m
                })
                .collect()),
        );
        top.insert(
            "routers".into(),
            arr(self
                .routers
                .iter()
                .map(|r| {
                    let mut m = Map::new();
                    m.insert("name".into(), s(&r.name));
                    m.insert("port".into(), s(&r.port));
                    m.insert("policy".into(), s(&r.policy));
                    extend(&mut m, &r.extras);
                    m
                })
                .collect()),
        );
        top.insert(
            "sources".into(),
            arr(self
                .sources
                .iter()
                .map(|x| {
                    let mut m = Map::new();
                    m.insert("name".into(), s(&x.name));
                    m.insert("port".into(), s(&x.port));
                    m.insert("frequency".into(), s(&x.frequency));
                    m.insert("policy".into(), s(&x.policy));
                    m.insert("epochs".into(), s(&x.epochs));
                    m.insert("type".into(), s(&x.source_type));
                    if !x.args.trim().is_empty() {
                        m.insert("args".into(), s(x.args.trim()));
                    }
                    extend(&mut m, &x.extras);
                    m
                })
                .collect()),
        );
        top.insert(
            "clients".into(),
            arr(self
                .clients
                .iter()
                .map(|c| {
                    let mut m = Map::new();
                    m.insert("name".into(), s(&c.name));
                    m.insert("port".into(), s(&c.port));
                    m.insert("workers".into(), s(&c.workers.join(",")));
                    extend(&mut m, &c.extras);
                    m
                })
                .collect()),
        );
        let mut workers = Vec::new();
        let mut models = Map::new();
        let keys = self.model_keys();
        for (w, sha) in self.workers.iter().zip(keys) {
            let mut m = Map::new();
            m.insert("name".into(), s(&w.name));
            m.insert("model_sha".into(), s(&sha));
            extend(&mut m, &w.extras);
            workers.push(Value::Object(m));
            if w.unresolved_key().is_none() && !models.contains_key(&sha) {
                models.insert(sha, w.model.to_value(documentation));
            }
        }
        for (sha, raw) in &self.invalid_models {
            if !models.contains_key(sha) {
                models.insert(sha.clone(), raw.clone());
            }
        }
        for (sha, m) in &self.unreferenced_models {
            if !models.contains_key(sha) {
                models.insert(sha.clone(), m.to_value(documentation));
            }
        }
        top.insert("workers".into(), Value::Array(workers));
        top.insert("model_sha".into(), Value::Object(models));
        if !self.collaborations.is_empty() {
            top.insert("collaborations".into(), Value::Array(self.collaborations.iter().map(Collaboration::to_value).collect()));
        }
        extend(&mut top, &self.extras);
        Value::Object(top)
    }

    pub fn to_json_string(&self, documentation: bool) -> String {
        pyjson::dumps(&self.to_value(documentation))
    }

    /// The `model_sha` key of every worker (same order as `workers`). A key
    /// shared by workers whose models differ (e.g. one worker of a custom key
    /// was edited alone) is never merged: unchanged models keep it, and each
    /// other model is stored under its own content sha.
    pub fn model_keys(&self) -> Vec<String> {
        let mut keys: Vec<Option<String>> = vec![None; self.workers.len()];
        let mut owner: IndexMap<String, &Worker> = IndexMap::new();
        // unchanged models first, so they keep the key they were loaded with
        let order = (0..self.workers.len())
            .filter(|&i| self.workers[i].model.is_pristine())
            .chain((0..self.workers.len()).filter(|&i| !self.workers[i].model.is_pristine()));
        for i in order {
            if let Some(k) = self.workers[i].unresolved_key() {
                keys[i] = Some(k.to_string());
                continue;
            }
            let model = &self.workers[i].model;
            let mut key = model.sha();
            if owner.get(&key).is_some_and(|m| *m != model) {
                key = model.content_sha();
            }
            owner.entry(key.clone()).or_insert(model);
            keys[i] = Some(key);
        }
        keys.into_iter().map(|k| k.unwrap_or_default()).collect()
    }

    // ----- queries & edits -----

    /// All communication entities: clients, routers, sources, then specials.
    pub fn entity_names(&self) -> Vec<String> {
        let mut v: Vec<String> = Vec::new();
        v.extend(self.clients.iter().map(|c| c.name.clone()));
        v.extend(self.routers.iter().map(|c| c.name.clone()));
        v.extend(self.sources.iter().map(|c| c.name.clone()));
        v.push(defs::MAIN_SERVER.into());
        v.push(defs::API_SERVER.into());
        v
    }

    pub fn entity_kind(&self, name: &str) -> Option<EntityKind> {
        if name == defs::MAIN_SERVER {
            Some(EntityKind::MainServer)
        } else if name == defs::API_SERVER {
            Some(EntityKind::ApiServer)
        } else if self.routers.iter().any(|r| r.name == name) {
            Some(EntityKind::Router)
        } else if self.sources.iter().any(|r| r.name == name) {
            Some(EntityKind::Source)
        } else if self.clients.iter().any(|r| r.name == name) {
            Some(EntityKind::Client)
        } else {
            None
        }
    }

    pub fn entity_port(&self, name: &str) -> Option<String> {
        match self.entity_kind(name)? {
            EntityKind::MainServer => Some(self.main_server.port.clone()),
            EntityKind::ApiServer => Some(self.api_server.port.clone()),
            EntityKind::Router => self.routers.iter().find(|x| x.name == name).map(|x| x.port.clone()),
            EntityKind::Source => self.sources.iter().find(|x| x.name == name).map(|x| x.port.clone()),
            EntityKind::Client => self.clients.iter().find(|x| x.name == name).map(|x| x.port.clone()),
        }
    }

    pub fn device_of(&self, entity: &str) -> Option<usize> {
        self.devices.iter().position(|d| d.entities.iter().any(|e| e == entity))
    }

    // ----- the main server and its API endpoint (one unit) -----

    /// Whether `name` is the main server or its API endpoint.
    pub fn is_main_server_unit(name: &str) -> bool {
        name == defs::MAIN_SERVER || name == defs::API_SERVER
    }

    /// Entities as the UIs draw them: [`Self::entity_names`] without
    /// `apiServer`, which is shown as part of the main server.
    pub fn node_names(&self) -> Vec<String> {
        self.entity_names().into_iter().filter(|e| e != defs::API_SERVER).collect()
    }

    /// The device that hosts the main server (and normally its API endpoint).
    pub fn main_server_device(&self) -> Option<usize> {
        self.device_of(defs::MAIN_SERVER)
    }

    /// The device that hosts the API endpoint as written in the file.
    pub fn api_device(&self) -> Option<usize> {
        self.device_of(defs::API_SERVER)
    }

    /// Place the main server and its API endpoint together on `device`
    /// (`None` takes both off every device).
    pub fn set_main_server_device(&mut self, device: Option<usize>) {
        self.detach(defs::MAIN_SERVER);
        self.detach(defs::API_SERVER);
        if let Some(d) = device.and_then(|i| self.devices.get_mut(i)) {
            d.entities.push(defs::MAIN_SERVER.to_string());
            d.entities.push(defs::API_SERVER.to_string());
        }
    }

    /// The main server is placed but its API endpoint is on another device
    /// or on none (a file written by hand or by an older tool).
    pub fn api_split(&self) -> bool {
        self.main_server_device().is_some() && self.api_device() != self.main_server_device()
    }

    /// The quick fix of [`Self::api_split`]: move the API endpoint next to the
    /// main server. Returns `false` when there was nothing to do.
    pub fn colocate_api_with_main_server(&mut self) -> bool {
        if !self.api_split() {
            return false;
        }
        let Some(d) = self.main_server_device() else { return false };
        self.detach(defs::API_SERVER);
        let ents = &mut self.devices[d].entities;
        let at = ents.iter().position(|e| e == defs::MAIN_SERVER).map(|i| i + 1).unwrap_or(ents.len());
        ents.insert(at, defs::API_SERVER.to_string());
        true
    }

    /// Port and extra arguments of the main server's API endpoint.
    pub fn api_endpoint(&self) -> &ServerCfg {
        &self.api_server
    }

    pub fn api_endpoint_mut(&mut self) -> &mut ServerCfg {
        &mut self.api_server
    }

    pub fn set_api_port(&mut self, port: &str) {
        self.api_server.port = port.to_string();
    }

    pub fn set_api_args(&mut self, args: &str) {
        self.api_server.args = args.to_string();
    }

    pub fn owner_client(&self, worker: &str) -> Option<usize> {
        self.clients.iter().position(|c| c.workers.iter().any(|w| w == worker))
    }

    pub fn worker_index(&self, name: &str) -> Option<usize> {
        self.workers.iter().position(|w| w.name == name)
    }

    pub fn all_names(&self) -> Vec<String> {
        let mut v = self.entity_names();
        v.extend(self.workers.iter().map(|w| w.name.clone()));
        v
    }

    /// `prefix` followed by the smallest positive integer not yet used.
    pub fn next_free_name(&self, prefix: &str) -> String {
        let used = self.all_names();
        let devs: Vec<&str> = self.devices.iter().map(|d| d.name.as_str()).collect();
        (1..).map(|i| format!("{prefix}{i}")).find(|n| !used.contains(n) && !devs.contains(&n.as_str())).expect("names")
    }

    /// The smallest port >= `start` not used by any entity.
    pub fn next_free_port(&self, start: u16) -> String {
        let mut used: Vec<String> = vec![self.main_server.port.clone(), self.api_server.port.clone()];
        used.extend(self.routers.iter().map(|x| x.port.clone()));
        used.extend(self.sources.iter().map(|x| x.port.clone()));
        used.extend(self.clients.iter().map(|x| x.port.clone()));
        (start..=u16::MAX).map(|p| p.to_string()).find(|p| !used.contains(p)).unwrap_or_else(|| start.to_string())
    }

    /// Groups of entities placed on device `device` that listen on the same
    /// port (each group has at least two entities, in device order).
    pub fn port_conflicts(&self, device: usize) -> Vec<PortConflict> {
        let Some(d) = self.devices.get(device) else { return Vec::new() };
        let mut by_port: IndexMap<String, Vec<String>> = IndexMap::new();
        for e in &d.entities {
            if let Some(p) = self.entity_port(e) {
                let p = p.trim();
                if !p.is_empty() {
                    by_port.entry(p.to_string()).or_default().push(e.clone());
                }
            }
        }
        by_port.into_iter().filter(|(_, v)| v.len() > 1).map(|(port, entities)| PortConflict { port, entities }).collect()
    }

    /// The port conflict `entity` takes part in on its device, if any.
    pub fn port_conflict_of(&self, entity: &str) -> Option<PortConflict> {
        let d = self.device_of(entity)?;
        self.port_conflicts(d).into_iter().find(|c| c.entities.iter().any(|e| e == entity))
    }

    /// Set the port of a communication entity; `false` when there is none.
    pub fn set_entity_port(&mut self, name: &str, port: &str) -> bool {
        let slot = match self.entity_kind(name) {
            Some(EntityKind::MainServer) => &mut self.main_server.port,
            Some(EntityKind::ApiServer) => &mut self.api_server.port,
            Some(EntityKind::Router) => match self.routers.iter_mut().find(|x| x.name == name) {
                Some(x) => &mut x.port,
                None => return false,
            },
            Some(EntityKind::Source) => match self.sources.iter_mut().find(|x| x.name == name) {
                Some(x) => &mut x.port,
                None => return false,
            },
            Some(EntityKind::Client) => match self.clients.iter_mut().find(|x| x.name == name) {
                Some(x) => &mut x.port,
                None => return false,
            },
            None => return false,
        };
        *slot = port.to_string();
        true
    }

    /// Quick fix for a port conflict: move `entity` to the first port above
    /// its current one that no entity of the cluster uses. Returns the port.
    pub fn use_free_port(&mut self, entity: &str) -> Option<String> {
        let current = self.entity_port(entity)?;
        let start = current.trim().parse::<u16>().ok().and_then(|p| p.checked_add(1)).unwrap_or(8081);
        let port = self.next_free_port(start);
        self.set_entity_port(entity, &port).then_some(port)
    }

    /// Rename an entity or worker everywhere inside the DC.
    pub fn rename(&mut self, old: &str, new: &str) {
        for d in &mut self.devices {
            for e in &mut d.entities {
                if e == old {
                    *e = new.to_string();
                }
            }
        }
        for r in &mut self.routers {
            if r.name == old {
                r.name = new.into();
            }
        }
        for s in &mut self.sources {
            if s.name == old {
                s.name = new.into();
            }
        }
        for c in &mut self.clients {
            if c.name == old {
                c.name = new.into();
            }
            for w in &mut c.workers {
                if w == old {
                    *w = new.into();
                }
            }
        }
        for w in &mut self.workers {
            if w.name == old {
                w.name = new.into();
            }
        }
        for c in &mut self.collaborations {
            c.rename(old, new);
        }
    }

    /// Remove a router/source/client and its device assignment.
    pub fn remove_entity(&mut self, name: &str) {
        if Self::is_main_server_unit(name) {
            return; // the main server (with its API endpoint) cannot be removed
        }
        self.routers.retain(|x| x.name != name);
        self.sources.retain(|x| x.name != name);
        self.clients.retain(|x| x.name != name);
        self.detach(name);
    }

    pub fn remove_worker(&mut self, name: &str) {
        self.workers.retain(|w| w.name != name);
        for c in &mut self.collaborations {
            c.remove_worker(name);
        }
        for c in &mut self.clients {
            c.workers.retain(|w| w != name);
        }
    }

    /// Move an entity onto a device (removing it from any other device). The
    /// main server and its API endpoint always move together.
    pub fn assign_entity(&mut self, entity: &str, device: usize) {
        if Self::is_main_server_unit(entity) {
            return self.set_main_server_device(Some(device));
        }
        self.detach(entity);
        if let Some(d) = self.devices.get_mut(device) {
            d.entities.push(entity.to_string());
        }
    }

    /// Take an entity off every device (the main server and its API endpoint
    /// together).
    pub fn unassign_entity(&mut self, entity: &str) {
        if Self::is_main_server_unit(entity) {
            return self.set_main_server_device(None);
        }
        self.detach(entity);
    }

    fn detach(&mut self, entity: &str) {
        for d in &mut self.devices {
            d.entities.retain(|e| e != entity);
        }
    }

    /// Move a worker to a client (removing it from any other client).
    pub fn assign_worker(&mut self, worker: &str, client: usize) {
        for c in &mut self.clients {
            c.workers.retain(|w| w != worker);
        }
        if let Some(c) = self.clients.get_mut(client) {
            c.workers.push(worker.to_string());
        }
    }

    /// Put every entity on the first device (creating one if needed).
    pub fn place_all_on_one_device(&mut self) {
        if self.devices.is_empty() {
            self.devices.push(Device { name: "pc1".into(), ipv4: "127.0.0.1".into(), ..Default::default() });
        }
        let all = self.entity_names();
        for d in &mut self.devices {
            d.entities.clear();
        }
        self.devices[0].entities = all;
    }

    /// The collaboration (index) a worker belongs to, if any.
    pub fn collaboration_of(&self, worker: &str) -> Option<usize> {
        self.collaborations.iter().position(|c| c.members().iter().any(|m| m == worker))
    }

    /// Workers grouped by model key: `sha -> worker indices`.
    pub fn models(&self) -> IndexMap<String, Vec<usize>> {
        let mut m: IndexMap<String, Vec<usize>> = IndexMap::new();
        for (i, w) in self.workers.iter().enumerate() {
            m.entry(w.model.sha()).or_default().push(i);
        }
        m
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn default_roundtrip() {
        let dc = DistributedConfig::new_default();
        let text = dc.to_json_string(true);
        let (dc2, w) = DistributedConfig::from_json_str(&text).unwrap();
        assert!(w.is_empty());
        assert_eq!(dc2.to_json_string(true), text);
        assert_eq!(dc2.workers[0].model.sha(), dc.workers[0].model.sha());
    }

    #[test]
    fn rename_and_names() {
        let mut dc = DistributedConfig::new_default();
        assert_eq!(dc.next_free_name("router_"), "router_2");
        dc.rename("client_1", "client_a");
        assert_eq!(dc.devices[0].entities[0], "client_a");
        assert_eq!(dc.owner_client("worker_1"), Some(0));
        assert_eq!(dc.next_free_port(8081), "8084");
    }

    fn two_devices() -> DistributedConfig {
        let mut dc = DistributedConfig::new_default();
        dc.devices.push(Device { name: "pc2".into(), ipv4: "10.0.0.2".into(), ..Default::default() });
        dc
    }

    #[test]
    fn main_server_and_api_move_together() {
        let mut dc = two_devices();
        assert_eq!(dc.main_server_device(), Some(0));
        assert_eq!(dc.api_device(), Some(0));
        assert!(!dc.api_split());
        // moving the main server moves its API endpoint
        dc.assign_entity(defs::MAIN_SERVER, 1);
        assert_eq!((dc.main_server_device(), dc.api_device()), (Some(1), Some(1)));
        assert!(!dc.devices[0].entities.iter().any(|e| DistributedConfig::is_main_server_unit(e)));
        // and vice versa
        dc.assign_entity(defs::API_SERVER, 0);
        assert_eq!((dc.main_server_device(), dc.api_device()), (Some(0), Some(0)));
        dc.set_main_server_device(Some(1));
        assert_eq!(dc.devices[1].entities, vec!["mainServer".to_string(), "apiServer".to_string()]);
        // removing either takes both off
        dc.unassign_entity(defs::API_SERVER);
        assert_eq!((dc.main_server_device(), dc.api_device()), (None, None));
        dc.assign_entity(defs::MAIN_SERVER, 0);
        dc.unassign_entity(defs::MAIN_SERVER);
        assert_eq!((dc.main_server_device(), dc.api_device()), (None, None));
        // the unit cannot be deleted
        dc.set_main_server_device(Some(0));
        dc.remove_entity(defs::API_SERVER);
        assert_eq!(dc.api_device(), Some(0));
        // the API is drawn inside the main server
        assert!(!dc.node_names().contains(&defs::API_SERVER.to_string()));
        assert!(dc.entity_names().contains(&defs::API_SERVER.to_string()));
    }

    #[test]
    fn api_endpoint_accessors() {
        let mut dc = DistributedConfig::new_default();
        assert_eq!(dc.api_endpoint().port, "8082");
        dc.set_api_port("9000");
        dc.set_api_args("--x");
        assert_eq!(dc.entity_port(defs::API_SERVER).as_deref(), Some("9000"));
        assert_eq!(dc.api_endpoint_mut().args, "--x");
        assert_eq!(display_name(defs::API_SERVER), "the main server's API endpoint");
        assert_eq!(display_name("router_1"), "router_1");
    }

    #[test]
    fn split_file_is_kept_and_fixed_on_request() {
        let mut dc = two_devices();
        // as a hand-written file may have it: the API endpoint on another device
        dc.devices[0].entities.retain(|e| e != defs::API_SERVER);
        dc.devices[1].entities.push(defs::API_SERVER.into());
        let text = dc.to_json_string(true);
        let (mut back, _) = DistributedConfig::from_json_str(&text).unwrap();
        assert_eq!(back.to_json_string(true), text, "a split file round-trips unchanged");
        assert!(back.api_split());
        assert!(back.colocate_api_with_main_server());
        assert!(!back.api_split() && !back.colocate_api_with_main_server());
        let ents = &back.devices[0].entities;
        let ms = ents.iter().position(|e| e == defs::MAIN_SERVER).unwrap();
        assert_eq!(ents[ms + 1], defs::API_SERVER);
        assert!(back.devices[1].entities.is_empty());
        // an unplaced API endpoint is fixed the same way
        back.devices[0].entities.retain(|e| e != defs::API_SERVER);
        assert!(back.api_split());
        assert!(back.colocate_api_with_main_server());
        assert_eq!(back.api_device(), Some(0));
    }

    #[test]
    fn port_conflicts_and_quick_fix() {
        let mut dc = DistributedConfig::new_default();
        assert!(dc.port_conflicts(0).is_empty());
        dc.routers[0].port = dc.clients[0].port.clone(); // r1 and c1 on 8083
        let c = dc.port_conflicts(0);
        assert_eq!(c, vec![PortConflict { port: "8083".into(), entities: vec!["client_1".into(), "router_1".into()] }]);
        assert_eq!(dc.port_conflict_of("router_1").map(|c| c.port), Some("8083".into()));
        assert!(dc.port_conflict_of("source_1").is_none());
        // the fix picks a port nobody uses (8084 is free, 8085 is s1)
        assert_eq!(dc.use_free_port("router_1").as_deref(), Some("8084"));
        assert!(dc.port_conflicts(0).is_empty());
        assert!(dc.port_conflicts(7).is_empty());
        // the same port on two different devices is not a conflict
        dc.devices.push(Device { name: "pc2".into(), ipv4: "10.0.0.2".into(), ..Default::default() });
        dc.assign_entity("source_1", 1);
        dc.sources[0].port = dc.clients[0].port.clone();
        assert!(dc.port_conflicts(0).is_empty() && dc.port_conflicts(1).is_empty());
        assert!(!dc.set_entity_port("nope", "1"));
    }
}
