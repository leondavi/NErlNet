//! Distributed configuration (`dc_*.json`), compatible with
//! `JsonDistributedConfig.export_dc_json()` in NerlPlanner.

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
            EntityKind::ApiServer => "API Server",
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
    pub extras: Extras,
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
    pub fn new_default() -> DistributedConfig {
        DistributedConfig {
            settings: Settings { frequency: "100".into(), batch_size: "50".into(), ..Default::default() },
            main_server: ServerCfg { port: "8081".into(), ..Default::default() },
            api_server: ServerCfg { port: "8082".into(), ..Default::default() },
            devices: vec![Device {
                name: "pc1".into(),
                ipv4: "127.0.0.1".into(),
                entities: ["c1", "r1", "s1", defs::API_SERVER, defs::MAIN_SERVER].iter().map(|s| s.to_string()).collect(),
                ..Default::default()
            }],
            routers: vec![Router { name: "r1".into(), port: "8086".into(), policy: "0".into(), ..Default::default() }],
            sources: vec![Source {
                name: "s1".into(),
                port: "8085".into(),
                frequency: "100".into(),
                policy: "0".into(),
                epochs: "1".into(),
                source_type: "0".into(),
                ..Default::default()
            }],
            clients: vec![Client { name: "c1".into(), port: "8083".into(), workers: vec!["w1".into()], ..Default::default() }],
            workers: vec![DcWorker { name: "w1".into(), model: Worker::new_torch_default(), ..Default::default() }],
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
            let model = match models.get(&sha) {
                Some(m) => match Worker::from_value_with_sha(m, Some(&sha)) {
                    Ok(model) => model,
                    Err(e) => {
                        warnings.push(format!("worker '{name}': model {sha} is invalid ({e}); using a default model"));
                        Worker::new_default()
                    }
                },
                None => {
                    warnings.push(format!("worker '{name}': model_sha '{sha}' not found; using a default model"));
                    Worker::new_default()
                }
            };
            dc.workers.push(DcWorker { name, model, extras: take_extras(w, &["name", "model_sha"]) });
        }
        for (sha, m) in &models {
            if !referenced.contains(sha) {
                match Worker::from_value_with_sha(m, Some(sha)) {
                    Ok(model) => {
                        dc.unreferenced_models.insert(sha.clone(), model);
                    }
                    Err(e) => warnings.push(format!("model_sha '{sha}' is invalid and was dropped ({e})")),
                }
            }
        }
        if let Some(list) = top.get("collaborations").and_then(Value::as_array) {
            for (i, c) in list.iter().enumerate() {
                match Collaboration::from_value(c) {
                    Some(c) => dc.collaborations.push(c),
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
        for w in &self.workers {
            let sha = w.model.sha();
            let mut m = Map::new();
            m.insert("name".into(), s(&w.name));
            m.insert("model_sha".into(), s(&sha));
            extend(&mut m, &w.extras);
            workers.push(Value::Object(m));
            if !models.contains_key(&sha) {
                models.insert(sha, w.model.to_value(documentation));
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
        self.routers.retain(|x| x.name != name);
        self.sources.retain(|x| x.name != name);
        self.clients.retain(|x| x.name != name);
        self.unassign_entity(name);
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

    /// Move an entity onto a device (removing it from any other device).
    pub fn assign_entity(&mut self, entity: &str, device: usize) {
        self.unassign_entity(entity);
        if let Some(d) = self.devices.get_mut(device) {
            d.entities.push(entity.to_string());
        }
    }

    pub fn unassign_entity(&mut self, entity: &str) {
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
        assert_eq!(dc.next_free_name("r"), "r2");
        dc.rename("c1", "client_a");
        assert_eq!(dc.devices[0].entities[0], "client_a");
        assert_eq!(dc.owner_client("w1"), Some(0));
        assert_eq!(dc.next_free_port(8081), "8084");
    }
}
