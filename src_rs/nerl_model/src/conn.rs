//! Connection map (`conn_*.json`): `{"connectionsMap": {"r1": ["mainServer", "c1", "s1"]}}`.
//!
//! Each key is a router and its value lists the entities (including other
//! routers) it is linked to. Links are treated as undirected.

use crate::dc::{DistributedConfig, EntityKind, Extras};
use crate::pyjson::{self, scalar_to_string};
use crate::{defs, ModelError};
use indexmap::{IndexMap, IndexSet};
use serde_json::{Map, Value};
use std::collections::{HashMap, HashSet, VecDeque};

#[derive(Clone, Debug, PartialEq, Default)]
pub struct ConnectionMap {
    /// router name -> linked entity names (file order preserved).
    pub routers: IndexMap<String, Vec<String>>,
    pub extras: Extras,
}

impl ConnectionMap {
    pub fn from_json_str(text: &str) -> Result<ConnectionMap, ModelError> {
        ConnectionMap::from_value(&serde_json::from_str(text)?)
    }

    pub fn from_value(v: &Value) -> Result<ConnectionMap, ModelError> {
        let top = v.as_object().ok_or_else(|| ModelError::Format("connection map must be an object".into()))?;
        let map = top
            .get("connectionsMap")
            .and_then(Value::as_object)
            .ok_or_else(|| ModelError::Format("missing 'connectionsMap' object".into()))?;
        let mut cm = ConnectionMap::default();
        for (router, list) in map {
            let entries = match list {
                Value::Array(a) => a.iter().map(scalar_to_string).collect(),
                Value::String(s) => s.split(',').map(|x| x.trim().to_string()).filter(|x| !x.is_empty()).collect(),
                _ => Vec::new(),
            };
            cm.routers.insert(router.clone(), entries);
        }
        cm.extras = top.iter().filter(|(k, _)| *k != "connectionsMap").map(|(k, v)| (k.clone(), v.clone())).collect();
        Ok(cm)
    }

    pub fn to_value(&self) -> Value {
        let mut inner = Map::new();
        for (r, list) in &self.routers {
            inner.insert(r.clone(), Value::Array(list.iter().map(|s| Value::String(s.clone())).collect()));
        }
        let mut top = Map::new();
        top.insert("connectionsMap".into(), Value::Object(inner));
        for (k, v) in &self.extras {
            top.insert(k.clone(), v.clone());
        }
        Value::Object(top)
    }

    pub fn to_json_string(&self) -> String {
        pyjson::dumps(&self.to_value())
    }

    /// Undirected adjacency built from the map.
    pub fn adjacency(&self) -> HashMap<String, IndexSet<String>> {
        let mut adj: HashMap<String, IndexSet<String>> = HashMap::new();
        for (r, list) in &self.routers {
            adj.entry(r.clone()).or_default();
            for e in list {
                adj.entry(r.clone()).or_default().insert(e.clone());
                adj.entry(e.clone()).or_default().insert(r.clone());
            }
        }
        adj
    }

    /// Unique undirected edges `(a, b)` in map order.
    pub fn edges(&self) -> Vec<(String, String)> {
        let mut seen = HashSet::new();
        let mut out = Vec::new();
        for (r, list) in &self.routers {
            for e in list {
                let key = if r < e { (r.clone(), e.clone()) } else { (e.clone(), r.clone()) };
                if seen.insert(key) {
                    out.push((r.clone(), e.clone()));
                }
            }
        }
        out
    }

    pub fn connected(&self, a: &str, b: &str) -> bool {
        self.routers.get(a).is_some_and(|l| l.iter().any(|x| x == b)) || self.routers.get(b).is_some_and(|l| l.iter().any(|x| x == a))
    }

    /// Link two entities. At least one of them must be a router; the link is
    /// stored under the router (the first one when both are routers).
    pub fn connect(&mut self, a: &str, b: &str, is_router: impl Fn(&str) -> bool) -> Result<(), String> {
        if a == b {
            return Err("cannot connect an entity to itself".into());
        }
        if self.connected(a, b) {
            return Ok(());
        }
        let (r, e) = if is_router(a) {
            (a, b)
        } else if is_router(b) {
            (b, a)
        } else {
            return Err(format!("'{a}' and '{b}' are not routers: every link must go through a router"));
        };
        self.routers.entry(r.to_string()).or_default().push(e.to_string());
        Ok(())
    }

    /// Remove the link (and its emulation properties, see [`crate::links`]).
    pub fn disconnect(&mut self, a: &str, b: &str) {
        if let Some(l) = self.routers.get_mut(a) {
            l.retain(|x| x != b);
        }
        if let Some(l) = self.routers.get_mut(b) {
            l.retain(|x| x != a);
        }
        crate::links::remove_link(self, a, b);
        crate::routing::remove_link_from_routing(self, a, b);
    }

    pub fn rename(&mut self, old: &str, new: &str) {
        let routers = std::mem::take(&mut self.routers);
        for (r, list) in routers {
            let r = if r == old { new.to_string() } else { r };
            let list = list.into_iter().map(|e| if e == old { new.to_string() } else { e }).collect();
            self.routers.insert(r, list);
        }
        crate::links::rename(self, old, new);
        crate::routing::rename_in_routing(self, old, new);
    }

    pub fn remove_entity(&mut self, name: &str) {
        self.routers.shift_remove(name);
        for l in self.routers.values_mut() {
            l.retain(|x| x != name);
        }
        let stale: Vec<String> = match crate::links::section(self) {
            Some(Value::Object(m)) => {
                m.keys().filter(|k| crate::links::split_key(k).is_some_and(|(a, b, _)| a == name || b == name)).cloned().collect()
            }
            _ => Vec::new(),
        };
        for k in stale {
            crate::links::remove_entry(self, &k);
        }
        crate::routing::remove_from_routing(self, name);
    }

    /// Entities of the DC that cannot reach `mainServer` (apiServer excluded:
    /// it talks to the main server directly over HTTP).
    pub fn unreachable_from_main(&self, dc: &DistributedConfig) -> Vec<String> {
        let adj = self.adjacency();
        let mut seen: HashSet<String> = HashSet::new();
        let mut q = VecDeque::from([defs::MAIN_SERVER.to_string()]);
        seen.insert(defs::MAIN_SERVER.to_string());
        while let Some(n) = q.pop_front() {
            // traffic only flows *through* routers (and the main server)
            let can_relay = n == defs::MAIN_SERVER || dc.entity_kind(&n) == Some(EntityKind::Router) || self.routers.contains_key(&n);
            if !can_relay {
                continue;
            }
            for m in adj.get(&n).into_iter().flatten() {
                if seen.insert(m.clone()) {
                    q.push_back(m.clone());
                }
            }
        }
        dc.entity_names().into_iter().filter(|e| e != defs::API_SERVER && !seen.contains(e)).collect()
    }

    /// Entities placed on devices that are not in the main server's connected
    /// component of the runtime graph: exactly the check of
    /// `jsonParser:connectRouters/3` (every key → entity pair is a bidirectional
    /// edge; linking `mainServer` also links `apiServer`).
    pub fn runtime_disconnected(&self, dc: &DistributedConfig) -> Vec<String> {
        let placed: HashSet<String> = dc.devices.iter().flat_map(|d| d.entities.iter().cloned()).collect();
        let mut adj: HashMap<String, Vec<String>> = HashMap::new();
        let mut link = |a: &str, b: &str| {
            adj.entry(a.to_string()).or_default().push(b.to_string());
            adj.entry(b.to_string()).or_default().push(a.to_string());
        };
        for (k, list) in &self.routers {
            for e in list {
                if e == defs::MAIN_SERVER {
                    link(k, defs::API_SERVER);
                }
                link(k, e);
            }
        }
        let mut seen: HashSet<String> = HashSet::from([defs::MAIN_SERVER.to_string()]);
        let mut q = VecDeque::from([defs::MAIN_SERVER.to_string()]);
        while let Some(n) = q.pop_front() {
            for m in adj.get(&n).into_iter().flatten() {
                if seen.insert(m.clone()) {
                    q.push_back(m.clone());
                }
            }
        }
        dc.entity_names().into_iter().filter(|e| placed.contains(e) && !seen.contains(e)).collect()
    }

    /// Generate a simple star: one router linked to every entity.
    pub fn star(dc: &DistributedConfig) -> ConnectionMap {
        let mut cm = ConnectionMap::default();
        if let Some(r) = dc.routers.first() {
            let mut list = vec![defs::MAIN_SERVER.to_string()];
            list.extend(dc.clients.iter().map(|c| c.name.clone()));
            list.extend(dc.sources.iter().map(|c| c.name.clone()));
            list.extend(dc.routers.iter().skip(1).map(|c| c.name.clone()));
            cm.routers.insert(r.name.clone(), list);
        }
        cm
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reachability() {
        let dc = DistributedConfig::new_default();
        let mut cm = ConnectionMap::star(&dc);
        assert!(cm.unreachable_from_main(&dc).is_empty());
        cm.disconnect("router_1", "source_1");
        assert_eq!(cm.unreachable_from_main(&dc), vec!["source_1".to_string()]);
        let is_router = |n: &str| n.starts_with('r');
        assert!(cm.connect("client_1", "source_1", is_router).is_err());
        cm.connect("source_1", "router_1", is_router).unwrap();
        assert!(cm.unreachable_from_main(&dc).is_empty());
    }

    #[test]
    fn roundtrip() {
        let text = "{\n    \"connectionsMap\": {\n        \"r1\": [\n            \"mainServer\",\n            \"c1\"\n        ]\n    }\n}";
        assert_eq!(ConnectionMap::from_json_str(text).unwrap().to_json_string(), text);
    }
}
