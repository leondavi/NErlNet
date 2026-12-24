//! Rust mirror of the bridge protocol (`src_py/nerlWorldBridge/protocol.py`).
//!
//! Commands are written as one JSON object per line on the bridge's stdin;
//! the bridge answers with [`BridgeEvent`]s, one JSON object per stdout line.

use crate::results::model::PhaseResults;
use serde::{Deserialize, Serialize};
use serde_json::Value;

/// Protocol version this build understands (see `PROTOCOL_VERSION` in protocol.py).
/// Protocol 2 (Nerlnet 1.7.3) adds the remote-controller commands; a local
/// protocol 1 bridge still works (its commands and events are unchanged).
pub const PROTOCOL_VERSION: u32 = 2;

/// The oldest bridge protocol the remote controller can drive.
pub const REMOTE_PROTOCOL_MIN: u32 = 2;

/// Capabilities a remote bridge must announce (`ready.capabilities`).
pub const REMOTE_CAPABILITIES: [&str; 4] = ["hello", "stage", "fetch", "base_dir"];

/// A command sent to the bridge.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct CommandMsg {
    pub id: u64,
    pub cmd: String,
    pub args: Value,
}

impl CommandMsg {
    /// Serialize as a single protocol line (with trailing newline).
    pub fn to_line(&self) -> String {
        let mut s = serde_json::to_string(self).expect("commands always serialize");
        s.push('\n');
        s
    }
}

/// Error payload of an `error` event or a failed response.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct BridgeError {
    #[serde(default)]
    pub kind: String,
    #[serde(default)]
    pub message: String,
    #[serde(default)]
    pub traceback: String,
    /// Suggested fix, shown prominently in the UI.
    #[serde(default)]
    pub hint: String,
    /// The command that failed, when known.
    #[serde(default)]
    pub command: String,
    /// What the ApiServer was waiting for (NerlnetSyncError family).
    #[serde(default)]
    pub reason: String,
    /// The timeout that expired, in seconds (NerlnetTimeoutError).
    #[serde(default)]
    pub timeout: String,
}

/// State carried by `step` events.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum StepState {
    Started,
    Done,
    Failed,
}

/// Every message the bridge can emit.
#[derive(Clone, Debug, PartialEq, Deserialize)]
#[serde(tag = "event", rename_all = "snake_case")]
pub enum BridgeEvent {
    /// First line after start-up.
    Ready {
        protocol: u32,
        #[serde(default)]
        bridge_version: String,
        #[serde(default)]
        python: String,
        #[serde(default)]
        pid: u32,
        #[serde(default)]
        nerlnet_path: String,
        /// Bridge 1.1+: every command it understands.
        #[serde(default)]
        commands: Vec<String>,
        /// Protocol 2: the features it offers (`stage`, `fetch`, `preflight`, ...).
        #[serde(default)]
        capabilities: Vec<String>,
    },
    /// Answer to the command with the same id.
    Response {
        id: u64,
        ok: bool,
        #[serde(default)]
        data: Value,
        #[serde(default)]
        error: Option<BridgeError>,
    },
    /// A log line from ApiServer / Python logging / prints.
    Log {
        #[serde(default)]
        level: String,
        #[serde(default)]
        source: String,
        #[serde(default)]
        message: String,
    },
    /// A protocol step started/finished (`send_jsons`, `send_data`, `set_phase`,
    /// `casting`, `processing`, `statistics`, `results`, `export`, `init`).
    Step {
        step: String,
        state: StepState,
        #[serde(default)]
        phase: Option<usize>,
    },
    /// Fractional progress of a long step (data transmission to sources).
    Progress {
        step: String,
        fraction: f32,
        #[serde(default)]
        phase: Option<usize>,
    },
    /// Phase lifecycle: `started`, `finished`, `failed`.
    Phase {
        state: String,
        index: usize,
        total: usize,
        #[serde(default)]
        name: String,
        #[serde(default)]
        phase_type: String,
        #[serde(default)]
        duration_s: Option<f64>,
        /// `finished` only: a results chunk was lost (statistics are partial).
        #[serde(default)]
        results_partial: bool,
        #[serde(default)]
        missing_results_chunks: Vec<u64>,
    },
    /// Statistics of a finished phase.
    PhaseResults {
        index: usize,
        results: Box<PhaseResults>,
    },
    /// A federated-learning round record streamed while a phase runs
    /// (shape: see `results::fl::FlRound::from_value`).
    FlRound {
        #[serde(default)]
        phase: Option<usize>,
        round: Value,
    },
    /// An error with traceback and suggested fix.
    Error(BridgeError),
    /// `run_all` finished (successfully or not); results were exported.
    Finished {
        ok: bool,
        #[serde(default)]
        cancelled: bool,
        #[serde(default)]
        results_dir: String,
        #[serde(default)]
        files: Vec<String>,
    },
    /// Relay (detached runs): this connection is attached to a run host; replayed lines follow.
    Attached {
        #[serde(default)]
        run_id: String,
        #[serde(default)]
        last_seq: u64,
        #[serde(default)]
        host_state: String,
        /// The highest command id the host has received.
        #[serde(default)]
        last_cmd_id: u64,
        #[serde(default)]
        host_alive: bool,
    },
    /// Relay: the replay is complete; live lines follow.
    ReplayDone {
        #[serde(default)]
        last_seq: u64,
        #[serde(default)]
        last_cmd_id: u64,
        /// The host's experiment session: new | initializing | initialized | running | finished | exited.
        #[serde(default)]
        session: String,
        /// Session commands the host is executing: (id, name).
        #[serde(default)]
        inflight: Vec<(u64, String)>,
    },
    /// Relay: the host closed this connection (a detach, or another NerlWorld attached).
    Detached {
        #[serde(default)]
        reason: String,
    },
    /// Relay: the run host has ended (exit code); transfer commands are still answered.
    HostExited {
        #[serde(default)]
        code: Option<i32>,
    },
    /// Forward compatibility: unknown event kinds are ignored.
    #[serde(other)]
    Unknown,
}

/// First bridge version with sessions (`end_session`, `device_sessions`,
/// `discover`, run option `end_session_after_run`).
pub const SESSIONS_BRIDGE_VERSION: (u32, u32, u32) = (1, 1, 0);

/// `"1.10.2"` -> `(1, 10, 2)` (missing parts are 0, `None` when not numeric).
pub fn parse_version(v: &str) -> Option<(u32, u32, u32)> {
    let mut it = v.trim().split('.').map(|p| p.trim().parse::<u32>());
    let major = it.next()?.ok()?;
    let minor = it.next().unwrap_or(Ok(0)).ok()?;
    let patch = it.next().unwrap_or(Ok(0)).ok()?;
    Some((major, minor, patch))
}

/// Whether a bridge supports sessions: its `ready.commands` list
/// `end_session`, or (older `ready` without commands) its version is 1.1.0+.
pub fn supports_sessions(bridge_version: &str, commands: &[String]) -> bool {
    if !commands.is_empty() {
        return commands.iter().any(|c| c == "end_session");
    }
    parse_version(bridge_version).is_some_and(|v| v >= SESSIONS_BRIDGE_VERSION)
}

/// Parse one stdout line of the bridge (the client parses with [`parse_envelope`]).
#[cfg(test)]
pub fn parse_event(line: &str) -> Result<BridgeEvent, String> {
    serde_json::from_str(line.trim()).map_err(|e| format!("{e}"))
}

/// The envelope fields a line may carry next to its event: `seq` (the event's
/// number in a run host's stream) and `replay` (re-sent while resuming). Lines
/// of a bridge without the envelope have neither. Used by milestone 2
/// (detach / reattach); the event itself parses the same with or without them.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Envelope {
    pub seq: Option<u64>,
    pub replay: bool,
}

/// Parse a line into its envelope and event.
pub fn parse_envelope(line: &str) -> Result<(Envelope, BridgeEvent), String> {
    let value: Value = serde_json::from_str(line.trim()).map_err(|e| format!("{e}"))?;
    let env = Envelope {
        seq: value.get("seq").and_then(Value::as_u64),
        replay: value
            .get("replay")
            .and_then(Value::as_bool)
            .unwrap_or(false),
    };
    let ev = serde_json::from_value(value).map_err(|e| format!("{e}"))?;
    Ok((env, ev))
}

/// Why a bridge cannot be driven as a remote controller (`None`: it can).
pub fn remote_support_problem(protocol: u32, capabilities: &[String]) -> Option<String> {
    if protocol < REMOTE_PROTOCOL_MIN {
        return Some(format!(
            "its bridge speaks protocol {protocol}, the remote controller needs {REMOTE_PROTOCOL_MIN}"
        ));
    }
    let missing: Vec<&str> = REMOTE_CAPABILITIES
        .iter()
        .copied()
        .filter(|c| !capabilities.iter().any(|x| x == c))
        .collect();
    (!missing.is_empty()).then(|| format!("its bridge lacks {}", missing.join(", ")))
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn command_line_format() {
        let c = CommandMsg {
            id: 3,
            cmd: "init".into(),
            args: json!({"dc": "a.json"}),
        };
        assert_eq!(
            c.to_line(),
            "{\"id\":3,\"cmd\":\"init\",\"args\":{\"dc\":\"a.json\"}}\n"
        );
    }

    #[test]
    fn phase_events_carry_partial_results() {
        let e = parse_event(
            r#"{"event":"phase","state":"finished","index":0,"total":2,"name":"train","phase_type":"training","duration_s":1.5,"results_partial":true,"missing_results_chunks":[1,3]}"#,
        )
        .unwrap();
        assert!(
            matches!(e, BridgeEvent::Phase { results_partial: true, ref missing_results_chunks, .. } if missing_results_chunks == &vec![1, 3])
        );
        let old =
            parse_event(r#"{"event":"phase","state":"finished","index":0,"total":1}"#).unwrap();
        assert!(matches!(
            old,
            BridgeEvent::Phase {
                results_partial: false,
                ..
            }
        ));
    }

    #[test]
    fn parses_every_event_kind() {
        let lines = [
            r#"{"event":"ready","protocol":1,"bridge_version":"1.0.0","python":"/x/python3","pid":12,"nerlnet_path":"/r"}"#,
            r#"{"event":"response","id":1,"ok":true,"data":{"pong":true}}"#,
            r#"{"event":"response","id":2,"ok":false,"error":{"kind":"SessionError","message":"m","traceback":"t","hint":"h"}}"#,
            r#"{"event":"log","level":"info","source":"root","message":"hello"}"#,
            r#"{"event":"step","step":"casting","state":"started","phase":0}"#,
            r#"{"event":"step","step":"send_jsons","state":"done","phase":null}"#,
            r#"{"event":"progress","step":"send_data","fraction":0.5,"phase":1}"#,
            r#"{"event":"phase","state":"finished","index":0,"total":2,"name":"train","phase_type":"training","duration_s":1.5}"#,
            r#"{"event":"phase_results","index":0,"results":{"index":0,"name":"train","phase_type":"training","loss":{"w1":[1.0,null]}}}"#,
            r#"{"event":"error","kind":"ConnectionError","message":"refused","traceback":"","hint":"start nerlnet","command":"send_jsons"}"#,
            r#"{"event":"finished","ok":true,"cancelled":false,"results_dir":"/tmp/r","files":["/tmp/r/results.json"]}"#,
            r#"{"event":"something_new","x":1}"#,
            r#"{"event":"fl_round","phase":0,"round":{"collaboration":"fl1","round":3}}"#,
        ];
        let events: Vec<BridgeEvent> = lines.iter().map(|l| parse_event(l).unwrap()).collect();
        assert!(matches!(
            events[0],
            BridgeEvent::Ready {
                protocol: 1,
                pid: 12,
                ..
            }
        ));
        assert!(matches!(
            &events[1],
            BridgeEvent::Response {
                id: 1,
                ok: true,
                ..
            }
        ));
        match &events[2] {
            BridgeEvent::Response {
                ok: false,
                error: Some(e),
                ..
            } => assert_eq!(e.hint, "h"),
            other => panic!("unexpected {other:?}"),
        }
        assert_eq!(
            events[4],
            BridgeEvent::Step {
                step: "casting".into(),
                state: StepState::Started,
                phase: Some(0)
            }
        );
        assert_eq!(
            events[5],
            BridgeEvent::Step {
                step: "send_jsons".into(),
                state: StepState::Done,
                phase: None
            }
        );
        match &events[8] {
            BridgeEvent::PhaseResults { results, .. } => {
                assert_eq!(results.loss["w1"], vec![Some(1.0), None])
            }
            other => panic!("unexpected {other:?}"),
        }
        match &events[9] {
            BridgeEvent::Error(e) => assert_eq!(
                (e.kind.as_str(), e.command.as_str()),
                ("ConnectionError", "send_jsons")
            ),
            other => panic!("unexpected {other:?}"),
        }
        assert!(matches!(
            &events[10],
            BridgeEvent::Finished { ok: true, .. }
        ));
        assert_eq!(events[11], BridgeEvent::Unknown);
        assert!(
            matches!(&events[12], BridgeEvent::FlRound { phase: Some(0), round } if round["round"] == 3)
        );
        let relay = [
            r#"{"event":"attached","run_id":"r1","last_seq":40,"host_state":"running","last_cmd_id":3,"host_alive":true}"#,
            r#"{"event":"replay_done","last_seq":42,"last_cmd_id":3}"#,
            r#"{"event":"detached","reason":"another NerlWorld attached"}"#,
            r#"{"event":"host_exited","code":0}"#,
        ];
        let r: Vec<BridgeEvent> = relay.iter().map(|l| parse_event(l).unwrap()).collect();
        assert!(matches!(
            r[0],
            BridgeEvent::Attached {
                last_cmd_id: 3,
                host_alive: true,
                ..
            }
        ));
        assert!(matches!(r[1], BridgeEvent::ReplayDone { last_seq: 42, .. }));
        assert!(matches!(r[2], BridgeEvent::Detached { .. }));
        assert_eq!(r[3], BridgeEvent::HostExited { code: Some(0) });
    }

    #[test]
    fn session_support_is_feature_detected() {
        let ready = parse_event(
            r#"{"event":"ready","protocol":1,"bridge_version":"1.1.0","commands":["ping","end_session","discover"]}"#,
        )
        .unwrap();
        match ready {
            BridgeEvent::Ready {
                bridge_version,
                commands,
                ..
            } => assert!(supports_sessions(&bridge_version, &commands)),
            other => panic!("unexpected {other:?}"),
        }
        assert!(!supports_sessions("1.0.0", &[]));
        assert!(supports_sessions("1.1.0", &[]));
        assert!(supports_sessions("1.12", &[]));
        assert!(!supports_sessions("1.4.0", &["ping".to_string()]));
        assert!(!supports_sessions("dev", &[]));
        assert_eq!(parse_version("2"), Some((2, 0, 0)));
    }

    #[test]
    fn envelope_fields_do_not_change_the_event() {
        let plain = r#"{"event":"step","step":"casting","state":"started","phase":0}"#;
        let wrapped = r#"{"event":"step","step":"casting","state":"started","phase":0,"seq":17,"replay":true}"#;
        let (e1, ev1) = parse_envelope(plain).unwrap();
        let (e2, ev2) = parse_envelope(wrapped).unwrap();
        assert_eq!(e1, Envelope::default());
        assert_eq!(
            e2,
            Envelope {
                seq: Some(17),
                replay: true
            }
        );
        assert_eq!(ev1, ev2);
        assert_eq!(parse_event(wrapped).unwrap(), ev1);
    }

    #[test]
    fn remote_support_needs_protocol_2_and_capabilities() {
        let caps: Vec<String> = ["hello", "stage", "fetch", "base_dir", "preflight"]
            .iter()
            .map(|s| s.to_string())
            .collect();
        assert_eq!(remote_support_problem(2, &caps), None);
        assert!(remote_support_problem(1, &caps)
            .unwrap()
            .contains("protocol 1"));
        assert!(remote_support_problem(2, &caps[..2])
            .unwrap()
            .contains("fetch"));
        let ready =
            parse_event(r#"{"event":"ready","protocol":2,"capabilities":["stage"]}"#).unwrap();
        assert!(
            matches!(ready, BridgeEvent::Ready { ref capabilities, .. } if capabilities == &vec!["stage".to_string()])
        );
    }

    #[test]
    fn garbage_is_an_error_not_a_panic() {
        assert!(parse_event("Traceback (most recent call last):").is_err());
        assert!(parse_event(r#"{"no_event_tag": 1}"#).is_err());
    }
}
