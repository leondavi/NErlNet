//! Turning ssh failures into an error with a fix: ssh exits with 255 for its
//! own problems (authentication, host key, DNS, timeouts) and with the remote
//! command's status otherwise (127: `nerlnet` not found).

use super::ssh::SshTarget;
use crate::bridge::BridgeError;

/// What went wrong, from the exit code and the stderr text of ssh.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SshFailure {
    Auth,
    HostKeyChanged,
    HostKeyUnknown,
    Dns,
    Timeout,
    Refused,
    Unreachable,
    KeyFile,
    NerlnetMissing,
    NerlnetTooOld,
    NoPython,
    Other,
}

pub fn classify(code: Option<i32>, stderr: &str) -> SshFailure {
    let t = stderr.to_ascii_lowercase();
    let has = |s: &str| t.contains(s);
    if has("remote host identification has changed") || has("host key for") && has("has changed") {
        SshFailure::HostKeyChanged
    } else if has("host key verification failed") || has("no matching host key") {
        SshFailure::HostKeyUnknown
    } else if has("permission denied") || has("too many authentication failures") {
        SshFailure::Auth
    } else if has("could not resolve hostname")
        || has("name or service not known")
        || has("nodename nor servname")
    {
        SshFailure::Dns
    } else if has("connection timed out") || has("operation timed out") || has("timed out") {
        SshFailure::Timeout
    } else if has("connection refused") {
        SshFailure::Refused
    } else if has("no route to host") || has("network is unreachable") || has("host is down") {
        SshFailure::Unreachable
    } else if has("identity file") && has("not accessible")
        || has("bad permissions")
        || has("unprotected private key")
    {
        SshFailure::KeyFile
    } else if has("unknown command 'bridge'") || has("bridge.py is missing") {
        SshFailure::NerlnetTooOld
    } else if has("nerlnet not found")
        || has("nerlnet: not found")
        || has("command not found")
        || code == Some(127)
    {
        SshFailure::NerlnetMissing
    } else if code == Some(4) && has("python3 not found") {
        SshFailure::NoPython
    } else {
        SshFailure::Other
    }
}

/// A BridgeError (kind, message, hint) for an ssh failure toward `target`.
pub fn error_for(code: Option<i32>, stderr: &str, target: &SshTarget) -> BridgeError {
    let host = target.host.trim();
    let dest = target.destination();
    let port_opt = if target.port == 22 {
        String::new()
    } else {
        format!("-p {} ", target.port)
    };
    let last = stderr
        .lines()
        .map(str::trim)
        .rfind(|l| !l.is_empty())
        .unwrap_or("")
        .to_string();
    let (kind, message, hint) = match classify(code, stderr) {
        SshFailure::Auth => (
            "SshAuthFailed",
            format!("{dest} refused the SSH login"),
            if target.key.trim().is_empty() {
                format!("NerlWorld logs in without a password (BatchMode). Install your key on the host: ssh-copy-id {port_opt}{dest} (or load it into the agent: ssh-add)")
            } else {
                format!("Install the key on the host: ssh-copy-id -i {} {port_opt}{dest} (or ssh-add {})", target.key, target.key)
            },
        ),
        SshFailure::HostKeyChanged => (
            "SshHostKeyChanged",
            format!("the host key of {host} changed since it was saved in ~/.ssh/known_hosts"),
            format!("If the host was reinstalled, verify its new key and run: ssh-keygen -R {host}. Otherwise do not connect: someone may be intercepting the connection."),
        ),
        SshFailure::HostKeyUnknown => (
            "SshHostKeyUnknown",
            format!("the host key of {host} is not known"),
            format!("Connect once in a terminal to check and save it: ssh {port_opt}{dest} (or set host_key_policy to accept-new)"),
        ),
        SshFailure::Dns => (
            "SshHostNotFound",
            format!("cannot resolve the host name {host}"),
            "Check the host name in the main server connection (or use its IP address).".into(),
        ),
        SshFailure::Timeout => (
            "SshTimeout",
            format!("the SSH connection to {} timed out", target.label()),
            "Check that the host is on and reachable from this computer, and the SSH port; a jump host may be needed.".into(),
        ),
        SshFailure::Refused => (
            "SshRefused",
            format!("{} refused the connection on port {}", host, target.port),
            "Start the SSH server on the host or fix the port in the main server connection.".into(),
        ),
        SshFailure::Unreachable => (
            "SshUnreachable",
            format!("no route to {host}"),
            "Check the network between this computer and the host (VPN, Wi-Fi, a jump host).".into(),
        ),
        SshFailure::KeyFile => (
            "SshKeyFile",
            format!("ssh cannot use the key {}", target.key),
            format!("Check that the key exists and only you can read it: chmod 600 {}", target.key),
        ),
        SshFailure::NerlnetTooOld => (
            "RemoteNerlnetTooOld",
            format!("the Nerlnet on {host} has no remote-controller support"),
            format!("Run `nerlnet upgrade` on {host} (Nerlnet 1.7.3 or newer is needed)."),
        ),
        SshFailure::NerlnetMissing => (
            "RemoteNerlnetMissing",
            format!("Nerlnet was not found on {host}"),
            "Install it there (curl -fsSL https://leondavi.github.io/NErlNet/install.sh | bash), or set the remote Nerlnet folder / command in the main server connection.".to_string(),
        ),
        SshFailure::NoPython => (
            "RemotePythonMissing",
            format!("python3 was not found on {host}"),
            format!("Install Python 3 on {host}, then run: nerlnet install"),
        ),
        SshFailure::Other => (
            "SshFailed",
            format!(
                "ssh to {} failed (exit code {}){}",
                target.label(),
                code.map(|c| c.to_string()).unwrap_or_else(|| "none".into()),
                if last.is_empty() { String::new() } else { format!(": {last}") }
            ),
            format!("Try it in a terminal: ssh {port_opt}{dest} true"),
        ),
    };
    BridgeError {
        kind: kind.into(),
        message,
        hint,
        ..Default::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn classifies_common_ssh_errors() {
        let cases = [
            (
                Some(255),
                "pi@10.0.0.5: Permission denied (publickey,password).",
                SshFailure::Auth,
            ),
            (
                Some(255),
                "@@@ WARNING: REMOTE HOST IDENTIFICATION HAS CHANGED! @@@",
                SshFailure::HostKeyChanged,
            ),
            (
                Some(255),
                "Host key verification failed.",
                SshFailure::HostKeyUnknown,
            ),
            (
                Some(255),
                "ssh: Could not resolve hostname nope: nodename nor servname provided",
                SshFailure::Dns,
            ),
            (
                Some(255),
                "ssh: connect to host 10.9.9.9 port 22: Operation timed out",
                SshFailure::Timeout,
            ),
            (
                Some(255),
                "ssh: connect to host 127.0.0.1 port 2222: Connection refused",
                SshFailure::Refused,
            ),
            (
                Some(255),
                "ssh: connect to host 10.0.0.5 port 22: No route to host",
                SshFailure::Unreachable,
            ),
            (
                Some(127),
                "nerlnet not found on gpu-box",
                SshFailure::NerlnetMissing,
            ),
            (
                Some(1),
                "nerlnet: unknown command 'bridge'",
                SshFailure::NerlnetTooOld,
            ),
            (
                Some(4),
                "nerlnet bridge: python3 not found on h",
                SshFailure::NoPython,
            ),
            (Some(1), "boom", SshFailure::Other),
        ];
        for (code, text, want) in cases {
            assert_eq!(classify(code, text), want, "{text}");
        }
    }

    #[test]
    fn hints_name_the_fix() {
        let t = SshTarget {
            host: "edge-1".into(),
            user: "pi".into(),
            port: 2222,
            ..Default::default()
        };
        let e = error_for(Some(255), "Permission denied (publickey).", &t);
        assert!(
            e.hint.contains("ssh-copy-id -p 2222 pi@edge-1"),
            "{}",
            e.hint
        );
        let e = error_for(Some(255), "REMOTE HOST IDENTIFICATION HAS CHANGED", &t);
        assert!(e.hint.contains("ssh-keygen -R edge-1"));
        let e = error_for(Some(1), "nerlnet: unknown command 'bridge'", &t);
        assert!(e.hint.contains("nerlnet upgrade"));
        assert!(!e.hint.contains("sudo"));
    }
}
