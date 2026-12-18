#!/usr/bin/env rust-script
//! ```cargo
//! [dependencies]
//! anyhow = "1"
//! serde = { version = "1", features = ["derive"] }
//! serde_json = "1"
//! ```

//! Sandboxed AI-agent runner. Mirrors the (previously shell) `agent`
//! launcher: build a bubblewrap namespace and exec the requested command
//! inside it.
//!
//! Invoked as: agent [args...]
//!   The trailing args are passed verbatim to the sandboxed command.

use anyhow::{bail, Context, Result};
use serde::Deserialize;
use std::{
    env,
    ffi::OsStr,
    fs, io,
    path::{Path, PathBuf},
    process::{self, Command},
};

// NIX-RUST-PROGRAM: BWRAP bubblewrap bwrap
const BWRAP: &str = "bwrap";

/// Deployment configuration, read from `AGENT_CONFIG` at startup and then
/// extended with the `AGENT_*` environment variables.
#[derive(Debug, Default, Deserialize)]
#[serde(default, deny_unknown_fields)]
struct AgentConfig {
    /// Writable mounts. Each entry is `src` or `src=dest`.
    binds: Vec<PathBuf>,
    /// Read-only mounts. Each entry is `src` or `src=dest`.
    robinds: Vec<PathBuf>,
    /// `--setenv` entries. Each entry is `name=value` (literal) or `name`
    /// (copy value from the host environment).
    envs: Vec<String>,
}

/// Config file path. `AGENT_CONFIG` overrides it. The default file is
/// optional, an explicitly named file must exist.
const DEFAULT_CONFIG_PATH: &str = "/etc/agent/config.json";

/// Split a comma-separated environment variable into a list. Commas (and not
/// colons) are used so that `PATH`-style values are not split.
fn split_list(var: &str) -> Vec<String> {
    match env::var(var) {
        Ok(v) => v
            .split(',')
            .filter(|e| !e.is_empty())
            .map(str::to_string)
            .collect(),
        Err(_) => Vec::new(),
    }
}

impl AgentConfig {
    /// Read `path`. When `required` is false, a missing file yields the default
    /// (empty) config. An unreadable or malformed file is always an error.
    fn load(path: &Path, required: bool) -> Result<Self> {
        match fs::read_to_string(path) {
            Ok(raw) => serde_json::from_str(&raw)
                .with_context(|| format!("agent: cannot parse {}", path.display())),
            Err(e) if !required && e.kind() == io::ErrorKind::NotFound => Ok(Self::default()),
            Err(e) => Err(e).with_context(|| format!("agent: cannot read {}", path.display())),
        }
    }

    /// Append the environment-driven entries. Config-file entries keep their
    /// position, so `AGENT_*` entries come last.
    fn merge_env(&mut self) {
        self.binds
            .extend(split_list("AGENT_BINDS").into_iter().map(PathBuf::from));
        self.robinds
            .extend(split_list("AGENT_ROBINDS").into_iter().map(PathBuf::from));
        self.envs.extend(split_list("AGENT_ENVS"));
    }
}

/// Expand a leading `~` to `home`. Returns `input` unchanged when it does not
/// start with `~` (or when `home` is empty).
fn expand_tilde(input: &str, home: &str) -> String {
    match input.strip_prefix('~') {
        Some(rest) if !home.is_empty() && rest.starts_with('/') => format!("{home}{rest}"),
        Some(rest) if !home.is_empty() && rest.is_empty() => home.to_string(),
        // `~user` forms are not supported.
        _ => input.to_string(),
    }
}

fn main() -> Result<()> {
    let home = match env::var("HOME") {
        Ok(h) if !h.is_empty() => h,
        _ => bail!("HOME is not set"),
    };
    // Config file first, then the `AGENT_*` environment variables. A path in
    // `AGENT_CONFIG` (with `~` expanded) replaces the default and must exist.
    let (config_path, required) = match env::var("AGENT_CONFIG") {
        Ok(v) if !v.is_empty() => (PathBuf::from(expand_tilde(&v, &home)), true),
        _ => (PathBuf::from(DEFAULT_CONFIG_PATH), false),
    };
    let mut config = AgentConfig::load(&config_path, required)?;
    config.merge_env();

    let args: Vec<String> = env::args().skip(1).collect();

    // If the first argument starts with `--`, the leading args are bwrap
    // options (until a `--` separator, after which the inner command begins).
    // Otherwise the args are the command, as before.
    let (bwrap_args, command): (Vec<String>, Vec<String>) =
        if args.first().is_some_and(|a| a.starts_with("--")) {
            match args.iter().position(|a| a == "--") {
                Some(i) => (args[..i].to_vec(), args[i + 1..].to_vec()),
                None => (args, Vec::new()),
            }
        } else {
            (Vec::new(), args)
        };
    let command: Vec<String> = if command.is_empty() {
        let shell = env::var("SHELL")
            .ok()
            .filter(|s| !s.is_empty())
            .unwrap_or_else(|| "/bin/sh".to_string());
        vec![shell]
    } else {
        command
    };

    let mut b = Command::new(BWRAP);

    // Empty, read-only root: everything must be explicitly mounted in.
    b.args(["--tmpfs", "/"]);

    // Bind mounts.
    b.args(["--dev", "/dev"]);
    b.args(["--proc", "/proc"]);
    b.args(["--ro-bind", "/run/current-system", "/run/current-system"]);
    b.args(["--ro-bind", "/etc/ssl/", "/etc/ssl/"]);
    b.args(["--ro-bind", "/etc/static/ssl/", "/etc/static/ssl/"]);
    b.args(["--ro-bind", "/etc/nix/nix.conf", "/etc/nix/nix.conf"]);
    b.args([
        "--ro-bind",
        "/etc/nix/registry.json",
        "/etc/nix/registry.json",
    ]);
    b.args(["--ro-bind", "/nix", "/nix"]);
    b.args(["--ro-bind", "/bin/sh", "/bin/sh"]);
    b.args(["--ro-bind", "/usr/bin/env", "/usr/bin/env"]);
    b.args(["--tmpfs", "/tmp"]);

    // Empty home skeleton on the (later remounted read-only) root tmpfs.
    b.args(["--dir", &home]);

    // Ephemeral, writable cache dir (hardcoded ~/.cache users).
    let cache = PathBuf::from(&home).join(".cache");
    b.args([OsStr::new("--tmpfs"), cache.as_os_str()]);

    // Namespace / privilege setup.
    // b.args(["--uid", "0"]);
    // b.args(["--gid", "0"]);
    b.arg("--unshare-user");
    b.arg("--unshare-pid");
    b.arg("--unshare-uts");
    b.arg("--unshare-ipc");
    b.arg("--clearenv");

    // Environment.
    let path = env::var("PATH")
        .ok()
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| "/usr/bin:/bin".to_string());
    b.args(["--setenv", "PATH", &path]);

    let term = match env::var("TERM") {
        Ok(v) if !v.is_empty() => v,
        _ => "dumb".to_string(),
    };
    b.args(["--setenv", "TERM", &term]);

    b.args(["--setenv", "HOME", &home]);
    b.args(["--setenv", "TMPDIR", "/tmp"]);

    if let Some(v) = env::var("XDG_RUNTIME_DIR").ok().filter(|v| !v.is_empty()) {
        b.args(["--setenv", "XDG_RUNTIME_DIR", &v]);
    }
    if let Some(v) = env::var("NIX_PATH").ok().filter(|v| !v.is_empty()) {
        b.args(["--setenv", "NIX_PATH", &v]);
    }

    // Copy or set additional env vars from `config.envs` (merged config file
    // and AGENT_ENVS). Each entry is `name` (copy host value) or `name=value`
    // (literal).
    //   `FOO,BAR`    copies host FOO/BAR
    //   `FOO=1,BAR`  sets FOO to literal "1", copies BAR
    for entry in &config.envs {
        // Split on the FIRST `=`; `name=value` literals override lookups.
        if let Some((name, value)) = entry.split_once('=') {
            if !name.is_empty() && !value.is_empty() {
                b.args(["--setenv", name, &expand_tilde(value, &home)]);
            }
        } else if let Some(v) = env::var(entry).ok().filter(|v| !v.is_empty()) {
            b.args(["--setenv", entry.as_str(), &v]);
        }
    }

    // Mount the merged bind lists (`~` expanded). Each entry is `src` (mapping
    // to its own path) or `src=dest`. A missing source is an error.
    for (flag, var, entries) in [
        ("--bind", "binds", &config.binds),
        ("--ro-bind", "robinds", &config.robinds),
    ] {
        for entry in entries {
            let entry = entry.to_string_lossy();
            // Split on the FIRST `=`; a bare path maps to its own path.
            let (src, dest) = match entry.split_once('=') {
                Some((s, d)) if !s.is_empty() && !d.is_empty() => {
                    (expand_tilde(s, &home), expand_tilde(d, &home))
                }
                _ => {
                    let p = expand_tilde(&entry, &home);
                    (p.clone(), p)
                }
            };
            if !Path::new(&src).exists() {
                bail!(
                    "agent: {var} entry not found: {src} (from {} or AGENT_{})",
                    config_path.display(),
                    var.to_uppercase()
                );
            }
            b.args([flag, &src, &dest]);
        }
    }

    // All static/agent binds are in place; make the root (and thus the
    // otherwise-empty $HOME) read-only. AGENT_BINDS entries remain writable
    // (separate mounts).
    b.args(["--remount-ro", "/"]);

    // Forward user-supplied bwrap options, then the inner command.
    b.args(&bwrap_args);
    b.args(&command);

    let status = b.status()?;
    match status.code() {
        Some(code) => process::exit(code),
        None => {
            use std::os::unix::process::ExitStatusExt;
            process::exit(128 + status.signal().unwrap_or(1));
        }
    }
}
