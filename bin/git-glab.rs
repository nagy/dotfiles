#!/usr/bin/env rust-script
//! ```cargo
//! [dependencies]
//! anyhow = "1"
//! clap = { version = "4", features = ["derive"] }
//! clap_complete = "4"
//! gix = { version = "0.90", default-features = false, features = ["sha1"] }
//! jiff = "0.2"
//! serde_json = { version = "1", features = ["preserve_order"] }
//! ```

//! git-glab: keep GitLab REST API objects in the local git repository.
//!
//! "fetch" asks GitLab (through `glab api`) and stores each object as a blob:
//!     refs/gitlab/<type>:<key>.json
//! "api" and "status" read the repository only. They never talk to the server.
//! "clear" removes all refs under refs/gitlab/.
//!
//! Each fetch writes one commit without a parent, so only the latest state is kept.
//! The commit message holds the cursor for the next incremental fetch.
//!
//! Limits:
//! - An incremental fetch gets only the objects with a new updated_at. A field that
//!   GitLab computes without a change of updated_at can be stale until `fetch --full`.
//! - `git log --all` shows the commits of the cache. To hide them:
//!   git log --exclude='refs/gitlab/*' --all
//!
//! Needs: git 2.36 or later, glab. Put this file on PATH as `git-glab` to call it as
//! `git glab`.

use std::{
    collections::{BTreeMap, BTreeSet},
    io::{BufWriter, Write},
    process::{Command, Stdio},
};

use anyhow::{anyhow, bail, Context, Result};
use clap::{CommandFactory, Parser, Subcommand, ValueEnum};
use clap_complete::Shell;
use gix::{
    bstr::BString,
    objs::{
        self,
        tree::{Entry, EntryKind},
    },
    refs::{
        transaction::{PreviousValue, RefEdit},
        FullName, Target,
    },
    ObjectId, Repository,
};
use jiff::Timestamp;
use serde_json::Value;

// NIX-RUST-PROGRAM: GLAB glab glab
const GLAB: &str = "glab";

const REF_PREFIX: &str = "refs/gitlab";
const TYPES: [Type; 4] = [
    Type::MergeRequests,
    Type::Issues,
    Type::Pipelines,
    Type::Deployments,
];

#[derive(Clone, Copy, Debug, PartialEq, Eq, ValueEnum)]
enum Type {
    #[value(name = "merge_requests")]
    MergeRequests,
    #[value(name = "issues")]
    Issues,
    #[value(name = "pipelines")]
    Pipelines,
    #[value(name = "deployments")]
    Deployments,
}

impl Type {
    fn name(self) -> &'static str {
        match self {
            Self::MergeRequests => "merge_requests",
            Self::Issues => "issues",
            Self::Pipelines => "pipelines",
            Self::Deployments => "deployments",
        }
    }

    fn from_name(name: &str) -> Option<Self> {
        TYPES.into_iter().find(|ty| ty.name() == name)
    }

    fn key(self) -> &'static str {
        match self {
            Self::MergeRequests | Self::Issues => "iid",
            Self::Pipelines | Self::Deployments => "id",
        }
    }

    fn ref_name(self) -> String {
        format!("{REF_PREFIX}/{}", self.name())
    }
}

#[derive(Clone, Copy, Debug, ValueEnum)]
enum ApiOutput {
    Json,
    Ndjson,
}

fn parse_per_page(value: &str) -> std::result::Result<u32, String> {
    let value: u32 = value
        .parse()
        .map_err(|_| "--per-page must be a number from 1 to 100".to_string())?;
    if (1..=100).contains(&value) {
        Ok(value)
    } else {
        Err("--per-page must be a number from 1 to 100".to_string())
    }
}

/// Keep GitLab REST API objects in the local git repository.
#[derive(Parser)]
#[command(name = "git-glab", about)]
struct Cli {
    #[command(subcommand)]
    cmd: Cmd,
}

#[derive(Subcommand)]
enum Cmd {
    /// Fetch objects from GitLab into refs/gitlab/<type>
    Fetch {
        /// Objects for each request, 1 to 100
        #[arg(long, default_value_t = 100, value_parser = parse_per_page)]
        per_page: u32,
        /// Continue with more requests until the server has no more objects
        #[arg(long)]
        paginate: bool,
        /// Ignore the cache and fetch all objects again (includes --paginate, also removes deleted objects)
        #[arg(long)]
        full: bool,
        /// Types to fetch (default: all)
        #[arg(value_enum)]
        types: Vec<Type>,
    },
    /// Read cached objects without talking to the server
    Api {
        /// Endpoint: projects/:id/<type> or projects/:id/<type>/<key>
        endpoint: String,
        /// Output format
        #[arg(long, value_enum, default_value_t = ApiOutput::Json)]
        output: ApiOutput,
        /// Accepted for compatibility with glab api; the cache has no pages
        #[arg(long)]
        paginate: bool,
    },
    /// Show cache state
    Status,
    /// Remove all cached refs under refs/gitlab/
    Clear,
    /// Generate shell completions
    Completions {
        /// The shell to generate completions for
        #[arg(value_enum)]
        shell: Shell,
    },
}

#[derive(Default)]
struct Meta {
    cursor: String,
    project: String,
    complete: bool,
}

fn parse_meta(message: &str) -> Meta {
    let mut meta = Meta::default();
    for line in message.lines() {
        if let Some(value) = line.strip_prefix("Cursor: ") {
            meta.cursor = value.trim().to_string();
        } else if let Some(value) = line.strip_prefix("Project: ") {
            meta.project = value.trim().to_string();
        } else if let Some(value) = line.strip_prefix("Complete: ") {
            meta.complete = value.trim() == "yes";
        }
    }
    meta
}

struct Cache {
    id: ObjectId,
    meta: Meta,
    entries: BTreeMap<BString, ObjectId>,
    committed_at: i64,
}

fn load_cache(repo: &Repository, ref_name: &str) -> Result<Option<Cache>> {
    let Some(mut reference) = repo.try_find_reference(ref_name)? else {
        return Ok(None);
    };
    let commit = reference.peel_to_commit()?;
    let message = std::str::from_utf8(commit.message_raw()?)
        .context("cache commit message is not UTF-8")?;
    let meta = parse_meta(message);
    let tree = commit.tree()?;
    let mut entries = BTreeMap::new();
    for entry in tree.iter() {
        let entry = entry?;
        entries.insert(entry.filename().to_owned(), entry.object_id());
    }
    Ok(Some(Cache {
        id: commit.id,
        meta,
        entries,
        committed_at: commit.time()?.seconds,
    }))
}

struct FetchOptions {
    per_page: u32,
    paginate: bool,
    full: bool,
}

fn cache_commit_id(repo: &Repository, ref_name: &str) -> Result<Option<ObjectId>> {
    let Some(mut reference) = repo.try_find_reference(ref_name)? else {
        return Ok(None);
    };
    let commit = reference.peel_to_commit()?;
    Ok(Some(commit.id))
}

fn fetch_type(repo: &Repository, ty: Type, opts: &FetchOptions) -> Result<()> {
    let ref_name = ty.ref_name();
    let existing = if opts.full {
        None
    } else {
        load_cache(repo, &ref_name)?
    };
    let old_ref = match &existing {
        Some(cache) => Some(cache.id),
        None => cache_commit_id(repo, &ref_name)?,
    };

    let (meta, mut entries, use_existing) = match existing {
        Some(cache) => (cache.meta, cache.entries, true),
        None => (Meta::default(), BTreeMap::new(), false),
    };

    let mut projects = BTreeSet::new();
    if !meta.project.is_empty() {
        projects.insert(meta.project.clone());
    }
    let mut cursor = if meta.cursor.is_empty() {
        None
    } else {
        Some(
            meta.cursor
                .parse::<Timestamp>()
                .with_context(|| format!("invalid cursor in {ref_name}"))?
                .as_second(),
        )
    };

    let mut total = 0usize;
    let mut complete = meta.complete;
    let mut full_page_had_cursor = None;
    let paginate = opts.paginate || opts.full;

    loop {
        let cursor_before = cursor;
        let query = build_query(opts.per_page, paginate, cursor_before)?;
        let endpoint = format!("projects/:id/{}?{query}", ty.name());
        let objects = fetch_page(ty, &endpoint)?;
        let page_len = objects.len();
        total += page_len;

        for object in objects {
            let key = match object.get(ty.key()) {
                Some(Value::Number(number)) => number.to_string(),
                _ => bail!(
                    "cannot use the answer for {}: object without {}",
                    ty.name(),
                    ty.key()
                ),
            };
            if let Some(Value::String(updated_at)) = object.get("updated_at") {
                let timestamp = updated_at.parse::<Timestamp>().map_err(|_| {
                    anyhow!(
                        "cannot use the answer for {}: unknown time format: {updated_at}",
                        ty.name()
                    )
                })?;
                let seconds = timestamp.as_second();
                cursor = Some(cursor.map_or(seconds, |max| max.max(seconds)));
            }
            if let Some(Value::Number(number)) = object.get("project_id") {
                projects.insert(number.to_string());
            }

            let mut data = serde_json::to_vec(&object)?;
            data.push(b'\n');
            let blob = repo.write_blob(data)?;
            entries.insert(format!("{key}.json").into(), blob.detach());
        }

        // glab finds the project from the git remotes, and that can change between two fetches.
        // Deployments have no project_id, so they are not checked.
        if projects.len() > 1 {
            let list = projects.into_iter().collect::<Vec<_>>().join(", ");
            bail!("objects of more than one project ({list}): use fetch --full");
        }
        // Complete: the cache holds all objects of the server, not only the newest page.
        if !use_existing {
            complete = paginate || page_len < opts.per_page as usize;
        }

        if page_len < opts.per_page as usize {
            break;
        }
        // shortcut: the cursor has a resolution of 1 second and updated_after includes
        // the cursor, so a full page of objects with the same second cannot be passed.
        if let Some(before) = cursor_before {
            if cursor == Some(before) {
                bail!(
                    "{}: {} objects have the same second in updated_at, the cursor cannot move",
                    ty.name(),
                    opts.per_page
                );
            }
        } else if paginate && cursor.is_none() {
            bail!(
                "{}: page was full but no object has a usable updated_at cursor",
                ty.name()
            );
        }
        if !paginate {
            full_page_had_cursor = Some(cursor_before.is_some());
            break;
        }
    }
    let project = projects.iter().next().cloned().unwrap_or_default();
    let cursor = match cursor {
        Some(seconds) => Timestamp::from_second(seconds)?.to_string(),
        None => String::new(),
    };

    let cached = entries.len();
    let tree_entries: Vec<Entry> = entries
        .into_iter()
        .map(|(filename, oid)| Entry {
            mode: EntryKind::Blob.into(),
            filename,
            oid,
        })
        .collect();
    let tree_id = repo
        .write_object(&objs::Tree {
            entries: tree_entries,
        })?
        .detach();

    let message = fetch_message(ty, total, &cursor, &project, complete);
    let signature = gix::actor::Signature {
        name: "git-glab".into(),
        email: "git-glab@localhost".into(),
        time: gix::date::Time::now_utc(),
    };
    let commit_id = repo
        .write_object(&objs::Commit {
            tree: tree_id,
            parents: Default::default(),
            author: signature.clone(),
            committer: signature.clone(),
            encoding: None,
            message: message.into(),
            extra_headers: Vec::new(),
        })?
        .detach();

    // The ref moves once, and only when it still has the value from the start of
    // this fetch: a failure in the middle keeps the old cache, and a parallel fetch
    // cannot be overwritten.
    if let Err(err) = update_ref(repo, &ref_name, commit_id, old_ref, &signature) {
        let conflict = err
            .chain()
            .any(|cause| cause.downcast_ref::<gix::Error>().is_some_and(|err| err.is_conflict()));
        if conflict {
            bail!(
                "{} changed during the fetch (parallel fetch?), run fetch again",
                ty.name()
            );
        }
        return Err(err.context(format!("cannot update {ref_name}")));
    }

    println!(
        "{:<15} {:>4} fetched, {:>5} cached",
        ty.name(),
        total,
        cached
    );
    if let Some(had_cursor) = full_page_had_cursor {
        if had_cursor {
            println!("  page was full: more changes wait on the server, run fetch again");
        } else {
            println!("  page was full: older objects are not cached, 'fetch --full' gets all");
        }
    }
    Ok(())
}

fn build_query(per_page: u32, paginate: bool, cursor: Option<i64>) -> Result<String> {
    // Each request asks for the first page of a new query, also with --paginate.
    // Pages by offset lose objects when the order changes between two requests,
    // and the sort key updated_at does change.
    // With a cursor, or to get all objects: oldest change first, so a full page
    // moves the cursor and the next request continues. Else: newest first, so
    // the one page holds the latest objects.
    let mut query = format!("per_page={per_page}&order_by=updated_at");
    match cursor {
        Some(seconds) => {
            let cursor = Timestamp::from_second(seconds)?.to_string();
            query.push_str("&sort=asc&updated_after=");
            query.push_str(&cursor.replace(':', "%3A"));
        }
        None if paginate => query.push_str("&sort=asc"),
        None => query.push_str("&sort=desc"),
    }
    Ok(query)
}

fn fetch_page(ty: Type, endpoint: &str) -> Result<Vec<Value>> {
    let output = Command::new(GLAB)
        .args(["api", endpoint, "--output", "ndjson"])
        .stderr(Stdio::inherit())
        .output()
        .map_err(|err| anyhow!("request for {} failed: {err}", ty.name()))?;
    if !output.status.success() {
        bail!("request for {} failed", ty.name());
    }

    let mut objects = Vec::new();
    let stream = serde_json::Deserializer::from_slice(&output.stdout).into_iter::<Value>();
    for item in stream {
        let object = match item {
            Ok(object) if object.is_object() => object,
            Ok(_) => bail!("answer is not a JSON object"),
            Err(err) => bail!("{err}"),
        };
        objects.push(object);
    }
    Ok(objects)
}

fn fetch_message(ty: Type, total: usize, cursor: &str, project: &str, complete: bool) -> String {
    format!(
        "fetch {}\n\nFetched: {}\nCursor: {}\nProject: {}\nComplete: {}\n",
        ty.name(),
        total,
        cursor,
        project,
        if complete { "yes" } else { "no" }
    )
}

fn update_ref(
    repo: &Repository,
    ref_name: &str,
    new: ObjectId,
    old: Option<ObjectId>,
    signature: &gix::actor::Signature,
) -> Result<()> {
    let name = FullName::try_from(ref_name.to_owned())?;
    let expected = match old {
        Some(id) => PreviousValue::MustExistAndMatch(Target::Object(id)),
        None => PreviousValue::MustNotExist,
    };
    let edit = RefEdit::update(name, Target::Object(new), expected, "git glab fetch");
    let mut time_buf = gix::date::parse::TimeBuf::default();
    let committer = signature.to_ref(&mut time_buf);
    repo.edit_references_as([edit], Some(committer))?;
    Ok(())
}

fn cmd_fetch(
    repo: &Repository,
    types: Vec<Type>,
    per_page: u32,
    paginate: bool,
    full: bool,
) -> Result<()> {
    let opts = FetchOptions {
        per_page,
        paginate,
        full,
    };
    let types = if types.is_empty() { TYPES.to_vec() } else { types };
    for ty in types {
        fetch_type(repo, ty, &opts)?;
    }
    Ok(())
}

fn cmd_api(repo: &Repository, endpoint: &str, output: ApiOutput) -> Result<()> {
    let endpoint = endpoint.strip_prefix('/').unwrap_or(endpoint);
    if endpoint.contains('?') {
        bail!("api: query parameters are not supported, filter the output with jq");
    }
    let path = endpoint
        .strip_prefix("projects/:id/")
        .or_else(|| endpoint.strip_prefix("projects/:fullpath/"))
        .ok_or_else(|| {
            anyhow!("api: only projects/:id/<type> and projects/:id/<type>/<key> are cached")
        })?;
    let (type_name, rest) = match path.split_once('/') {
        Some((type_name, rest)) => (type_name, Some(rest)),
        None => (path, None),
    };
    let ty = Type::from_name(type_name).ok_or_else(|| {
        anyhow!(
            "unknown type '{type_name}' (known: merge_requests issues pipelines deployments)"
        )
    })?;
    let Some(cache) = load_cache(repo, &ty.ref_name())? else {
        bail!(
            "{} is not fetched: run 'git glab fetch {}'",
            ty.name(),
            ty.name()
        );
    };

    match rest {
        Some(rest) if rest.contains('/') => {
            bail!(
                "api: '{path}' is not cached, only {} and {}/<{}>",
                ty.name(),
                ty.name(),
                ty.key()
            );
        }
        Some(key) => {
            let filename: BString = format!("{key}.json").into();
            let Some(oid) = cache.entries.get(&filename) else {
                bail!("{path} is not in the cache");
            };
            let blob = repo.find_blob(*oid)?;
            std::io::stdout().write_all(&blob.data)?;
        }
        None => {
            let mut objects = Vec::with_capacity(cache.entries.len());
            for oid in cache.entries.values() {
                let blob = repo.find_blob(*oid)?;
                let value: Value = serde_json::from_slice(&blob.data)
                    .with_context(|| format!("{} cache entry is not JSON", ty.name()))?;
                let sort_key = value
                    .get(ty.key())
                    .and_then(Value::as_i64)
                    .with_context(|| {
                        format!("{} cache entry has no numeric {}", ty.name(), ty.key())
                    })?;
                objects.push((sort_key, value));
            }
            objects.sort_by(|a, b| b.0.cmp(&a.0));
            let values: Vec<Value> = objects.into_iter().map(|(_, value)| value).collect();

            let stdout = std::io::stdout();
            let mut out = BufWriter::new(stdout.lock());
            match output {
                ApiOutput::Json => {
                    serde_json::to_writer(&mut out, &values)?;
                    out.write_all(b"\n")?;
                }
                ApiOutput::Ndjson => {
                    for value in &values {
                        serde_json::to_writer(&mut out, value)?;
                        out.write_all(b"\n")?;
                    }
                }
            }
            out.flush()?;
        }
    }
    Ok(())
}

fn cmd_status(repo: &Repository) -> Result<()> {
    let now = Timestamp::now().as_second();
    for ty in TYPES {
        let Some(cache) = load_cache(repo, &ty.ref_name())? else {
            println!("{:<15} not fetched", ty.name());
            continue;
        };
        let state = if cache.meta.complete {
            "complete"
        } else {
            "partial"
        };
        println!(
            "{:<15} {:>5} cached ({}), fetched {}, cursor {}",
            ty.name(),
            cache.entries.len(),
            state,
            human_ago(now - cache.committed_at),
            cache.meta.cursor
        );
    }
    Ok(())
}

fn cmd_clear(repo: &Repository) -> Result<()> {
    let mut edits = Vec::new();
    for reference in repo.references()?.prefixed("refs/gitlab/")? {
        let reference = reference?;
        edits.push(RefEdit::delete(
            FullName::from(reference.name()),
            PreviousValue::MustExistAndMatch(reference.target().into()),
        ));
    }
    let count = edits.len();
    if !edits.is_empty() {
        let signature = gix::actor::Signature {
            name: "git-glab".into(),
            email: "git-glab@localhost".into(),
            time: gix::date::Time::now_utc(),
        };
        let mut time_buf = gix::date::parse::TimeBuf::default();
        let committer = signature.to_ref(&mut time_buf);
        repo.edit_references_as(edits, Some(committer))?;
    }
    println!("cleared {count} refs");
    Ok(())
}

fn human_ago(seconds: i64) -> String {
    let seconds = seconds.max(0);
    let (count, unit) = if seconds < 60 {
        (seconds, "second")
    } else if seconds < 3600 {
        (seconds / 60, "minute")
    } else if seconds < 86400 {
        (seconds / 3600, "hour")
    } else if seconds < 7 * 86400 {
        (seconds / 86400, "day")
    } else if seconds < 30 * 86400 {
        (seconds / (7 * 86400), "week")
    } else if seconds < 365 * 86400 {
        (seconds / (30 * 86400), "month")
    } else {
        (seconds / (365 * 86400), "year")
    };
    let suffix = if count == 1 { "" } else { "s" };
    format!("{count} {unit}{suffix} ago")
}

fn open_repo() -> Result<Repository> {
    gix::discover_with_environment_overrides(".").context("cannot open the current git repository")
}

fn run() -> Result<()> {
    let cli = Cli::parse();
    match cli.cmd {
        Cmd::Completions { shell } => {
            let mut cmd = Cli::command();
            let name = cmd.get_name().to_string();
            clap_complete::generate(shell, &mut cmd, name, &mut std::io::stdout());
        }
        Cmd::Fetch {
            per_page,
            paginate,
            full,
            types,
        } => {
            let repo = open_repo()?;
            cmd_fetch(&repo, types, per_page, paginate, full)?;
        }
        Cmd::Api {
            endpoint,
            output,
            paginate: _,
        } => {
            let repo = open_repo()?;
            cmd_api(&repo, &endpoint, output)?;
        }
        Cmd::Status => {
            let repo = open_repo()?;
            cmd_status(&repo)?;
        }
        Cmd::Clear => {
            let repo = open_repo()?;
            cmd_clear(&repo)?;
        }
    }
    Ok(())
}

fn main() -> std::process::ExitCode {
    match run() {
        Ok(()) => std::process::ExitCode::SUCCESS,
        Err(err) => {
            eprintln!("git-glab: {err:#}");
            std::process::ExitCode::FAILURE
        }
    }
}
