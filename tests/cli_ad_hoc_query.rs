#![cfg(unix)]

//! Black-box tests for `orgfdb query --source` and `orgfdb search --source`: stderr, exit codes and files on disk.

use std::{
    collections::BTreeMap,
    fs,
    os::unix::fs::PermissionsExt,
    path::{Path, PathBuf},
    process::{Command, Output},
};

use serde_json::Value;

struct Fixture(PathBuf);

impl Fixture {
    fn new(name: &str) -> Self {
        let dir = std::env::temp_dir().join(format!("orgfdb-ad-hoc-{name}-{}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).unwrap();
        Self(fs::canonicalize(dir).unwrap())
    }

    fn path(&self, relative: &str) -> PathBuf {
        self.0.join(relative)
    }

    fn write(&self, relative: &str, content: &[u8]) {
        let path = self.path(relative);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, content).unwrap();
    }

    /// Runs `orgfdb` in `cwd` with the cache and runtime directories inside the fixture.
    fn run_in(&self, cwd: &Path, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_orgfdb"))
            .current_dir(cwd)
            .env("XDG_RUNTIME_DIR", self.path("xdg/run"))
            .env("XDG_CACHE_HOME", self.path("xdg/cache"))
            .args(args)
            .output()
            .unwrap()
    }

    fn run(&self, args: &[&str]) -> Output {
        self.run_in(&self.0, args)
    }
}

impl Drop for Fixture {
    fn drop(&mut self) {
        let _ = make_accessible(&self.0);
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn make_accessible(path: &Path) -> std::io::Result<()> {
    fs::set_permissions(path, fs::Permissions::from_mode(0o755))?;
    if path.is_dir() {
        for entry in fs::read_dir(path)? {
            let _ = make_accessible(&entry?.path());
        }
    }
    Ok(())
}

fn stdout_json(output: &Output) -> Value {
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    serde_json::from_slice(&output.stdout).unwrap()
}

fn stderr(output: &Output) -> String {
    String::from_utf8(output.stderr.clone()).unwrap()
}

fn file_paths(value: &Value) -> Vec<String> {
    value["results"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| row["path"].as_str().unwrap().to_string())
        .collect()
}

/// Makes `path` unreadable and reports whether that took effect; root ignores modes.
fn make_unreadable(path: &Path) -> bool {
    fs::set_permissions(path, fs::Permissions::from_mode(0o000)).unwrap();
    let readable = if path.is_dir() {
        fs::read_dir(path).is_ok()
    } else {
        fs::read(path).is_ok()
    };
    if readable {
        eprintln!(
            "note: {} stays readable (running as root?); skipping that case",
            path.display()
        );
    }
    !readable
}

#[test]
fn relative_sources_resolve_against_working_directory() {
    let fixture = Fixture::new("relative");
    fixture.write("work/notes/a.org", b"* Alpha\n");
    let output = fixture.run_in(
        &fixture.path("work"),
        &["query", "--source", "./notes/../notes/a.org", "(files)"],
    );
    let value = stdout_json(&output);
    assert_eq!(
        file_paths(&value),
        [fixture.path("work/notes/a.org").display().to_string()]
    );
}

#[test]
fn explicit_non_org_source_writes_no_warning() {
    let fixture = Fixture::new("non-org");
    fixture.write("notes.txt", b"* Not parsed\n\xff\n");
    let output = fixture.run(&["query", "--source", "notes.txt", "(headings)"]);
    assert_eq!(stdout_json(&output)["results"], Value::Array(Vec::new()));
    assert_eq!(stderr(&output), "");
}

#[test]
fn unreadable_explicit_non_org_source_is_listed() {
    let fixture = Fixture::new("unreadable-non-org");
    fixture.write("report.pdf", b"%PDF\n");
    make_unreadable(&fixture.path("report.pdf"));
    let output = fixture.run(&["query", "--source", "report.pdf", "(fs-files)"]);
    let paths = file_paths(&stdout_json(&output));
    assert_eq!(paths.len(), 1, "{paths:?}");
    assert!(paths[0].ends_with("/report.pdf"), "{paths:?}");
    assert_eq!(stderr(&output), "");
}

#[test]
fn unreadable_explicit_sources_fail_with_io() {
    let fixture = Fixture::new("unreadable");
    fixture.write("locked.org", b"* Locked\n");
    fixture.write("locked-dir/a.org", b"* A\n");
    for relative in ["locked.org", "locked-dir"] {
        let path = fixture.path(relative);
        if !make_unreadable(&path) {
            continue;
        }
        let output = fixture.run(&[
            "query",
            "--error-format",
            "json",
            "--source",
            relative,
            "(headings)",
        ]);
        assert_eq!(output.status.code(), Some(1), "{relative}");
        let error: Value = serde_json::from_str(stderr(&output).trim()).unwrap();
        assert_eq!(error["error"]["kind"], "io", "{relative}");
        assert_eq!(
            error["error"]["path"],
            path.display().to_string(),
            "{relative}"
        );
    }
}

#[test]
fn bad_discovered_files_are_skipped_with_rebuild_warning() {
    let fixture = Fixture::new("discovered");
    fixture.write("notes/good.org", b"* Good\n");
    fixture.write("notes/invalid.org", b"* Bad \xff\n");
    fixture.write("notes/locked.org", b"* Locked\n");
    let locked = make_unreadable(&fixture.path("notes/locked.org"));
    fixture.write(
        "config.toml",
        format!(
            "db_path = {:?}\n\n[search]\nfts5_enabled = false\n\n[[dirs]]\npath = \"notes\"\nrecursive = false\n",
            fixture.path("db/index.sqlite"),
        )
        .as_bytes(),
    );
    let rebuild = fixture.run(&["rebuild", "--config", "config.toml"]);
    assert!(rebuild.status.success(), "{}", stderr(&rebuild));
    assert!(stderr(&rebuild).contains("skipped: file is not valid UTF-8"));

    let output = fixture.run(&["query", "--source", "notes", "(files)"]);
    let mut expected = vec![fixture.path("notes/good.org").display().to_string()];
    if locked {
        assert!(stderr(&rebuild).contains("locked.org: skipped:"));
    } else {
        expected.push(fixture.path("notes/locked.org").display().to_string());
    }
    assert_eq!(file_paths(&stdout_json(&output)), expected);
    assert_eq!(stderr(&output), stderr(&rebuild));
}

/// Makes the directory `path` listable but not searchable (`r` without `x`) and
/// reports whether its entries can no longer be stat'ed; root ignores modes.
fn make_unsearchable(path: &Path) -> bool {
    fs::set_permissions(path, fs::Permissions::from_mode(0o644)).unwrap();
    let searchable = fs::read_dir(path)
        .unwrap()
        .all(|entry| fs::symlink_metadata(entry.unwrap().path()).is_ok());
    if searchable {
        eprintln!(
            "note: {} stays searchable (running as root?); skipping that case",
            path.display()
        );
    }
    !searchable
}

/// An entry below a directory source that cannot be read or stat'ed is skipped
/// with a warning by ad-hoc runs, while `rebuild` fails with kind `io` and keeps
/// the existing index.
#[test]
fn unreadable_discovered_entries_skip_ad_hoc_and_fail_rebuild() {
    type BreakEntry = fn(&Fixture) -> Option<&'static str>;
    let cases: [(&str, BreakEntry); 3] = [
        ("symlink-loop", |fixture| {
            std::os::unix::fs::symlink("loop.org", fixture.path("notes/loop.org")).unwrap();
            Some("notes/loop.org")
        }),
        ("locked-dir", |fixture| {
            fixture.write("notes/locked/c.org", b"* C\n");
            make_unreadable(&fixture.path("notes/locked")).then_some("notes/locked")
        }),
        ("unsearchable-dir", |fixture| {
            fixture.write("notes/listed/d.txt", b"");
            make_unsearchable(&fixture.path("notes/listed")).then_some("notes/listed/d.txt")
        }),
    ];
    for (name, break_entry) in cases {
        let fixture = Fixture::new(&format!("unreadable-entry-{name}"));
        fixture.write("notes/a.org", b"* A\n");
        fixture.write("notes/sub/b.org", b"* B\n");
        fixture.write(
            "config.toml",
            format!(
                "db_path = {:?}\n\n[search]\nfts5_enabled = false\n\n[[dirs]]\npath = \"notes\"\nrecursive = true\n",
                fixture.path("db/index.sqlite"),
            )
            .as_bytes(),
        );
        let rebuild = fixture.run(&["rebuild", "--config", "config.toml"]);
        assert!(rebuild.status.success(), "{name}: {}", stderr(&rebuild));
        let index_state = || {
            let files = fixture.run(&["query", "--config", "config.toml", "(files)"]);
            let status = fixture.run(&["status", "--config", "config.toml"]);
            (
                stdout_json(&files),
                stdout_json(&status)["generation"].clone(),
            )
        };
        let before = index_state();

        let Some(relative) = break_entry(&fixture) else {
            continue;
        };
        let entry = fixture.path(relative).display().to_string();

        // Persistent indexing fails and writes nothing.
        let rebuild = fixture.run(&[
            "--error-format",
            "json",
            "rebuild",
            "--config",
            "config.toml",
        ]);
        assert_eq!(
            rebuild.status.code(),
            Some(1),
            "{name}: {}",
            stderr(&rebuild)
        );
        assert_eq!(
            stderr(&rebuild).lines().count(),
            1,
            "{name}: {}",
            stderr(&rebuild)
        );
        let error: Value = serde_json::from_str(stderr(&rebuild).trim()).unwrap();
        assert_eq!(error["error"]["kind"], "io", "{name}: {error}");
        assert_eq!(error["error"]["path"], entry, "{name}: {error}");
        assert!(
            error["error"]["message"].as_str().unwrap().contains(&entry),
            "{name}: {error}"
        );
        assert_eq!(index_state(), before, "{name}");

        // Ad-hoc runs skip the entry with one warning, for every target.
        let warning = format!("warning: {entry}: skipped: ");
        let query = fixture.run(&["query", "--source", "notes", "--recursive", "(files)"]);
        assert_eq!(
            file_paths(&stdout_json(&query)),
            [
                fixture.path("notes/a.org").display().to_string(),
                fixture.path("notes/sub/b.org").display().to_string(),
            ],
            "{name}"
        );
        let text = stderr(&query);
        assert!(
            text.starts_with(&warning) && text.lines().count() == 1,
            "{name}: {text}"
        );
        for args in [
            &["search", "--source", "notes", "--recursive", "A"][..],
            &["query", "--source", "notes", "--recursive", "(fs-files)"],
        ] {
            let output = fixture.run(args);
            assert!(
                output.status.success(),
                "{name} {args:?}: {}",
                stderr(&output)
            );
            assert_eq!(stderr(&output), text, "{name} {args:?}");
        }
        let json = fixture.run(&[
            "--error-format",
            "json",
            "query",
            "--source",
            "notes",
            "--recursive",
            "(files)",
        ]);
        assert!(json.status.success(), "{name}: {}", stderr(&json));
        let warning: Value = serde_json::from_str(stderr(&json).trim()).unwrap();
        assert_eq!(warning["warning"]["path"], entry, "{name}: {warning}");
        assert_eq!(
            format!(
                "warning: {entry}: {}\n",
                warning["warning"]["message"].as_str().unwrap()
            ),
            text,
            "{name}"
        );
    }
}

#[test]
fn filesystem_queries_read_no_org_content() {
    let fixture = Fixture::new("fs-no-content");
    fixture.write("notes/good.org", b"* Good\n");
    fixture.write("notes/invalid.org", b"* Bad \xff\n");
    fixture.write("notes/locked.org", b"* Locked\n");
    make_unreadable(&fixture.path("notes/locked.org"));
    for query in ["(fs-files)", "(fs-dirs)"] {
        let output = fixture.run(&["query", "--source", "notes", query]);
        assert!(output.status.success(), "{query}: {}", stderr(&output));
        assert_eq!(stderr(&output), "", "{query}");
    }
    let output = fixture.run(&["query", "--source", "notes", "(files)"]);
    assert!(output.status.success(), "{}", stderr(&output));
    assert!(stderr(&output).contains("skipped: file is not valid UTF-8"));

    fixture.write("locked-explicit.org", b"* Locked\n");
    if make_unreadable(&fixture.path("locked-explicit.org")) {
        let output = fixture.run(&[
            "--error-format",
            "json",
            "query",
            "--source",
            "locked-explicit.org",
            "(fs-files)",
        ]);
        assert!(output.status.success(), "{}", stderr(&output));
        let output = fixture.run(&[
            "--error-format",
            "json",
            "query",
            "--source",
            "locked-explicit.org",
            "(headings)",
        ]);
        assert_eq!(output.status.code(), Some(1));
        let error: Value = serde_json::from_str(&stderr(&output)).unwrap();
        assert_eq!(error["error"]["kind"], "io");
        assert_eq!(
            error["error"]["path"],
            fixture.path("locked-explicit.org").display().to_string()
        );
    }
    let output = fixture.run(&["query", "--source", "notes/invalid.org", "(fs-dirs)"]);
    assert!(output.status.success(), "{}", stderr(&output));
    assert_eq!(stderr(&output), "");
}

#[test]
fn ad_hoc_error_precedence_reports_exactly_one_error() {
    let fixture = Fixture::new("precedence");
    fixture.write("bad.toml", b"db_path = [");
    let first = fixture.path("first.org").display().to_string();
    let spec = r#"{"columns":[{"name":"file-name"}]}"#;
    let cases: [(&[&str], &str, Option<&str>); 8] = [
        (
            &[
                "--source",
                "missing.org",
                "--output",
                "outline",
                "(fs-files)",
            ],
            "usage",
            None,
        ),
        (
            &["--source", "missing.org", "--include", "path", "(fs-files)"],
            "usage",
            None,
        ),
        (
            &[
                "--source",
                "missing.org",
                "--output",
                "outline",
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                spec,
                "(fs-files)",
            ],
            "usage",
            None,
        ),
        (
            &[
                "--source",
                "missing.org",
                "--include",
                "path",
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                spec,
                "(fs-dirs)",
            ],
            "usage",
            None,
        ),
        (
            &["--source", "missing.org", "(headings"],
            "query-invalid",
            None,
        ),
        (
            &["--source", "first.org", "--source", "second", "(headings)"],
            "io",
            Some(&first),
        ),
        (
            &["--source", "missing.org", r#"(links (status "resolved"))"#],
            "query-invalid",
            None,
        ),
        (
            &[
                "--config",
                "bad.toml",
                "--source",
                "missing.org",
                "(headings",
            ],
            "config",
            Some("bad.toml"),
        ),
    ];
    for (args, kind, path) in cases {
        let mut full = vec!["query", "--error-format", "json"];
        full.extend(args);
        let output = fixture.run(&full);
        let exit_code = if kind == "usage" { 2 } else { 1 };
        assert_eq!(output.status.code(), Some(exit_code), "{args:?}");
        assert!(output.stdout.is_empty(), "{args:?}");
        let stderr = stderr(&output);
        assert_eq!(stderr.lines().count(), 1, "{args:?}: {stderr}");
        let error: Value = serde_json::from_str(&stderr).unwrap();
        assert_eq!(error["error"]["kind"], kind, "{args:?}");
        assert_eq!(error["error"]["path"].as_str(), path, "{args:?}");

        let text = fixture.run(&[&["query"], args].concat());
        assert_eq!(text.status.code(), Some(exit_code), "{args:?}");
        // The text form writes the same single error message.
        assert_eq!(
            String::from_utf8_lossy(&text.stderr).trim_end(),
            error["error"]["message"].as_str().unwrap(),
            "{args:?}"
        );
    }
}

/// Every path under `root` with file contents, so new or changed files show.
fn snapshot(root: &Path) -> BTreeMap<PathBuf, Option<Vec<u8>>> {
    let mut entries = BTreeMap::new();
    let mut pending = vec![root.to_path_buf()];
    while let Some(dir) = pending.pop() {
        for entry in fs::read_dir(&dir).unwrap() {
            let path = entry.unwrap().path();
            if path.is_dir() {
                pending.push(path.clone());
                entries.insert(path, None);
            } else {
                entries.insert(path.clone(), Some(fs::read(&path).unwrap()));
            }
        }
    }
    entries
}

#[test]
fn ad_hoc_query_writes_no_files() {
    let fixture = Fixture::new("isolation");
    fixture.write("indexed/notes/a.org", b"* Alpha\nbody\n");
    fixture.write(
        "indexed/config.toml",
        b"db_path = \"org-files-db.sqlite\"\n\n[search]\nfts5_enabled = false\n\n[[dirs]]\npath = \"notes\"\nrecursive = true\n",
    );
    fs::create_dir_all(fixture.path("empty")).unwrap();
    let indexed = fixture.path("indexed");
    let rebuild = fixture.run_in(&indexed, &["rebuild", "--config", "config.toml"]);
    assert!(rebuild.status.success(), "{}", stderr(&rebuild));
    let database = fixture.path("indexed/org-files-db.sqlite");
    let database_bytes = fs::read(&database).unwrap();
    fs::create_dir_all(fixture.path("xdg/run")).unwrap();
    fs::create_dir_all(fixture.path("xdg/cache")).unwrap();

    let before = snapshot(&fixture.0);
    let spec = r#"{"columns":[{"name":"title"}]}"#;
    for cwd in [indexed.clone(), fixture.path("empty")] {
        let source = indexed.join("notes");
        let source = source.to_str().unwrap();
        for args in [
            vec!["query", "--source", source, "--recursive", "(headings)"],
            vec!["query", "--source", source, "(fs-files)"],
            vec![
                "query",
                "--source",
                source,
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                spec,
                "(headings)",
            ],
            vec![
                "query",
                "--source",
                source,
                "--config",
                indexed.join("config.toml").to_str().unwrap(),
                "(headings)",
            ],
            vec!["search", "--source", source, "--recursive", "alpha"],
            vec![
                "search",
                "--source",
                source,
                "--recursive",
                "--substring",
                "alpha",
            ],
        ] {
            let output = fixture.run_in(&cwd, &args);
            assert!(
                output.status.success(),
                "{args:?}: {}",
                String::from_utf8_lossy(&output.stderr)
            );
        }
    }
    assert_eq!(snapshot(&fixture.0), before);
    assert_eq!(fs::read(&database).unwrap(), database_bytes);
}

#[test]
fn ad_hoc_search_error_precedence_reports_exactly_one_error() {
    let fixture = Fixture::new("search-precedence");
    fixture.write("bad.toml", b"db_path = [");
    fixture.write("invalid.org", b"* Bad \xff\n");
    let invalid = fixture.path("invalid.org").display().to_string();
    let first = fixture.path("first.org").display().to_string();
    let cases: [(&[&str], &str, Option<&str>); 6] = [
        (&["--source", "missing.org", " "], "usage", None),
        (
            &["--source", "missing.org", "--title", "title:x"],
            "query-invalid",
            None,
        ),
        (
            &["--source", "missing.org", "\"open"],
            "query-invalid",
            None,
        ),
        (
            &["--source", "first.org", "--source", "second", "alpha"],
            "io",
            Some(&first),
        ),
        (
            &["--config", "bad.toml", "--source", "missing.org", "\"open"],
            "config",
            Some("bad.toml"),
        ),
        (
            &["--source", "invalid.org", "alpha"],
            "source-invalid",
            Some(&invalid),
        ),
    ];
    for (args, kind, path) in cases {
        let mut full = vec!["search", "--error-format", "json"];
        full.extend(args);
        let output = fixture.run(&full);
        let exit_code = if kind == "usage" { 2 } else { 1 };
        assert_eq!(output.status.code(), Some(exit_code), "{args:?}");
        assert!(output.stdout.is_empty(), "{args:?}");
        let stderr = stderr(&output);
        assert_eq!(stderr.lines().count(), 1, "{args:?}: {stderr}");
        let error: Value = serde_json::from_str(&stderr).unwrap();
        assert_eq!(error["error"]["kind"], kind, "{args:?}");
        assert_eq!(error["error"]["path"].as_str(), path, "{args:?}");

        let text = fixture.run(&[&["search"], args].concat());
        assert_eq!(text.status.code(), Some(exit_code), "{args:?}");
        assert_eq!(
            String::from_utf8_lossy(&text.stderr).trim_end(),
            error["error"]["message"].as_str().unwrap(),
            "{args:?}"
        );
    }
}

#[test]
fn ad_hoc_search_skips_bad_discovered_files_with_rebuild_warning() {
    let fixture = Fixture::new("search-discovered");
    fixture.write("notes/good.org", b"* Good\n");
    fixture.write("notes/invalid.org", b"* Bad \xff\n");
    fixture.write(
        "config.toml",
        format!(
            "db_path = {:?}\n\n[search]\nfts5_enabled = false\n\n[[dirs]]\npath = \"notes\"\nrecursive = false\n",
            fixture.path("db/index.sqlite"),
        )
        .as_bytes(),
    );
    let rebuild = fixture.run(&["rebuild", "--config", "config.toml"]);
    assert!(rebuild.status.success(), "{}", stderr(&rebuild));
    assert!(stderr(&rebuild).contains("skipped: file is not valid UTF-8"));

    let output = fixture.run(&["search", "--source", "notes", "good"]);
    let rows = stdout_json(&output);
    assert!(rows
        .as_array()
        .unwrap()
        .iter()
        .any(|row| row["title"] == "Good"));
    assert_eq!(stderr(&output), stderr(&rebuild));
}
