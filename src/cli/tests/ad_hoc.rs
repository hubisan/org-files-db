//! `orgfdb query --source`: ad-hoc results against a persisted reference index.

use super::{cli_error_summary, run_cli_output};
use crate::cli::{args::Cli, rebuild};
use crate::test_support::{write_file, TestDir};
use clap::Parser;
use serde_json::Value;
use std::{
    fs,
    path::{Path, PathBuf},
    time::{Duration, UNIX_EPOCH},
};

mod search;

const HEADINGS_SPEC: &str = r#"{"columns":[{"name":"title"},{"name":"todo-keyword"},{"name":"tags"},{"name":"file-name"}]}"#;
const FILES_SPEC: &str = r#"{"columns":[{"name":"file-title"},{"name":"file-name"}]}"#;
const FILESYSTEM_SPEC: &str = r#"{"columns":[{"name":"file-name"},{"name":"file-path"}]}"#;
const LINKS_SPEC: &str = r#"{"columns":[{"name":"link-type"},{"name":"link-target"},{"name":"link-description"},{"name":"source-outline-path"}]}"#;

const A_ORG: &str = "#+title: Notes A
* TODO Alpha :work:
:PROPERTIES:
:ID: alpha-id
:EFFORT: 1:00
:END:
Body with x.y and [[file:sub/b.org][to b]] and [[id:alpha-id]].
Plain https://plain.example and [[https://described.example][described]].
** DONE Beta
:PROPERTIES:
:CUSTOM_ID: beta
:END:
See [[#beta]] and [[file:sub/b.org::*Bee]] xay.
** WAIT Gamma jira:ABC-1
* Delta
SCHEDULED: <2026-07-18 Sat>
";

/// The shared fixture tree; `root` is canonical.
struct Tree {
    _dir: TestDir,
    root: PathBuf,
}

impl Tree {
    fn new(name: &str) -> Self {
        let dir = TestDir::new(name);
        let root = fs::canonicalize(dir.path()).unwrap();
        write_file(&root.join("notes/a.org"), A_ORG);
        write_file(&root.join("notes/sub/b.org"), "* Bee\nbody x\n");
        write_file(&root.join("notes/.hidden/c.org"), "* Hidden x.y\n");
        write_file(&root.join("notes/readme.txt"), "readme\n");
        write_file(&root.join("notes/Upper.ORG"), "* Upper\n");
        write_file(
            &root.join("single.org"),
            "* Single :solo:\nsingle x.y text\n",
        );
        write_file(&root.join("other.txt"), "* Not Org\n");
        #[cfg(unix)]
        std::os::unix::fs::symlink("sub", root.join("notes/alias")).unwrap();
        fs::create_dir_all(root.join("ref")).unwrap();
        Self { _dir: dir, root }
    }

    fn path(&self, relative: &str) -> PathBuf {
        self.root.join(relative)
    }

    /// Rebuilds a reference index under `ref/` with the equivalent configuration.
    fn reference(&self, name: &str, files: &[&str], dirs: &[(&str, bool)], extra: &str) -> PathBuf {
        let config = self.path(&format!("ref/{name}.toml"));
        let mut toml = format!(
            "db_path = {:?}\nfiles = [{}]\n",
            self.path(&format!("ref/{name}.sqlite")),
            files
                .iter()
                .map(|file| format!("{:?}", self.path(file)))
                .collect::<Vec<_>>()
                .join(", "),
        );
        for (dir, recursive) in dirs {
            toml.push_str(&format!(
                "\n[[dirs]]\npath = {:?}\nrecursive = {recursive}\n",
                self.path(dir)
            ));
        }
        toml.push_str("\n[search]\nfts5_enabled = false\nindex_body_text = true\n");
        toml.push_str(extra);
        write_file(&config, &toml);
        rebuild(&config).unwrap();
        config
    }

    fn write_config(&self, name: &str, content: &str) -> PathBuf {
        let path = self.path(&format!("ref/{name}.toml"));
        write_file(&path, content);
        path
    }
}

fn source_args(tree: &Tree, sources: &[&str], recursive: bool) -> Vec<String> {
    let mut args = Vec::new();
    for source in sources {
        args.push("--source".to_string());
        args.push(tree.path(source).display().to_string());
    }
    if recursive {
        args.push("--recursive".to_string());
    }
    args
}

/// A case name, explicit files, directories and `--recursive`.
type SourceSet = (
    &'static str,
    &'static [&'static str],
    &'static [&'static str],
    bool,
);

/// The `--config` arguments of a reference index and the equivalent `--source` arguments.
fn equivalent_selectors(tree: &Tree, case: SourceSet) -> (&'static str, Vec<String>, Vec<String>) {
    let (name, files, dirs, recursive) = case;
    let reference_dirs = dirs.iter().map(|dir| (*dir, recursive)).collect::<Vec<_>>();
    let reference = config_args(&tree.reference(name, files, &reference_dirs, ""));
    let sources = dirs.iter().chain(files).copied().collect::<Vec<_>>();
    (name, reference, source_args(tree, &sources, recursive))
}

fn query_args(selector: &[String], query: &str, extra: &[&str]) -> Vec<String> {
    let mut args = vec!["orgfdb".to_string(), "query".to_string()];
    args.extend(selector.iter().cloned());
    args.extend(extra.iter().map(|arg| (*arg).to_string()));
    args.push(query.to_string());
    args
}

fn run_json(args: Vec<String>) -> Value {
    let output = run_cli_output(args.clone()).unwrap_or_else(|error| panic!("{args:?}: {error}"));
    serde_json::from_slice(&output).unwrap()
}

fn config_args(config: &Path) -> Vec<String> {
    vec!["--config".to_string(), config.display().to_string()]
}

fn format_args(spec: Option<&'static str>) -> Vec<&'static str> {
    match spec {
        Some(spec) => vec![
            "--format",
            "presentation-json",
            "--presentation-spec-json",
            spec,
        ],
        None => Vec::new(),
    }
}

/// Database ids and index identity; they differ between two indexes.
const ID_FIELDS: [&str; 7] = [
    "id",
    "file_id",
    "heading_id",
    "parent_id",
    "database_id",
    "generation",
    "indexed_at",
];
/// Link fields that only a resolver pass fills in.
const RESOLUTION_FIELDS: [&str; 7] = [
    "path_absolute",
    "target_file_id",
    "target_heading_id",
    "target_custom_id",
    "target_id",
    "resolution_status",
    "resolution_diagnostic",
];
/// Fields of an included link's `target` object that a resolver pass fills in.
const RESOLVED_TARGET_FIELDS: [&str; 3] = ["resolved_kind", "file", "heading"];

/// Drops database ids and index identity so two indexes of the same tree compare.
fn normalize(value: &Value) -> Value {
    if value.get("presentation_version").is_some() {
        return normalize_presentation(value);
    }
    match value {
        Value::Object(map) => Value::Object(
            map.iter()
                .filter(|(key, _)| !ID_FIELDS.contains(&key.as_str()))
                .map(|(key, value)| (key.clone(), normalize(value)))
                .collect(),
        ),
        Value::Array(items) => Value::Array(items.iter().map(normalize).collect()),
        other => other.clone(),
    }
}

/// Clears what only a resolver pass fills in. Applied to the reference side
/// only, so the comparison asserts that ad-hoc link results carry nulls.
fn without_resolution(value: &Value) -> Value {
    match value {
        Value::Object(map) => Value::Object(
            map.iter()
                .map(|(key, value)| {
                    let resolved_target = map.contains_key("resolved_kind")
                        && RESOLVED_TARGET_FIELDS.contains(&key.as_str());
                    // Positions of decoded presentation link records.
                    let target_position =
                        map.contains_key("target_line") && key.starts_with("target_");
                    if RESOLUTION_FIELDS.contains(&key.as_str())
                        || resolved_target
                        || target_position
                    {
                        (key.clone(), Value::Null)
                    } else {
                        (key.clone(), without_resolution(value))
                    }
                })
                .collect(),
        ),
        Value::Array(items) => Value::Array(items.iter().map(without_resolution).collect()),
        other => other.clone(),
    }
}

/// Decodes positional result records into objects with file paths, without
/// ids, so file-table order and target files do not matter.
fn normalize_presentation(value: &Value) -> Value {
    let files = value["files"].as_array().unwrap();
    let schemas = &value["schemas"];
    let kinds = schemas["result_kinds"].as_array().unwrap();
    let results = value["results"]
        .as_array()
        .unwrap()
        .iter()
        .map(|record| {
            let record = record.as_array().unwrap();
            let kind = kinds[record[0].as_u64().unwrap() as usize]
                .as_str()
                .unwrap();
            let shape = schemas["result_shapes"][kind].as_array().unwrap();
            let mut object = serde_json::Map::new();
            for (field, value) in shape.iter().zip(record) {
                let field = field.as_str().unwrap();
                let value = match field {
                    "id" => continue,
                    "kind" => Value::from(kind),
                    "file" | "target_file" => value
                        .as_u64()
                        .map_or(Value::Null, |index| files[index as usize].clone()),
                    _ => value.clone(),
                };
                object.insert(field.to_string(), value);
            }
            Value::Object(object)
        })
        .collect::<Vec<_>>();
    let mut map = value.as_object().unwrap().clone();
    for key in ["database_id", "generation", "files"] {
        map.remove(key);
    }
    map.insert("results".to_string(), Value::Array(results));
    Value::Object(map)
}

fn result_paths(value: &Value) -> Vec<String> {
    value["results"]
        .as_array()
        .unwrap()
        .iter()
        .map(|row| row["path"].as_str().unwrap().to_string())
        .collect()
}

fn result_count(value: &Value) -> usize {
    value["results"].as_array().unwrap().len()
}

#[test]
fn ad_hoc_query_arguments_are_validated_by_clap() {
    let parsed = Cli::try_parse_from([
        "orgfdb",
        "query",
        "--source",
        "a.org",
        "--source",
        "dir",
        "--recursive",
        "(headings)",
    ]);
    assert!(parsed.is_ok(), "repeated --source should parse");
    for args in [
        vec!["orgfdb", "query", "--recursive", "(headings)"],
        vec![
            "orgfdb",
            "query",
            "--source",
            "a.org",
            "--expect-database-id",
            "x",
            "(headings)",
        ],
        vec![
            "orgfdb",
            "query",
            "--source",
            "a.org",
            "--expect-generation",
            "1",
            "(headings)",
        ],
    ] {
        let (exit_code, message) =
            cli_error_summary(args.iter().map(|arg| (*arg).to_string()).collect());
        assert_eq!(exit_code, 2, "{args:?}: {message}");
    }
}

#[test]
fn ad_hoc_org_results_equal_reference_index() {
    let tree = Tree::new("ad-hoc-org-equivalence");
    let cases: [SourceSet; 4] = [
        ("single", &["single.org"], &[], false),
        ("dir", &[], &["notes"], false),
        ("dir-recursive", &[], &["notes"], true),
        ("mixed", &["single.org"], &["notes"], true),
    ];
    for case in cases {
        let (name, reference, ad_hoc) = equivalent_selectors(&tree, case);
        for query in [
            "(headings)",
            "(files)",
            r#"(headings (has-text "x"))"#,
            r#"(headings (has-text "x.y" :regexp t))"#,
        ] {
            for output in ["flat", "outline"] {
                let spec = if query == "(files)" {
                    FILES_SPEC
                } else {
                    HEADINGS_SPEC
                };
                for spec in [None, Some(spec)] {
                    let mut extra = vec!["--output", output];
                    extra.extend(format_args(spec));
                    let expected = run_json(query_args(&reference, query, &extra));
                    let actual = run_json(query_args(&ad_hoc, query, &extra));
                    assert!(result_count(&expected) > 0, "{name} {query}");
                    assert_eq!(
                        normalize(&actual),
                        normalize(&expected),
                        "{name} {query} {output} {spec:?}"
                    );
                }
            }
        }
    }
}

#[test]
fn ad_hoc_filesystem_results_equal_reference_index() {
    let tree = Tree::new("ad-hoc-filesystem-equivalence");
    let cases: [SourceSet; 3] = [
        ("dir", &[], &["notes"], false),
        ("dir-recursive", &[], &["notes"], true),
        ("overlapping", &[], &["notes", "notes/sub"], true),
    ];
    for case in cases {
        let (name, reference, ad_hoc) = equivalent_selectors(&tree, case);
        for query in ["(fs-files)", "(fs-dirs)"] {
            for hidden in [false, true] {
                for spec in [None, Some(FILESYSTEM_SPEC)] {
                    let mut extra = format_args(spec);
                    if hidden {
                        extra.push("--hidden");
                    }
                    let expected = run_json(query_args(&reference, query, &extra));
                    let actual = run_json(query_args(&ad_hoc, query, &extra));
                    assert_eq!(
                        normalize(&actual),
                        normalize(&expected),
                        "{name} {query} hidden={hidden} {spec:?}"
                    );
                }
            }
        }
    }

    // Every extension, hidden entries only with --hidden, the symlink once.
    let ad_hoc = source_args(&tree, &["notes"], true);
    let visible = result_paths(&run_json(query_args(&ad_hoc, "(fs-files)", &[])));
    let all = result_paths(&run_json(query_args(&ad_hoc, "(fs-files)", &["--hidden"])));
    let expected = [
        "notes/Upper.ORG",
        "notes/a.org",
        "notes/readme.txt",
        "notes/sub/b.org",
    ]
    .map(|path| tree.path(path).display().to_string());
    assert_eq!(visible, expected);
    assert!(all.contains(&tree.path("notes/.hidden/c.org").display().to_string()));
    assert_eq!(all.len(), visible.len() + 1);
}

#[test]
fn ad_hoc_lists_database_named_files() {
    let tree = Tree::new("ad-hoc-database-named");
    write_file(&tree.path("notes2/org-files-db.sqlite"), "not a database");
    write_file(&tree.path("notes2/org-files-db.sqlite-wal"), "");
    let paths = result_paths(&run_json(query_args(
        &source_args(&tree, &["notes2"], false),
        "(fs-files)",
        &[],
    )));
    assert_eq!(
        paths,
        [
            "notes2/org-files-db.sqlite",
            "notes2/org-files-db.sqlite-wal"
        ]
        .map(|path| tree.path(path).display().to_string())
    );
}

#[test]
fn ad_hoc_filesystem_queries_skip_org_content() {
    let tree = Tree::new("ad-hoc-fs-skip-org");
    fs::write(tree.path("notes/invalid.org"), [b'*', b' ', 0xff, b'\n']).unwrap();
    let reference = config_args(&tree.reference("fs-only", &[], &[("notes", true)], ""));
    let ad_hoc = source_args(&tree, &["notes"], true);
    let restriction = tree.path("ref/fs-restriction.json");
    write_file(
        &restriction,
        &serde_json::to_string(&[tree.path("notes/readme.txt"), tree.path("notes/sub")]).unwrap(),
    );
    let restriction = restriction.display().to_string();
    let mut restricted_non_empty = false;
    for query in ["(fs-files)", "(fs-dirs)"] {
        for hidden in [false, true] {
            for spec in [None, Some(FILESYSTEM_SPEC)] {
                for restricted in [false, true] {
                    let mut extra = format_args(spec);
                    if hidden {
                        extra.push("--hidden");
                    }
                    if restricted {
                        extra.extend(["--restrict-files-json", &restriction]);
                    }
                    let expected = run_json(query_args(&reference, query, &extra));
                    let actual = run_json(query_args(&ad_hoc, query, &extra));
                    assert_eq!(
                        normalize(&actual),
                        normalize(&expected),
                        "{query} {extra:?}"
                    );
                    restricted_non_empty |= restricted && result_count(&actual) > 0;
                }
            }
        }
    }
    assert!(restricted_non_empty);

    // An explicit `.org` source whose content is bad does not fail filesystem queries.
    fs::write(tree.path("bad.org"), [b'*', b' ', 0xff, b'\n']).unwrap();
    let bad = source_args(&tree, &["bad.org"], false);
    for query in ["(fs-files)", "(fs-dirs)"] {
        run_json(query_args(&bad, query, &[]));
    }
    let error = run_cli_output(query_args(&bad, "(headings)", &[]))
        .expect_err("Org queries still read explicit Org content");
    assert_eq!((error.kind(), error.exit_code()), ("source-invalid", 1));
}

#[test]
fn ad_hoc_empty_directory_returns_only_itself() {
    let tree = Tree::new("ad-hoc-empty-dir");
    fs::create_dir_all(tree.path("empty")).unwrap();
    let ad_hoc = source_args(&tree, &["empty"], true);
    for query in ["(headings)", "(files)", "(fs-files)"] {
        assert_eq!(
            result_count(&run_json(query_args(&ad_hoc, query, &[]))),
            0,
            "{query}"
        );
    }
    assert_eq!(
        result_paths(&run_json(query_args(&ad_hoc, "(fs-dirs)", &[]))),
        [tree.path("empty").display().to_string()]
    );
}

#[test]
fn ad_hoc_explicit_non_org_file_yields_no_org_rows() {
    let tree = Tree::new("ad-hoc-non-org");
    let ad_hoc = source_args(&tree, &["other.txt"], false);
    for query in ["(headings)", "(files)", "(links)"] {
        assert_eq!(
            result_count(&run_json(query_args(&ad_hoc, query, &[]))),
            0,
            "{query}"
        );
    }
}

#[test]
fn ad_hoc_explicit_files_are_listed_once() {
    let tree = Tree::new("ad-hoc-explicit-files");
    let list =
        |args: Vec<String>, query: &str| result_paths(&run_json(query_args(&args, query, &[])));
    let names = |paths: Vec<String>| {
        paths
            .iter()
            .map(|path| {
                path.strip_prefix(&format!("{}/", tree.root.display()))
                    .unwrap()
                    .to_string()
            })
            .collect::<Vec<_>>()
    };

    // Any extension, once, and no parent directory row.
    let both = source_args(&tree, &["other.txt", "single.org"], false);
    assert_eq!(
        names(list(both.clone(), "(fs-files)")),
        ["other.txt", "single.org"]
    );
    assert!(list(both, "(fs-dirs)").is_empty());

    // The row equals the row of a file discovered in a directory.
    for spec in [None, Some(FILESYSTEM_SPEC)] {
        let row = |sources: &[&str]| {
            let args = source_args(&tree, sources, false);
            let value = normalize(&run_json(query_args(
                &args,
                "(fs-files)",
                &format_args(spec),
            )));
            let rows = value["results"].as_array().unwrap().clone();
            let matching = rows
                .into_iter()
                .filter(|row| row.to_string().contains("readme.txt"))
                .collect::<Vec<_>>();
            assert_eq!(matching.len(), 1, "{spec:?}");
            matching[0].clone()
        };
        assert_eq!(row(&["notes/readme.txt"]), row(&["notes"]), "{spec:?}");
    }

    // An explicit dot file is visible without --hidden.
    let dot = source_args(&tree, &["notes/.hidden/c.org"], false);
    assert_eq!(names(list(dot, "(fs-files)")), ["notes/.hidden/c.org"]);

    // Deduplication.
    let directory = names(list(source_args(&tree, &["notes"], true), "(fs-files)"));
    let mut expected = directory.clone();
    expected.push("notes/.hidden/c.org".to_string());
    expected.sort();
    let merged = source_args(&tree, &["notes", "notes/.hidden/c.org"], true);
    assert_eq!(names(list(merged, "(fs-files)")), expected);

    let mut twice = source_args(&tree, &["single.org"], false);
    twice.extend([
        "--source".to_string(),
        format!("{}/ref/../single.org", tree.root.display()),
    ]);
    assert_eq!(names(list(twice, "(fs-files)")), ["single.org"]);

    let aliased = source_args(&tree, &["notes/alias/b.org", "notes"], true);
    let listed = names(list(aliased, "(fs-files)"));
    assert_eq!(
        listed.iter().filter(|path| path.ends_with("b.org")).count(),
        1,
        "{listed:?}"
    );
    assert!(listed.contains(&"notes/sub/b.org".to_string()));

    // Configured files keep their meaning: they are not filesystem entries.
    let reference = config_args(&tree.reference("files-only", &["single.org"], &[], ""));
    assert_eq!(
        result_count(&run_json(query_args(&reference, "(fs-files)", &[]))),
        0
    );
}

#[test]
fn ad_hoc_stored_link_queries_equal_reference_index() {
    let tree = Tree::new("ad-hoc-links");
    let reference = config_args(&tree.reference("links", &[], &[("notes", true)], ""));
    let ad_hoc = source_args(&tree, &["notes"], true);
    let cases: [(&str, &[&str]); 12] = [
        ("(links)", &[]),
        (r#"(links (link-type "https"))"#, &[]),
        (r#"(links (source-context "normal"))"#, &[]),
        (r#"(links (link-target "sub/b.org"))"#, &[]),
        (r#"(links (link-description "described"))"#, &[]),
        ("(links (has-description))", &[]),
        ("(links (source (headings (todo))))", &[]),
        ("(headings (has-link))", &[]),
        (r#"(headings (has-link (links (link-type "id"))))"#, &[]),
        ("(headings)", &["--include", "links"]),
        ("(links)", &["--include", "source"]),
        (
            "(links)",
            &[
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                LINKS_SPEC,
            ],
        ),
    ];
    for (query, extra) in cases {
        let expected = run_json(query_args(&reference, query, extra));
        let actual = run_json(query_args(&ad_hoc, query, extra));
        assert!(result_count(&expected) > 0, "{query} {extra:?}");
        assert_eq!(
            normalize(&actual),
            without_resolution(&normalize(&expected)),
            "{query} {extra:?}"
        );
    }
}

#[test]
fn ad_hoc_rejects_link_resolution_before_reading_sources() {
    let tree = Tree::new("ad-hoc-link-rule");
    let missing = source_args(&tree, &["missing.org"], false);
    let target_spec =
        r#"{"columns":[{"name":"link-type"}],"sort":[{"column":"target-outline-path"}]}"#;
    let status_spec = r#"{"columns":[{"name":"resolution-status"}]}"#;
    let cases: [(&str, &[&str]); 13] = [
        (r#"(links (status "resolved"))"#, &[]),
        ("(links (target (headings)))", &[]),
        ("(headings (links-to (headings)))", &[]),
        ("(headings (linked-from (files)))", &[]),
        ("(headings (not (links-to (headings))))", &[]),
        ("(headings (or (todo) (linked-from (headings))))", &[]),
        (r#"(headings (has-link (links (status "broken"))))"#, &[]),
        ("(links (source (headings (links-to (files)))))", &[]),
        ("(links)", &["--include", "target"]),
        ("(headings)", &["--include", "backlinks"]),
        (
            "(links)",
            &[
                "--include",
                "target",
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                LINKS_SPEC,
            ],
        ),
        (
            "(links)",
            &[
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                status_spec,
            ],
        ),
        (
            "(links)",
            &[
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                target_spec,
            ],
        ),
    ];
    for (query, extra) in cases {
        let error = run_cli_output(query_args(&missing, query, extra))
            .expect_err("link resolution should be rejected");
        assert_eq!(
            (error.kind(), error.exit_code()),
            ("query-invalid", 1),
            "{query} {extra:?}: {error}"
        );
        assert!(
            error.to_string().contains("needs link resolution"),
            "{error}"
        );
    }
}

#[test]
fn ad_hoc_source_errors_report_kind_and_path() {
    let tree = Tree::new("ad-hoc-source-errors");
    fs::write(tree.path("invalid.org"), [b'*', b' ', 0xff, b'\n']).unwrap();
    write_file(&tree.path("bad.toml"), "db_path = [");
    std::os::unix::fs::symlink("loop", tree.path("loop")).unwrap();
    for (args, kind, path) in [
        (
            source_args(&tree, &["missing.org"], false),
            "io",
            Some(tree.path("missing.org")),
        ),
        (
            source_args(&tree, &["loop"], true),
            "io",
            Some(tree.path("loop")),
        ),
        (
            source_args(&tree, &["missing-dir"], true),
            "io",
            Some(tree.path("missing-dir")),
        ),
        (
            source_args(&tree, &["invalid.org"], false),
            "source-invalid",
            Some(tree.path("invalid.org")),
        ),
        (
            [
                source_args(&tree, &["single.org"], false),
                config_args(&tree.path("missing.toml")),
            ]
            .concat(),
            "config",
            Some(tree.path("missing.toml")),
        ),
        (
            [
                source_args(&tree, &["single.org"], false),
                config_args(&tree.path("bad.toml")),
            ]
            .concat(),
            "config",
            Some(tree.path("bad.toml")),
        ),
    ] {
        let error = run_cli_output(query_args(&args, "(headings)", &[]))
            .expect_err("source error should fail the query");
        assert_eq!(
            (error.kind(), error.exit_code()),
            (kind, 1),
            "{args:?}: {error}"
        );
        let rendered: Value =
            serde_json::from_str(&error.render(crate::cli::error::ErrorFormat::Json)).unwrap();
        assert_eq!(
            rendered["error"]["path"].as_str().map(PathBuf::from),
            path,
            "{args:?}"
        );
    }
    let error = run_cli_output(query_args(
        &source_args(&tree, &["invalid.org"], false),
        "(headings)",
        &[],
    ))
    .unwrap_err();
    assert_eq!(
        error.to_string(),
        format!(
            "{}: file is not valid UTF-8",
            tree.path("invalid.org").display()
        )
    );

    // With two invalid explicit files, the first on the command line is reported.
    fs::write(tree.path("invalid2.org"), [b'*', b' ', 0xfe, b'\n']).unwrap();
    for (first, second) in [
        ("invalid.org", "invalid2.org"),
        ("invalid2.org", "invalid.org"),
    ] {
        let error = run_cli_output(query_args(
            &source_args(&tree, &[first, second], false),
            "(headings)",
            &[],
        ))
        .unwrap_err();
        assert_eq!(error.kind(), "source-invalid");
        assert_eq!(
            error.to_string(),
            format!("{}: file is not valid UTF-8", tree.path(first).display())
        );
    }

    // The same problem in a discovered file is skipped.
    fs::create_dir_all(tree.path("mixed")).unwrap();
    fs::rename(tree.path("invalid.org"), tree.path("mixed/invalid.org")).unwrap();
    write_file(&tree.path("mixed/good.org"), "* Good\n");
    let value = run_json(query_args(
        &source_args(&tree, &["mixed"], false),
        "(files)",
        &[],
    ));
    assert_eq!(
        result_paths(&value),
        [tree.path("mixed/good.org").display().to_string()]
    );
}

#[test]
fn ad_hoc_contracts_are_unchanged() {
    let tree = Tree::new("ad-hoc-contracts");
    let ad_hoc = source_args(&tree, &["notes"], false);
    let json = run_json(query_args(&ad_hoc, "(headings)", &[]));
    let keys = json
        .as_object()
        .unwrap()
        .keys()
        .cloned()
        .collect::<Vec<_>>();
    assert!(!keys.contains(&"database_id".to_string()), "{keys:?}");
    assert!(!keys.contains(&"generation".to_string()), "{keys:?}");

    let presentation = || {
        run_json(query_args(
            &ad_hoc,
            "(headings)",
            &format_args(Some(HEADINGS_SPEC)),
        ))
    };
    let first = presentation();
    let second = presentation();
    assert_eq!(first["presentation_version"], 3);
    assert!(first["database_id"]
        .as_str()
        .is_some_and(|id| !id.is_empty()));
    assert_ne!(first["database_id"], second["database_id"]);
}

#[test]
fn ad_hoc_query_options_behave_as_indexed() {
    let tree = Tree::new("ad-hoc-options");
    let reference = config_args(&tree.reference("options", &[], &[("notes", true)], ""));
    let ad_hoc = source_args(&tree, &["notes"], true);
    let restriction = tree.path("ref/restriction.json");
    write_file(
        &restriction,
        &serde_json::to_string(&[tree.path("notes/sub/b.org")]).unwrap(),
    );
    let restriction = restriction.display().to_string();
    let cases: [(&str, Vec<&str>); 4] = [
        ("(headings)", vec!["--restrict-files-json", &restriction]),
        ("(fs-files)", vec!["--hidden"]),
        ("(headings)", vec!["--include", "properties,path"]),
        (
            "(headings)",
            vec![
                "--restrict-files-json",
                &restriction,
                "--format",
                "presentation-json",
                "--presentation-spec-json",
                HEADINGS_SPEC,
            ],
        ),
    ];
    for (query, extra) in cases {
        let expected = run_json(query_args(&reference, query, &extra));
        let actual = run_json(query_args(&ad_hoc, query, &extra));
        assert!(result_count(&expected) > 0, "{query} {extra:?}");
        assert_eq!(
            normalize(&actual),
            normalize(&expected),
            "{query} {extra:?}"
        );
    }
}

#[test]
fn ad_hoc_config_applies_only_parser_and_query_settings() {
    let tree = Tree::new("ad-hoc-config");
    let parser_settings = r#"
[todo]
default_open_keywords = ["TODO", "WAIT"]
default_closed_keywords = ["DONE"]

[links]
custom_protocols = ["jira"]
"#;
    let reference =
        config_args(&tree.reference("parser", &[], &[("notes", false)], parser_settings));
    let custom = config_args(&tree.write_config(
        "custom",
        &format!("db_path = \"never.sqlite\"\n{parser_settings}"),
    ));
    let ad_hoc = source_args(&tree, &["notes"], false);
    let with_config = [ad_hoc.clone(), custom].concat();
    for (query, without_config_count) in [
        (r#"(headings (todo "WAIT"))"#, 0),
        ("(headings (done))", 1),
        (r#"(links (link-type "jira"))"#, 0),
        (r#"(headings (title "Gamma"))"#, 1),
    ] {
        let expected = run_json(query_args(&reference, query, &[]));
        let actual = run_json(query_args(&with_config, query, &[]));
        assert!(result_count(&expected) > 0, "{query}");
        assert_eq!(
            normalize(&actual),
            without_resolution(&normalize(&expected)),
            "{query}"
        );
        assert_eq!(
            result_count(&run_json(query_args(&ad_hoc, query, &[]))),
            without_config_count,
            "{query} without --config"
        );
    }

    // 2026-07-17T22:34:56Z is 2026-07-18 in Zurich.
    fs::File::options()
        .write(true)
        .open(tree.path("single.org"))
        .unwrap()
        .set_modified(UNIX_EPOCH + Duration::from_secs(1_784_327_696))
        .unwrap();
    let modified_on = r#"(files (file-modified :on "2026-07-18"))"#;
    let single = source_args(&tree, &["single.org"], false);
    for (timezone, expected_count) in [("Europe/Zurich", 1), ("UTC", 0)] {
        let settings = format!("\n[query]\ntimezone = \"{timezone}\"\n");
        let reference = config_args(&tree.reference(
            &format!("timezone-{expected_count}"),
            &["single.org"],
            &[],
            &settings,
        ));
        let config = config_args(&tree.write_config(
            &format!("query-{expected_count}"),
            &format!("db_path = \"never.sqlite\"\n{settings}"),
        ));
        let actual = run_json(query_args(
            &[single.clone(), config].concat(),
            modified_on,
            &[],
        ));
        assert_eq!(result_count(&actual), expected_count, "{timezone}");
        assert_eq!(
            normalize(&actual),
            normalize(&run_json(query_args(&reference, modified_on, &[]))),
            "{timezone}"
        );
    }

    // Relative dates resolve against the current time, which the CLI does not
    // let tests fix. UTC+14 and UTC-12 are 26 hours apart, so their calendar
    // dates always differ; a heading scheduled on today's UTC+14 date matches
    // `today` only with that timezone. A run across midnight is retried.
    let relative = "(headings (scheduled :on today))";
    let today = |timezone: chrono_tz::Tz| {
        chrono::Utc::now()
            .with_timezone(&timezone)
            .format("%Y-%m-%d")
            .to_string()
    };
    let mut checked = false;
    for _attempt in 0..3 {
        let date = today(chrono_tz::Pacific::Kiritimati);
        write_file(
            &tree.path("relative/today.org"),
            &format!("* Due\nSCHEDULED: <{date}>\n"),
        );
        let mut counts = Vec::new();
        for (name, timezone) in [("east", "Pacific/Kiritimati"), ("west", "Etc/GMT+12")] {
            let config = config_args(&tree.write_config(
                &format!("relative-{name}"),
                &format!("db_path = \"never.sqlite\"\n\n[query]\ntimezone = \"{timezone}\"\n"),
            ));
            let args = [source_args(&tree, &["relative/today.org"], false), config].concat();
            counts.push(result_count(&run_json(query_args(&args, relative, &[]))));
        }
        if today(chrono_tz::Pacific::Kiritimati) == date {
            assert_eq!(counts, [1, 0], "scheduled {date}");
            checked = true;
            break;
        }
    }
    assert!(checked, "the date changed during every attempt");

    // Sources, exclusions, database and search settings never apply.
    let never = tree.path("ref/never/org-files-db.sqlite");
    let ignored = config_args(&tree.write_config(
        "ignored",
        &format!(
            "db_path = {never:?}\nfiles = [{:?}]\nfiles_exclude = [\"**/a.org\"]\n\n[[dirs]]\npath = {:?}\nrecursive = true\n\n[search]\nfts5_enabled = false\nindex_body_text = false\n",
            tree.path("single.org"),
            tree.path("notes"),
        ),
    ));
    let args = [ad_hoc.clone(), ignored].concat();
    assert_eq!(
        result_paths(&run_json(query_args(&args, "(files)", &[]))),
        result_paths(&run_json(query_args(&ad_hoc, "(files)", &[])))
    );
    let matches = run_json(query_args(&args, r#"(headings (has-text "x.y"))"#, &[]));
    assert_eq!(result_count(&matches), 1);
    assert!(!never.exists());
    assert!(!tree.path("ref/never").exists());
}
