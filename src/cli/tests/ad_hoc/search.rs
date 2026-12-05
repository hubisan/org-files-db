//! `orgfdb search --source`: ad-hoc results against a persisted reference index.

use super::super::run_cli_output;
use super::{config_args, normalize, run_json, source_args, Tree};
use crate::cli::rebuild;
use serde_json::Value;

/// Writes and rebuilds a reference index with every search feature enabled.
fn search_reference(
    tree: &Tree,
    name: &str,
    files: &[&str],
    dirs: &[(&str, bool)],
    extra: &str,
) -> Vec<String> {
    let mut toml = format!(
        "db_path = {:?}\nfiles = [{}]\n",
        tree.path(&format!("ref/{name}.sqlite")),
        files
            .iter()
            .map(|file| format!("{:?}", tree.path(file)))
            .collect::<Vec<_>>()
            .join(", "),
    );
    for (dir, recursive) in dirs {
        toml.push_str(&format!(
            "\n[[dirs]]\npath = {:?}\nrecursive = {recursive}\n",
            tree.path(dir)
        ));
    }
    toml.push_str(
        "\n[search]\nfts5_enabled = true\nindex_body_text = true\nsubstring_search = true\n",
    );
    toml.push_str(extra);
    let config = tree.write_config(name, &toml);
    rebuild(&config).unwrap();
    config_args(&config)
}

fn search_args(selector: &[String], expression: &str, extra: &[&str]) -> Vec<String> {
    let mut args = vec!["orgfdb".to_string(), "search".to_string()];
    args.extend(selector.iter().cloned());
    args.extend(extra.iter().map(|arg| (*arg).to_string()));
    args.push(expression.to_string());
    args
}

fn row_count(value: &Value) -> usize {
    value.as_array().unwrap().len()
}

#[test]
fn ad_hoc_search_equals_reference_index() {
    let tree = Tree::new("ad-hoc-search-equivalence");
    let cases: [(&str, &[&str], &[&str], bool); 4] = [
        ("single", &["single.org"], &[], false),
        ("dir", &[], &["notes"], false),
        ("dir-recursive", &[], &["notes"], true),
        ("mixed", &["single.org"], &["notes"], true),
    ];
    let variants: [(&str, &[&str]); 6] = [
        ("body", &[]),
        ("single OR bee", &["--title"]),
        ("body OR x", &["--body"]),
        ("single OR bee OR body", &["--occurrences"]),
        ("ngl", &["--substring"]),
        ("ngl OR ody", &["--substring", "--body", "--occurrences"]),
    ];
    for (name, files, dirs, recursive) in cases {
        let reference_dirs = dirs.iter().map(|dir| (*dir, recursive)).collect::<Vec<_>>();
        let reference = search_reference(&tree, name, files, &reference_dirs, "");
        let sources = dirs.iter().chain(files).copied().collect::<Vec<_>>();
        let ad_hoc = source_args(&tree, &sources, recursive);
        let mut non_empty = 0;
        for (expression, extra) in variants {
            let expected = run_json(search_args(&reference, expression, extra));
            let actual = run_json(search_args(&ad_hoc, expression, extra));
            assert_eq!(
                normalize(&actual),
                normalize(&expected),
                "{name} {expression} {extra:?}"
            );
            non_empty += usize::from(row_count(&expected) > 0);
        }
        assert!(non_empty >= 3, "{name}: too few non-empty cases");
    }
}

#[test]
fn ad_hoc_search_scopes_each_match_something() {
    let tree = Tree::new("ad-hoc-search-scopes");
    let ad_hoc = source_args(&tree, &["notes", "single.org"], true);
    for (expression, extra) in [
        ("single", vec!["--title"]),
        ("body", vec!["--body"]),
        ("ngl", vec!["--substring"]),
    ] {
        let rows = run_json(search_args(&ad_hoc, expression, &extra));
        assert!(row_count(&rows) > 0, "{expression} {extra:?}");
    }
    // A title-only word does not match in the body scope.
    assert_eq!(
        row_count(&run_json(search_args(&ad_hoc, "delta", &["--body"]))),
        0
    );
}

#[test]
fn ad_hoc_search_substring_terms_need_three_characters() {
    let tree = Tree::new("ad-hoc-search-trigram");
    let reference = search_reference(&tree, "trigram", &["single.org"], &[], "");
    let ad_hoc = source_args(&tree, &["single.org"], false);
    for term in ["si", "sin"] {
        let args = ["--substring"];
        let actual = run_json(search_args(&ad_hoc, term, &args));
        let reference = run_json(search_args(&reference, term, &args));
        assert_eq!(row_count(&actual) > 0, term == "sin", "{term}");
        assert_eq!(normalize(&actual), normalize(&reference), "{term}");
    }
}

#[test]
fn ad_hoc_search_ignores_search_config() {
    let tree = Tree::new("ad-hoc-search-config");
    let ad_hoc = source_args(&tree, &["notes"], false);
    let disabled = config_args(&tree.write_config(
        "disabled",
        "db_path = \"never.sqlite\"\n[search]\nfts5_enabled = false\nindex_body_text = false\nsubstring_search = false\n",
    ));
    let with_config = [ad_hoc.clone(), disabled].concat();
    for (expression, extra) in [
        ("body", vec![]),
        ("body", vec!["--body"]),
        ("alpha", vec!["--title", "--occurrences"]),
        ("lph", vec!["--substring"]),
    ] {
        let expected = run_json(search_args(&ad_hoc, expression, &extra));
        let actual = run_json(search_args(&with_config, expression, &extra));
        assert!(row_count(&expected) > 0, "{expression} {extra:?}");
        assert_eq!(actual, expected, "{expression} {extra:?}");
    }

    // The shared parser settings still apply: a custom open keyword leaves the title.
    let todo = "\n[todo]\ndefault_open_keywords = [\"TODO\", \"WAIT\"]\ndefault_closed_keywords = [\"DONE\"]\n";
    let reference = search_reference(&tree, "todo", &[], &[("notes", false)], todo);
    let custom =
        config_args(&tree.write_config("custom", &format!("db_path = \"never.sqlite\"\n{todo}")));
    let actual = run_json(search_args(
        &[ad_hoc.clone(), custom].concat(),
        "gamma",
        &["--title"],
    ));
    let expected = run_json(search_args(&reference, "gamma", &["--title"]));
    assert_eq!(actual[0]["title"], "Gamma jira:ABC-1");
    assert_eq!(normalize(&actual), normalize(&expected));
    let without = run_json(search_args(&ad_hoc, "gamma", &["--title"]));
    assert_eq!(without[0]["title"], "WAIT Gamma jira:ABC-1");
}

#[test]
fn ad_hoc_search_arguments_are_validated_by_clap() {
    let output = run_cli_output(
        ["orgfdb", "search", "--recursive", "x"]
            .map(String::from)
            .to_vec(),
    );
    assert!(output.is_err());
}
