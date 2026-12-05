//! `orgfdb query --source`: queries over a short-lived in-memory index.

use std::{
    io::Write,
    path::{Path, PathBuf},
};

use clap::ValueEnum;
use rusqlite::Connection;

use crate::{
    config::Config,
    db::read_index_state,
    indexer::{
        ad_hoc_config, resolve_ad_hoc_sources, AdHocIndex, AdHocIndexError, AdHocIndexOptions,
        FtsBuild, Indexer,
    },
    parser::OrgizeAdapter,
    presentation::PresentationSpec,
    query::{
        result::validate_filesystem_query_options, QueryInclude, QueryValidationOptions,
        ValidatedQuery,
    },
};

use super::{
    args::{CliQueryInclude, CliQueryOutput},
    error::{CliError, ErrorFormat},
    load_cli_config, print_diagnostics,
    query::{
        execute_json_query, execute_presentation_query, explicit_query_includes,
        parse_and_validate, presentation_query_includes, QueryExecution, QuerySelection,
    },
    search::{
        check_search_expression_syntax, search_rows, validated_search_expression, CliSearchScope,
        SearchIndex, SearchJsonRow, SearchOptions,
    },
    write_compact_json_output, write_json_output,
};

/// Validation needs no database: ad-hoc indexes always store body text.
const AD_HOC_VALIDATION_OPTIONS: QueryValidationOptions = QueryValidationOptions {
    body_text_available: true,
    regexp_matching_supported: true,
};

pub(super) struct AdHocQuery<'a> {
    pub(super) query: &'a str,
    pub(super) output: CliQueryOutput,
    pub(super) includes: &'a [CliQueryInclude],
    pub(super) config_path: Option<&'a Path>,
    pub(super) selection: QuerySelection,
    /// Present for `--format presentation-json`.
    pub(super) spec: Option<&'a PresentationSpec>,
    pub(super) sources: &'a [PathBuf],
    pub(super) recursive: bool,
}

/// Runs a query over the named sources. Errors follow the ad-hoc precedence:
/// configuration, query, explicit sources in command-line order, then
/// explicit file content (Org targets only; filesystem queries read none).
pub(super) fn run_ad_hoc_query(
    request: AdHocQuery<'_>,
    error_format: ErrorFormat,
    writer: &mut impl Write,
) -> Result<(), CliError> {
    let config = load_cli_config(request.config_path)?;
    let validated = parse_and_validate(request.query, || Ok(AD_HOC_VALIDATION_OPTIONS))?;
    let query_includes = match request.spec {
        Some(spec) => {
            presentation_query_includes(&validated, request.output, request.includes, spec)?
        }
        None => {
            // The indexed JSON path checks this while shaping results; ad hoc
            // it must fail before any source is touched.
            validate_filesystem_query_options(
                validated.target(),
                request.output.into(),
                !request.includes.is_empty(),
            )
            .map_err(CliError::QueryShape)?;
            explicit_query_includes(request.includes)
        }
    };
    check_link_rule(&validated, request.includes, request.spec)?;

    let connection = build_ad_hoc_connection(
        &config,
        request.sources,
        request.recursive,
        AdHocIndexOptions {
            fts: FtsBuild::Disabled,
            org_content: !validated.target().is_filesystem(),
        },
        error_format,
    )?;

    let execution = QueryExecution {
        output: request.output,
        query_timezone: config.query.timezone.clone(),
        selection: request.selection,
    };
    match request.spec {
        Some(spec) => {
            let state = read_index_state(&connection).map_err(CliError::IndexState)?;
            let response = execute_presentation_query(
                &connection,
                state,
                &validated,
                spec,
                query_includes,
                execution,
            )?;
            write_compact_json_output(writer, &response)
        }
        None => {
            let response = execute_json_query(&connection, &validated, query_includes, execution)?;
            write_json_output(writer, &response)
        }
    }
}

/// Resolves the sources, builds the in-memory index and prints its diagnostics.
fn build_ad_hoc_connection(
    config: &Config,
    sources: &[PathBuf],
    recursive: bool,
    options: AdHocIndexOptions,
    error_format: ErrorFormat,
) -> Result<Connection, CliError> {
    let cwd = std::env::current_dir().map_err(CliError::Io)?;
    let sources =
        resolve_ad_hoc_sources(&cwd, sources, recursive).map_err(CliError::AdHocSource)?;
    let ad_hoc_config = ad_hoc_config(config, &sources, &cwd);
    let AdHocIndex { connection, report } = Indexer::new(OrgizeAdapter::new())
        .build_ad_hoc_index(&ad_hoc_config, &sources, options)
        .map_err(|error| match error {
            AdHocIndexError::Source(error) => CliError::AdHocSource(error),
            AdHocIndexError::Index(error) => CliError::Indexer(error),
        })?;
    print_diagnostics(&report, error_format);
    Ok(connection)
}

pub(super) struct AdHocSearch<'a> {
    pub(super) scope: CliSearchScope,
    pub(super) expression: &'a str,
    pub(super) options: SearchOptions,
    pub(super) config_path: Option<&'a Path>,
    pub(super) sources: &'a [PathBuf],
    pub(super) recursive: bool,
}

/// Searches the named sources. The in-memory index is built for this call with the
/// FTS tables it needs, so the indexed search gate and `[search]` do not apply.
/// Errors follow the ad-hoc precedence, with query errors before source errors.
pub(super) fn run_ad_hoc_search(
    request: AdHocSearch<'_>,
    error_format: ErrorFormat,
) -> Result<Vec<SearchJsonRow>, CliError> {
    let config = load_cli_config(request.config_path)?;
    let compiled = validated_search_expression(request.scope, request.expression)?;
    check_search_expression_syntax(&compiled)?;
    let connection = build_ad_hoc_connection(
        &config,
        request.sources,
        request.recursive,
        AdHocIndexOptions {
            fts: FtsBuild::Enabled {
                substring: request.options.index == SearchIndex::Substring,
            },
            org_content: true,
        },
        error_format,
    )?;
    search_rows(
        &connection,
        &compiled,
        request.options.index,
        request.options.occurrences,
    )
}

/// Rejects queries that need link resolution, which ad-hoc indexes skip.
///
/// Explicit includes count in both formats, although presentation responses
/// ignore them.
fn check_link_rule(
    validated: &ValidatedQuery,
    includes: &[CliQueryInclude],
    spec: Option<&PresentationSpec>,
) -> Result<(), CliError> {
    let subject = if let Some(predicate) = validated.link_resolution_predicate() {
        format!("predicate {predicate}")
    } else if let Some(include) = includes
        .iter()
        .find(|include| QueryInclude::from(**include).requires_link_resolution())
    {
        let name = include
            .to_possible_value()
            .map(|value| value.get_name().to_string())
            .unwrap_or_default();
        format!("include {name}")
    } else if let Some(column) = spec.and_then(PresentationSpec::link_resolution_column) {
        format!("column {}", column.as_str())
    } else {
        return Ok(());
    };
    Err(CliError::LinkResolutionUnavailable { subject })
}
