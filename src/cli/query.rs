use std::{
    fs,
    io::{self, Read},
    path::Path,
};

use rusqlite::Connection;

use crate::{
    db::{index_state::IndexState, open_existing_database_read_only, read_index_state},
    presentation::{PresentationResponse, PresentationSpec},
    query::{
        execute_and_shape_query, load_link_target_locations, parse_query,
        result::validate_filesystem_query_options, sqlite_query_validation_options, validate_query,
        QueryExecutionOptions, QueryInclude, QueryResponse, QueryValidationOptions, ValidatedQuery,
    },
};

use super::{
    args::{CliQueryInclude, CliQueryOutput, CliQueryOutputFormat},
    error::CliError,
    load_cli_config,
};

#[cfg(test)]
pub(super) fn query_json_response(
    query: &str,
    output: CliQueryOutput,
    includes: &[CliQueryInclude],
    config_path: Option<&Path>,
) -> Result<QueryResponse, CliError> {
    query_json_response_with_restriction(query, output, includes, config_path, None)
}

#[cfg(test)]
pub(super) fn query_json_response_with_restriction(
    query: &str,
    output: CliQueryOutput,
    includes: &[CliQueryInclude],
    config_path: Option<&Path>,
    restricted_file_paths: Option<Vec<String>>,
) -> Result<QueryResponse, CliError> {
    query_response_with_restriction(
        query,
        output,
        includes,
        config_path,
        QuerySelection {
            restricted_file_paths,
            ..QuerySelection::default()
        },
        &IndexStateGuard::default(),
    )
}

/// Optional `--expect-database-id` / `--expect-generation` checks, applied to
/// the index state read inside the query's own read transaction.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(super) struct IndexStateGuard {
    pub(super) expect_database_id: Option<String>,
    pub(super) expect_generation: Option<i64>,
}

impl IndexStateGuard {
    fn is_empty(&self) -> bool {
        self.expect_database_id.is_none() && self.expect_generation.is_none()
    }

    fn check(&self, state: &IndexState) -> Result<(), CliError> {
        let database_id_matches = self
            .expect_database_id
            .as_ref()
            .is_none_or(|expected| *expected == state.database_id);
        let generation_matches = self
            .expect_generation
            .is_none_or(|expected| expected == state.generation);
        if database_id_matches && generation_matches {
            return Ok(());
        }
        Err(CliError::StaleIndex {
            expected_database_id: self.expect_database_id.clone(),
            expected_generation: self.expect_generation,
            actual_database_id: state.database_id.clone(),
            actual_generation: state.generation,
        })
    }
}

#[derive(Default)]
pub(super) struct QuerySelection {
    pub(super) restricted_file_paths: Option<Vec<String>>,
    pub(super) show_hidden: bool,
}

pub(super) fn query_response_with_restriction(
    query: &str,
    output: CliQueryOutput,
    includes: &[CliQueryInclude],
    config_path: Option<&Path>,
    selection: QuerySelection,
    guard: &IndexStateGuard,
) -> Result<QueryResponse, CliError> {
    let config = load_cli_config(config_path)?;
    let connection =
        open_existing_database_read_only(&config.db_path).map_err(CliError::Database)?;
    if !guard.is_empty() {
        // The guard check and the query must see one committed snapshot.
        connection
            .execute_batch("BEGIN DEFERRED TRANSACTION")
            .map_err(|source| CliError::PresentationSnapshot {
                operation: "begin",
                source,
            })?;
        let state = read_index_state(&connection).map_err(CliError::IndexState)?;
        guard.check(&state)?;
    }
    let validated = parse_and_validate(query, || {
        sqlite_query_validation_options(&connection).map_err(CliError::QueryExecute)
    })?;
    let response = execute_json_query(
        &connection,
        &validated,
        explicit_query_includes(includes),
        QueryExecution {
            output,
            query_timezone: config.query.timezone.clone(),
            selection,
        },
    )?;
    if !guard.is_empty() {
        connection
            .execute_batch("COMMIT")
            .map_err(|source| CliError::PresentationSnapshot {
                operation: "commit",
                source,
            })?;
    }
    Ok(response)
}

pub(super) fn presentation_response_with_restriction(
    query: &str,
    output: CliQueryOutput,
    includes: &[CliQueryInclude],
    config_path: Option<&Path>,
    selection: QuerySelection,
    spec: &PresentationSpec,
    guard: &IndexStateGuard,
) -> Result<PresentationResponse, CliError> {
    let config = load_cli_config(config_path)?;
    let connection =
        open_existing_database_read_only(&config.db_path).map_err(CliError::Database)?;
    connection
        .execute_batch("BEGIN DEFERRED TRANSACTION")
        .map_err(|source| CliError::PresentationSnapshot {
            operation: "begin",
            source,
        })?;

    let state = read_index_state(&connection).map_err(CliError::IndexState)?;
    guard.check(&state)?;
    let validated = parse_and_validate(query, || {
        sqlite_query_validation_options(&connection).map_err(CliError::QueryExecute)
    })?;
    let query_includes = presentation_query_includes(&validated, output, includes, spec)?;
    let response = execute_presentation_query(
        &connection,
        state,
        &validated,
        spec,
        query_includes,
        QueryExecution {
            output,
            query_timezone: config.query.timezone.clone(),
            selection,
        },
    )?;

    connection
        .execute_batch("COMMIT")
        .map_err(|source| CliError::PresentationSnapshot {
            operation: "commit",
            source,
        })?;
    Ok(response)
}

/// Parses `query`, then reads the validation options and validates it.
pub(super) fn parse_and_validate(
    query: &str,
    validation_options: impl FnOnce() -> Result<QueryValidationOptions, CliError>,
) -> Result<ValidatedQuery, CliError> {
    let parsed = parse_query(query).map_err(CliError::QueryParse)?;
    let options = validation_options()?;
    validate_query(parsed, &options).map_err(CliError::QueryValidate)
}

pub(super) fn explicit_query_includes(includes: &[CliQueryInclude]) -> Vec<QueryInclude> {
    includes.iter().copied().map(QueryInclude::from).collect()
}

/// Checks the presentation options against the query and returns the
/// includes the columns, sort rules and row source need.
pub(super) fn presentation_query_includes(
    validated: &ValidatedQuery,
    output: CliQueryOutput,
    includes: &[CliQueryInclude],
    spec: &PresentationSpec,
) -> Result<Vec<QueryInclude>, CliError> {
    validate_filesystem_query_options(validated.target(), output.into(), !includes.is_empty())
        .map_err(CliError::QueryShape)?;
    // `--include` adds nothing to a presentation response; only the includes
    // the columns, sort rules and row source need are loaded.
    spec.required_includes_for_query_target(validated.target)
        .map_err(CliError::PresentationSpec)
}

/// Settings shared by the indexed and the ad-hoc query execution.
pub(super) struct QueryExecution {
    pub(super) output: CliQueryOutput,
    pub(super) query_timezone: Option<String>,
    pub(super) selection: QuerySelection,
}

impl QueryExecution {
    fn options(self, includes: Vec<QueryInclude>) -> QueryExecutionOptions {
        QueryExecutionOptions {
            output_mode: self.output.into(),
            includes,
            query_timezone: self.query_timezone,
            now_utc: None,
            restricted_file_paths: self.selection.restricted_file_paths,
            show_hidden: self.selection.show_hidden,
        }
    }
}

pub(super) fn execute_json_query(
    connection: &Connection,
    validated: &ValidatedQuery,
    includes: Vec<QueryInclude>,
    execution: QueryExecution,
) -> Result<QueryResponse, CliError> {
    let options = execution.options(includes);
    execute_and_shape_query(connection, validated, &options).map_err(CliError::QueryShape)
}

pub(super) fn execute_presentation_query(
    connection: &Connection,
    state: IndexState,
    validated: &ValidatedQuery,
    spec: &PresentationSpec,
    query_includes: Vec<QueryInclude>,
    execution: QueryExecution,
) -> Result<PresentationResponse, CliError> {
    let options = execution.options(query_includes);
    let query_response =
        execute_and_shape_query(connection, validated, &options).map_err(CliError::QueryShape)?;
    let link_targets = load_link_target_locations(connection, &query_response.results)
        .map_err(CliError::QueryShape)?;
    Ok(spec
        .build_response(
            state.database_id,
            state.generation,
            query_response.results,
            &link_targets,
        )
        .map_err(CliError::PresentationBuild)?
        .for_query_target(query_response.target))
}

pub(super) fn read_restricted_file_paths(source: &str) -> Result<Vec<String>, CliError> {
    let content = if source == "-" {
        let mut content = String::new();
        io::stdin()
            .read_to_string(&mut content)
            .map_err(|source| CliError::ReadRestriction {
                location: "stdin".to_string(),
                source,
            })?;
        content
    } else {
        fs::read_to_string(source).map_err(|error| CliError::ReadRestriction {
            location: source.to_string(),
            source: error,
        })?
    };
    let paths = serde_json::from_str::<Vec<String>>(&content).map_err(CliError::RestrictionJson)?;
    if paths.iter().any(|path| path.is_empty()) {
        return Err(CliError::InvalidRestriction(
            "restricted file paths must not be empty".to_string(),
        ));
    }
    Ok(paths
        .into_iter()
        .collect::<std::collections::BTreeSet<_>>()
        .into_iter()
        .collect())
}

pub(super) fn parse_query_presentation_spec(
    format: CliQueryOutputFormat,
    source: Option<&str>,
) -> Result<Option<PresentationSpec>, CliError> {
    match (format, source) {
        (CliQueryOutputFormat::Json, None) => Ok(None),
        (CliQueryOutputFormat::Json, Some(_)) => Err(CliError::InvalidPresentationUsage(
            "--presentation-spec-json requires --format presentation-json".to_string(),
        )),
        (CliQueryOutputFormat::PresentationJson, None) => Err(CliError::InvalidPresentationUsage(
            "--format presentation-json requires --presentation-spec-json".to_string(),
        )),
        (CliQueryOutputFormat::PresentationJson, Some(source)) => {
            PresentationSpec::parse_json(source)
                .map(Some)
                .map_err(CliError::PresentationSpec)
        }
    }
}
