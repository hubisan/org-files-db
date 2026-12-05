use std::{error::Error, fmt, path::Path};

use rusqlite::Connection;
use serde::Serialize;

use crate::{
    config::Config,
    db::{
        open_existing_database_read_only, sqlite_supports_fts5, DbReader,
        DB_METADATA_FTS_AVAILABLE_KEY, DB_METADATA_FTS_BODY_INDEXED_KEY,
        DB_METADATA_FTS_SCHEMA_VERSION_KEY, DB_METADATA_FTS_SUBSTRING_INDEXED_KEY,
        FTS_SCHEMA_CONTRACT_VERSION,
    },
    query::{shape_matched_heading_nodes, HeadingResultNode},
};

pub(crate) use occurrences::SearchOccurrence;

use super::{error::CliError, load_cli_config};

/// The FTS index a search reads.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum SearchIndex {
    /// `heading_fts`: whole words and `prefix*`.
    #[default]
    Words,
    /// `heading_trigram_fts`: any substring of at least three characters.
    Substring,
}

impl SearchIndex {
    pub(crate) const fn table(self) -> &'static str {
        match self {
            Self::Words => "heading_fts",
            Self::Substring => "heading_trigram_fts",
        }
    }
}

/// Output and index choices of one search call.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) struct SearchOptions {
    pub(crate) occurrences: bool,
    pub(crate) index: SearchIndex,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CliSearchScope {
    All,
    Title,
    Body,
}

pub(super) fn cli_search_scope(title: bool, body: bool) -> CliSearchScope {
    if title {
        CliSearchScope::Title
    } else if body {
        CliSearchScope::Body
    } else {
        CliSearchScope::All
    }
}

#[cfg(test)]
pub(super) fn search_json_rows(
    scope: CliSearchScope,
    expression: &str,
    config_path: Option<&Path>,
) -> Result<Vec<SearchJsonRow>, CliError> {
    search_json_rows_with_options(scope, expression, config_path, SearchOptions::default())
}

/// Like `search_json_rows`; with `options.occurrences` each row lists its matched title and
/// body text with source positions, and `options.index` selects the FTS index.
pub(super) fn search_json_rows_with_options(
    scope: CliSearchScope,
    expression: &str,
    config_path: Option<&Path>,
    options: SearchOptions,
) -> Result<Vec<SearchJsonRow>, CliError> {
    let config = load_cli_config(config_path)?;
    search_json_rows_for_config_with_options(scope, expression, &config, options)
}

fn search_json_rows_for_config_with_options(
    scope: CliSearchScope,
    expression: &str,
    config: &Config,
    options: SearchOptions,
) -> Result<Vec<SearchJsonRow>, CliError> {
    // Validate purely syntactic usage before opening the configured database.
    // This preserves the CLI error contract for invalid input even when the
    // configured database does not exist yet.
    let compiled = validated_search_expression(scope, expression)?;
    let connection =
        open_existing_database_read_only(&config.db_path).map_err(CliError::Database)?;
    check_indexed_search_backend(&connection, scope, config, options.index)?;
    search_rows(&connection, &compiled, options.index, options.occurrences)
}

/// Checks the expression for empty input and scope misuse; returns the compiled text.
pub(super) fn validated_search_expression(
    scope: CliSearchScope,
    expression: &str,
) -> Result<String, CliError> {
    if expression.trim().is_empty() {
        return Err(CliError::InvalidSearchUsage(
            "search requires a non-empty FTS expression".to_string(),
        ));
    }
    compile_search_expression(scope, expression)
}

/// Reports FTS5 syntax errors without any index, so ad-hoc search can fail on the
/// query before it reads a source.
pub(super) fn check_search_expression_syntax(compiled: &str) -> Result<(), CliError> {
    let inspect = |operation: &'static str| {
        move |source| CliError::Search(SearchError::Inspect { operation, source })
    };
    let connection = Connection::open_in_memory().map_err(inspect("open search syntax probe"))?;
    connection
        .execute_batch(
            "CREATE VIRTUAL TABLE temp.search_probe USING fts5(title, body, tokenize='unicode61')",
        )
        .map_err(inspect("create search syntax probe"))?;
    let probe = connection
        .prepare("SELECT rowid FROM search_probe WHERE search_probe MATCH ?1")
        .and_then(|mut statement| {
            statement
                .query_map([compiled], |row| row.get::<_, i64>(0))?
                .collect::<Result<Vec<_>, _>>()
        });
    match probe {
        Ok(_) => Ok(()),
        Err(source) if is_expected_fts5_expression_error(&source) => {
            Err(CliError::Search(SearchError::InvalidExpression {
                expression: None,
            }))
        }
        Err(source) => Err(inspect("probe search syntax")(source)),
    }
}

/// Searches `index` for the compiled expression and shapes the rows.
pub(super) fn search_rows(
    connection: &Connection,
    compiled: &str,
    index: SearchIndex,
    occurrences: bool,
) -> Result<Vec<SearchJsonRow>, CliError> {
    let search_rows = DbReader::search_headings(connection, index.table(), compiled)
        .map_err(map_search_db_read_error)?;
    let heading_ids = search_rows
        .iter()
        .map(|row| row.heading_id)
        .collect::<Vec<_>>();
    let headings =
        shape_matched_heading_nodes(connection, &heading_ids).map_err(CliError::QueryShape)?;
    let mut rows = search_rows
        .into_iter()
        .zip(headings)
        .map(|(row, heading)| SearchJsonRow::from_parts(heading, row.rank))
        .collect::<Vec<_>>();
    if occurrences {
        attach_occurrences(connection, compiled, index, &mut rows)?;
    }
    Ok(rows)
}

fn attach_occurrences(
    connection: &Connection,
    compiled_expression: &str,
    index: SearchIndex,
    rows: &mut [SearchJsonRow],
) -> Result<(), CliError> {
    let heading_ids = rows.iter().map(|row| row.heading.id).collect::<Vec<_>>();
    let mut found =
        occurrences::load_occurrences(connection, index.table(), compiled_expression, &heading_ids)
            .map_err(map_search_occurrence_error)?;
    for row in rows {
        row.occurrences = Some(found.remove(&row.heading.id).unwrap_or_default());
    }
    Ok(())
}

fn map_search_occurrence_error(source: rusqlite::Error) -> CliError {
    if is_expected_fts5_expression_error(&source) {
        return CliError::Search(SearchError::InvalidExpression { expression: None });
    }
    CliError::Search(SearchError::Execute {
        operation: "load search occurrences",
        source,
    })
}

fn check_indexed_search_backend(
    connection: &Connection,
    scope: CliSearchScope,
    config: &Config,
    index: SearchIndex,
) -> Result<(), CliError> {
    if !config.search.fts5_enabled {
        return Err(CliError::Search(SearchError::DisabledByConfig));
    }
    match sqlite_supports_fts5(connection) {
        Ok(true) => {}
        Ok(false) => return Err(CliError::Search(SearchError::FtsUnavailable)),
        Err(source) => {
            return Err(CliError::Search(SearchError::Inspect {
                operation: "probe SQLite FTS5 support",
                source,
            }))
        }
    }
    let trust = inspect_search_backend_state(connection)?;
    if scope == CliSearchScope::Body && !trust.body_indexed {
        return Err(CliError::Search(SearchError::BodyScopeUnavailable));
    }
    if index == SearchIndex::Substring
        && !(config.search.substring_search && trust.substring_indexed)
    {
        return Err(CliError::Search(SearchError::SubstringIndexUnavailable));
    }
    Ok(())
}

pub(super) fn map_search_db_read_error(error: crate::db::DbReadError) -> CliError {
    match error {
        crate::db::DbReadError::Query { operation, source }
            if is_expected_fts5_expression_error(&source) =>
        {
            let _operation = operation;
            CliError::Search(SearchError::InvalidExpression { expression: None })
        }
        crate::db::DbReadError::Query { operation, source } => {
            CliError::Search(SearchError::Execute { operation, source })
        }
    }
}

pub(super) fn compile_search_expression(
    scope: CliSearchScope,
    expression: &str,
) -> Result<String, CliError> {
    match scope {
        CliSearchScope::All => Ok(expression.to_string()),
        CliSearchScope::Title => {
            reject_explicit_column_filter(expression, "title")?;
            Ok(format!("title: ({expression})"))
        }
        CliSearchScope::Body => {
            reject_explicit_column_filter(expression, "body")?;
            Ok(format!("body: ({expression})"))
        }
    }
}

pub(super) fn reject_explicit_column_filter(
    expression: &str,
    scope: &'static str,
) -> Result<(), CliError> {
    if contains_unquoted_colon(expression) {
        return Err(CliError::Search(SearchError::ScopedColumnFilter { scope }));
    }
    if !parentheses_balanced_outside_quotes(expression) {
        return Err(CliError::Search(SearchError::ScopedUnbalancedParentheses {
            scope,
        }));
    }
    Ok(())
}

/// True when unquoted parentheses never close more than they open and end balanced,
/// so user text cannot break out of the scope wrapper.
pub(super) fn parentheses_balanced_outside_quotes(expression: &str) -> bool {
    let mut in_quotes = false;
    let mut depth: usize = 0;
    let mut chars = expression.chars().peekable();
    while let Some(ch) = chars.next() {
        match ch {
            '"' => {
                if in_quotes && chars.peek() == Some(&'"') {
                    chars.next();
                } else {
                    in_quotes = !in_quotes;
                }
            }
            '(' if !in_quotes => depth += 1,
            ')' if !in_quotes => match depth.checked_sub(1) {
                Some(next) => depth = next,
                None => return false,
            },
            _ => {}
        }
    }
    depth == 0
}

pub(super) fn contains_unquoted_colon(expression: &str) -> bool {
    let mut in_quotes = false;
    let mut chars = expression.chars().peekable();
    while let Some(ch) = chars.next() {
        match ch {
            '"' => {
                if in_quotes && chars.peek() == Some(&'"') {
                    chars.next();
                } else {
                    in_quotes = !in_quotes;
                }
            }
            ':' if !in_quotes => return true,
            _ => {}
        }
    }
    false
}

pub(super) fn inspect_search_backend_state(
    connection: &Connection,
) -> Result<SearchBackendState, CliError> {
    let metadata_table_exists = table_exists(connection, "db_metadata").map_err(|source| {
        CliError::Search(SearchError::Inspect {
            operation: "inspect db_metadata existence",
            source,
        })
    })?;
    if !metadata_table_exists {
        return Err(CliError::Search(SearchError::MissingTrustMetadata));
    }

    let fts_available =
        load_metadata_value(connection, DB_METADATA_FTS_AVAILABLE_KEY).map_err(|source| {
            CliError::Search(SearchError::Inspect {
                operation: "load fts_available",
                source,
            })
        })?;
    let fts_body_indexed = load_metadata_value(connection, DB_METADATA_FTS_BODY_INDEXED_KEY)
        .map_err(|source| {
            CliError::Search(SearchError::Inspect {
                operation: "load fts_body_indexed",
                source,
            })
        })?;
    let fts_schema_version = load_metadata_value(connection, DB_METADATA_FTS_SCHEMA_VERSION_KEY)
        .map_err(|source| {
            CliError::Search(SearchError::Inspect {
                operation: "load fts_schema_version",
                source,
            })
        })?;

    let Some(fts_available) = fts_available else {
        return Err(CliError::Search(SearchError::MissingTrustMetadata));
    };
    let Some(fts_body_indexed) = fts_body_indexed else {
        return Err(CliError::Search(SearchError::MissingTrustMetadata));
    };
    let Some(fts_schema_version) = fts_schema_version else {
        return Err(CliError::Search(SearchError::MissingTrustMetadata));
    };

    if fts_available != "1" && fts_available != "0" {
        return Err(CliError::Search(SearchError::InvalidTrustMetadata));
    }
    if fts_body_indexed != "1" && fts_body_indexed != "0" {
        return Err(CliError::Search(SearchError::InvalidTrustMetadata));
    }
    let Ok(fts_schema_version) = fts_schema_version.parse::<u64>() else {
        return Err(CliError::Search(SearchError::InvalidTrustMetadata));
    };
    let current_fts_schema_version = FTS_SCHEMA_CONTRACT_VERSION
        .parse::<u64>()
        .expect("FTS schema contract version must be a non-negative integer");
    if fts_available != "1" || fts_schema_version != current_fts_schema_version {
        return Err(CliError::Search(SearchError::MissingTrustedIndex));
    }

    let heading_fts_exists = table_exists(connection, "heading_fts").map_err(|source| {
        CliError::Search(SearchError::Inspect {
            operation: "inspect heading_fts existence",
            source,
        })
    })?;
    if !heading_fts_exists {
        return Err(CliError::Search(SearchError::MissingTrustedIndex));
    }

    let table_sql = connection
        .query_row(
            "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = 'heading_fts'",
            [],
            |row| row.get::<_, String>(0),
        )
        .map_err(|source| {
            CliError::Search(SearchError::Inspect {
                operation: "load heading_fts definition",
                source,
            })
        })?;
    let normalized = normalize_sql_definition(&table_sql);
    if !normalized.contains("createvirtualtable")
        || !normalized.contains("usingfts5")
        || !normalized.contains("content='heading_fts_content'")
        || !normalized.contains("tokenize='unicode61'")
    {
        return Err(CliError::Search(SearchError::IncompatibleIndexSchema));
    }

    let columns = load_table_columns(connection, "heading_fts").map_err(|source| {
        CliError::Search(SearchError::Inspect {
            operation: "inspect heading_fts columns",
            source,
        })
    })?;
    if columns != ["title".to_string(), "body".to_string()] {
        return Err(CliError::Search(SearchError::IncompatibleIndexSchema));
    }

    let substring_indexed = load_metadata_value(connection, DB_METADATA_FTS_SUBSTRING_INDEXED_KEY)
        .map_err(|source| {
            CliError::Search(SearchError::Inspect {
                operation: "load fts_substring_indexed",
                source,
            })
        })?
        .as_deref()
        == Some("1")
        && table_exists(connection, "heading_trigram_fts").map_err(|source| {
            CliError::Search(SearchError::Inspect {
                operation: "inspect heading_trigram_fts existence",
                source,
            })
        })?;

    Ok(SearchBackendState {
        body_indexed: fts_body_indexed == "1",
        substring_indexed,
    })
}

pub(super) fn load_metadata_value(
    connection: &Connection,
    key: &str,
) -> Result<Option<String>, rusqlite::Error> {
    connection
        .query_row(
            "SELECT value FROM db_metadata WHERE key = ?1",
            [key],
            |row| row.get::<_, String>(0),
        )
        .map(Some)
        .or_else(|error| match error {
            rusqlite::Error::QueryReturnedNoRows => Ok(None),
            other => Err(other),
        })
}

pub(super) fn table_exists(connection: &Connection, table: &str) -> Result<bool, rusqlite::Error> {
    connection.query_row(
        "SELECT EXISTS(
             SELECT 1
             FROM sqlite_master
             WHERE type = 'table' AND name = ?1
         )",
        [table],
        |row| row.get(0),
    )
}

pub(super) fn load_table_columns(
    connection: &Connection,
    table: &str,
) -> Result<Vec<String>, rusqlite::Error> {
    let pragma = format!("PRAGMA table_info({table})");
    let mut statement = connection.prepare(&pragma)?;
    let rows = statement.query_map([], |row| row.get::<_, String>(1))?;
    rows.collect::<Result<Vec<_>, _>>()
}

pub(super) fn normalize_sql_definition(sql: &str) -> String {
    sql.chars()
        .filter(|ch| !ch.is_whitespace())
        .flat_map(char::to_lowercase)
        .collect()
}

pub(super) fn is_expected_fts5_expression_error(error: &rusqlite::Error) -> bool {
    let Some(message) = sqlite_error_message(error) else {
        return false;
    };
    message.contains("fts5:")
        || message.contains("unterminated string")
        || message.contains("no such column:")
}

pub(super) fn sqlite_error_message(error: &rusqlite::Error) -> Option<&str> {
    match error {
        rusqlite::Error::SqliteFailure(_, Some(message)) => Some(message.as_str()),
        _ => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct SearchBackendState {
    pub(super) body_indexed: bool,
    pub(super) substring_indexed: bool,
}

#[derive(Debug)]
pub(super) enum SearchError {
    DisabledByConfig,
    FtsUnavailable,
    MissingTrustMetadata,
    InvalidTrustMetadata,
    MissingTrustedIndex,
    IncompatibleIndexSchema,
    BodyScopeUnavailable,
    SubstringIndexUnavailable,
    ScopedColumnFilter {
        scope: &'static str,
    },
    ScopedUnbalancedParentheses {
        scope: &'static str,
    },
    InvalidExpression {
        expression: Option<String>,
    },
    Inspect {
        operation: &'static str,
        source: rusqlite::Error,
    },
    Execute {
        operation: &'static str,
        source: rusqlite::Error,
    },
}

impl fmt::Display for SearchError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::DisabledByConfig => {
                write!(f, "search requires [search].fts5_enabled = true in the active config")
            }
            Self::FtsUnavailable => write!(
                f,
                "search is unavailable because the opened SQLite connection does not support FTS5"
            ),
            Self::MissingTrustMetadata => write!(
                f,
                "search is unavailable because this database has no trusted FTS metadata; run orgfdb rebuild to create the search index"
            ),
            Self::InvalidTrustMetadata => write!(
                f,
                "search is unavailable because this database has invalid FTS metadata; run orgfdb rebuild to refresh the search index"
            ),
            Self::MissingTrustedIndex => write!(
                f,
                "search is unavailable because this database does not contain a trusted FTS index; run orgfdb rebuild to create the search index"
            ),
            Self::IncompatibleIndexSchema => write!(
                f,
                "search is unavailable because the stored FTS index is incompatible with this build; run orgfdb rebuild to refresh the search index"
            ),
            Self::BodyScopeUnavailable => write!(
                f,
                "body search is unavailable because the stored FTS index was built without body text; rebuild with body indexing enabled"
            ),
            Self::SubstringIndexUnavailable => write!(
                f,
                "substring search is unavailable because the database has no substring index; set [search].substring_search = true and run orgfdb rebuild"
            ),
            Self::ScopedColumnFilter { scope } => write!(
                f,
                "invalid SQLite FTS5 search expression: explicit column filters are not allowed with --{scope}"
            ),
            Self::ScopedUnbalancedParentheses { scope } => write!(
                f,
                "invalid SQLite FTS5 search expression: unbalanced parentheses are not allowed with --{scope}"
            ),
            Self::InvalidExpression { expression } => {
                if let Some(expression) = expression {
                    write!(f, "invalid SQLite FTS5 search expression: {expression}")
                } else {
                    write!(f, "invalid SQLite FTS5 search expression")
                }
            }
            Self::Inspect { operation, source } => {
                write!(f, "failed to inspect SQLite search state during {operation}: {source}")
            }
            Self::Execute { operation, source } => {
                write!(f, "failed to execute SQLite search query during {operation}: {source}")
            }
        }
    }
}

impl Error for SearchError {
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        match self {
            Self::DisabledByConfig
            | Self::FtsUnavailable
            | Self::MissingTrustMetadata
            | Self::InvalidTrustMetadata
            | Self::MissingTrustedIndex
            | Self::IncompatibleIndexSchema
            | Self::BodyScopeUnavailable
            | Self::SubstringIndexUnavailable
            | Self::ScopedColumnFilter { .. }
            | Self::ScopedUnbalancedParentheses { .. }
            | Self::InvalidExpression { .. } => None,
            Self::Inspect { source, .. } | Self::Execute { source, .. } => Some(source),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Serialize)]
pub(super) struct SearchJsonRow {
    #[serde(flatten)]
    pub(super) heading: HeadingResultNode,
    pub(super) rank: f64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) occurrences: Option<Vec<SearchOccurrence>>,
}

impl SearchJsonRow {
    pub(super) fn from_parts(heading: HeadingResultNode, rank: f64) -> Self {
        Self {
            heading,
            rank,
            occurrences: None,
        }
    }
}

mod occurrences;
#[cfg(test)]
mod tests;
