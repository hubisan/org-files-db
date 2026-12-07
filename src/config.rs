use std::{
    collections::{BTreeSet, HashSet},
    error::Error,
    fmt, fs,
    path::{Component, Path, PathBuf},
    str::FromStr,
};

use chrono_tz::Tz;
use serde::Deserialize;
use toml::Value;

use crate::{
    exclusions::validate_pattern as validate_exclusion_pattern,
    parser::{
        LinkScannerConfig, ParseOptions, TodoKeyword, TodoKeywordConfig,
        DEFAULT_PLAIN_LINK_PROTOCOLS,
    },
    todo_keywords::parse_todo_keyword_spec,
};

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Config {
    pub db_path: PathBuf,
    pub files: Vec<PathBuf>,
    pub dirs: Vec<ConfiguredDir>,
    pub discovery: DiscoveryConfig,
    pub links: LinkConfig,
    pub todo: TodoConfig,
    pub search: SearchConfig,
    pub query: QueryConfig,
    pub index: IndexConfig,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ConfiguredDir {
    pub path: PathBuf,
    pub recursive: bool,
    pub exclude: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct DiscoveryConfig {
    pub files_exclude: Vec<String>,
    pub config_dir: PathBuf,
    pub home_dir: Option<PathBuf>,
}

impl Config {
    pub fn load_from_file(path: impl AsRef<Path>) -> Result<Self, ConfigError> {
        let path = path.as_ref();
        let content = fs::read_to_string(path).map_err(|source| ConfigError::ReadFile {
            path: path.to_path_buf(),
            source,
        })?;
        let value: Value = toml::from_str(&content).map_err(|source| ConfigError::ParseToml {
            path: path.to_path_buf(),
            source,
        })?;
        reject_legacy_discovery_config(path, &value)?;
        let raw: RawConfig = value.try_into().map_err(|source| ConfigError::ParseToml {
            path: path.to_path_buf(),
            source,
        })?;
        Self::from_raw(path, raw)
    }

    fn from_raw(path: &Path, raw: RawConfig) -> Result<Self, ConfigError> {
        Self::from_raw_with_home_dir(path, raw, current_home_dir().as_deref())
    }

    fn from_raw_with_home_dir(
        path: &Path,
        raw: RawConfig,
        home_dir: Option<&Path>,
    ) -> Result<Self, ConfigError> {
        let RawConfig {
            db_path: raw_db_path,
            files: raw_files,
            dirs: raw_dirs,
            files_exclude,
            links,
            todo,
            search,
            query,
            index,
        } = raw;
        let base_dir = absolute_base_dir(path.parent().unwrap_or_else(|| Path::new(".")));
        let db_path = resolve_path(&base_dir, raw_db_path, home_dir)?;
        let files = raw_files
            .into_iter()
            .map(|file| resolve_path(&base_dir, file, home_dir))
            .collect::<Result<Vec<_>, _>>()?;
        let dirs = raw_dirs
            .into_iter()
            .map(|dir| {
                validate_exclusion_patterns(path, "dirs.exclude", &dir.exclude, home_dir)?;
                Ok(ConfiguredDir {
                    path: resolve_path(&base_dir, dir.path, home_dir)?,
                    recursive: dir.recursive,
                    exclude: dir.exclude,
                })
            })
            .collect::<Result<Vec<_>, _>>()?;
        validate_exclusion_patterns(path, "files_exclude", &files_exclude, home_dir)?;
        let todo = todo.unwrap_or(RawTodoConfig {
            default_open_keywords: None,
            default_closed_keywords: None,
        });
        let links = links.unwrap_or_default();
        let search = search.unwrap_or(RawSearchConfig {
            fts5_enabled: None,
            index_body_text: None,
            substring_search: None,
        });
        let query = query.unwrap_or(RawQueryConfig { timezone: None });
        let journal_retention_generations =
            match index.and_then(|index| index.journal_retention_generations) {
                Some(value) if value < 1 => {
                    return Err(ConfigError::InvalidJournalRetention {
                        path: path.to_path_buf(),
                        value,
                    })
                }
                Some(value) => value,
                None => DEFAULT_JOURNAL_RETENTION_GENERATIONS,
            };
        let query_timezone = match query.timezone {
            Some(timezone) => {
                validate_query_timezone(path, &timezone)?;
                Some(timezone)
            }
            None => None,
        };

        Ok(Self {
            db_path,
            files,
            dirs,
            discovery: DiscoveryConfig {
                files_exclude,
                config_dir: base_dir,
                home_dir: home_dir.map(Path::to_path_buf),
            },
            links: LinkConfig {
                plain_protocols: effective_plain_link_protocols(
                    links.plain_protocols,
                    links.custom_protocols,
                ),
            },
            todo: todo_config(path, todo)?,
            search: SearchConfig {
                fts5_enabled: search.fts5_enabled.unwrap_or(true),
                index_body_text: search.index_body_text.unwrap_or(false),
                substring_search: search.substring_search.unwrap_or(false),
            },
            query: QueryConfig {
                timezone: query_timezone,
            },
            index: IndexConfig {
                journal_retention_generations,
            },
        })
    }

    pub fn parse_options(&self) -> ParseOptions {
        ParseOptions {
            todo_keywords: self.todo.to_keyword_config(),
            link_scanner: LinkScannerConfig {
                plain_link_protocols: self.links.plain_protocols.clone(),
            },
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LinkConfig {
    pub plain_protocols: Vec<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TodoConfig {
    pub default_open_keywords: Vec<TodoKeyword>,
    pub default_closed_keywords: Vec<TodoKeyword>,
}

impl TodoConfig {
    pub fn to_keyword_config(&self) -> TodoKeywordConfig {
        if self.default_open_keywords.is_empty() && self.default_closed_keywords.is_empty() {
            return TodoKeywordConfig::default();
        }

        TodoKeywordConfig {
            open: self.default_open_keywords.clone(),
            closed: self.default_closed_keywords.clone(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SearchConfig {
    pub fts5_enabled: bool,
    pub index_body_text: bool,
    /// Also build a trigram index for `orgfdb search --substring`.
    pub substring_search: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Default)]
pub struct QueryConfig {
    pub timezone: Option<String>,
}

/// Default number of committed generations that the generation journal keeps.
pub const DEFAULT_JOURNAL_RETENTION_GENERATIONS: i64 = 1000;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IndexConfig {
    /// Number of newest generations whose affected-file journal is kept. At least 1.
    pub journal_retention_generations: i64,
}

impl Default for IndexConfig {
    fn default() -> Self {
        Self {
            journal_retention_generations: DEFAULT_JOURNAL_RETENTION_GENERATIONS,
        }
    }
}

impl Default for Config {
    fn default() -> Self {
        Self {
            db_path: PathBuf::from("org-files-db.sqlite"),
            files: Vec::new(),
            dirs: Vec::new(),
            discovery: DiscoveryConfig::default(),
            links: LinkConfig::default(),
            todo: TodoConfig::default(),
            search: SearchConfig::default(),
            query: QueryConfig::default(),
            index: IndexConfig::default(),
        }
    }
}

impl Default for LinkConfig {
    fn default() -> Self {
        Self {
            plain_protocols: DEFAULT_PLAIN_LINK_PROTOCOLS
                .iter()
                .map(|protocol| (*protocol).to_string())
                .collect(),
        }
    }
}

impl Default for TodoConfig {
    fn default() -> Self {
        Self {
            default_open_keywords: default_open_keywords(),
            default_closed_keywords: default_closed_keywords(),
        }
    }
}

impl Default for SearchConfig {
    fn default() -> Self {
        Self {
            fts5_enabled: true,
            index_body_text: false,
            substring_search: false,
        }
    }
}

#[derive(Debug)]
pub enum ConfigError {
    ReadFile {
        path: PathBuf,
        source: std::io::Error,
    },
    ParseToml {
        path: PathBuf,
        source: toml::de::Error,
    },
    UnsupportedConfig {
        path: PathBuf,
        message: String,
    },
    MissingFile {
        path: PathBuf,
    },
    MissingDirectory {
        path: PathBuf,
    },
    MissingHomeDirectory {
        path: PathBuf,
    },
    InvalidTimezone {
        path: PathBuf,
        value: String,
    },
    InvalidTodoKeyword {
        path: PathBuf,
        field: &'static str,
        value: String,
        message: &'static str,
    },
    InvalidJournalRetention {
        path: PathBuf,
        value: i64,
    },
    InvalidExclusionPattern {
        path: PathBuf,
        field: &'static str,
        pattern: String,
        message: String,
    },
}

impl fmt::Display for ConfigError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::ReadFile { path, source } => {
                write!(
                    f,
                    "failed to read config file {}: {}",
                    path.display(),
                    source
                )
            }
            Self::ParseToml { path, source } => {
                write!(
                    f,
                    "failed to parse config file {}: {}",
                    path.display(),
                    source
                )
            }
            Self::UnsupportedConfig { path, message } => {
                write!(f, "unsupported config in {}: {}", path.display(), message)
            }
            Self::MissingFile { path } => {
                write!(f, "configured file does not exist: {}", path.display())
            }
            Self::MissingDirectory { path } => {
                write!(f, "configured directory does not exist: {}", path.display())
            }
            Self::MissingHomeDirectory { path } => write!(
                f,
                "failed to expand config path {}: home directory could not be determined",
                path.display()
            ),
            Self::InvalidTodoKeyword {
                path,
                field,
                value,
                message,
            } => write!(
                f,
                "invalid {field} entry `{value}` in config {}: {message}",
                path.display()
            ),
            Self::InvalidTimezone { path, value } => write!(
                f,
                "invalid query.timezone `{}` in config {}: expected an IANA timezone name such as `UTC` or `Europe/Zurich`",
                value,
                path.display()
            ),
            Self::InvalidJournalRetention { path, value } => write!(
                f,
                "invalid index.journal_retention_generations `{value}` in config {}: expected an integer of at least 1",
                path.display()
            ),
            Self::InvalidExclusionPattern {
                path,
                field,
                pattern,
                message,
            } => write!(
                f,
                "invalid {field} glob `{pattern}` in config {}: {message}",
                path.display()
            ),
        }
    }
}

impl Error for ConfigError {
    fn source(&self) -> Option<&(dyn Error + 'static)> {
        match self {
            Self::ReadFile { source, .. } => Some(source),
            Self::ParseToml { source, .. } => Some(source),
            Self::UnsupportedConfig { .. }
            | Self::MissingFile { .. }
            | Self::MissingDirectory { .. }
            | Self::MissingHomeDirectory { .. }
            | Self::InvalidTimezone { .. }
            | Self::InvalidJournalRetention { .. }
            | Self::InvalidTodoKeyword { .. }
            | Self::InvalidExclusionPattern { .. } => None,
        }
    }
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct RawConfig {
    #[serde(default = "default_db_path")]
    db_path: PathBuf,
    #[serde(default)]
    files: Vec<PathBuf>,
    #[serde(default)]
    dirs: Vec<RawConfiguredDir>,
    #[serde(default)]
    files_exclude: Vec<String>,
    links: Option<RawLinksConfig>,
    todo: Option<RawTodoConfig>,
    search: Option<RawSearchConfig>,
    query: Option<RawQueryConfig>,
    index: Option<RawIndexConfig>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct RawConfiguredDir {
    path: PathBuf,
    #[serde(default)]
    recursive: bool,
    #[serde(default)]
    exclude: Vec<String>,
}

#[derive(Debug, Default, Deserialize)]
#[serde(deny_unknown_fields)]
struct RawLinksConfig {
    plain_protocols: Option<Vec<String>>,
    custom_protocols: Option<Vec<String>>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct RawTodoConfig {
    default_open_keywords: Option<Vec<String>>,
    default_closed_keywords: Option<Vec<String>>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct RawSearchConfig {
    fts5_enabled: Option<bool>,
    index_body_text: Option<bool>,
    substring_search: Option<bool>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct RawQueryConfig {
    timezone: Option<String>,
}

#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct RawIndexConfig {
    journal_retention_generations: Option<i64>,
}

fn default_db_path() -> PathBuf {
    PathBuf::from("org-files-db.sqlite")
}

fn todo_config(path: &Path, todo: RawTodoConfig) -> Result<TodoConfig, ConfigError> {
    let mut seen = BTreeSet::new();
    let default_open_keywords = todo_keyword_list(
        path,
        "todo.default_open_keywords",
        todo.default_open_keywords
            .unwrap_or_else(default_open_keyword_specs),
        &mut seen,
    )?;
    let default_closed_keywords = todo_keyword_list(
        path,
        "todo.default_closed_keywords",
        todo.default_closed_keywords
            .unwrap_or_else(default_closed_keyword_specs),
        &mut seen,
    )?;
    Ok(TodoConfig {
        default_open_keywords,
        default_closed_keywords,
    })
}

fn todo_keyword_list(
    path: &Path,
    field: &'static str,
    specs: Vec<String>,
    seen: &mut BTreeSet<String>,
) -> Result<Vec<TodoKeyword>, ConfigError> {
    specs
        .into_iter()
        .map(|spec| {
            let invalid = |message| ConfigError::InvalidTodoKeyword {
                path: path.to_path_buf(),
                field,
                value: spec.clone(),
                message,
            };
            if !crate::todo_keywords::is_valid_todo_keyword_spec_suffix(spec.trim()) {
                return Err(invalid(
                    "expected `NAME` or `NAME(x)`, optionally with log settings like `NAME(x@/!)`",
                ));
            }
            let keyword = parse_todo_keyword_spec(&spec);
            if keyword.name.is_empty() {
                return Err(invalid("keyword must not be empty"));
            }
            if keyword
                .name
                .chars()
                .any(|c| c.is_whitespace() || matches!(c, '(' | ')' | '|'))
            {
                return Err(invalid(
                    "expected `NAME` or `NAME(x)`; keywords must not contain whitespace, `(`, `)` or `|`",
                ));
            }
            if !seen.insert(keyword.name.clone()) {
                return Err(invalid(
                    "keyword is listed more than once across open and closed keywords",
                ));
            }
            Ok(keyword)
        })
        .collect()
}

fn default_open_keyword_specs() -> Vec<String> {
    vec!["TODO".to_string()]
}

fn default_closed_keyword_specs() -> Vec<String> {
    vec!["DONE".to_string()]
}

fn default_open_keywords() -> Vec<TodoKeyword> {
    default_open_keyword_specs()
        .into_iter()
        .map(|spec| parse_todo_keyword_spec(&spec))
        .collect()
}

fn default_closed_keywords() -> Vec<TodoKeyword> {
    default_closed_keyword_specs()
        .into_iter()
        .map(|spec| parse_todo_keyword_spec(&spec))
        .collect()
}

fn validate_query_timezone(path: &Path, timezone: &str) -> Result<(), ConfigError> {
    Tz::from_str(timezone)
        .map(|_| ())
        .map_err(|_| ConfigError::InvalidTimezone {
            path: path.to_path_buf(),
            value: timezone.to_string(),
        })
}

fn validate_exclusion_patterns(
    config_path: &Path,
    field: &'static str,
    patterns: &[String],
    home_dir: Option<&Path>,
) -> Result<(), ConfigError> {
    for pattern in patterns {
        if pattern.starts_with("~/") {
            expand_home_directory(Path::new(pattern), home_dir)?;
        }
        validate_exclusion_pattern(pattern).map_err(|source| {
            ConfigError::InvalidExclusionPattern {
                path: config_path.to_path_buf(),
                field,
                pattern: pattern.clone(),
                message: source.to_string(),
            }
        })?;
    }
    Ok(())
}

fn reject_legacy_discovery_config(path: &Path, value: &Value) -> Result<(), ConfigError> {
    let Some(table) = value.as_table() else {
        return Ok(());
    };

    if table.contains_key("recursive") {
        return Err(ConfigError::UnsupportedConfig {
            path: path.to_path_buf(),
            message: "top-level `recursive` is no longer supported; configure recursion per `[[dirs]]` entry".to_string(),
        });
    }

    let Some(dirs) = table.get("dirs") else {
        return Ok(());
    };

    let Some(entries) = dirs.as_array() else {
        return Ok(());
    };

    if entries.is_empty() || entries.iter().any(|entry| !entry.is_table()) {
        return Err(ConfigError::UnsupportedConfig {
            path: path.to_path_buf(),
            message: "`dirs` must be configured with `[[dirs]]` entries containing at least `path = \"...\"`".to_string(),
        });
    }

    Ok(())
}

fn effective_plain_link_protocols(
    plain_protocols: Option<Vec<String>>,
    custom_protocols: Option<Vec<String>>,
) -> Vec<String> {
    let defaults_or_explicit = plain_protocols.unwrap_or_else(|| {
        DEFAULT_PLAIN_LINK_PROTOCOLS
            .iter()
            .map(|protocol| (*protocol).to_string())
            .collect()
    });

    deduplicated_protocols(
        defaults_or_explicit
            .into_iter()
            .chain(custom_protocols.unwrap_or_default()),
    )
}

fn deduplicated_protocols(protocols: impl IntoIterator<Item = String>) -> Vec<String> {
    let mut seen = HashSet::new();
    let mut deduplicated = Vec::new();

    for protocol in protocols {
        let normalized = protocol.to_ascii_lowercase();
        if normalized.is_empty() || !seen.insert(normalized.clone()) {
            continue;
        }
        deduplicated.push(normalized);
    }

    deduplicated
}

// Relative paths in the config are resolved relative to the config file location.
// A leading ~ resolves to the current user's home directory before that fallback.
fn resolve_path(
    base_dir: &Path,
    path: PathBuf,
    home_dir: Option<&Path>,
) -> Result<PathBuf, ConfigError> {
    if let Some(expanded) = expand_home_directory(&path, home_dir)? {
        return Ok(absolute_syntactic_path(expanded));
    }

    let resolved = if path.is_absolute() {
        path
    } else {
        base_dir.join(path)
    };

    Ok(absolute_syntactic_path(resolved))
}

fn expand_home_directory(
    path: &Path,
    home_dir: Option<&Path>,
) -> Result<Option<PathBuf>, ConfigError> {
    let mut components = path.components();
    let Some(std::path::Component::Normal(first_component)) = components.next() else {
        return Ok(None);
    };

    if first_component != "~" {
        return Ok(None);
    }

    let home_dir = home_dir.ok_or_else(|| ConfigError::MissingHomeDirectory {
        path: path.to_path_buf(),
    })?;
    let mut resolved = home_dir.to_path_buf();

    for component in components {
        resolved.push(component.as_os_str());
    }

    Ok(Some(resolved))
}

pub(crate) fn normalize_syntactic_path(path: PathBuf) -> PathBuf {
    let mut normalized = PathBuf::new();

    for component in path.components() {
        if matches!(component, Component::CurDir) {
            continue;
        }
        normalized.push(component.as_os_str());
    }

    normalized
}

fn absolute_base_dir(path: &Path) -> PathBuf {
    if path.is_absolute() {
        return normalize_syntactic_path(path.to_path_buf());
    }

    let current_dir = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
    normalize_syntactic_path(current_dir.join(path))
}

pub(crate) fn absolute_syntactic_path(path: PathBuf) -> PathBuf {
    let normalized = normalize_syntactic_path(path);
    if normalized.is_absolute() {
        normalized
    } else {
        let current_dir = std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."));
        normalize_syntactic_path(current_dir.join(normalized))
    }
}

fn current_home_dir() -> Option<PathBuf> {
    std::env::var_os("HOME")
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
}

#[cfg(test)]
mod tests {
    use super::{
        resolve_path, Config, ConfigError, ConfiguredDir, LinkConfig, QueryConfig, RawConfig,
        RawConfiguredDir, RawLinksConfig, RawQueryConfig, RawSearchConfig, RawTodoConfig,
    };
    use crate::parser::{LinkScannerConfig, ParseOptions, TodoKeyword, TodoKeywordConfig};
    use crate::test_support::{write_file, TestDir};
    use std::{
        fs,
        path::{Path, PathBuf},
    };

    #[test]
    fn loads_minimal_config() {
        let test_dir = TestDir::new("minimal");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(config.db_path, test_dir.path().join("db.sqlite"));
        assert!(config.files.is_empty());
        assert!(config.dirs.is_empty());
        assert_eq!(config.query, QueryConfig::default());
    }

    #[test]
    fn rejects_unknown_top_level_config_key() {
        let test_dir = TestDir::new("unknown-top-level-key");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"
filez = []
"#,
        );

        let error = Config::load_from_file(&config_path).expect_err("config should fail");

        match error {
            ConfigError::ParseToml { source, .. } => {
                let message = source.to_string();
                assert!(message.contains("unknown field `filez`"), "{message}");
            }
            other => panic!("unexpected error: {other}"),
        }
    }

    #[test]
    fn rejects_unknown_nested_config_key() {
        let test_dir = TestDir::new("unknown-search-key");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[search]
fts5_enabeld = false
"#,
        );

        let error = Config::load_from_file(&config_path).expect_err("config should fail");

        match error {
            ConfigError::ParseToml { source, .. } => {
                let message = source.to_string();
                assert!(
                    message.contains("unknown field `fts5_enabeld`"),
                    "{message}"
                );
            }
            other => panic!("unexpected error: {other}"),
        }
    }

    #[test]
    fn default_todo_keywords_are_available() {
        let test_dir = TestDir::new("todo-defaults");
        let config_path = test_dir.path().join("config.toml");

        write_file(&config_path, r#"db_path = "db.sqlite""#);

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.todo.default_open_keywords,
            vec![TodoKeyword::new("TODO")]
        );
        assert_eq!(
            config.todo.default_closed_keywords,
            vec![TodoKeyword::new("DONE")]
        );
    }

    #[test]
    fn custom_todo_keywords_can_be_configured() {
        let test_dir = TestDir::new("todo-custom");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[todo]
default_open_keywords = ["PLAN", "BUILD", "REVIEW"]
default_closed_keywords = ["DONE", "CANCEL"]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.todo.default_open_keywords,
            vec![
                TodoKeyword::new("PLAN"),
                TodoKeyword::new("BUILD"),
                TodoKeyword::new("REVIEW"),
            ]
        );
        assert_eq!(
            config.todo.default_closed_keywords,
            vec![TodoKeyword::new("DONE"), TodoKeyword::new("CANCEL")]
        );
    }

    #[test]
    fn fast_selection_keys_are_preserved() {
        let test_dir = TestDir::new("todo-fast-keys");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[todo]
default_open_keywords = ["TODO(t)", "NEXT(n)"]
default_closed_keywords = ["DONE(d)"]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.todo.default_open_keywords,
            vec![
                TodoKeyword::with_fast_key("TODO", 't'),
                TodoKeyword::with_fast_key("NEXT", 'n'),
            ]
        );
        assert_eq!(
            config.todo.default_closed_keywords,
            vec![TodoKeyword::with_fast_key("DONE", 'd')]
        );
    }

    #[test]
    fn fast_selection_keys_trim_outer_whitespace_in_config() {
        let test_dir = TestDir::new("todo-fast-keys-trimmed");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[todo]
default_open_keywords = [" TODO(t) ", " NEXT(n) "]
default_closed_keywords = [" DONE(d) "]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.todo.default_open_keywords,
            vec![
                TodoKeyword::with_fast_key("TODO", 't'),
                TodoKeyword::with_fast_key("NEXT", 'n'),
            ]
        );
        assert_eq!(
            config.todo.default_closed_keywords,
            vec![TodoKeyword::with_fast_key("DONE", 'd')]
        );
    }

    #[test]
    fn resolves_relative_paths_against_config_file_location() {
        let test_dir = TestDir::new("relative-paths");
        let config_dir = test_dir.path().join("nested/config");
        let file_path = config_dir.join("notes.org");
        let dir_path = config_dir.join("notes");
        let config_path = config_dir.join("config.toml");

        write_file(&file_path, "* Note");
        fs::create_dir_all(&dir_path).expect("dir path should be created");
        write_file(
            &config_path,
            r#"
db_path = "../db.sqlite"
files = ["notes.org"]
[[dirs]]
path = "notes"
recursive = true
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(config.db_path, config_dir.join("../db.sqlite"));
        assert_eq!(config.files, vec![file_path]);
        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: dir_path,
                recursive: true,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn resolves_relative_config_paths_to_absolute_locations() {
        let resolved = resolve_path(
            Path::new("nested/config"),
            PathBuf::from("./notes/test.org"),
            None,
        )
        .expect("relative config path should resolve");
        let current_dir = std::env::current_dir().expect("cwd should be available");

        assert_eq!(resolved, current_dir.join("nested/config/notes/test.org"));
        assert!(resolved.is_absolute());
        assert!(!resolved.to_string_lossy().contains("/./"));
    }

    #[test]
    fn normalizes_syntactic_dots_after_resolving_config_relative_paths() {
        let test_dir = TestDir::new("relative-dot-paths");
        let config_dir = test_dir.path().join("nested/config");
        let file_path = config_dir.join("test.org");
        let dir_path = config_dir.join("notes");
        let config_path = config_dir.join("config.toml");

        write_file(&file_path, "* Note");
        fs::create_dir_all(&dir_path).expect("dir path should be created");
        write_file(
            &config_path,
            r#"
db_path = "./org-files-db.sqlite"
files = ["./test.org"]
[[dirs]]
path = "./notes"
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(config.db_path, config_dir.join("org-files-db.sqlite"));
        assert_eq!(config.files, vec![file_path]);
        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: dir_path,
                recursive: false,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn normalizes_syntactic_dots_in_absolute_paths() {
        let test_dir = TestDir::new("absolute-dot-paths");
        let config_path = test_dir.path().join("config.toml");
        let db_path = test_dir.path().join("db/./org-files-db.sqlite");
        let file_path = test_dir.path().join("notes/./test.org");
        let dir_path = test_dir.path().join("dirs/./notes");
        let normalized_file_path = test_dir.path().join("notes/test.org");
        let normalized_dir_path = test_dir.path().join("dirs/notes");
        let config_body = format!(
            r#"
db_path = "{}"
files = ["{}"]
[[dirs]]
path = "{}"
"#,
            db_path.display(),
            file_path.display(),
            dir_path.display()
        );

        write_file(&normalized_file_path, "* Note");
        fs::create_dir_all(&normalized_dir_path).expect("dir path should be created");
        write_file(&config_path, &config_body);

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.db_path,
            test_dir.path().join("db/org-files-db.sqlite")
        );
        assert_eq!(config.files, vec![normalized_file_path]);
        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: normalized_dir_path,
                recursive: false,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn normalizes_syntactic_dots_together_with_tilde_expansion() {
        let test_dir = TestDir::new("tilde-dot-paths");
        let config_path = test_dir.path().join("config.toml");
        let home_dir = test_dir.path().join("home");
        let notes_dir = home_dir.join("notes");
        let file_path = notes_dir.join("test.org");

        fs::create_dir_all(&notes_dir).expect("notes dir should be created");
        write_file(&file_path, "* Note");

        let config = Config::from_raw_with_home_dir(
            &config_path,
            raw_config(
                "~/./org-files-db.sqlite",
                vec!["~/./notes/test.org".to_string()],
                vec!["~/./notes".to_string()],
            ),
            Some(home_dir.as_path()),
        )
        .expect("config should load");

        assert_eq!(config.db_path, home_dir.join("org-files-db.sqlite"));
        assert_eq!(config.files, vec![file_path]);
        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: notes_dir,
                recursive: false,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn loads_missing_file_paths_without_validation() {
        let test_dir = TestDir::new("missing-file");
        let config_path = test_dir.path().join("config.toml");
        let missing_file = test_dir.path().join("missing.org");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"
files = ["missing.org"]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(config.files, vec![missing_file]);
    }

    #[test]
    fn loads_missing_directory_paths_without_validation() {
        let test_dir = TestDir::new("missing-dir");
        let config_path = test_dir.path().join("config.toml");
        let missing_dir = test_dir.path().join("missing-dir");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"
[[dirs]]
path = "missing-dir"
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: missing_dir,
                recursive: false,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn directory_entries_default_to_non_recursive() {
        let test_dir = TestDir::new("dirs-default-recursive");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[[dirs]]
path = "notes"
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: test_dir.path().join("notes"),
                recursive: false,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn rejects_legacy_string_array_dirs_format() {
        let test_dir = TestDir::new("legacy-dirs-format");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"
dirs = ["notes"]
"#,
        );

        let error = Config::load_from_file(&config_path).expect_err("config should fail");

        match error {
            ConfigError::UnsupportedConfig { message, .. } => {
                assert!(message.contains("`[[dirs]]`"));
            }
            other => panic!("unexpected error: {other}"),
        }
    }

    #[test]
    fn rejects_legacy_top_level_recursive_option() {
        let test_dir = TestDir::new("legacy-recursive-option");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"
recursive = true
"#,
        );

        let error = Config::load_from_file(&config_path).expect_err("config should fail");

        match error {
            ConfigError::UnsupportedConfig { message, .. } => {
                assert!(message.contains("top-level `recursive`"));
                assert!(message.contains("`[[dirs]]`"));
            }
            other => panic!("unexpected error: {other}"),
        }
    }

    #[test]
    fn rejects_directory_entry_without_path() {
        let test_dir = TestDir::new("dirs-missing-path");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[[dirs]]
recursive = true
"#,
        );

        let error = Config::load_from_file(&config_path).expect_err("config should fail");

        match error {
            ConfigError::ParseToml { source, .. } => {
                assert!(source.to_string().contains("missing field `path`"));
            }
            other => panic!("unexpected error: {other}"),
        }
    }

    #[test]
    fn loads_fts_and_body_indexing_values() {
        let test_dir = TestDir::new("search-config");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[search]
fts5_enabled = false
index_body_text = true
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert!(!config.search.fts5_enabled);
        assert!(config.search.index_body_text);
    }

    #[test]
    fn journal_retention_defaults_and_loads() {
        let test_dir = TestDir::new("journal-retention");
        let config_path = test_dir.path().join("config.toml");

        write_file(&config_path, "db_path = \"db.sqlite\"\n");
        let config = Config::load_from_file(&config_path).expect("config should load");
        assert_eq!(config.index.journal_retention_generations, 1000);

        write_file(&config_path, "[index]\njournal_retention_generations = 5\n");
        let config = Config::load_from_file(&config_path).expect("config should load");
        assert_eq!(config.index.journal_retention_generations, 5);
    }

    #[test]
    fn journal_retention_rejects_values_below_one() {
        let test_dir = TestDir::new("journal-retention-invalid");
        let config_path = test_dir.path().join("config.toml");

        for value in ["0", "-3"] {
            write_file(
                &config_path,
                &format!("[index]\njournal_retention_generations = {value}\n"),
            );
            match Config::load_from_file(&config_path).expect_err("config should fail") {
                ConfigError::InvalidJournalRetention { value: got, .. } => {
                    assert_eq!(got.to_string(), value);
                }
                other => panic!("unexpected error: {other}"),
            }
        }
    }

    #[test]
    fn journal_retention_rejects_non_integer_and_unknown_keys() {
        let test_dir = TestDir::new("journal-retention-types");
        let config_path = test_dir.path().join("config.toml");

        for body in [
            "[index]\njournal_retention_generations = \"many\"\n",
            "[index]\njournal_retention_generations = 1.5\n",
            "[index]\nunknown = 1\n",
        ] {
            write_file(&config_path, body);
            assert!(matches!(
                Config::load_from_file(&config_path),
                Err(ConfigError::ParseToml { .. })
            ));
        }
    }

    #[test]
    fn loads_query_timezone() {
        let test_dir = TestDir::new("query-timezone");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[query]
timezone = "Europe/Zurich"
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.query,
            QueryConfig {
                timezone: Some("Europe/Zurich".to_string()),
            }
        );
    }

    #[test]
    fn accepts_every_org_todo_keyword_spec_form() {
        let test_dir = TestDir::new("todo-spec-forms");
        let config_path = test_dir.path().join("config.toml");
        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[todo]
default_open_keywords = ["A", "B(b)", "C(c!)", "D(d@)", "E(e/!)", "WAIT(w@/!)", "G(g!/@)", "H(@/!)", "I(!)", "J(/!)"]
default_closed_keywords = ["DONE(d!)"]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");
        let keys: Vec<_> = config
            .todo
            .default_open_keywords
            .iter()
            .map(|k| (k.name.as_str(), k.fast_key))
            .collect();

        assert_eq!(
            keys,
            vec![
                ("A", None),
                ("B", Some('b')),
                ("C", Some('c')),
                ("D", Some('d')),
                ("E", Some('e')),
                ("WAIT", Some('w')),
                ("G", Some('g')),
                ("H", None),
                ("I", None),
                ("J", None),
            ]
        );
        assert_eq!(
            config.todo.default_closed_keywords,
            vec![TodoKeyword::with_fast_key("DONE", 'd')]
        );
    }

    #[test]
    fn rejects_invalid_todo_keyword_specs() {
        let test_dir = TestDir::new("invalid-todo-keywords");
        let config_path = test_dir.path().join("config.toml");
        for (open, closed, field, value) in [
            (
                r#"["TODO", ""]"#,
                r#"["DONE"]"#,
                "todo.default_open_keywords",
                "",
            ),
            (
                r#"["A B"]"#,
                r#"["DONE"]"#,
                "todo.default_open_keywords",
                "A B",
            ),
            (
                r#"["X(xy)"]"#,
                r#"["DONE"]"#,
                "todo.default_open_keywords",
                "X(xy)",
            ),
            (
                r#"["TODO", "TODO(t)"]"#,
                r#"["DONE"]"#,
                "todo.default_open_keywords",
                "TODO(t)",
            ),
            (
                r#"["WAIT("]"#,
                r#"["DONE"]"#,
                "todo.default_open_keywords",
                "WAIT(",
            ),
            (
                r#"["WAIT()"]"#,
                r#"["DONE"]"#,
                "todo.default_open_keywords",
                "WAIT()",
            ),
            (
                r#"["WAIT(w)x"]"#,
                r#"["DONE"]"#,
                "todo.default_open_keywords",
                "WAIT(w)x",
            ),
            (
                r#"["TODO", "WAIT"]"#,
                r#"["TODO"]"#,
                "todo.default_closed_keywords",
                "TODO",
            ),
        ] {
            write_file(
                &config_path,
                &format!(
                    "db_path = \"db.sqlite\"\n\n[todo]\ndefault_open_keywords = {open}\ndefault_closed_keywords = {closed}\n"
                ),
            );

            let error = Config::load_from_file(&config_path).expect_err("config should fail");

            match error {
                ConfigError::InvalidTodoKeyword {
                    field: actual_field,
                    value: actual_value,
                    ..
                } => {
                    assert_eq!(actual_field, field, "{open} / {closed}");
                    assert_eq!(actual_value, value, "{open} / {closed}");
                }
                other => panic!("unexpected error for {open} / {closed}: {other}"),
            }
        }
    }

    #[test]
    fn rejects_invalid_query_timezone() {
        let test_dir = TestDir::new("invalid-query-timezone");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[query]
timezone = "Mars/Olympus"
"#,
        );

        let error = Config::load_from_file(&config_path).expect_err("config should fail");

        match error {
            ConfigError::InvalidTimezone { path, value } => {
                assert_eq!(path, config_path);
                assert_eq!(value, "Mars/Olympus");
            }
            other => panic!("unexpected error: {other}"),
        }
    }

    #[test]
    fn parse_options_carry_configured_todo_keywords() {
        let test_dir = TestDir::new("parse-options");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[todo]
default_open_keywords = ["PLAN(p)", "BUILD(b)"]
default_closed_keywords = ["DONE(d)"]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");
        let options = config.parse_options();

        assert_eq!(
            options,
            ParseOptions {
                todo_keywords: TodoKeywordConfig {
                    open: vec![
                        TodoKeyword::with_fast_key("PLAN", 'p'),
                        TodoKeyword::with_fast_key("BUILD", 'b'),
                    ],
                    closed: vec![TodoKeyword::with_fast_key("DONE", 'd')],
                },
                link_scanner: LinkScannerConfig::default(),
            }
        );
    }

    #[test]
    fn empty_configured_todo_keywords_fall_back_to_org_defaults() {
        let test_dir = TestDir::new("empty-todo-config");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[todo]
default_open_keywords = []
default_closed_keywords = []
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.parse_options(),
            ParseOptions {
                todo_keywords: TodoKeywordConfig {
                    open: vec![TodoKeyword::new("TODO")],
                    closed: vec![TodoKeyword::new("DONE")],
                },
                link_scanner: LinkScannerConfig::default(),
            }
        );
    }

    #[test]
    fn missing_plain_protocols_use_defaults() {
        let config = Config::default();

        assert_eq!(config.links, LinkConfig::default());
        assert_eq!(
            config.parse_options().link_scanner,
            LinkScannerConfig::default()
        );
    }

    #[test]
    fn empty_plain_protocols_disable_defaults_but_keep_custom_protocols() {
        let test_dir = TestDir::new("empty-plain-protocols");
        let config_path = test_dir.path().join("config.toml");

        write_file(
            &config_path,
            r#"
db_path = "db.sqlite"

[links]
plain_protocols = []
custom_protocols = ["JIRA", "jira", "shell"]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");

        assert_eq!(
            config.links.plain_protocols,
            vec!["jira".to_string(), "shell".to_string()]
        );
        assert_eq!(
            config.parse_options().link_scanner.plain_link_protocols,
            vec!["jira".to_string(), "shell".to_string()]
        );
    }

    #[test]
    fn expands_leading_tilde_in_db_path() {
        let test_dir = TestDir::new("tilde-db");
        let config_path = test_dir.path().join("config.toml");
        let home_dir = test_dir.path().join("home");
        fs::create_dir_all(&home_dir).expect("home dir should be created");

        let config = Config::from_raw_with_home_dir(
            &config_path,
            raw_config("~/org-files-db.sqlite", Vec::new(), Vec::new()),
            Some(home_dir.as_path()),
        )
        .expect("config should load");

        assert_eq!(config.db_path, home_dir.join("org-files-db.sqlite"));
    }

    #[test]
    fn expands_leading_tilde_in_files() {
        let test_dir = TestDir::new("tilde-files");
        let config_path = test_dir.path().join("config.toml");
        let home_dir = test_dir.path().join("home");
        let notes_dir = home_dir.join("notes");
        let file_path = notes_dir.join("test.org");

        fs::create_dir_all(&notes_dir).expect("notes dir should be created");
        write_file(&file_path, "* Note");

        let config = Config::from_raw_with_home_dir(
            &config_path,
            raw_config(
                "db.sqlite",
                vec!["~/notes/test.org".to_string()],
                Vec::new(),
            ),
            Some(home_dir.as_path()),
        )
        .expect("config should load");

        assert_eq!(config.files, vec![file_path]);
    }

    #[test]
    fn expands_leading_tilde_in_dirs() {
        let test_dir = TestDir::new("tilde-dirs");
        let config_path = test_dir.path().join("config.toml");
        let home_dir = test_dir.path().join("home");
        let notes_dir = home_dir.join("notes");

        fs::create_dir_all(&notes_dir).expect("notes dir should be created");

        let config = Config::from_raw_with_home_dir(
            &config_path,
            raw_config("db.sqlite", Vec::new(), vec!["~/notes".to_string()]),
            Some(home_dir.as_path()),
        )
        .expect("config should load");

        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: notes_dir,
                recursive: false,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn does_not_expand_non_leading_tilde() {
        let test_dir = TestDir::new("tilde-not-leading");
        let config_dir = test_dir.path().join("nested");
        let config_path = config_dir.join("config.toml");
        let file_path = config_dir.join("notes/~draft.org");
        let dir_path = config_dir.join("notes/~drafts");

        write_file(&file_path, "* Note");
        fs::create_dir_all(&dir_path).expect("dir path should be created");

        let config = Config::from_raw_with_home_dir(
            &config_path,
            raw_config(
                "../db.sqlite",
                vec!["notes/~draft.org".to_string()],
                vec!["notes/~drafts".to_string()],
            ),
            None,
        )
        .expect("config should load");

        assert_eq!(config.db_path, config_dir.join("../db.sqlite"));
        assert_eq!(config.files, vec![file_path]);
        assert_eq!(
            config.dirs,
            vec![ConfiguredDir {
                path: dir_path,
                recursive: false,
                exclude: Vec::new(),
            }]
        );
    }

    #[test]
    fn reports_missing_home_directory_for_leading_tilde() {
        let test_dir = TestDir::new("tilde-missing-home");
        let config_path = test_dir.path().join("config.toml");

        let error = Config::from_raw_with_home_dir(
            &config_path,
            raw_config("~/org-files-db.sqlite", Vec::new(), Vec::new()),
            None,
        )
        .expect_err("config should fail");

        match error {
            ConfigError::MissingHomeDirectory { path } => {
                assert_eq!(path, PathBuf::from("~/org-files-db.sqlite"));
            }
            other => panic!("unexpected error: {other}"),
        }
    }

    #[test]
    fn loads_global_and_directory_exclusion_patterns() {
        let test_dir = TestDir::new("discovery-exclusions");
        let config_path = test_dir.path().join("config.toml");
        write_file(
            &config_path,
            r#"
files_exclude = ["secret.org", "**/*.private.org"]

[[dirs]]
path = "notes"
recursive = true
exclude = ["archive/**"]
"#,
        );

        let config = Config::load_from_file(&config_path).expect("config should load");
        assert_eq!(
            config.discovery.files_exclude,
            vec!["secret.org", "**/*.private.org"]
        );
        assert_eq!(config.dirs[0].exclude, vec!["archive/**"]);
        assert_eq!(config.discovery.config_dir, test_dir.path());
    }

    #[test]
    fn stores_the_injected_home_directory_for_home_relative_exclusions() {
        let test_dir = TestDir::new("stable-exclusion-home");
        let config_path = test_dir.path().join("config.toml");
        let home_dir = test_dir.path().join("injected-home");
        let mut raw = raw_config("db.sqlite", Vec::new(), Vec::new());
        raw.files_exclude = vec!["~/private.org".to_string()];

        let config = Config::from_raw_with_home_dir(&config_path, raw, Some(&home_dir))
            .expect("config should load with injected home");
        assert_eq!(config.discovery.home_dir, Some(home_dir));
    }

    #[test]
    fn rejects_invalid_exclusion_globs_with_field_context() {
        let test_dir = TestDir::new("invalid-discovery-exclusion");
        let config_path = test_dir.path().join("config.toml");
        write_file(&config_path, "files_exclude = [\"[\"]\n");

        assert!(matches!(
            Config::load_from_file(&config_path),
            Err(ConfigError::InvalidExclusionPattern {
                field: "files_exclude",
                ..
            })
        ));
    }

    #[test]
    fn rejects_exclusion_globs_that_only_fail_after_normalization() {
        // `notes\/` is a valid raw glob, but the matcher trims the directory
        // marker and would then compile a dangling escape.
        let cases = [
            ("files_exclude = ['notes\\/']\n", "files_exclude"),
            (
                "[[dirs]]\npath = \"notes\"\nexclude = ['notes\\/**']\n",
                "dirs.exclude",
            ),
        ];
        for (index, (body, label)) in cases.iter().enumerate() {
            let test_dir = TestDir::new(&format!("normalized-exclusion-{index}"));
            let config_path = test_dir.path().join("config.toml");
            write_file(&config_path, body);

            assert!(
                matches!(
                    Config::load_from_file(&config_path),
                    Err(ConfigError::InvalidExclusionPattern { field, .. }) if field == *label
                ),
                "{body}"
            );
        }
    }

    fn raw_config(db_path: &str, files: Vec<String>, dirs: Vec<String>) -> RawConfig {
        RawConfig {
            db_path: PathBuf::from(db_path),
            files: files.into_iter().map(PathBuf::from).collect(),
            dirs: dirs
                .into_iter()
                .map(|path| RawConfiguredDir {
                    path: PathBuf::from(path),
                    recursive: false,
                    exclude: Vec::new(),
                })
                .collect(),
            links: Some(RawLinksConfig::default()),
            todo: Some(RawTodoConfig {
                default_open_keywords: None,
                default_closed_keywords: None,
            }),
            search: Some(RawSearchConfig {
                fts5_enabled: None,
                index_body_text: None,
                substring_search: None,
            }),
            query: Some(RawQueryConfig { timezone: None }),
            index: None,
            files_exclude: Vec::new(),
        }
    }
}
