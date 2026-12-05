//! Short-lived in-memory indexes over sources named on the command line.
//!
//! An ad-hoc index reuses discovery, file preparation and the shared source
//! write, but skips the persistent lifecycle: no link resolution, no
//! source-root evidence, no empty-source protection, no generation journal and
//! no internal-path exclusions.

use super::*;
use crate::{
    config::{absolute_syntactic_path, DiscoveryConfig, IndexConfig, SearchConfig},
    db::open_in_memory_database_with_schema,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AdHocSourceKind {
    /// A regular file whose supplied path ends in `.org` (ASCII case-insensitive).
    OrgFile,
    /// Any other regular file; it yields no Org rows.
    OtherFile,
    Directory,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct AdHocSource {
    /// The absolute logical path as supplied, resolved lexically.
    pub(crate) supplied: PathBuf,
    pub(crate) canonical: PathBuf,
    pub(crate) kind: AdHocSourceKind,
}

/// Checked sources in command-line order.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct AdHocSources {
    pub(crate) sources: Vec<AdHocSource>,
    pub(crate) recursive: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AdHocSourceErrorKind {
    /// The source cannot be found, accessed or read.
    Io,
    /// The source content is not valid UTF-8 or cannot be parsed.
    Invalid,
}

/// A named source that cannot be delivered.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct AdHocSourceError {
    pub(crate) path: PathBuf,
    pub(crate) kind: AdHocSourceErrorKind,
    pub(crate) cause: String,
}

impl AdHocSourceError {
    fn io(path: &Path, cause: impl Into<String>) -> Self {
        Self {
            path: path.to_path_buf(),
            kind: AdHocSourceErrorKind::Io,
            cause: cause.into(),
        }
    }
}

impl fmt::Display for AdHocSourceError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}: {}", self.path.display(), self.cause)
    }
}

impl Error for AdHocSourceError {}

#[derive(Debug, Clone, Copy)]
pub(crate) struct AdHocIndexOptions {
    pub(crate) fts: FtsBuild,
    /// Read and parse Org files. `false` builds only filesystem metadata: no
    /// file content is read, so explicit `.org` sources cannot fail and no
    /// file skip warning is written. Skipped directory entries still warn,
    /// because the listing is incomplete.
    pub(crate) org_content: bool,
}

#[derive(Debug)]
pub(crate) struct AdHocIndex {
    pub(crate) connection: Connection,
    pub(crate) report: RebuildReport,
}

#[derive(Debug)]
pub(crate) enum AdHocIndexError {
    Source(AdHocSourceError),
    Index(IndexerError),
}

impl From<IndexerError> for AdHocIndexError {
    fn from(error: IndexerError) -> Self {
        Self::Index(error)
    }
}

/// Checks each source in command-line order without reading file content.
///
/// Relative paths resolve against `cwd`. The first source that is missing,
/// inaccessible or neither a regular file nor a directory is reported.
pub(crate) fn resolve_ad_hoc_sources(
    cwd: &Path,
    raw: &[PathBuf],
    recursive: bool,
) -> Result<AdHocSources, AdHocSourceError> {
    let mut sources = Vec::with_capacity(raw.len());
    for raw_path in raw {
        let supplied = absolute_syntactic_path(cwd.join(raw_path));
        let metadata = fs::metadata(&supplied)
            .map_err(|error| AdHocSourceError::io(&supplied, error.to_string()))?;
        let kind = if metadata.is_dir() {
            fs::read_dir(&supplied)
                .map_err(|error| AdHocSourceError::io(&supplied, error.to_string()))?;
            AdHocSourceKind::Directory
        } else if metadata.is_file() {
            if is_org_source_path(&supplied) {
                AdHocSourceKind::OrgFile
            } else {
                AdHocSourceKind::OtherFile
            }
        } else {
            return Err(AdHocSourceError::io(
                &supplied,
                "not a regular file or directory",
            ));
        };
        let canonical = fs::canonicalize(&supplied)
            .map_err(|error| AdHocSourceError::io(&supplied, error.to_string()))?;
        sources.push(AdHocSource {
            supplied,
            canonical,
            kind,
        });
    }
    Ok(AdHocSources { sources, recursive })
}

/// Builds the configuration of an ad-hoc run: only the given sources, with
/// parser and query settings taken from `base`.
pub(crate) fn ad_hoc_config(base: &Config, sources: &AdHocSources, cwd: &Path) -> Config {
    let files = sources
        .sources
        .iter()
        .filter(|source| source.kind == AdHocSourceKind::OrgFile)
        .map(|source| source.supplied.clone())
        .collect();
    let dirs = sources
        .sources
        .iter()
        .filter(|source| source.kind == AdHocSourceKind::Directory)
        .map(|source| crate::config::ConfiguredDir {
            path: source.supplied.clone(),
            recursive: sources.recursive,
            exclude: Vec::new(),
        })
        .collect();
    Config {
        // A placeholder: internal paths are included, so it is never read.
        db_path: Config::default().db_path,
        files,
        dirs,
        discovery: DiscoveryConfig {
            files_exclude: Vec::new(),
            config_dir: cwd.to_path_buf(),
            home_dir: None,
        },
        links: base.links.clone(),
        todo: base.todo.clone(),
        search: SearchConfig {
            fts5_enabled: false,
            index_body_text: true,
            substring_search: false,
        },
        query: base.query.clone(),
        index: IndexConfig::default(),
    }
}

impl<P: OrgParserCore> Indexer<P> {
    /// Reads and parses discovered Org files; an explicit `.org` source that fails is fatal.
    fn prepare_ad_hoc_org_files(
        &self,
        files: Vec<DiscoveredOrgFile>,
        config: &Config,
        sources: &AdHocSources,
    ) -> Result<(Vec<PreparedFile>, Vec<IndexDiagnostic>), AdHocIndexError> {
        let (files, failures) = self.prepare_org_files(files, config);
        let mut fatal: Option<(usize, AdHocSourceError)> = None;
        let mut diagnostics = Vec::new();
        for failure in &failures {
            let explicit = sources.sources.iter().position(|source| {
                source.kind == AdHocSourceKind::OrgFile && source.canonical == failure.path
            });
            match explicit {
                Some(index) if fatal.as_ref().is_none_or(|(first, _)| index < *first) => {
                    let source = &sources.sources[index];
                    fatal = Some((
                        index,
                        explicit_source_error(&source.supplied, &failure.error),
                    ));
                }
                Some(_) => {}
                None => diagnostics.push(failure.skip_diagnostic()),
            }
        }
        if let Some((_, error)) = fatal {
            return Err(AdHocIndexError::Source(error));
        }
        Ok((files, diagnostics))
    }

    /// Indexes `config`'s sources into a new in-memory database.
    ///
    /// With `org_content`, an explicit `.org` source that cannot be read or
    /// parsed fails the build; the first one in command-line order is
    /// reported. Every other failed file is skipped with the `rebuild`
    /// warning. Without it, no Org file is read.
    ///
    /// An entry below a directory source that cannot be read or stat'ed is
    /// skipped with the same warning, with or without `org_content`.
    pub(crate) fn build_ad_hoc_index(
        &self,
        config: &Config,
        sources: &AdHocSources,
        options: AdHocIndexOptions,
    ) -> Result<AdHocIndex, AdHocIndexError> {
        let discovery = discover_sources(
            config,
            DiscoveryOptions {
                internal_paths: InternalPathPolicy::Include,
                unreadable_entries: UnreadableEntryPolicy::Skip,
            },
        )?;
        if let Some(missing) = sources
            .sources
            .iter()
            .find(|source| discovery.missing_explicit_files.contains(&source.supplied))
        {
            return Err(AdHocIndexError::Source(AdHocSourceError::io(
                &missing.supplied,
                io::Error::from(io::ErrorKind::NotFound).to_string(),
            )));
        }

        let mut diagnostics = discovery
            .skipped_entries
            .into_iter()
            .map(|(path, source)| skip_entry_diagnostic(path, source))
            .collect::<Vec<_>>();
        let (files, file_diagnostics) = if options.org_content {
            self.prepare_ad_hoc_org_files(discovery.files, config, sources)?
        } else {
            (Vec::new(), Vec::new())
        };

        let mut entries = discovery.filesystem_entries;
        add_explicit_file_entries(&mut entries, sources);
        let filesystem_entries =
            read_ad_hoc_filesystem_entries(entries, sources, &mut diagnostics)?;
        diagnostics.extend(file_diagnostics);
        let schema = SchemaDefinition::new(
            CURRENT_SCHEMA_VERSION,
            matches!(options.fts, FtsBuild::Enabled { .. }),
        );
        let mut connection =
            open_in_memory_database_with_schema(&schema).map_err(IndexerError::Database)?;
        let tx = connection
            .transaction()
            .map_err(|source| IndexerError::Write(DbWriteError::Transaction { source }))?;
        let report = write_prepared_sources(
            &tx,
            files,
            filesystem_entries,
            diagnostics,
            SourceWriteOptions {
                index_body_text: true,
                fts: options.fts,
            },
        )?;
        tx.commit()
            .map_err(|source| IndexerError::Write(DbWriteError::Transaction { source }))?;
        Ok(AdHocIndex { connection, report })
    }
}

fn skip_entry_diagnostic(path: PathBuf, source: io::Error) -> IndexDiagnostic {
    SourceFailure {
        path: path.clone(),
        error: IndexerError::Discover { path, source },
    }
    .skip_diagnostic()
}

/// Reads the metadata of each entry like `read_filesystem_entries`, but skips a
/// discovered entry that cannot be stat'ed with a warning. Named sources must be
/// delivered, so their failure stays fatal.
fn read_ad_hoc_filesystem_entries(
    entries: BTreeMap<PathBuf, DiscoveredFilesystemEntry>,
    sources: &AdHocSources,
    diagnostics: &mut Vec<IndexDiagnostic>,
) -> Result<Vec<FilesystemEntry>, IndexerError> {
    let mut filesystem_entries = Vec::with_capacity(entries.len());
    for (path, discovered) in entries {
        match FilesystemEntry::read(&path, discovered) {
            Ok(entry) => filesystem_entries.extend(entry),
            Err(IndexerError::Discover { path, source })
                if !sources.sources.iter().any(|named| named.canonical == path) =>
            {
                diagnostics.push(skip_entry_diagnostic(path, source));
            }
            Err(error) => return Err(error),
        }
    }
    Ok(filesystem_entries)
}

fn explicit_source_error(path: &Path, error: &IndexerError) -> AdHocSourceError {
    let kind = match error {
        IndexerError::ReadFile { source, .. } if source.kind() == io::ErrorKind::InvalidData => {
            AdHocSourceErrorKind::Invalid
        }
        IndexerError::Parse { .. } => AdHocSourceErrorKind::Invalid,
        _ => AdHocSourceErrorKind::Io,
    };
    AdHocSourceError {
        path: path.to_path_buf(),
        kind,
        cause: skip_cause(error),
    }
}

/// Adds every explicit file as a visible `fs-files` entry, whatever its extension.
/// Explicit files are visible like configured roots; their parents get no entry.
/// The key is the canonical path, so a symlink is listed as its target and a file
/// reached twice yields one row.
fn add_explicit_file_entries(
    entries: &mut BTreeMap<PathBuf, DiscoveredFilesystemEntry>,
    sources: &AdHocSources,
) {
    for source in &sources.sources {
        if matches!(
            source.kind,
            AdHocSourceKind::OrgFile | AdHocSourceKind::OtherFile
        ) {
            entries
                .entry(source.canonical.clone())
                .and_modify(|entry| entry.visible = true)
                .or_insert(DiscoveredFilesystemEntry {
                    kind: FilesystemKind::File,
                    visible: true,
                });
        }
    }
}
