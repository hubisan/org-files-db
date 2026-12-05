use super::*;
use rusqlite::Transaction;

/// How the shared source write builds the heading full-text indexes.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum FtsBuild {
    Disabled,
    Enabled { substring: bool },
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct SourceWriteOptions {
    pub(crate) index_body_text: bool,
    pub(crate) fts: FtsBuild,
}

/// A discovered Org file that could not be read or parsed.
pub(in crate::indexer) struct SourceFailure {
    pub(in crate::indexer) path: PathBuf,
    pub(in crate::indexer) error: IndexerError,
}

impl SourceFailure {
    pub(in crate::indexer) fn skip_diagnostic(&self) -> IndexDiagnostic {
        IndexDiagnostic {
            severity: DiagnosticSeverity::Warning,
            message: format!("skipped: {}", skip_cause(&self.error)),
            file_path: Some(self.path.clone()),
            line_number: None,
            byte_range: None,
        }
    }
}

impl<P: OrgParserCore> Indexer<P> {
    /// Reads and parses each discovered Org file; per-file errors are returned, not raised.
    pub(in crate::indexer) fn prepare_org_files(
        &self,
        files: Vec<DiscoveredOrgFile>,
        config: &Config,
    ) -> (Vec<PreparedFile>, Vec<SourceFailure>) {
        let mut prepared = Vec::with_capacity(files.len());
        let mut failures = Vec::new();
        for discovered in files {
            let path = discovered.path.clone();
            match self.prepare_discovered_file(discovered, config) {
                Ok(file) => prepared.push(file),
                Err(error) => failures.push(SourceFailure { path, error }),
            }
        }
        (prepared, failures)
    }
}

/// Reads metadata for discovered filesystem entries; entries that vanished are dropped.
pub(in crate::indexer) fn read_filesystem_entries(
    entries: BTreeMap<PathBuf, DiscoveredFilesystemEntry>,
) -> Result<Vec<FilesystemEntry>, IndexerError> {
    let mut filesystem_entries = Vec::with_capacity(entries.len());
    for (path, discovered) in entries {
        if let Some(entry) = FilesystemEntry::read(&path, discovered)? {
            filesystem_entries.push(entry);
        }
    }
    Ok(filesystem_entries)
}

/// Writes into an empty or just-cleared index inside the caller's transaction.
///
/// `diagnostics` seeds the report, so they precede the per-file diagnostics.
pub(in crate::indexer) fn write_prepared_sources(
    tx: &Transaction<'_>,
    files: Vec<PreparedFile>,
    filesystem_entries: Vec<FilesystemEntry>,
    diagnostics: Vec<IndexDiagnostic>,
    options: SourceWriteOptions,
) -> Result<RebuildReport, IndexerError> {
    {
        let mut statement = FilesystemEntry::prepare_upsert(tx)?;
        for entry in filesystem_entries {
            entry.upsert(&mut statement)?;
        }
    }
    DbWriter::set_metadata_flag(
        tx,
        DB_METADATA_BODY_TEXT_AVAILABLE_KEY,
        options.index_body_text,
    )
    .map_err(IndexerError::Write)?;

    let mut report = RebuildReport {
        diagnostics,
        ..RebuildReport::default()
    };
    for pending_file in files {
        debug_assert_eq!(
            pending_file.file_record.identity.as_deref(),
            Some(pending_file.identity.as_bytes())
        );
        let file_record = file_record_for_write(&pending_file.file_record, &pending_file.path)?;
        let file_id = DbWriter::upsert_file(tx, &file_record).map_err(IndexerError::Write)?;
        let heading_count = index_document(
            tx,
            file_id,
            &pending_file.document,
            &pending_file.todo_keywords,
            options.index_body_text,
        )
        .map_err(IndexerError::Write)?;
        let indexed_file = IndexedFile {
            path: pending_file.path.clone(),
            file_id,
            heading_count,
        };

        report
            .diagnostics
            .extend(pending_file.diagnostics.iter().cloned());
        report.diagnostics.extend(
            pending_file
                .document
                .diagnostics
                .iter()
                .cloned()
                .map(IndexDiagnostic::from),
        );
        report.indexed_files.push(indexed_file);
    }

    match options.fts {
        FtsBuild::Enabled { substring } => {
            DbWriter::rebuild_heading_fts(tx, options.index_body_text)
                .map_err(IndexerError::Write)?;
            DbWriter::rebuild_heading_trigram_fts(tx, substring).map_err(IndexerError::Write)?;
            persist_search_trust_metadata(tx, true, options.index_body_text, substring)
                .map_err(IndexerError::Write)?;
        }
        FtsBuild::Disabled => {
            DbWriter::rebuild_heading_trigram_fts(tx, false).map_err(IndexerError::Write)?;
            persist_search_trust_metadata(tx, false, false, false).map_err(IndexerError::Write)?;
        }
    }

    Ok(report)
}
