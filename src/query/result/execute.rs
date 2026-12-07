use super::*;

pub fn execute_and_shape_query(
    connection: &Connection,
    query: &ValidatedQuery,
    options: &QueryExecutionOptions,
) -> Result<QueryResponse, QueryShapeError> {
    validate_filesystem_query_options(
        query.target,
        options.output_mode,
        !options.includes.is_empty(),
    )?;
    let owns_snapshot = connection.is_autocommit();
    if owns_snapshot {
        connection
            .execute_batch("BEGIN DEFERRED TRANSACTION")
            .map_err(|source| QueryShapeError::database("query_snapshot.begin", source))?;
    }

    let result = execute_and_shape_query_in_snapshot(connection, query, options);
    if !owns_snapshot {
        return result;
    }

    match result {
        Ok(response) => {
            connection
                .execute_batch("COMMIT")
                .map_err(|source| QueryShapeError::database("query_snapshot.commit", source))?;
            Ok(response)
        }
        Err(error) => {
            let _ = connection.execute_batch("ROLLBACK");
            Err(error)
        }
    }
}

pub(in crate::query::result) fn execute_and_shape_query_in_snapshot(
    connection: &Connection,
    query: &ValidatedQuery,
    options: &QueryExecutionOptions,
) -> Result<QueryResponse, QueryShapeError> {
    let executed = execute_sqlite_query_with_relation(connection, query, options)?;
    let crate::query::sqlite::ExecutedSqliteQuery {
        rows,
        relation,
        temporary_relation,
    } = executed;
    let shaped = shape_query_results_internal(connection, rows, options, Some(&relation));
    let cleanup = match temporary_relation {
        Some(temporary_relation) => {
            cleanup_temporary_matched_relation(connection, temporary_relation)
        }
        None => Ok(()),
    };

    match (shaped, cleanup) {
        (Err(error), _) => Err(error),
        (Ok(_), Err(error)) => Err(error.into()),
        (Ok(response), Ok(())) => Ok(response),
    }
}

pub fn shape_query_results(
    connection: &Connection,
    rows: QueryRows,
    options: &QueryExecutionOptions,
) -> Result<QueryResponse, QueryShapeError> {
    shape_query_results_internal(connection, rows, options, None)
}

pub(in crate::query::result) fn shape_query_results_internal(
    connection: &Connection,
    rows: QueryRows,
    options: &QueryExecutionOptions,
    relation: Option<&MatchedSqlRelation>,
) -> Result<QueryResponse, QueryShapeError> {
    let rows = match rows {
        QueryRows::Filesystem(target, rows) => {
            validate_filesystem_query_options(
                target,
                options.output_mode,
                !options.includes.is_empty(),
            )?;
            let kind = match target {
                QueryTarget::FsFiles => QueryResultKind::FsFile,
                QueryTarget::FsDirs => QueryResultKind::FsDir,
                _ => unreachable!("filesystem result has a filesystem target"),
            };
            return Ok(QueryResponse {
                target,
                output: QueryOutputMode::Flat,
                includes: Vec::new(),
                results: rows
                    .into_iter()
                    .map(|entry| QueryResultNode::Filesystem(FilesystemResultNode { kind, entry }))
                    .collect(),
            });
        }
        rows => rows,
    };
    let includes = normalized_includes(&options.includes);
    if options.output_mode == QueryOutputMode::Flat
        && supports_direct_flat_shaping(&rows, &includes, relation.is_some())
    {
        return shape_direct_flat_results(connection, rows, includes, relation);
    }

    let context = EnrichmentContext::load(connection, &rows, &includes, options.output_mode)?;
    let results = match (&rows, options.output_mode) {
        (QueryRows::Headings(rows), QueryOutputMode::Flat) => rows
            .iter()
            .map(|row| match row {
                HeadingQueryMatch::File(row) => context
                    .shape_file_node(row.id, ResultDomain::Headings, true, &includes, false)
                    .map(QueryResultNode::File),
                HeadingQueryMatch::Heading(row) => context
                    .shape_heading_node(row.id, true, &includes, false)
                    .map(QueryResultNode::Heading),
            })
            .collect::<Result<Vec<_>, QueryShapeError>>()?,
        (QueryRows::Headings(rows), QueryOutputMode::Outline) => {
            context.shape_heading_outline(rows, &includes)?
        }
        (QueryRows::Links(rows), QueryOutputMode::Flat) => rows
            .iter()
            .map(|row| {
                context
                    .shape_link_node(row, &includes)
                    .map(|node| QueryResultNode::Link(Box::new(node)))
            })
            .collect::<Result<Vec<_>, QueryShapeError>>()?,
        (QueryRows::Links(rows), QueryOutputMode::Outline) => {
            context.shape_link_outline(rows, &includes)?
        }
        (QueryRows::Files(rows), QueryOutputMode::Flat) => rows
            .iter()
            .map(|row| {
                context
                    .shape_file_node(row.id, ResultDomain::Files, true, &includes, false)
                    .map(QueryResultNode::File)
            })
            .collect::<Result<Vec<_>, QueryShapeError>>()?,
        (QueryRows::Files(rows), QueryOutputMode::Outline) => rows
            .iter()
            .map(|row| {
                context
                    .shape_file_node(row.id, ResultDomain::Files, true, &includes, true)
                    .map(QueryResultNode::File)
            })
            .collect::<Result<Vec<_>, QueryShapeError>>()?,
        (QueryRows::Filesystem(..), _) => unreachable!("filesystem results need no Org shaping"),
    };

    Ok(QueryResponse {
        target: match rows {
            QueryRows::Headings(_) => QueryTarget::Headings,
            QueryRows::Links(_) => QueryTarget::Links,
            QueryRows::Files(_) => QueryTarget::Files,
            QueryRows::Filesystem(..) => unreachable!("filesystem results need no Org shaping"),
        },
        output: options.output_mode,
        includes,
        results,
    })
}

pub(crate) fn validate_filesystem_query_options(
    target: QueryTarget,
    output: QueryOutputMode,
    has_includes: bool,
) -> Result<(), QueryShapeError> {
    if !target.is_filesystem() {
        return Ok(());
    }
    let message = match (output, has_includes) {
        (QueryOutputMode::Outline, _) => "supports only flat output",
        (_, true) => "does not support includes",
        _ => return Ok(()),
    };
    Err(QueryShapeError {
        kind: QueryShapeErrorKind::InvalidOptions,
        message: format!("{} {message}", target.as_str()),
        source: None,
    })
}

pub(in crate::query::result) fn supports_direct_flat_shaping(
    rows: &QueryRows,
    includes: &[QueryInclude],
    has_relation: bool,
) -> bool {
    let supports_path = has_relation && !matches!(rows, QueryRows::Links(_));
    includes.iter().all(|include| {
        matches!(
            include,
            QueryInclude::Properties | QueryInclude::EffectiveProperties | QueryInclude::Keywords
        ) || (supports_path && *include == QueryInclude::Path)
    })
}

pub(in crate::query::result) fn shape_direct_flat_results(
    connection: &Connection,
    rows: QueryRows,
    includes: Vec<QueryInclude>,
    relation: Option<&MatchedSqlRelation>,
) -> Result<QueryResponse, QueryShapeError> {
    let mut metadata = FlatMetadataContext::load(connection, &rows, &includes, relation)?;
    let target = match &rows {
        QueryRows::Headings(_) => QueryTarget::Headings,
        QueryRows::Links(_) => QueryTarget::Links,
        QueryRows::Files(_) => QueryTarget::Files,
        QueryRows::Filesystem(..) => unreachable!("filesystem results need no Org shaping"),
    };
    let results = match rows {
        QueryRows::Headings(rows) => rows
            .into_iter()
            .map(|row| match row {
                HeadingQueryMatch::File(row) => metadata
                    .shape_file_row(row, ResultDomain::Headings, &includes)
                    .map(QueryResultNode::File),
                HeadingQueryMatch::Heading(row) => metadata
                    .shape_heading_row(row, &includes)
                    .map(QueryResultNode::Heading),
            })
            .collect::<Result<Vec<_>, QueryShapeError>>()?,
        QueryRows::Links(rows) => rows
            .into_iter()
            .map(|row| QueryResultNode::Link(Box::new(metadata.shape_link_row(row))))
            .collect(),
        QueryRows::Files(rows) => rows
            .into_iter()
            .map(|row| {
                metadata
                    .shape_file_row(row, ResultDomain::Files, &includes)
                    .map(QueryResultNode::File)
            })
            .collect::<Result<Vec<_>, QueryShapeError>>()?,
        QueryRows::Filesystem(..) => unreachable!("filesystem results need no Org shaping"),
    };

    Ok(QueryResponse {
        target,
        output: QueryOutputMode::Flat,
        includes,
        results,
    })
}

pub fn shape_matched_heading_nodes(
    connection: &Connection,
    heading_ids: &[i64],
) -> Result<Vec<HeadingResultNode>, QueryShapeError> {
    if heading_ids.is_empty() {
        return Ok(Vec::new());
    }

    let heading_id_set = heading_ids.iter().copied().collect::<BTreeSet<_>>();
    let headings = load_headings(connection, "headings.id", &heading_id_set, true)?;
    let file_ids = headings
        .values()
        .map(|heading| heading.file_id)
        .collect::<BTreeSet<_>>();
    let context = EnrichmentContext {
        files: load_files(connection, &file_ids)?,
        headings,
        properties: HashMap::new(),
        effective_properties: HashMap::new(),
        keywords: HashMap::new(),
        links_by_file: HashMap::new(),
        links_by_heading: HashMap::new(),
        backlinks_by_file: HashMap::new(),
        backlinks_by_heading: HashMap::new(),
    };

    heading_ids
        .iter()
        .map(|heading_id| context.shape_heading_node(*heading_id, true, &[], false))
        .collect()
}

pub(in crate::query::result) fn normalized_includes(
    includes: &[QueryInclude],
) -> Vec<QueryInclude> {
    includes
        .iter()
        .copied()
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect()
}
