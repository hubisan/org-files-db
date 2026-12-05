use std::{collections::HashSet, fmt};

use serde::Serialize;

use super::ast::{
    Expr, PredicateArg, PredicateCall, QueryAst, QueryOption, QueryTarget, QueryValue,
};
use super::priority::normalize_priority_value;

/// Only the validator constructs this; the compiler relies on its invariants.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ValidatedQuery {
    pub(crate) target: QueryTarget,
    pub(crate) predicate: Option<ValidatedExpr>,
}

impl ValidatedQuery {
    pub fn target(&self) -> QueryTarget {
        self.target
    }

    pub fn predicate(&self) -> Option<&ValidatedExpr> {
        self.predicate.as_ref()
    }

    /// The first predicate, at any depth, whose result depends on link
    /// resolution.
    pub fn link_resolution_predicate(&self) -> Option<&str> {
        self.predicate
            .as_ref()
            .and_then(ValidatedExpr::link_resolution_predicate)
    }
}

/// Predicates that read link resolution results.
const LINK_RESOLUTION_PREDICATES: [&str; 4] = ["status", "target", "links-to", "linked-from"];

impl ValidatedExpr {
    fn link_resolution_predicate(&self) -> Option<&str> {
        match self {
            Self::And(exprs) | Self::Or(exprs) => {
                exprs.iter().find_map(Self::link_resolution_predicate)
            }
            Self::Not(expr) => expr.link_resolution_predicate(),
            Self::Predicate(predicate) => {
                if LINK_RESOLUTION_PREDICATES.contains(&predicate.name.as_str()) {
                    return Some(&predicate.name);
                }
                predicate.args.iter().find_map(|arg| match arg {
                    ValidatedArg::NestedQuery(query) => query.link_resolution_predicate(),
                    ValidatedArg::Scalar(_) => None,
                })
            }
        }
    }
}

/// Only the validator constructs this; the compiler relies on its invariants.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub enum ValidatedExpr {
    And(Vec<ValidatedExpr>),
    Or(Vec<ValidatedExpr>),
    Not(Box<ValidatedExpr>),
    Predicate(ValidatedPredicate),
}

/// Only the validator constructs this; the compiler relies on its invariants.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ValidatedPredicate {
    pub(crate) target: QueryTarget,
    pub(crate) name: String,
    pub(crate) args: Vec<ValidatedArg>,
    pub(crate) options: Vec<ValidatedOption>,
}

impl ValidatedPredicate {
    pub fn name(&self) -> &str {
        &self.name
    }

    pub fn args(&self) -> &[ValidatedArg] {
        &self.args
    }

    pub fn options(&self) -> &[ValidatedOption] {
        &self.options
    }
}

/// Only the validator constructs this; the compiler relies on its invariants.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub enum ValidatedArg {
    Scalar(QueryValue),
    NestedQuery(Box<ValidatedQuery>),
}

/// Only the validator constructs this; the compiler relies on its invariants.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct ValidatedOption {
    pub(crate) name: String,
    pub(crate) value: QueryValue,
}

impl ValidatedOption {
    pub fn name(&self) -> &str {
        &self.name
    }

    pub fn value(&self) -> &QueryValue {
        &self.value
    }
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct QueryValidationOptions {
    pub body_text_available: bool,
    pub regexp_matching_supported: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum QueryValidationErrorKind {
    UnsupportedOperator,
    InvalidTarget,
    WrongArity,
    InvalidOption,
    InvalidOptionCombination,
    InvalidValue,
    UnsupportedBackendFeature,
    UnavailableIndexedData,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct QueryValidationError {
    pub kind: QueryValidationErrorKind,
    pub target: QueryTarget,
    pub predicate: String,
    pub message: String,
}

impl QueryValidationError {
    fn new(
        kind: QueryValidationErrorKind,
        target: QueryTarget,
        predicate: impl Into<String>,
        message: impl Into<String>,
    ) -> Self {
        Self {
            kind,
            target,
            predicate: predicate.into(),
            message: message.into(),
        }
    }
}

impl fmt::Display for QueryValidationError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{} (target {}, predicate {})",
            self.message,
            self.target.as_str(),
            self.predicate
        )
    }
}

impl std::error::Error for QueryValidationError {}

pub fn validate_query(
    ast: QueryAst,
    options: &QueryValidationOptions,
) -> Result<ValidatedQuery, QueryValidationError> {
    Ok(ValidatedQuery {
        target: ast.target,
        predicate: match ast.predicate {
            Some(predicate) => Some(validate_expr(predicate, ast.target, options)?),
            None => None,
        },
    })
}

fn validate_expr(
    expr: Expr,
    target: QueryTarget,
    options: &QueryValidationOptions,
) -> Result<ValidatedExpr, QueryValidationError> {
    match expr {
        Expr::And(children) => Ok(ValidatedExpr::And(
            children
                .into_iter()
                .map(|child| validate_expr(child, target, options))
                .collect::<Result<Vec<_>, _>>()?,
        )),
        Expr::Or(children) => Ok(ValidatedExpr::Or(
            children
                .into_iter()
                .map(|child| validate_expr(child, target, options))
                .collect::<Result<Vec<_>, _>>()?,
        )),
        Expr::Not(child) => Ok(ValidatedExpr::Not(Box::new(validate_expr(
            *child, target, options,
        )?))),
        Expr::Call(call) => Ok(ValidatedExpr::Predicate(validate_call(
            call, target, options,
        )?)),
    }
}

fn validate_call(
    call: PredicateCall,
    target: QueryTarget,
    options: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    if target.is_filesystem() {
        return match call.name.as_str() {
            "name" | "path" | "parent" | "file-name" => validate_text_predicate(
                call,
                target,
                options,
                &["regexp", "exact"],
                ExactRule::SingleArg,
            ),
            "extension" => validate_extension(call, target),
            other => Err(unavailable_predicate(target, other)),
        };
    }

    match call.name.as_str() {
        "todo" => validate_todo(call, target),
        "done" => validate_done(call, target),
        "title" => validate_text_predicate(
            call,
            target,
            options,
            &["regexp", "exact"],
            ExactRule::SingleArg,
        ),
        "has-text" => validate_has_text(call, target, options),
        "level" => validate_level(call, target),
        "id" => validate_id(call, target),
        "priority" => validate_priority(call, target),
        "tags" => validate_tags(call, target, options),
        "property" => validate_property(call, target, options),
        "keyword" => validate_keyword(call, target, options),
        "file-name" | "file-path" | "file-dir" | "file-title" => validate_text_predicate(
            call,
            target,
            options,
            &["regexp", "exact"],
            ExactRule::SingleArg,
        ),
        "file-modified" => validate_keyword_only_date_predicate(call, target, false),
        "outline-contains" => {
            validate_text_predicate(call, target, options, &["regexp"], ExactRule::NotSupported)
        }
        "outline-sequence" => validate_text_predicate(
            call,
            target,
            options,
            &["regexp", "exact"],
            ExactRule::PerSegmentAllowed,
        ),
        "ts" | "ts-active" | "ts-inactive" | "deadline" | "scheduled" | "closed" | "planning" => {
            validate_keyword_only_date_predicate(call, target, true)
        }
        "parent" | "ancestors" | "children" | "descendants" => {
            validate_hierarchy(call, target, options)
        }
        "has-link" => validate_has_link(call, target, options),
        "links-to" => validate_links_to(call, target, options),
        "linked-from" => validate_linked_from(call, target, options),
        "link-type" => validate_link_type(call, target),
        "source-context" => validate_source_context(call, target),
        "link-target" | "link-description" => validate_text_predicate(
            call,
            target,
            options,
            &["regexp", "exact"],
            ExactRule::SingleArg,
        ),
        "has-description" => validate_has_description(call, target),
        "status" => validate_status(call, target),
        "source" | "target" => validate_source_or_target(call, target, options),
        "tags-regexp" => Err(QueryValidationError::new(
            QueryValidationErrorKind::UnsupportedOperator,
            target,
            "tags-regexp",
            "unsupported operator: tags-regexp; use (tags ... :regexp t) instead",
        )),
        other => Err(unavailable_predicate(target, other)),
    }
}

fn unavailable_predicate(target: QueryTarget, predicate: &str) -> QueryValidationError {
    if predicate_is_known_globally(predicate) {
        invalid_target(target, predicate)
    } else {
        QueryValidationError::new(
            QueryValidationErrorKind::UnsupportedOperator,
            target,
            predicate,
            format!("unsupported operator: {predicate}"),
        )
    }
}

fn validate_extension(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::FsFiles])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_scalar_values(
        target,
        &call.name,
        &call.args,
        Arity::ExactlyOne,
        |value| matches!(value, QueryValue::String(text) if !text.is_empty() && !text.contains('.')),
        "nonempty string without a dot",
    )?;
    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_todo(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Headings])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::ZeroOrMore)?;
    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_done(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Headings])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    ensure_arg_count(target, &call.name, &call.args, 0, 0)?;
    Ok(validated_predicate(target, call.name, Vec::new(), options))
}

fn validate_has_text(
    call: PredicateCall,
    target: QueryTarget,
    validation: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Headings])?;
    let options = validate_options(target, &call.name, &call.options, &["regexp"])?;
    let regexp = bool_option(target, &call.name, &options, "regexp")?.unwrap_or(false);
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrMore)?;

    if !validation.body_text_available {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::UnavailableIndexedData,
            target,
            call.name,
            "has-text requires body text to be available in the database",
        ));
    }
    if regexp && !validation.regexp_matching_supported {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::UnsupportedBackendFeature,
            target,
            "has-text",
            "has-text with :regexp t is not supported by the current backend",
        ));
    }

    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_level(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Headings])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_all_scalar(target, &call.name, &call.args)?;

    match args.as_slice() {
        [ValidatedArg::Scalar(QueryValue::Integer(_))] => {}
        [ValidatedArg::Scalar(QueryValue::Integer(_)), ValidatedArg::Scalar(QueryValue::Integer(_))] =>
            {}
        [ValidatedArg::Scalar(QueryValue::Symbol(symbol)), ValidatedArg::Scalar(QueryValue::Integer(_))]
            if is_comparator(symbol) => {}
        _ => {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::WrongArity,
                target,
                "level",
                "level expects (level NUMBER), (level MIN MAX), or (level COMPARATOR NUMBER)",
            ))
        }
    }

    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_id(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_all_scalar(target, &call.name, &call.args)?;
    if args.is_empty() {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::WrongArity,
            target,
            "id",
            "id expects one or more integer database ids",
        ));
    }
    if args
        .iter()
        .any(|arg| !matches!(arg, ValidatedArg::Scalar(QueryValue::Integer(_))))
    {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::InvalidValue,
            target,
            "id",
            "id expects integer database ids",
        ));
    }
    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_priority(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Headings])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_all_scalar(target, &call.name, &call.args)?;

    match args.as_slice() {
        [] => {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::WrongArity,
                target,
                "priority",
                "priority expects one or more priority values, or (priority COMPARATOR PRIORITY)",
            ))
        }
        [ValidatedArg::Scalar(QueryValue::Symbol(symbol)), value] if is_comparator(symbol) => {
            normalize_priority_arg(target, value)?;
        }
        values => {
            for value in values {
                normalize_priority_arg(target, value)?;
            }
        }
    }

    Ok(validated_predicate(target, call.name, args, options))
}

fn normalize_priority_arg(
    target: QueryTarget,
    value: &ValidatedArg,
) -> Result<(), QueryValidationError> {
    let ValidatedArg::Scalar(value) = value else {
        unreachable!("priority arguments are scalar after validation");
    };
    normalize_priority_value(value)
        .map(|_| ())
        .map_err(|message| {
            QueryValidationError::new(
                QueryValidationErrorKind::InvalidValue,
                target,
                "priority",
                message,
            )
        })
}

fn validate_tags(
    call: PredicateCall,
    target: QueryTarget,
    validation: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(
        target,
        &call.name,
        &[QueryTarget::Headings, QueryTarget::Files],
    )?;
    let allowed = match target {
        QueryTarget::Headings => &["inherit", "regexp", "match"][..],
        QueryTarget::Files => &["regexp", "match"][..],
        _ => unreachable!("tags target was validated above"),
    };
    let options = validate_options(target, &call.name, &call.options, allowed)?;
    let regexp = bool_option(target, &call.name, &options, "regexp")?.unwrap_or(false);
    let _inherit = optional_bool_option(target, &call.name, &options, "inherit")?;
    let match_mode = keyword_option(target, &call.name, &options, "match")?;
    if let Some(match_mode) = match_mode.as_deref() {
        if match_mode != "any" && match_mode != "all" {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidValue,
                target,
                "tags",
                "tags :match must be :any or :all",
            ));
        }
    }

    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrMore)?;
    if regexp && !validation.regexp_matching_supported {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::UnsupportedBackendFeature,
            target,
            "tags",
            "tags with :regexp t are not supported by the current backend",
        ));
    }
    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_property(
    call: PredicateCall,
    target: QueryTarget,
    validation: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(
        target,
        &call.name,
        &[QueryTarget::Headings, QueryTarget::Files],
    )?;
    let allowed = match target {
        QueryTarget::Headings => &["inherit", "regexp"][..],
        QueryTarget::Files => &["regexp"][..],
        _ => unreachable!("property target was validated above"),
    };
    let options = validate_options(target, &call.name, &call.options, allowed)?;
    let _regexp = optional_bool_option(target, &call.name, &options, "regexp")?;
    let _inherit = optional_bool_option(target, &call.name, &options, "inherit")?;
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrTwo)?;

    if bool_option(target, &call.name, &options, "regexp")?.unwrap_or(false) && args.len() != 2 {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::InvalidOptionCombination,
            target,
            "property",
            "property :regexp t requires a property value argument",
        ));
    }
    if bool_option(target, &call.name, &options, "regexp")?.unwrap_or(false)
        && !validation.regexp_matching_supported
    {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::UnsupportedBackendFeature,
            target,
            "property",
            "property with :regexp t is not supported by the current backend",
        ));
    }

    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_keyword(
    call: PredicateCall,
    target: QueryTarget,
    validation: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(
        target,
        &call.name,
        &[QueryTarget::Headings, QueryTarget::Files],
    )?;
    let allowed_options = match target {
        QueryTarget::Headings => &["regexp", "inherit"][..],
        QueryTarget::Files => &["regexp"][..],
        _ => unreachable!("keyword target was validated above"),
    };
    let options = validate_options(target, &call.name, &call.options, allowed_options)?;
    if target == QueryTarget::Headings {
        bool_option(target, &call.name, &options, "inherit")?;
    }
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrTwo)?;

    if bool_option(target, &call.name, &options, "regexp")?.unwrap_or(false) && args.len() != 2 {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::InvalidOptionCombination,
            target,
            "keyword",
            "keyword :regexp t requires a keyword value argument",
        ));
    }
    if bool_option(target, &call.name, &options, "regexp")?.unwrap_or(false)
        && !validation.regexp_matching_supported
    {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::UnsupportedBackendFeature,
            target,
            "keyword",
            "keyword with :regexp t is not supported by the current backend",
        ));
    }

    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_text_predicate(
    call: PredicateCall,
    target: QueryTarget,
    validation: &QueryValidationOptions,
    allowed_options: &[&str],
    exact_rule: ExactRule,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_text_predicate_target(target, &call.name)?;
    let options = validate_options(target, &call.name, &call.options, allowed_options)?;
    let regexp = bool_option(target, &call.name, &options, "regexp")?.unwrap_or(false);
    let exact = bool_option(target, &call.name, &options, "exact")?.unwrap_or(false);
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrMore)?;

    if regexp && exact {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::InvalidOptionCombination,
            target,
            &call.name,
            format!(
                "{} does not allow :regexp t together with :exact t",
                call.name
            ),
        ));
    }
    if regexp && !validation.regexp_matching_supported {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::UnsupportedBackendFeature,
            target,
            &call.name,
            format!(
                "{} with :regexp t is not supported by the current backend",
                call.name
            ),
        ));
    }

    if exact {
        match exact_rule {
            ExactRule::NotSupported => {
                return Err(QueryValidationError::new(
                    QueryValidationErrorKind::InvalidOption,
                    target,
                    &call.name,
                    format!("{} does not support :exact", call.name),
                ))
            }
            ExactRule::SingleArg if args.len() != 1 => {
                return Err(QueryValidationError::new(
                    QueryValidationErrorKind::InvalidOptionCombination,
                    target,
                    &call.name,
                    ":exact t accepts exactly one text argument",
                ))
            }
            ExactRule::PerSegmentAllowed => {}
            ExactRule::SingleArg => {}
        }
    }

    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_keyword_only_date_predicate(
    call: PredicateCall,
    target: QueryTarget,
    allow_zero_options: bool,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_date_predicate_target(target, &call.name)?;
    let options = validate_options(target, &call.name, &call.options, &["from", "to", "on"])?;
    ensure_arg_count(target, &call.name, &call.args, 0, 0)?;
    validate_date_options(target, &call.name, &options)?;

    let has_date_bound = options
        .iter()
        .any(|option| matches!(option.name.as_str(), "from" | "to" | "on"));
    if !allow_zero_options && !has_date_bound {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::WrongArity,
            target,
            &call.name,
            format!("{} requires at least one of :from, :to, or :on", call.name),
        ));
    }

    Ok(validated_predicate(target, call.name, Vec::new(), options))
}

fn validate_hierarchy(
    call: PredicateCall,
    target: QueryTarget,
    options: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Headings])?;
    let validated_options = validate_options(target, &call.name, &call.options, &[])?;

    let args = match call.args.len() {
        0 => Vec::new(),
        1 => vec![validate_nested_headings_arg(
            target,
            &call.name,
            call.args.into_iter().next().unwrap(),
            options,
        )?],
        _ => {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::WrongArity,
                target,
                &call.name,
                format!("{} accepts zero args or one headings query", call.name),
            ))
        }
    };

    Ok(validated_predicate(
        target,
        call.name,
        args,
        validated_options,
    ))
}

fn validate_has_link(
    call: PredicateCall,
    target: QueryTarget,
    options: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(
        target,
        &call.name,
        &[QueryTarget::Headings, QueryTarget::Files],
    )?;
    let validated_options = validate_options(target, &call.name, &call.options, &[])?;

    let args = match call.args.len() {
        0 => Vec::new(),
        1 => vec![validate_nested_target_arg(
            target,
            &call.name,
            call.args.into_iter().next().unwrap(),
            &[QueryTarget::Links],
            options,
        )?],
        _ => {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::WrongArity,
                target,
                "has-link",
                "has-link accepts zero args or one links query",
            ))
        }
    };

    Ok(validated_predicate(
        target,
        call.name,
        args,
        validated_options,
    ))
}

fn validate_links_to(
    call: PredicateCall,
    target: QueryTarget,
    options: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(
        target,
        &call.name,
        &[QueryTarget::Headings, QueryTarget::Files],
    )?;
    let validated_options = validate_options(target, &call.name, &call.options, &[])?;
    ensure_arg_count(target, &call.name, &call.args, 1, 1)?;
    let arg = validate_nested_target_arg(
        target,
        &call.name,
        call.args.into_iter().next().unwrap(),
        &[QueryTarget::Headings, QueryTarget::Files],
        options,
    )?;

    Ok(validated_predicate(
        target,
        call.name,
        vec![arg],
        validated_options,
    ))
}

fn validate_linked_from(
    call: PredicateCall,
    target: QueryTarget,
    options: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(
        target,
        &call.name,
        &[QueryTarget::Headings, QueryTarget::Files],
    )?;
    let validated_options = validate_options(target, &call.name, &call.options, &[])?;
    ensure_arg_count(target, &call.name, &call.args, 1, 1)?;
    let arg = validate_any_or_nested_targets(
        target,
        &call.name,
        call.args.into_iter().next().unwrap(),
        &[QueryTarget::Headings, QueryTarget::Files],
        options,
    )?;

    Ok(validated_predicate(
        target,
        call.name,
        vec![arg],
        validated_options,
    ))
}

fn validate_link_type(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Links])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrMore)?;
    Ok(validated_predicate(target, call.name, args, options))
}

/// Stored `links.source_context` values (`ParsedLinkSourceContext::as_db_str`).
const LINK_SOURCE_CONTEXTS: [&str; 8] = [
    "normal",
    "heading",
    "property_drawer",
    "drawer",
    "verse_block",
    "quote_block",
    "center_block",
    "justify_block",
];

fn validate_source_context(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Links])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrMore)?;
    for arg in &args {
        if let ValidatedArg::Scalar(QueryValue::String(value)) = arg {
            if !LINK_SOURCE_CONTEXTS.contains(&value.as_str()) {
                return Err(QueryValidationError::new(
                    QueryValidationErrorKind::InvalidValue,
                    target,
                    call.name,
                    format!(
                        "unknown source-context {value:?}; allowed values: {}",
                        LINK_SOURCE_CONTEXTS.join(", ")
                    ),
                ));
            }
        }
    }
    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_has_description(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Links])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    ensure_arg_count(target, &call.name, &call.args, 0, 0)?;
    Ok(validated_predicate(target, call.name, Vec::new(), options))
}

fn validate_status(
    call: PredicateCall,
    target: QueryTarget,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Links])?;
    let options = validate_options(target, &call.name, &call.options, &[])?;
    let args = validate_scalar_strings(target, &call.name, &call.args, Arity::OneOrMore)?;
    Ok(validated_predicate(target, call.name, args, options))
}

fn validate_source_or_target(
    call: PredicateCall,
    target: QueryTarget,
    options: &QueryValidationOptions,
) -> Result<ValidatedPredicate, QueryValidationError> {
    ensure_target(target, &call.name, &[QueryTarget::Links])?;
    let validated_options = validate_options(target, &call.name, &call.options, &[])?;
    ensure_arg_count(target, &call.name, &call.args, 1, 1)?;
    let arg = validate_any_or_nested_targets(
        target,
        &call.name,
        call.args.into_iter().next().unwrap(),
        &[QueryTarget::Headings, QueryTarget::Files],
        options,
    )?;
    Ok(validated_predicate(
        target,
        call.name,
        vec![arg],
        validated_options,
    ))
}

fn validate_nested_headings_arg(
    target: QueryTarget,
    predicate: &str,
    arg: PredicateArg,
    options: &QueryValidationOptions,
) -> Result<ValidatedArg, QueryValidationError> {
    validate_nested_target_arg(target, predicate, arg, &[QueryTarget::Headings], options)
}

fn validate_nested_target_arg(
    target: QueryTarget,
    predicate: &str,
    arg: PredicateArg,
    allowed_targets: &[QueryTarget],
    options: &QueryValidationOptions,
) -> Result<ValidatedArg, QueryValidationError> {
    match arg {
        PredicateArg::NestedQuery(query) => {
            if !allowed_targets.contains(&query.target) {
                return Err(QueryValidationError::new(
                    QueryValidationErrorKind::InvalidTarget,
                    target,
                    predicate,
                    format!(
                        "{} requires a nested query targeting {}",
                        predicate,
                        allowed_targets
                            .iter()
                            .map(|target| target.as_str())
                            .collect::<Vec<_>>()
                            .join(" or ")
                    ),
                ));
            }
            Ok(ValidatedArg::NestedQuery(Box::new(validate_query(
                *query, options,
            )?)))
        }
        PredicateArg::Scalar(_) => Err(QueryValidationError::new(
            QueryValidationErrorKind::InvalidValue,
            target,
            predicate,
            format!("{predicate} requires a nested query argument"),
        )),
    }
}

fn validate_any_or_nested_targets(
    target: QueryTarget,
    predicate: &str,
    arg: PredicateArg,
    allowed_targets: &[QueryTarget],
    options: &QueryValidationOptions,
) -> Result<ValidatedArg, QueryValidationError> {
    match arg {
        PredicateArg::Scalar(QueryValue::Keyword(value)) if value == "any" => {
            Ok(ValidatedArg::Scalar(QueryValue::Keyword(value)))
        }
        other => validate_nested_target_arg(target, predicate, other, allowed_targets, options),
    }
}

fn ensure_target(
    target: QueryTarget,
    predicate: &str,
    allowed_targets: &[QueryTarget],
) -> Result<(), QueryValidationError> {
    if allowed_targets.contains(&target) {
        Ok(())
    } else {
        Err(invalid_target(target, predicate))
    }
}

fn invalid_target(target: QueryTarget, predicate: &str) -> QueryValidationError {
    QueryValidationError::new(
        QueryValidationErrorKind::InvalidTarget,
        target,
        predicate,
        format!(
            "predicate {predicate} is not valid for target {}",
            target.as_str()
        ),
    )
}

fn ensure_text_predicate_target(
    target: QueryTarget,
    predicate: &str,
) -> Result<(), QueryValidationError> {
    let allowed = match predicate {
        "title" | "has-text" | "outline-contains" | "outline-sequence" => {
            &[QueryTarget::Headings][..]
        }
        "link-target" | "link-description" => &[QueryTarget::Links][..],
        "file-name" => &[
            QueryTarget::Headings,
            QueryTarget::Files,
            QueryTarget::FsFiles,
        ][..],
        "file-path" | "file-dir" | "file-title" => &[QueryTarget::Headings, QueryTarget::Files][..],
        "name" | "path" | "parent" => &[QueryTarget::FsFiles, QueryTarget::FsDirs][..],
        _ => &[
            QueryTarget::Headings,
            QueryTarget::Links,
            QueryTarget::Files,
        ][..],
    };
    ensure_target(target, predicate, allowed)
}

fn ensure_date_predicate_target(
    target: QueryTarget,
    predicate: &str,
) -> Result<(), QueryValidationError> {
    let allowed = match predicate {
        "file-modified" => &[QueryTarget::Headings, QueryTarget::Files][..],
        _ => &[QueryTarget::Headings][..],
    };
    ensure_target(target, predicate, allowed)
}

fn validate_options(
    target: QueryTarget,
    predicate: &str,
    options: &[QueryOption],
    allowed: &[&str],
) -> Result<Vec<ValidatedOption>, QueryValidationError> {
    let allowed: HashSet<&str> = allowed.iter().copied().collect();
    let mut seen = HashSet::new();
    let mut validated = Vec::with_capacity(options.len());

    for option in options {
        if option.name == "with-root" {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidOption,
                target,
                predicate,
                format!(
                    "unknown option for {predicate}: :with-root; heading queries always include file/root participation where the predicate semantics allow it"
                ),
            ));
        }
        if !allowed.contains(option.name.as_str()) {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidOption,
                target,
                predicate,
                format!("unknown option for {predicate}: :{}", option.name),
            ));
        }
        if !seen.insert(option.name.as_str()) {
            return Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidOption,
                target,
                predicate,
                format!("duplicate option for {predicate}: :{}", option.name),
            ));
        }
        validated.push(ValidatedOption {
            name: option.name.clone(),
            value: option.value.clone(),
        });
    }

    Ok(validated)
}

fn ensure_arg_count(
    target: QueryTarget,
    predicate: &str,
    args: &[PredicateArg],
    min: usize,
    max: usize,
) -> Result<(), QueryValidationError> {
    if args.len() < min || args.len() > max {
        Err(QueryValidationError::new(
            QueryValidationErrorKind::WrongArity,
            target,
            predicate,
            if min == max {
                format!("{predicate} expects exactly {min} argument(s)")
            } else {
                format!("{predicate} expects between {min} and {max} arguments")
            },
        ))
    } else {
        Ok(())
    }
}

fn validate_scalar_strings(
    target: QueryTarget,
    predicate: &str,
    args: &[PredicateArg],
    arity: Arity,
) -> Result<Vec<ValidatedArg>, QueryValidationError> {
    validate_scalar_values(
        target,
        predicate,
        args,
        arity,
        |value| matches!(value, QueryValue::String(_)),
        "string",
    )
}

fn validate_all_scalar(
    target: QueryTarget,
    predicate: &str,
    args: &[PredicateArg],
) -> Result<Vec<ValidatedArg>, QueryValidationError> {
    args.iter()
        .map(|arg| match arg {
            PredicateArg::Scalar(value) => Ok(ValidatedArg::Scalar(value.clone())),
            PredicateArg::NestedQuery(_) => Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidValue,
                target,
                predicate,
                format!("{predicate} does not accept nested query arguments"),
            )),
        })
        .collect()
}

fn validate_scalar_values<F>(
    target: QueryTarget,
    predicate: &str,
    args: &[PredicateArg],
    arity: Arity,
    predicate_fn: F,
    expected: &str,
) -> Result<Vec<ValidatedArg>, QueryValidationError>
where
    F: Fn(&QueryValue) -> bool,
{
    let count_ok = match arity {
        Arity::ZeroOrMore => true,
        Arity::ExactlyOne => args.len() == 1,
        Arity::OneOrMore => !args.is_empty(),
        Arity::OneOrTwo => (1..=2).contains(&args.len()),
    };
    if !count_ok {
        return Err(QueryValidationError::new(
            QueryValidationErrorKind::WrongArity,
            target,
            predicate,
            match arity {
                Arity::ZeroOrMore => {
                    format!("{predicate} accepts zero or more {expected} arguments")
                }
                Arity::ExactlyOne => format!("{predicate} expects exactly one {expected} argument"),
                Arity::OneOrMore => format!("{predicate} expects one or more {expected} arguments"),
                Arity::OneOrTwo => format!("{predicate} expects one or two {expected} arguments"),
            },
        ));
    }

    args.iter()
        .map(|arg| match arg {
            PredicateArg::Scalar(value) if predicate_fn(value) => {
                Ok(ValidatedArg::Scalar(value.clone()))
            }
            PredicateArg::Scalar(_) => Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidValue,
                target,
                predicate,
                format!("{predicate} expects {expected} arguments"),
            )),
            PredicateArg::NestedQuery(_) => Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidValue,
                target,
                predicate,
                format!("{predicate} does not accept nested query arguments"),
            )),
        })
        .collect()
}

fn bool_option(
    target: QueryTarget,
    predicate: &str,
    options: &[ValidatedOption],
    name: &str,
) -> Result<Option<bool>, QueryValidationError> {
    optional_bool_option(target, predicate, options, name)
}

fn optional_bool_option(
    target: QueryTarget,
    predicate: &str,
    options: &[ValidatedOption],
    name: &str,
) -> Result<Option<bool>, QueryValidationError> {
    match options.iter().find(|option| option.name == name) {
        Some(option) => match option.value {
            QueryValue::Bool(value) => Ok(Some(value)),
            _ => Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidValue,
                target,
                predicate,
                format!(":{} for {} must be t or nil", name, predicate),
            )),
        },
        None => Ok(None),
    }
}

fn keyword_option(
    target: QueryTarget,
    predicate: &str,
    options: &[ValidatedOption],
    name: &str,
) -> Result<Option<String>, QueryValidationError> {
    match options.iter().find(|option| option.name == name) {
        Some(option) => match &option.value {
            QueryValue::Keyword(value) => Ok(Some(value.clone())),
            _ => Err(QueryValidationError::new(
                QueryValidationErrorKind::InvalidValue,
                target,
                predicate,
                format!(":{} for {} must be a keyword value", name, predicate),
            )),
        },
        None => Ok(None),
    }
}

fn validate_date_options(
    target: QueryTarget,
    predicate: &str,
    options: &[ValidatedOption],
) -> Result<(), QueryValidationError> {
    for option in options {
        match option.name.as_str() {
            "from" | "to" | "on" => {
                validate_date_value(target, predicate, &option.name, &option.value)?
            }
            _ => {}
        }
    }
    Ok(())
}

fn validate_date_value(
    target: QueryTarget,
    predicate: &str,
    option_name: &str,
    value: &QueryValue,
) -> Result<(), QueryValidationError> {
    match value {
        QueryValue::String(_) | QueryValue::Integer(_) => Ok(()),
        QueryValue::Symbol(symbol) if symbol == "today" => Ok(()),
        _ => Err(QueryValidationError::new(
            QueryValidationErrorKind::InvalidValue,
            target,
            predicate,
            format!(
                ":{} for {} must be today, an integer day offset, or a date/datetime string",
                option_name, predicate
            ),
        )),
    }
}

fn validated_predicate(
    target: QueryTarget,
    name: String,
    args: Vec<ValidatedArg>,
    options: Vec<ValidatedOption>,
) -> ValidatedPredicate {
    ValidatedPredicate {
        target,
        name,
        args,
        options,
    }
}

fn predicate_is_known_globally(name: &str) -> bool {
    matches!(
        name,
        "todo"
            | "name"
            | "path"
            | "extension"
            | "done"
            | "title"
            | "has-text"
            | "level"
            | "id"
            | "priority"
            | "tags"
            | "property"
            | "keyword"
            | "file-name"
            | "file-path"
            | "file-dir"
            | "file-title"
            | "file-modified"
            | "outline-contains"
            | "outline-sequence"
            | "ts"
            | "ts-active"
            | "ts-inactive"
            | "deadline"
            | "scheduled"
            | "closed"
            | "planning"
            | "parent"
            | "ancestors"
            | "children"
            | "descendants"
            | "has-link"
            | "links-to"
            | "linked-from"
            | "link-type"
            | "source-context"
            | "link-target"
            | "link-description"
            | "has-description"
            | "status"
            | "source"
            | "target"
    )
}

fn is_comparator(value: &str) -> bool {
    matches!(value, "<" | "<=" | ">" | ">=")
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum ExactRule {
    NotSupported,
    SingleArg,
    PerSegmentAllowed,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Arity {
    ZeroOrMore,
    ExactlyOne,
    OneOrMore,
    OneOrTwo,
}
