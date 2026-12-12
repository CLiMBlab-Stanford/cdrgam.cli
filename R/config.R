.cdrgam_cli_dataset_keys <- c('schema', 'sources', 'columns', 'filters', 'preprocess')
.cdrgam_cli_source_keys <- c('path', 'format', 'separator', 'types')
.cdrgam_cli_dataset_column_keys <- c(
    'series', 'impulse_time', 'response_time', 'factors', 'factor_interactions', 'row_id'
)
.cdrgam_cli_comparison_keys <- c('schema', 'models', 'evaluation', 'methods')
.cdrgam_cli_visualization_keys <- c(
    'schema', 'model', 'kind', 'predictions', 'pages', 'query', 'layers', 'lines',
    'render', 'preset', 'options'
)

.cdrgam_cli_definition_files <- function(root, kind) {
    directory <- file.path(root, 'definitions', kind)
    if (!dir.exists(directory)) return(character())
    sort(list.files(directory, pattern='\\.ya?ml$', full.names=TRUE))
}

.cdrgam_cli_definition_identity_field <- function(type) {
    switch(
        type,
        dataset='dataset',
        model='model',
        visualization='visualization',
        comparison='comparison',
        test='test',
        .cdrgam_cli_abort(paste0('Unknown definition type: ', type))
    )
}

.cdrgam_cli_reject_definition_identity <- function(value, type, path) {
    field <- .cdrgam_cli_definition_identity_field(type)
    if (field %in% names(value)) {
        .cdrgam_cli_abort(paste0(
            path, ': ', field,
            ' is derived from the file name and must be omitted'
        ))
    }
    value
}

.cdrgam_cli_assign_definition_identity <- function(value, type, name, path) {
    field <- .cdrgam_cli_definition_identity_field(type)
    value[[field]] <- .cdrgam_cli_name(name, paste0(path, ': file name'))
    value
}

.cdrgam_cli_validate_schema <- function(value, path) {
    if (is.null(value$schema) || !is.numeric(value$schema) ||
            length(value$schema) != 1L || value$schema != 1) {
        .cdrgam_cli_abort(paste0(path, ': schema must be 1'))
    }
    invisible(value)
}

.cdrgam_cli_validate_project <- function(value, path) {
    .cdrgam_cli_validate_schema(value, path)
    .cdrgam_cli_check_keys(
        value, c('schema', 'project'), path, c('schema', 'project')
    )
    .cdrgam_cli_check_keys(
        value$project, c('name', 'id'), paste0(path, ': project'), c('name', 'id')
    )
    .cdrgam_cli_name(value$project$name, paste0(path, ': project.name'))
    id <- .cdrgam_cli_scalar_character(value$project$id, paste0(path, ': project.id'))
    if (grepl('[/\\\\]', id) || id %in% c('.', '..')) {
        .cdrgam_cli_abort(paste0(path, ': project.id must be one safe path component'))
    }
    value
}

.cdrgam_cli_canonical_formula <- function(value, field) {
    value <- .cdrgam_cli_scalar_character(value, field)
    formula <- tryCatch(
        stats::as.formula(value),
        error=function(error) .cdrgam_cli_abort(paste0(
            field, ' must be a valid R formula: ', conditionMessage(error)
        ))
    )
    paste(deparse(formula, width.cutoff=500L), collapse=' ')
}

.cdrgam_cli_validate_source <- function(value, field, root, check_exists=TRUE) {
    .cdrgam_cli_check_keys(value, .cdrgam_cli_source_keys, field, c('path', 'format'))
    path_text <- .cdrgam_cli_scalar_character(value$path, paste0(field, '.path'))
    format <- match.arg(
        .cdrgam_cli_scalar_character(value$format, paste0(field, '.format')),
        c('rds', 'csv', 'tsv')
    )
    resolved <- if (.cdrgam_cli_absolute_path(path_text)) {
        path.expand(path_text)
    } else {
        file.path(root, path_text)
    }
    resolved <- .cdrgam_cli_normalize_path(resolved, must_work=FALSE)
    store_root <- dirname(dirname(root))
    if (.cdrgam_cli_absolute_path(path_text) &&
            .cdrgam_cli_within(resolved, store_root)) {
        .cdrgam_cli_abort(paste0(
            field, '.path points inside cdrgam_root and must be relative to the project'
        ))
    }
    if (isTRUE(check_exists) && !file.exists(resolved)) {
        .cdrgam_cli_abort(paste0(field, '.path does not exist: ', resolved))
    }
    if (!is.null(value$separator)) {
        separator <- .cdrgam_cli_scalar_character(
            value$separator, paste0(field, '.separator'), allow_empty=TRUE
        )
        if (nchar(separator) != 1L) {
            .cdrgam_cli_abort(paste0(field, '.separator must be one character'))
        }
    }
    if (!is.null(value$types)) {
        if (!is.list(value$types) || is.null(names(value$types)) ||
                any(!nzchar(names(value$types)))) {
            .cdrgam_cli_abort(paste0(field, '.types must be a named mapping'))
        }
        allowed_types <- c('character', 'double', 'integer', 'logical', 'factor')
        invalid <- setdiff(unlist(value$types, use.names=FALSE), allowed_types)
        if (length(invalid)) {
            .cdrgam_cli_abort(paste0(
                field, '.types contains unsupported types: ',
                paste(unique(invalid), collapse=', ')
            ))
        }
    }
    value$format <- format
    value$resolved_path <- resolved
    value$external <- !.cdrgam_cli_within(resolved, root)
    value
}

.cdrgam_cli_validate_dataset <- function(value, path, root, check_exists=TRUE) {
    .cdrgam_cli_validate_schema(value, path)
    .cdrgam_cli_reject_definition_identity(value, 'dataset', path)
    .cdrgam_cli_check_keys(
        value, .cdrgam_cli_dataset_keys, path, c('schema', 'sources', 'columns')
    )
    .cdrgam_cli_check_keys(
        value$sources, c('impulses', 'responses'), paste0(path, ': sources'),
        c('impulses', 'responses')
    )
    value$sources$impulses <- .cdrgam_cli_validate_source(
        value$sources$impulses, paste0(path, ': sources.impulses'), root,
        check_exists
    )
    value$sources$responses <- .cdrgam_cli_validate_source(
        value$sources$responses, paste0(path, ': sources.responses'), root,
        check_exists
    )
    .cdrgam_cli_check_keys(
        value$columns,
        .cdrgam_cli_dataset_column_keys,
        paste0(path, ': columns'),
        c('impulse_time', 'response_time')
    )
    for (field in c('impulse_time', 'response_time')) {
        .cdrgam_cli_scalar_character(
            value$columns[[field]], paste0(path, ': columns.', field)
        )
    }
    for (field in intersect(c('series', 'factors'), names(value$columns))) {
        if (!is.character(value$columns[[field]]) || anyNA(value$columns[[field]])) {
            .cdrgam_cli_abort(paste0(path, ': columns.', field, ' must be a string list'))
        }
    }
    if (!is.null(value$columns$row_id)) {
        .cdrgam_cli_scalar_character(value$columns$row_id, paste0(path, ': columns.row_id'))
    }
    if (!is.null(value$columns$factor_interactions)) {
        interactions <- value$columns$factor_interactions
        field <- paste0(path, ': columns.factor_interactions')
        if (!is.list(interactions) || !length(interactions) ||
                is.null(names(interactions)) || any(!nzchar(names(interactions))) ||
                anyDuplicated(names(interactions))) {
            .cdrgam_cli_abort(paste0(field, ' must be a nonempty named mapping'))
        }
        for (name in names(interactions)) {
            columns <- interactions[[name]]
            if (!is.character(columns) || length(columns) < 2L || anyNA(columns) ||
                    any(!nzchar(columns)) || anyDuplicated(columns)) {
                .cdrgam_cli_abort(paste0(
                    field, '.', name,
                    ' must list at least two distinct source columns'
                ))
            }
        }
    }
    if (!is.null(value$filters)) {
        filters <- value$filters
        field <- paste0(path, ': filters')
        if (!is.list(filters) || !length(filters) ||
                any(!vapply(filters, is.list, logical(1)))) {
            .cdrgam_cli_abort(paste0(field, ' must be a nonempty list of filters'))
        }
        for (index in seq_along(filters)) {
            filter <- filters[[index]]
            filter_field <- paste0(field, '[[', index, ']]')
            .cdrgam_cli_check_keys(
                filter, c('column', 'fun', 'args', 'factor', 'min'), filter_field
            )
            comparator <- c('column', 'fun', 'args')
            frequency <- c('factor', 'min')
            is_comparator <- all(comparator %in% names(filter)) &&
                !any(frequency %in% names(filter))
            is_frequency <- all(frequency %in% names(filter)) &&
                !any(comparator %in% names(filter))
            if (!is_comparator && !is_frequency) {
                .cdrgam_cli_abort(paste0(
                    filter_field, ' must contain either column, fun, and args; ',
                    'or factor and min'
                ))
            }
            if (is_comparator) {
                .cdrgam_cli_scalar_character(
                    filter$column, paste0(filter_field, '.column')
                )
                fun <- .cdrgam_cli_scalar_character(
                    filter$fun, paste0(filter_field, '.fun')
                )
                tryCatch(
                    match.fun(fun),
                    error=function(error) .cdrgam_cli_abort(paste0(
                        filter_field, '.fun does not resolve to an R function: ',
                        conditionMessage(error)
                    ))
                )
            } else {
                .cdrgam_cli_scalar_character(
                    filter$factor, paste0(filter_field, '.factor')
                )
                if (!is.numeric(filter$min) || length(filter$min) != 1L ||
                        is.na(filter$min) || !is.finite(filter$min) ||
                        filter$min < 1 || filter$min %% 1 != 0 ||
                        filter$min > .Machine$integer.max) {
                    .cdrgam_cli_abort(paste0(
                        filter_field, '.min must be a positive integer'
                    ))
                }
                filter$min <- as.integer(filter$min)
                value$filters[[index]] <- filter
            }
        }
    }
    if (!is.null(value$preprocess)) {
        .cdrgam_cli_check_keys(
            value$preprocess, c('script', 'function'), paste0(path, ': preprocess'),
            c('script', 'function')
        )
        script <- .cdrgam_cli_scalar_character(
            value$preprocess$script, paste0(path, ': preprocess.script')
        )
        script_path <- if (.cdrgam_cli_absolute_path(script)) {
            script
        } else {
            file.path(root, script)
        }
        script_path <- .cdrgam_cli_normalize_path(script_path, must_work=FALSE)
        if (.cdrgam_cli_absolute_path(script) &&
                .cdrgam_cli_within(script_path, dirname(dirname(root)))) {
            .cdrgam_cli_abort(paste0(
                path, ': preprocess.script points inside cdrgam_root and must be ',
                'relative to the project'
            ))
        }
        if (check_exists && !file.exists(script_path)) {
            .cdrgam_cli_abort(paste0(path, ': preprocess.script does not exist: ', script_path))
        }
        value$preprocess$resolved_script <- script_path
        .cdrgam_cli_scalar_character(
            value$preprocess$`function`, paste0(path, ': preprocess.function')
        )
    }
    attr(value, 'path') <- path
    value
}

.cdrgam_cli_fit_keys <- c(
    'family', 'link', 'method', 'backend', 'engine', 'history', 'chunk_size',
    'rescale_predictors', 'center_predictors', 'sparse_control', 'rank_action', 'rank_tol',
    'rank_penalty', 'drop.unused.levels'
)

.cdrgam_cli_irf_default_keys <- c(
    'max_events', 'knots_l', 'k_l', 'k_t', 'k_p', 'bs_l', 'bs_t', 'bs_p'
)

.cdrgam_cli_autosimplify_actions <- c(
    'drop_grouped_deviation', 'drop_random_effect', 'drop_term',
    'intercept_only_parameter'
)

.cdrgam_cli_model_keys <- c(
    'schema', 'datasets', 'formula', 'window', .cdrgam_cli_irf_default_keys, 'fit',
    'autosimplify'
)

.cdrgam_cli_autosimplify_defaults <- function() list(
    enabled=TRUE, max_steps=5L, conservatism=1,
    allow=.cdrgam_cli_autosimplify_actions, protect=character()
)

.cdrgam_cli_validate_autosimplify <- function(value, path) {
    defaults <- .cdrgam_cli_autosimplify_defaults()
    if (is.logical(value) && length(value) == 1L && !is.na(value)) {
        defaults$enabled <- value
        return(defaults)
    }
    if (!is.list(value)) {
        .cdrgam_cli_abort(paste0(path, ' must be true, false, or a mapping'))
    }
    .cdrgam_cli_check_keys(
        value, names(defaults), path
    )
    output <- utils::modifyList(defaults, value)
    if (!is.logical(output$enabled) || length(output$enabled) != 1L ||
            is.na(output$enabled)) {
        .cdrgam_cli_abort(paste0(path, '.enabled must be true or false'))
    }
    if (!is.numeric(output$max_steps) || length(output$max_steps) != 1L ||
            !is.finite(output$max_steps) || output$max_steps < 1 ||
            output$max_steps != as.integer(output$max_steps)) {
        .cdrgam_cli_abort(paste0(path, '.max_steps must be a positive integer'))
    }
    output$max_steps <- as.integer(output$max_steps)
    if (!is.numeric(output$conservatism) || length(output$conservatism) != 1L ||
            !is.finite(output$conservatism) || output$conservatism < 0) {
        .cdrgam_cli_abort(paste0(
            path, '.conservatism must be one finite nonnegative number'
        ))
    }
    for (field in c('allow', 'protect')) {
        if (is.list(output[[field]]) && !length(output[[field]])) {
            output[[field]] <- character()
        }
        if (!is.character(output[[field]]) || anyNA(output[[field]]) ||
                any(!nzchar(output[[field]]))) {
            .cdrgam_cli_abort(paste0(path, '.', field, ' must be a string list'))
        }
        output[[field]] <- unique(output[[field]])
    }
    invalid <- setdiff(output$allow, .cdrgam_cli_autosimplify_actions)
    if (length(invalid)) .cdrgam_cli_abort(paste0(
        path, '.allow contains unsupported actions: ',
        paste(invalid, collapse=', ')
    ))
    output
}

.cdrgam_cli_validate_irf_defaults <- function(value, path) {
    scalar_dimension <- function(dimension, field, allow_null=FALSE) {
        if (allow_null && is.null(dimension)) return(invisible(NULL))
        if (!is.numeric(dimension) || length(dimension) != 1L ||
                !is.finite(dimension) || dimension < 3 ||
                dimension != as.integer(dimension)) {
            .cdrgam_cli_abort(paste0(field, ' must be an integer of at least 3'))
        }
    }
    if ('max_events' %in% names(value) && !is.null(value$max_events)) {
        cap <- value$max_events
        if (!is.numeric(cap) || length(cap) != 1L || !is.finite(cap) ||
                cap < 1 || cap != round(cap)) {
            .cdrgam_cli_abort(paste0(
                path, ': max_events must be a positive integer'
            ))
        }
    }
    for (field in intersect(c('k_l', 'k_t'), names(value))) {
        scalar_dimension(
            value[[field]], paste0(path, ': ', field),
            allow_null=identical(field, 'k_t')
        )
    }
    if ('k_p' %in% names(value) && !is.null(value$k_p)) {
        dimensions <- if (is.list(value$k_p)) value$k_p else as.list(value$k_p)
        if (!length(dimensions)) {
            .cdrgam_cli_abort(paste0(path, ': k_p must not be empty'))
        }
        for (dimension in dimensions) {
            scalar_dimension(dimension, paste0(path, ': k_p'), allow_null=TRUE)
        }
    }
    scalar_basis <- function(basis, field) {
        if (!is.character(basis) || length(basis) != 1L || is.na(basis) ||
                !nzchar(basis)) {
            .cdrgam_cli_abort(paste0(field, ' must be a nonempty basis name'))
        }
    }
    for (field in intersect(c('bs_l', 'bs_t'), names(value))) {
        scalar_basis(value[[field]], paste0(path, ': ', field))
    }
    if ('bs_p' %in% names(value)) {
        bases <- if (is.list(value$bs_p)) value$bs_p else as.list(value$bs_p)
        if (!length(bases)) {
            .cdrgam_cli_abort(paste0(path, ': bs_p must not be empty'))
        }
        for (basis in bases) scalar_basis(basis, paste0(path, ': bs_p'))
    }
    if ('knots_l' %in% names(value) && !is.null(value$knots_l)) {
        knots <- unlist(value$knots_l, use.names=FALSE)
        effective_k <- .cdrgam_cli_null(value$k_l, 10L)
        if (!is.numeric(knots) || length(knots) != effective_k ||
                any(!is.finite(knots)) || any(diff(knots) <= 0)) {
            .cdrgam_cli_abort(paste0(
                path, ': knots_l must contain exactly k_l strictly ',
                'increasing finite values'
            ))
        }
        if (identical(.cdrgam_cli_null(value$bs_l, 'cr'), 'ps')) {
            .cdrgam_cli_abort(paste0(
                path, ': knots_l is not supported with bs_l ps'
            ))
        }
        if (!is.null(value$window) &&
                (knots[[1L]] < value$window[[1L]] ||
                knots[[length(knots)]] > value$window[[2L]])) {
            .cdrgam_cli_abort(paste0(
                path, ': knots_l values must lie inside window'
            ))
        }
        value$knots_l <- knots
    }
    invisible(value)
}

.cdrgam_cli_validate_model <- function(value, path) {
    .cdrgam_cli_validate_schema(value, path)
    .cdrgam_cli_reject_definition_identity(value, 'model', path)
    .cdrgam_cli_check_keys(
        value, .cdrgam_cli_model_keys, path, c('schema', 'datasets', 'formula')
    )
    if (!is.list(value$datasets) || is.null(names(value$datasets)) ||
            any(!nzchar(names(value$datasets))) || anyDuplicated(names(value$datasets))) {
        .cdrgam_cli_abort(paste0(path, ': datasets must be a named mapping'))
    }
    if (!('train' %in% names(value$datasets))) {
        .cdrgam_cli_abort(paste0(path, ': datasets must define reserved key train'))
    }
    names(value$datasets) <- vapply(
        names(value$datasets), .cdrgam_cli_name, character(1),
        field=paste0(path, ': datasets key')
    )
    value$datasets <- lapply(value$datasets, .cdrgam_cli_name,
        field=paste0(path, ': datasets value'))
    distributional_formula <- is.list(value$formula)
    if (distributional_formula) {
        if (!identical(names(value$formula), c('location', 'scale'))) {
            .cdrgam_cli_abort(paste0(
                path, ': distributional formula must be a mapping named ',
                'location and scale, in that order'
            ))
        }
        value$formula <- lapply(
            value$formula,
            .cdrgam_cli_canonical_formula,
            field=paste0(path, ': formula parameter')
        )
    } else {
        value$formula <- .cdrgam_cli_canonical_formula(
            value$formula, paste0(path, ': formula')
        )
    }
    if (!is.null(value$window)) {
        value$window <- unlist(value$window, use.names=FALSE)
        if (!is.numeric(value$window) || length(value$window) != 2L ||
                !is.finite(value$window[[1L]]) || is.na(value$window[[2L]]) ||
                value$window[[2L]] < value$window[[1L]]) {
            .cdrgam_cli_abort(paste0(
                path, ': window must contain minimum and maximum lag'
            ))
        }
    }
    .cdrgam_cli_validate_irf_defaults(value, path)
    if (is.null(value$fit)) value$fit <- list()
    .cdrgam_cli_check_keys(value$fit, .cdrgam_cli_fit_keys, paste0(path, ': fit'))
    if (!is.null(value$fit$backend) &&
            !(value$fit$backend %in% c('mgcv', 'block', 'sparse'))) {
        .cdrgam_cli_abort(paste0(path, ': fit.backend must be mgcv, block, or sparse'))
    }
    for (field in c('drop.unused.levels', 'center_predictors')) {
        setting <- value$fit[[field, exact=TRUE]]
        if (!is.null(setting) && (length(setting) != 1L ||
                !is.logical(setting) || is.na(setting))) {
            .cdrgam_cli_abort(paste0(
                path, ': fit.', field, ' must be true or false'
            ))
        }
    }
    if (!is.null(value$fit$link) && is.null(value$fit$family)) {
        .cdrgam_cli_abort(paste0(
            path, ': fit.link requires an explicit fit.family'
        ))
    }
    if (!is.null(value$fit$family)) {
        resolved_family <- tryCatch(
            .cdrgam_cli_core_family(value$fit$family, value$fit$link),
            error=function(error) .cdrgam_cli_abort(paste0(
                path, ': ', conditionMessage(error)
            ))
        )
        backend <- .cdrgam_cli_null(value$fit$backend, 'mgcv')
        gaussian_identity <- identical(resolved_family$family, 'gaussian') &&
            identical(resolved_family$link, 'identity')
        block_generalized <-
            (identical(resolved_family$family, 'binomial') &&
                identical(resolved_family$link, 'logit')) ||
            (identical(resolved_family$family, 'poisson') &&
                identical(resolved_family$link, 'log')) ||
            (identical(resolved_family$family, 'Gamma') &&
                identical(resolved_family$link, 'log'))
        distributional <- identical(resolved_family$family, 'gaulss')
        if (identical(backend, 'sparse') && !gaussian_identity &&
                !block_generalized && !distributional) {
            .cdrgam_cli_abort(paste0(
                path, ': fit.backend sparse currently supports ',
                'gaussian(identity), binomial(logit), poisson(log), ',
                'Gamma(log), or gaulss'
            ))
        }
        if (identical(backend, 'block') && !gaussian_identity &&
                !block_generalized && !distributional) {
            .cdrgam_cli_abort(paste0(
                path, ': fit.backend block currently supports ',
                'gaussian(identity), binomial(logit), poisson(log), ',
                'Gamma(log), or gaulss'
            ))
        }
    }
    family_name <- .cdrgam_cli_null(value$fit$family, 'gaussian')
    if (distributional_formula && !identical(family_name, 'gaulss')) {
        .cdrgam_cli_abort(paste0(
            path, ': a distributional formula requires fit.family gaulss'
        ))
    }
    if (identical(family_name, 'gaulss') && !distributional_formula) {
        .cdrgam_cli_abort(paste0(
            path, ': fit.family gaulss requires location and scale formulas'
        ))
    }
    if (identical(family_name, 'gaulss') &&
            identical(value$fit$engine, 'bam')) {
        .cdrgam_cli_abort(paste0(
            path, ': mgcv does not support gaulss with fit.engine bam; ',
            'use gam or omit fit.engine'
        ))
    }
    if (!is.null(value$autosimplify)) {
        value$autosimplify <- .cdrgam_cli_validate_autosimplify(
            value$autosimplify, paste0(path, ': autosimplify')
        )
    }
    attr(value, 'path') <- path
    value
}

.cdrgam_cli_visualization_presets <- c('irf-lag', 'irf-predictor')

# Expand a preset visualization into the query and render it stands for.
# Both presets show every ungrouped IRF with at most one predictor, one curve
# per term, with simultaneous intervals by default. `irf-lag` plots each
# term over lag at a predictor step (default mean + sd) relative to a
# reference (default mean), optionally adding irf(1). `irf-predictor` plots
# each term over its predictor values, relative to the reference, at a fixed
# lag (default 0). Axes the plot does not vary are held as `hold` says,
# by default at their training means. A partial `render` overrides the
# preset's render settings.
.cdrgam_cli_expand_preset <- function(value, path) {
    field <- paste0(path, ': preset')
    preset <- .cdrgam_cli_scalar_character(value$preset, field)
    if (!(preset %in% .cdrgam_cli_visualization_presets)) .cdrgam_cli_abort(paste0(
        field, ' must be one of ',
        paste(.cdrgam_cli_visualization_presets, collapse=', ')
    ))
    if (!is.null(value$query) || !is.null(value$layers) || !is.null(value$kind)) {
        .cdrgam_cli_abort(paste0(path, ': preset cannot be combined with query, layers, or kind'))
    }
    option_field <- paste0(path, ': options')
    options <- .cdrgam_cli_restore_yaml_keys(
        .cdrgam_cli_null(value$options, list()), c('FALSE'='n'), option_field
    )
    lag_plot <- identical(preset, 'irf-lag')
    .cdrgam_cli_check_keys(options, c(
        'terms', 'reference', 'hold', 'n', 'level', 'interval', 'unconditional',
        'points', if (lag_plot) c('step', 'irf1') else 'values'
    ), option_field)
    hold <- .cdrgam_cli_null(options$hold, list())
    .cdrgam_cli_check_keys(
        hold, c('time', if (!lag_plot) 'lag'), paste0(option_field, '.hold')
    )
    if (!is.null(options$irf1) && (!is.logical(options$irf1) ||
            length(options$irf1) != 1L || is.na(options$irf1))) {
        .cdrgam_cli_abort(paste0(option_field, '.irf1 must be true or false'))
    }
    terms <- options$terms
    if (is.null(terms) || is.list(terms)) {
        defaults <- list(grouped=FALSE, interacting=FALSE)
        if (!(lag_plot && isTRUE(options$irf1))) defaults$predictors <- '*'
        terms <- utils::modifyList(defaults, .cdrgam_cli_null(terms, list()))
    } else if (lag_plot && isTRUE(options$irf1)) {
        terms <- unique(c(as.character(terms), 'irf(1)'))
    }
    interval <- .cdrgam_cli_null(options$interval, 'simultaneous')
    uncertainty <- list(
        kind=interval, level=.cdrgam_cli_null(options$level, 0.95),
        unconditional=.cdrgam_cli_null(options$unconditional, FALSE)
    )
    if (!is.null(options$points)) uncertainty$points <- options$points
    n <- .cdrgam_cli_null(options$n, 200L)
    axes <- list(time=.cdrgam_cli_null(hold$time, 'mean'))
    if (lag_plot) {
        axes$lag <- list(grid='fitted', n=n)
        axes$predictors <- list('*'=.cdrgam_cli_null(options$step, 'mean + sd'))
        render <- list(
            geometry='line', mappings=list(x='lag', y='estimate', color='term'),
            interval='ribbon', palette='rainbow', xlab='Lag',
            ylab='Effect on linear predictor'
        )
    } else {
        axes$lag <- .cdrgam_cli_null(hold$lag, 0)
        axes$predictors <- list('*'=.cdrgam_cli_null(
            options$values, list(grid='fitted', n=n)
        ))
        render <- list(
            geometry='line',
            mappings=list(x='predictor_value', y='estimate', color='term', facet='term'),
            interval='ribbon', palette='rainbow', scales='free_x',
            xlab='Predictor value', ylab='Effect on linear predictor'
        )
    }
    value$query <- list(
        terms=terms, composition='term', axes=axes,
        reference=list('*'=.cdrgam_cli_null(options$reference, 'mean')),
        uncertainty=uncertainty, n=n
    )
    if (!is.null(value$render)) {
        if (!is.list(value$render)) .cdrgam_cli_abort(paste0(path, ': render must be a mapping'))
        if (is.list(value$render$mappings)) {
            value$render$mappings <- .cdrgam_cli_restore_yaml_keys(
                value$render$mappings, c('TRUE'='y'), paste0(path, ': render.mappings')
            )
        }
        render <- utils::modifyList(render, value$render)
    }
    value$render <- render
    value
}

.cdrgam_cli_validate_visualization <- function(value, path) {
    .cdrgam_cli_validate_schema(value, path)
    .cdrgam_cli_reject_definition_identity(value, 'visualization', path)
    .cdrgam_cli_check_keys(
        value, .cdrgam_cli_visualization_keys,
        path, c('schema', 'model')
    )
    value$model <- .cdrgam_cli_name(value$model, paste0(path, ': model'))
    if (!is.null(value$options) && is.null(value$preset)) {
        .cdrgam_cli_abort(paste0(path, ': options requires preset'))
    }
    if (!is.null(value$preset)) value <- .cdrgam_cli_expand_preset(value, path)
    legacy <- !is.null(value$kind)
    if (legacy) value$kind <- match.arg(
        .cdrgam_cli_scalar_character(value$kind, paste0(path, ': kind')),
        'booklet'
    )
    if (legacy && (!is.null(value$query) || !is.null(value$layers) ||
            !is.null(value$render))) {
        .cdrgam_cli_abort(paste0(path, ': booklet fields cannot be combined with query or render'))
    }
    if (legacy && !is.null(value$lines)) {
        .cdrgam_cli_abort(paste0(path, ': booklet fields cannot be combined with lines'))
    }
    if (!is.null(value$lines)) return(.cdrgam_cli_validate_lines_visualization(value, path))
    if (!legacy && (is.null(value$query) || is.null(value$render))) {
        .cdrgam_cli_abort(paste0(
            path, ': effect visualizations require render and either query or lines'
        ))
    }
    if (!legacy && (!is.null(value$predictions) || !is.null(value$pages))) {
        .cdrgam_cli_abort(paste0(
            path, ': predictions and pages are only valid for booklet visualizations'
        ))
    }
    if (!is.null(value$predictions)) {
        if (!is.character(value$predictions) || !length(value$predictions) ||
                anyNA(value$predictions)) {
            .cdrgam_cli_abort(paste0(path, ': predictions must be a nonempty string list'))
        }
        value$predictions <- vapply(
            value$predictions, .cdrgam_cli_name, character(1),
            field=paste0(path, ': predictions')
        )
    }
    if (!is.null(value$pages)) {
        value$pages <- .cdrgam_cli_positive_integer(value$pages, paste0(path, ': pages'))
    }
    if (!legacy) {
        value$query <- .cdrgam_cli_validate_effect_query(
            value$query, paste0(path, ': query')
        )
        if (!is.null(value$layers)) {
            if (!is.list(value$layers) || !length(value$layers) ||
                    any(!vapply(value$layers, is.list, logical(1)))) {
                .cdrgam_cli_abort(paste0(path, ': layers must be a nonempty list'))
            }
            ids <- character(length(value$layers))
            for (index in seq_along(value$layers)) {
                field <- paste0(path, ': layers[[', index, ']]')
                layer <- value$layers[[index]]
                .cdrgam_cli_check_keys(
                    layer,
                    c('id', 'composition', 'grouping', 'groups', 'interval', 'style'),
                    field, 'id'
                )
                layer$id <- .cdrgam_cli_name(layer$id, paste0(field, '.id'))
                if (!is.null(layer$composition)) layer$composition <- match.arg(
                    layer$composition, c('term', 'total')
                )
                if (!is.null(layer$grouping)) layer$grouping <- match.arg(
                    layer$grouping, c('population', 'deviation', 'conditional')
                )
                if (!is.null(layer$groups)) {
                    layer$groups <- as.character(unlist(layer$groups, use.names=FALSE))
                }
                if (!is.null(layer$interval)) layer$interval <- match.arg(
                    layer$interval, c('ribbon', 'lines', 'errorbar', 'none')
                )
                if (!is.null(layer$style)) {
                    .cdrgam_cli_check_keys(
                        layer$style, c('color', 'fill', 'alpha', 'linewidth'),
                        paste0(field, '.style')
                    )
                    for (number in intersect(c('alpha', 'linewidth'), names(layer$style))) {
                        if (!is.numeric(layer$style[[number]]) ||
                                length(layer$style[[number]]) != 1L ||
                                !is.finite(layer$style[[number]])) {
                            .cdrgam_cli_abort(paste0(field, '.style.', number, ' must be numeric'))
                        }
                    }
                    for (name in intersect(c('color', 'fill'), names(layer$style))) {
                        layer$style[[name]] <- .cdrgam_cli_scalar_character(
                            layer$style[[name]], paste0(field, '.style.', name)
                        )
                    }
                }
                value$layers[[index]] <- layer
                ids[[index]] <- layer$id
            }
            if (anyDuplicated(ids)) .cdrgam_cli_abort(paste0(path, ': layer ids must be unique'))
        }
        value$render <- .cdrgam_cli_validate_render(
            value$render, paste0(path, ': render')
        )
        # Surfaces have no per-layer interval display, so their layers keep
        # accepting the line intervals.
        suitable <- if (value$render$geometry %in% .cdrgam_cli_surface_geometries) {
            c('ribbon', 'lines', 'none')
        } else .cdrgam_cli_geometry_intervals(value$render$geometry)
        for (index in seq_along(value$layers)) {
            interval <- value$layers[[index]]$interval
            if (is.null(interval) || interval %in% suitable) next
            .cdrgam_cli_abort(paste0(
                path, ': layers[[', index, ']].interval ', interval,
                ' does not suit ', value$render$geometry, ' geometry'
            ))
        }
    }
    attr(value, 'path') <- path
    value
}

# The query fields a line may set, and that the definition's `query` may
# set for every line to inherit.
.cdrgam_cli_line_query_fields <- c(
    'composition', 'grouping', 'groups', 'axes', 'reference', 'test', 'uncertainty', 'n'
)

# A line's query fields over the inherited defaults. A line's value replaces
# the default for the same field, except that `axes` and `reference` are
# merged per axis (axes.predictors per predictor) and `uncertainty` per
# setting, so a line can change one axis and inherit the others.
.cdrgam_cli_inherit_query <- function(defaults, line) {
    merged <- defaults
    per_key <- function(base, override) {
        if (is.null(base)) return(override)
        if (is.null(override)) return(base)
        for (key in names(override)) base[[key]] <- override[[key]]
        base
    }
    for (name in intersect(.cdrgam_cli_line_query_fields, names(line))) {
        value <- line[[name]]
        merged[[name]] <- switch(
            name,
            axes={
                axes <- per_key(merged$axes, value[setdiff(names(value), 'predictors')])
                if (!is.null(value$predictors)) {
                    axes$predictors <- per_key(merged$axes$predictors, value$predictors)
                }
                axes
            },
            reference=, uncertainty=per_key(merged[[name]], value),
            value
        )
    }
    merged
}

# A visualization of `lines`: each line is one effect query for one term,
# drawn on a shared plot. The definition's `model` and `query` give
# defaults that every line inherits (see .cdrgam_cli_inherit_query()) and
# may override. Each line has an optional `id` (default line1, line2, ...),
# `label` (default its term, with its model when that differs from the
# definition's), and `model`, and a required `term`, the exact term label.
# `render.mappings` defaults to the line's horizontal axis, the estimate,
# and color by line; the columns `line` and `.line_x` are available to
# mappings. Layers are not used: each line sets its own composition and
# grouping.
.cdrgam_cli_validate_lines_visualization <- function(value, path) {
    if (!is.null(value$layers)) .cdrgam_cli_abort(paste0(
        path, ': lines set their own composition and grouping; remove layers'
    ))
    if (is.null(value$render)) .cdrgam_cli_abort(paste0(
        path, ': effect visualizations require render and either query or lines'
    ))
    lines <- value$lines
    if (!is.list(lines) || !length(lines) || !is.null(names(lines)) ||
            any(!vapply(lines, is.list, logical(1)))) {
        .cdrgam_cli_abort(paste0(path, ': lines must be a nonempty list of mappings'))
    }
    defaults <- .cdrgam_cli_null(value$query, list())
    if (!is.list(defaults)) .cdrgam_cli_abort(paste0(path, ': query must be a mapping'))
    defaults <- .cdrgam_cli_restore_yaml_keys(defaults, c('FALSE'='n'), paste0(path, ': query'))
    if (!is.null(defaults$terms)) .cdrgam_cli_abort(paste0(
        path, ': query.terms cannot be combined with lines; give each line its term'
    ))
    .cdrgam_cli_check_keys(defaults, .cdrgam_cli_line_query_fields, paste0(path, ': query'))
    ids <- character(length(lines))
    for (index in seq_along(lines)) {
        field <- paste0(path, ': lines[[', index, ']]')
        line <- .cdrgam_cli_restore_yaml_keys(lines[[index]], c('FALSE'='n'), field)
        .cdrgam_cli_check_keys(
            line, c('id', 'label', 'model', 'term', .cdrgam_cli_line_query_fields),
            field, 'term'
        )
        term <- .cdrgam_cli_scalar_character(line$term, paste0(field, '.term'))
        model <- .cdrgam_cli_name(
            .cdrgam_cli_null(line$model, value$model), paste0(field, '.model')
        )
        id <- .cdrgam_cli_name(
            .cdrgam_cli_null(line$id, paste0('line', index)), paste0(field, '.id')
        )
        label <- if (is.null(line$label)) {
            if (identical(model, value$model)) term else paste0(model, ': ', term)
        } else .cdrgam_cli_scalar_character(line$label, paste0(field, '.label'))
        query <- .cdrgam_cli_inherit_query(defaults, line)
        query$terms <- list(names=term, match='exact')
        query <- .cdrgam_cli_validate_effect_query(query, paste0(field, ' query'))
        lines[[index]] <- list(id=id, label=label, model=model, query=query)
        ids[[index]] <- id
    }
    if (anyDuplicated(ids)) .cdrgam_cli_abort(paste0(path, ': line ids must be unique'))
    value$query <- NULL
    value$lines <- lines
    if (is.list(value$render) && is.null(value$render$mappings)) {
        value$render$mappings <- .cdrgam_cli_lines_mappings(value$render$statistic)
    }
    value$render <- .cdrgam_cli_validate_render(value$render, paste0(path, ': render'))
    if (value$render$geometry %in% .cdrgam_cli_surface_geometries) .cdrgam_cli_abort(
        paste0(path, ': lines are drawn with line, point, or bar geometry')
    )
    attr(value, 'path') <- path
    value
}

.cdrgam_cli_restore_yaml_keys <- function(value, aliases, field) {
    if (!is.list(value) || is.null(names(value))) return(value)
    for (parsed in intersect(names(aliases), names(value))) {
        canonical <- aliases[[parsed]]
        if (canonical %in% names(value)) {
            .cdrgam_cli_abort(paste0(
                field, ' defines ', canonical,
                ' twice; quote the key as "', canonical, '" in YAML'
            ))
        }
        names(value)[names(value) == parsed] <- canonical
    }
    value
}

.cdrgam_cli_validate_value <- function(value, field, lag) {
    if (is.numeric(value) && length(value) == 1L && is.finite(value)) {
        return(as.numeric(value))
    }
    .cdrgam_cli_value_parse(value, field, lag=lag)
    trimws(value)
}

# `pointwise` admits peak-pointwise and peak-pointwise-neg, as a string or
# as `at`, for a query's fixed lag.
.cdrgam_cli_validate_axis_request <- function(value, field, lag=FALSE, pointwise=FALSE) {
    if (is.numeric(value)) return(as.numeric(value))
    if (pointwise && !is.null(.cdrgam_cli_pointwise_direction(value))) {
        return(if (is.list(value)) list(at=trimws(value$at)) else trimws(value))
    }
    if (is.character(value) && length(value) == 1L) {
        return(.cdrgam_cli_validate_value(value, field, lag))
    }
    if (!is.list(value)) .cdrgam_cli_abort(paste0(
        field, ' must be numeric, a value expression, or a mapping'
    ))
    value <- .cdrgam_cli_restore_yaml_keys(value, c('FALSE'='n'), field)
    .cdrgam_cli_check_keys(
        value, c('at', 'values', 'quantiles', 'grid', 'range', 'n'), field
    )
    modes <- intersect(c('at', 'values', 'quantiles', 'grid', 'range'), names(value))
    if (length(modes) != 1L) .cdrgam_cli_abort(paste0(
        field, ' must define exactly one of at, values, quantiles, grid, or range'
    ))
    if (is.character(value$at)) {
        value$at <- .cdrgam_cli_validate_value(value$at, paste0(field, '.at'), lag)
    } else if (!is.null(value$at)) {
        if (is.list(value$at)) {
            .cdrgam_cli_check_keys(
                value$at, c('summary', 'offset-sd'), paste0(field, '.at'), 'summary'
            )
            value$at$summary <- match.arg(value$at$summary, c('mean', 'median'))
            if (!is.null(value$at$`offset-sd`) &&
                    (!is.numeric(value$at$`offset-sd`) ||
                     length(value$at$`offset-sd`) != 1L ||
                     !is.finite(value$at$`offset-sd`))) {
                .cdrgam_cli_abort(paste0(field, '.at.offset-sd must be numeric'))
            }
        } else {
            value$at <- as.numeric(value$at)
            if (!length(value$at) || any(!is.finite(value$at))) {
                .cdrgam_cli_abort(paste0(field, '.at must contain finite numbers'))
            }
        }
    }
    if (!is.null(value$values) && any(vapply(value$values, is.character, logical(1)))) {
        entries <- as.list(unlist(value$values, use.names=FALSE))
        if (!length(entries)) .cdrgam_cli_abort(paste0(field, '.values must not be empty'))
        value$values <- vapply(entries, function(entry) {
            as.character(.cdrgam_cli_validate_value(entry, paste0(field, '.values'), lag))
        }, character(1))
    }
    if (!is.null(value$range)) {
        entries <- as.list(unlist(value$range, use.names=FALSE))
        if (length(entries) != 2L) .cdrgam_cli_abort(paste0(
            field, '.range must give a lower and an upper value'
        ))
        value$range <- lapply(entries, .cdrgam_cli_validate_value,
            field=paste0(field, '.range'), lag=lag)
    }
    for (name in intersect(c('values', 'quantiles'), names(value))) {
        if (is.character(value[[name]])) next
        value[[name]] <- as.numeric(unlist(value[[name]], use.names=FALSE))
        if (!length(value[[name]]) || any(!is.finite(value[[name]]))) {
            .cdrgam_cli_abort(paste0(field, '.', name, ' must contain finite numbers'))
        }
    }
    if (!is.null(value$quantiles) && any(value$quantiles < 0 | value$quantiles > 1)) {
        .cdrgam_cli_abort(paste0(field, '.quantiles must lie between zero and one'))
    }
    if (!is.null(value$grid) && !identical(value$grid, 'fitted')) {
        .cdrgam_cli_abort(paste0(field, '.grid must be fitted'))
    }
    if (!is.null(value$n)) {
        value$n <- .cdrgam_cli_positive_integer(value$n, paste0(field, '.n'))
        if (value$n < 2L) .cdrgam_cli_abort(paste0(field, '.n must be at least two'))
    }
    value
}

.cdrgam_cli_validate_effect_query <- function(value, field) {
    if (!is.list(value)) .cdrgam_cli_abort(paste0(field, ' must be a mapping'))
    value <- .cdrgam_cli_restore_yaml_keys(value, c('FALSE'='n'), field)
    .cdrgam_cli_check_keys(
        value,
        c(
            'terms', 'composition', 'grouping', 'groups', 'axes', 'reference',
            'test', 'uncertainty', 'n'
        ),
        field
    )
    if (!is.null(value$terms)) {
        if (is.character(value$terms)) {
            value$terms <- as.character(value$terms)
        } else if (is.list(value$terms)) {
            .cdrgam_cli_check_keys(
                value$terms, c('names', 'predictors', 'match', 'grouped', 'interacting'),
                paste0(field, '.terms')
            )
            for (name in intersect(c('names', 'predictors'), names(value$terms))) {
                value$terms[[name]] <- as.character(unlist(
                    value$terms[[name]], use.names=FALSE
                ))
            }
            if (!is.null(value$terms$match)) value$terms$match <- match.arg(
                value$terms$match, c('contains', 'exact')
            )
            for (name in intersect(c('grouped', 'interacting'), names(value$terms))) {
                flag <- value$terms[[name]]
                if (!is.logical(flag) || length(flag) != 1L || is.na(flag)) {
                    .cdrgam_cli_abort(paste0(field, '.terms.', name, ' must be true or false'))
                }
            }
        } else .cdrgam_cli_abort(paste0(field, '.terms must be labels or a mapping'))
    }
    value$composition <- match.arg(
        .cdrgam_cli_null(value$composition, 'term'), c('term', 'total')
    )
    value$grouping <- match.arg(
        .cdrgam_cli_null(value$grouping, 'population'),
        c('population', 'deviation', 'conditional')
    )
    if (!is.null(value$groups)) value$groups <- as.character(unlist(
        value$groups, use.names=FALSE
    ))
    if (is.null(value$axes)) value$axes <- list()
    if (!is.list(value$axes)) .cdrgam_cli_abort(paste0(field, '.axes must be a mapping'))
    .cdrgam_cli_check_keys(value$axes, c('lag', 'time', 'predictors'), paste0(field, '.axes'))
    for (name in intersect(c('lag', 'time'), names(value$axes))) {
        value$axes[[name]] <- .cdrgam_cli_validate_axis_request(
            value$axes[[name]], paste0(field, '.axes.', name), lag=identical(name, 'lag'),
            pointwise=identical(name, 'lag')
        )
    }
    if (!is.null(value$axes$predictors)) {
        if (!is.list(value$axes$predictors) || is.null(names(value$axes$predictors)) ||
                any(!nzchar(names(value$axes$predictors)))) {
            .cdrgam_cli_abort(paste0(field, '.axes.predictors must be a named mapping'))
        }
        for (name in names(value$axes$predictors)) {
            value$axes$predictors[[name]] <- .cdrgam_cli_validate_axis_request(
                value$axes$predictors[[name]],
                paste0(field, '.axes.predictors.', name)
            )
        }
    }
    if (!is.null(value$reference)) {
        if (!is.list(value$reference) || !length(value$reference) ||
                is.null(names(value$reference)) || any(!nzchar(names(value$reference))) ||
                anyDuplicated(names(value$reference))) {
            .cdrgam_cli_abort(paste0(field, '.reference must be a nonempty named mapping'))
        }
        for (name in names(value$reference)) {
            if (identical(value$reference[[name]], 'default')) {
                if (name %in% c('lag', 'time')) .cdrgam_cli_abort(paste0(
                    field, '.reference.', name, ' has no model default; give a value'
                ))
                next
            }
            request <- .cdrgam_cli_validate_axis_request(
                value$reference[[name]], paste0(field, '.reference.', name),
                lag=identical(name, 'lag')
            )
            single <- (is.numeric(request) && length(request) == 1L) ||
                (is.character(request) && length(request) == 1L) ||
                (is.list(request) && !is.null(request$at) &&
                 (is.list(request$at) || length(request$at) == 1L)) ||
                (is.list(request) && length(request$values) == 1L) ||
                (is.list(request) && length(request$quantiles) == 1L)
            if (!single) .cdrgam_cli_abort(paste0(
                field, '.reference.', name, ' must resolve to one value'
            ))
            value$reference[[name]] <- request
        }
    }
    if (!is.null(value$test) && (!is.logical(value$test) ||
            length(value$test) != 1L || is.na(value$test))) {
        .cdrgam_cli_abort(paste0(field, '.test must be true or false'))
    }
    if (is.null(value$uncertainty)) value$uncertainty <- list()
    .cdrgam_cli_check_keys(
        value$uncertainty, c('level', 'kind', 'unconditional', 'points', 'peak_draws'),
        paste0(field, '.uncertainty')
    )
    # Left unset unless given, so that existing queries keep their identity;
    # execution then uses .cdrgam_cli_peak_draws.
    draws <- value$uncertainty$peak_draws
    if (!is.null(draws)) {
        if (!is.numeric(draws) || length(draws) != 1L || !is.finite(draws) ||
                draws < 0 || draws %% 1 != 0 || draws > .Machine$integer.max) {
            .cdrgam_cli_abort(paste0(
                field, '.uncertainty.peak_draws must be zero or a positive integer'
            ))
        }
        value$uncertainty$peak_draws <- as.integer(draws)
    }
    value$uncertainty$level <- .cdrgam_cli_null(value$uncertainty$level, 0.95)
    if (!is.numeric(value$uncertainty$level) || length(value$uncertainty$level) != 1L ||
            !is.finite(value$uncertainty$level) || value$uncertainty$level <= 0 ||
            value$uncertainty$level >= 1) {
        .cdrgam_cli_abort(paste0(field, '.uncertainty.level must lie between zero and one'))
    }
    value$uncertainty$kind <- .cdrgam_cli_null(value$uncertainty$kind, 'pointwise')
    if (!(identical(value$uncertainty$kind, 'pointwise') ||
            identical(value$uncertainty$kind, 'simultaneous'))) {
        .cdrgam_cli_abort(paste0(
            field, '.uncertainty.kind must be pointwise or simultaneous'
        ))
    }
    if (identical(value$uncertainty$kind, 'simultaneous')) {
        value$uncertainty$points <- .cdrgam_cli_positive_integer(
            .cdrgam_cli_null(value$uncertainty$points, 40L),
            paste0(field, '.uncertainty.points')
        )
        if (value$uncertainty$points < 2L) .cdrgam_cli_abort(paste0(
            field, '.uncertainty.points must be at least two'
        ))
    } else if (!is.null(value$uncertainty$points)) {
        .cdrgam_cli_abort(paste0(
            field, '.uncertainty.points requires kind simultaneous'
        ))
    }
    value$uncertainty$unconditional <- .cdrgam_cli_null(
        value$uncertainty$unconditional, FALSE
    )
    if (!is.logical(value$uncertainty$unconditional) ||
            length(value$uncertainty$unconditional) != 1L ||
            is.na(value$uncertainty$unconditional)) {
        .cdrgam_cli_abort(paste0(field, '.uncertainty.unconditional must be true or false'))
    }
    value$n <- .cdrgam_cli_positive_integer(.cdrgam_cli_null(value$n, 200L), paste0(field, '.n'))
    if (value$n < 2L) .cdrgam_cli_abort(paste0(field, '.n must be at least two'))
    if (!is.null(.cdrgam_cli_pointwise_direction(value$axes$lag))) {
        lag <- if (is.list(value$axes$lag)) value$axes$lag$at else value$axes$lag
        if (isTRUE(value$test)) .cdrgam_cli_abort(paste0(
            field, '.axes.lag ', lag, ' cannot be combined with test'
        ))
    }
    value
}

.cdrgam_cli_validate_comparison <- function(value, path) {
    .cdrgam_cli_validate_schema(value, path)
    .cdrgam_cli_reject_definition_identity(value, 'comparison', path)
    .cdrgam_cli_check_keys(
        value, .cdrgam_cli_comparison_keys, path, c('schema', 'models', 'methods')
    )
    if (!is.character(value$models) || length(value$models) < 2L) {
        .cdrgam_cli_abort(paste0(path, ': models must contain at least two names'))
    }
    value$models <- vapply(
        value$models, .cdrgam_cli_name, character(1), field=paste0(path, ': models')
    )
    if (!is.character(value$methods) || !length(value$methods)) {
        .cdrgam_cli_abort(paste0(path, ': methods must be a nonempty string list'))
    }
    unsupported <- setdiff(value$methods, c('mse', 'mae'))
    if (length(unsupported)) {
        .cdrgam_cli_abort(paste0(
            path, ': unsupported comparison methods: ',
            paste(unique(unsupported), collapse=', ')
        ))
    }
    if (!is.null(value$evaluation)) {
        .cdrgam_cli_check_keys(
            value$evaluation, c('dataset', 'row_id'), paste0(path, ': evaluation'),
            c('dataset', 'row_id')
        )
        .cdrgam_cli_name(value$evaluation$dataset, paste0(path, ': evaluation.dataset'))
        .cdrgam_cli_scalar_character(
            value$evaluation$row_id, paste0(path, ': evaluation.row_id')
        )
    }
    attr(value, 'path') <- path
    value
}

.cdrgam_cli_read_project_definition <- function(project=NULL, checkout=NULL) {
    root <- find_cdrgam_project(project, checkout)
    project_path <- file.path(root, .cdrgam_cli_marker)
    definition <- .cdrgam_cli_validate_project(
        .cdrgam_cli_read_yaml(project_path), project_path
    )
    definition$project$name <- basename(root)
    list(root=root, definition=definition)
}

.cdrgam_cli_read_definitions <- function(project=NULL, check_sources=TRUE, checkout=NULL) {
    project_record <- .cdrgam_cli_read_project_definition(project, checkout)
    root <- project_record$root
    project <- project_record$definition
    read_kind <- function(directory, validator, ...) {
        files <- .cdrgam_cli_definition_files(root, directory)
        type <- switch(
            directory,
            datasets='dataset', models='model',
            visualizations='visualization', comparisons='comparison',
            tests='test'
        )
        values <- lapply(files, function(path) {
            value <- validator(.cdrgam_cli_read_yaml(path), path, ...)
            expected <- sub('\\.ya?ml$', '', basename(path))
            .cdrgam_cli_assign_definition_identity(
                value, type, expected, path
            )
        })
        if (!length(values)) return(list())
        names(values) <- sub('\\.ya?ml$', '', basename(files))
        values
    }
    datasets <- read_kind('datasets', .cdrgam_cli_validate_dataset,
        root=root, check_exists=check_sources)
    models <- read_kind('models', .cdrgam_cli_validate_model)
    visualizations <- read_kind('visualizations', .cdrgam_cli_validate_visualization)
    comparisons <- read_kind('comparisons', .cdrgam_cli_validate_comparison)
    tests <- read_kind('tests', .cdrgam_cli_validate_test)
    model_datasets <- unique(unlist(lapply(models, function(value) {
        unlist(value$datasets, use.names=FALSE)
    })))
    missing_datasets <- setdiff(model_datasets, names(datasets))
    if (length(missing_datasets)) {
        .cdrgam_cli_abort(paste0(
            'Models reference missing datasets: ', paste(unique(missing_datasets), collapse=', ')
        ))
    }
    missing_visualization_models <- setdiff(
        vapply(visualizations, `[[`, character(1), 'model'), names(models)
    )
    if (length(missing_visualization_models)) {
        .cdrgam_cli_abort(paste0(
            'Visualizations reference missing models: ',
            paste(unique(missing_visualization_models), collapse=', ')
        ))
    }
    comparison_models <- unique(unlist(lapply(comparisons, `[[`, 'models')))
    missing_models <- setdiff(comparison_models, names(models))
    if (length(missing_models)) {
        .cdrgam_cli_abort(paste0(
            'Comparisons reference missing models: ', paste(missing_models, collapse=', ')
        ))
    }
    missing_test_models <- setdiff(
        vapply(tests, `[[`, character(1), 'model'), names(models)
    )
    if (length(missing_test_models)) {
        .cdrgam_cli_abort(paste0(
            'Tests reference missing models: ',
            paste(unique(missing_test_models), collapse=', ')
        ))
    }
    list(
        root=root, project=project, datasets=datasets, models=models,
        visualizations=visualizations, comparisons=comparisons, tests=tests,
        site=.cdrgam_cli_site(checkout)
    )
}
