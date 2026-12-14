.cdrgam_cli_abort <- function(message, call.=FALSE) {
    stop(message, call.=call.)
}

.cdrgam_cli_progress_context <- function(enabled=TRUE) {
    context <- new.env(parent=emptyenv())
    context$enabled <- isTRUE(enabled) &&
        !identical(getOption('cdrgam.cli.progress', TRUE), FALSE)
    context$terminal <- context$enabled && isatty(stderr())
    context$index <- 0L
    context$started <- Sys.time()
    context$open <- FALSE
    context
}

# Braille frames and per-frame interval match nro's terminal spinner. R has no
# background thread to redraw the line, so the frame is chosen from elapsed
# time at each update; the animation advances at nro's rate whenever updates
# arrive.
.cdrgam_cli_spinner_frames <- c(
    '\u280b', '\u2819', '\u2839', '\u2838', '\u283c',
    '\u2834', '\u2826', '\u2827', '\u2807', '\u280f'
)
.cdrgam_cli_spinner_interval <- 0.08

.cdrgam_cli_progress_frame <- function(context, now=Sys.time()) {
    elapsed <- max(0, as.numeric(difftime(now, context$started, units='secs')))
    frames <- .cdrgam_cli_spinner_frames
    frames[[(floor(elapsed / .cdrgam_cli_spinner_interval) %% length(frames)) + 1L]]
}

.cdrgam_cli_progress <- function(context, stage, pulse=FALSE) {
    if (is.null(context) || !isTRUE(context$enabled)) return(invisible(FALSE))
    stage <- .cdrgam_cli_scalar_character(stage, 'progress stage')
    context$index <- context$index + 1L
    if (!isTRUE(context$terminal)) {
        if (!isTRUE(pulse)) message('cdrgam run: ', stage)
        return(invisible(TRUE))
    }
    cat(
        '\r\u001b[2K', .cdrgam_cli_progress_frame(context), ' cdrgam run: ', stage,
        sep='', file=stderr()
    )
    flush(stderr())
    context$open <- TRUE
    invisible(TRUE)
}

.cdrgam_cli_progress_finish <- function(context, stage=NULL) {
    if (is.null(context) || !isTRUE(context$enabled)) return(invisible(FALSE))
    if (!is.null(stage)) .cdrgam_cli_progress(context, stage)
    if (isTRUE(context$terminal) && isTRUE(context$open)) {
        cat('\n', file=stderr())
        flush(stderr())
        context$open <- FALSE
    }
    invisible(TRUE)
}

.cdrgam_cli_scalar_character <- function(value, field, allow_empty=FALSE) {
    if (!is.character(value) || length(value) != 1L || is.na(value) ||
            (!allow_empty && !nzchar(value))) {
        .cdrgam_cli_abort(paste0(field, ' must be a character scalar'))
    }
    value
}

.cdrgam_cli_scalar_logical <- function(value, field) {
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
        .cdrgam_cli_abort(paste0(field, ' must be true or false'))
    }
    value
}

.cdrgam_cli_check_keys <- function(value, allowed, field, required=character()) {
    if (!is.list(value) || (length(value) && is.null(names(value)))) {
        .cdrgam_cli_abort(paste0(field, ' must be a mapping'))
    }
    unknown <- setdiff(names(value), allowed)
    if (length(unknown)) {
        .cdrgam_cli_abort(paste0(
            field, ' contains unknown field', if (length(unknown) == 1L) '' else 's',
            ': ', paste(unknown, collapse=', '),
            '. Allowed fields: ', paste(allowed, collapse=', ')
        ))
    }
    missing <- setdiff(required, names(value))
    if (length(missing)) {
        .cdrgam_cli_abort(paste0(
            field, ' is missing required field', if (length(missing) == 1L) '' else 's',
            ': ', paste(missing, collapse=', ')
        ))
    }
    invisible(value)
}

.cdrgam_cli_name <- function(value, field='name') {
    value <- .cdrgam_cli_scalar_character(value, field)
    if (!grepl('^[a-z][a-z0-9-]*$', value)) {
        .cdrgam_cli_abort(paste0(
            field, ' must begin with a lowercase letter and contain only ',
            'lowercase letters, digits, and hyphens; underscores are reserved'
        ))
    }
    if (grepl('^(con|prn|aux|nul|com[1-9]|lpt[1-9])$', value)) {
        .cdrgam_cli_abort(paste0(
            field, ' is reserved as a device name on Windows: ', value
        ))
    }
    value
}

.cdrgam_cli_positive_integer <- function(value, field) {
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
            !is.finite(value) || value < 1 || value %% 1 != 0 ||
            value > .Machine$integer.max) {
        .cdrgam_cli_abort(paste0(field, ' must be a positive integer'))
    }
    as.integer(value)
}

.cdrgam_cli_normalize_path <- function(path, must_work=FALSE) {
    if (isTRUE(must_work)) return(as.character(fs::path_real(path)))
    normalized <- vapply(path, function(value) {
        absolute <- fs::path_abs(fs::path_expand(value))
        current <- absolute
        suffix <- character()
        repeat {
            exists <- fs::file_exists(current) || fs::dir_exists(current) ||
                fs::link_exists(current)
            if (exists) break
            parent <- fs::path_dir(current)
            if (identical(as.character(parent), as.character(current))) break
            suffix <- c(as.character(fs::path_file(current)), suffix)
            current <- parent
        }
        prefix <- if (exists) fs::path_real(current) else current
        resolved <- if (length(suffix)) {
            do.call(fs::path, c(list(prefix), as.list(suffix)))
        } else {
            prefix
        }
        as.character(fs::path_norm(resolved))
    }, character(1), USE.NAMES=FALSE)
    names(normalized) <- names(path)
    normalized
}

.cdrgam_cli_os_type <- function() {
    .cdrgam_cli_null(getOption('cdrgam.cli.os_type'), .Platform$OS.type)
}

.cdrgam_cli_is_windows <- function() {
    identical(.cdrgam_cli_os_type(), 'windows')
}

.cdrgam_cli_host_name <- function() {
    .cdrgam_cli_null(unname(Sys.info()[['nodename']]), '')
}

.cdrgam_cli_same_host <- function(left, right=.cdrgam_cli_host_name()) {
    if (!is.character(left) || length(left) != 1L || is.na(left) ||
            !is.character(right) || length(right) != 1L || is.na(right)) {
        return(FALSE)
    }
    identical(tolower(left), tolower(right))
}

# Process start times are stored as strings: YAML keeps about 8 significant
# digits of a number, which rounds a Unix time by up to 50 seconds.
.cdrgam_cli_process_started <- function(pid=Sys.getpid()) {
    tryCatch(
        sprintf('%.3f', as.numeric(ps::ps_create_time(ps::ps_handle(as.integer(pid))))),
        error=function(error) NA_character_
    )
}

# Tolerance for comparing a recorded start time with the process's own. Values
# recorded as numbers by earlier versions were rounded to 8 significant digits.
.cdrgam_cli_start_time_tolerance <- function(started) {
    if (is.character(started)) return(0.01)
    max(0.01, 10^(floor(log10(abs(started))) - 7))
}

.cdrgam_cli_process_alive <- function(pid, started=NULL) {
    pid <- suppressWarnings(as.integer(pid))
    if (length(pid) != 1L || is.na(pid) || pid < 1L) return(FALSE)
    expected <- NULL
    if (!is.null(started)) {
        expected <- suppressWarnings(as.numeric(started))
        if (length(expected) != 1L || is.na(expected)) return(NA)
    }
    tryCatch({
        handle <- ps::ps_handle(pid)
        if (!isTRUE(ps::ps_is_running(handle))) return(FALSE)
        if (is.null(expected)) return(TRUE)
        actual <- as.numeric(ps::ps_create_time(handle))
        abs(actual - expected) <= .cdrgam_cli_start_time_tolerance(started)
    }, error=function(error) {
        if (inherits(error, 'no_such_process')) return(FALSE)
        # A process owned by another user cannot be one of this user's
        # workers, even though its state cannot be inspected.
        owner <- tryCatch(
            file.info(file.path('/proc', pid))$uname,
            error=function(e) NA_character_
        )
        if (is.character(owner) && length(owner) == 1L && !is.na(owner) &&
                !identical(owner, Sys.info()[['effective_user']])) {
            return(FALSE)
        }
        NA
    })
}

.cdrgam_cli_process_run <- function(
        command, arguments=character(), timeout=Inf, stdin=NULL,
        stdout='|', stderr='|', cleanup_tree=FALSE
) {
    if (cleanup_tree && is.finite(timeout) && is.null(stdin) &&
            identical(stdout, '|') && identical(stderr, '|')) {
        return(tryCatch(
            .cdrgam_cli_process_run_tree(command, arguments, timeout),
            error=function(error) NULL
        ))
    }
    tryCatch(
        processx::run(
            command, arguments, error_on_status=FALSE, timeout=timeout,
            stdin=stdin, stdout=stdout, stderr=stderr,
            cleanup_tree=cleanup_tree, windows_hide_window=TRUE
        ),
        error=function(error) NULL
    )
}

# Runs a command and stops it with its descendants on timeout, so a wrapper
# script's children cannot hold its output open. processx::run() with
# cleanup_tree=TRUE does the same but leaks about 1 KB on every call, which
# grows the long-lived root scheduler that polls Slurm every few seconds.
# Here the process tree is inspected only when the timeout expires.
.cdrgam_cli_process_run_tree <- function(command, arguments, timeout) {
    process <- processx::process$new(
        command, arguments, stdout='|', stderr='|', cleanup=TRUE,
        windows_hide_window=TRUE
    )
    started <- Sys.time()
    stdout <- character()
    stderr <- character()
    timed_out <- FALSE
    repeat {
        remaining <- timeout -
            1000 * as.numeric(difftime(Sys.time(), started, units='secs'))
        if (remaining <= 0) {
            timed_out <- TRUE
            process$kill_tree()
            break
        }
        process$poll_io(as.integer(ceiling(min(200, remaining))))
        stdout <- c(stdout, process$read_output())
        stderr <- c(stderr, process$read_error())
        if (!process$is_incomplete_output() && !process$is_incomplete_error()) break
    }
    process$wait(1000)
    if (process$is_alive()) process$kill()
    list(
        status=process$get_exit_status(),
        stdout=paste(stdout, collapse=''),
        stderr=paste(stderr, collapse=''),
        timeout=timed_out
    )
}

.cdrgam_cli_process_pager <- function(
        command, arguments=character(), runner=base::system2
) {
    status <- tryCatch(
        runner(command, vapply(arguments, shQuote, character(1))),
        error=function(error) NA_integer_
    )
    if (is.null(status)) status <- 0L
    list(status=as.integer(status[[1L]]))
}

.cdrgam_cli_absolute_path <- function(path) {
    path <- as.character(path)
    home <- grepl('^~($|[/\\\\])', path)
    home | (!startsWith(path, '~') & fs::is_absolute_path(path))
}

.cdrgam_cli_within <- function(path, root) {
    root <- .cdrgam_cli_normalize_path(root, must_work=FALSE)
    path <- .cdrgam_cli_normalize_path(path, must_work=FALSE)
    isTRUE(fs::path_has_parent(path, root))
}

.cdrgam_cli_try_move_path <- function(source, destination) {
    tryCatch({
        fs::file_move(source, destination)
        TRUE
    }, error=function(error) FALSE)
}

# Creates a directory, tolerating another process creating it first.
.cdrgam_cli_ensure_directory <- function(path, label='directory') {
    dir.create(path, recursive=TRUE, showWarnings=FALSE)
    if (!dir.exists(path)) {
        .cdrgam_cli_abort(paste0('Could not create ', label, ' ', sQuote(path)))
    }
    invisible(path)
}

.cdrgam_cli_with_lock <- function(path, code, timeout=5000) {
    directory <- fs::path_dir(path)
    if (!fs::dir_exists(directory)) fs::dir_create(directory, recurse=TRUE)
    handle <- filelock::lock(path, timeout=timeout)
    if (is.null(handle)) {
        .cdrgam_cli_abort(paste0(
            'Timed out waiting for root lock ', sQuote(as.character(path))
        ))
    }
    on.exit(filelock::unlock(handle), add=TRUE)
    force(code)
}

.cdrgam_cli_replace_path <- function(source, destination) {
    source_is_directory <- fs::dir_exists(source)
    if (!fs::file_exists(source) && !source_is_directory) {
        .cdrgam_cli_abort(paste0('Replacement source does not exist: ', source))
    }
    destination_is_directory <- fs::dir_exists(destination)
    destination_exists <- fs::file_exists(destination) || destination_is_directory
    if (!destination_is_directory) {
        moved <- .cdrgam_cli_try_move_path(source, destination)
        if (moved) return(invisible(destination))
    }
    if (!destination_exists) {
        .cdrgam_cli_abort(paste0('Could not publish ', sQuote(destination)))
    }
    backup <- tempfile(
        paste0('.', basename(destination), '-previous-'),
        tmpdir=dirname(destination)
    )
    archived <- .cdrgam_cli_try_move_path(destination, backup)
    if (!archived) {
        .cdrgam_cli_abort(paste0(
            'Could not replace ', sQuote(destination),
            '; another process may have it open'
        ))
    }
    published <- .cdrgam_cli_try_move_path(source, destination)
    if (!published) {
        restored <- .cdrgam_cli_try_move_path(backup, destination)
        .cdrgam_cli_abort(paste0(
            'Could not publish ', sQuote(destination),
            if (restored) '' else '; the previous value remains at ',
            if (restored) '' else sQuote(backup)
        ))
    }
    if (fs::dir_exists(backup)) {
        fs::dir_delete(backup)
    } else if (fs::file_exists(backup) || fs::link_exists(backup)) {
        fs::file_delete(backup)
    }
    invisible(destination)
}

.cdrgam_cli_atomic_write <- function(path, writer) {
    directory <- dirname(path)
    if (!dir.exists(directory) && !dir.create(directory, recursive=TRUE)) {
        .cdrgam_cli_abort(paste0('Could not create directory ', sQuote(directory)))
    }
    temporary <- tempfile(paste0('.', basename(path), '-'), tmpdir=directory)
    on.exit(unlink(temporary, recursive=TRUE, force=TRUE), add=TRUE)
    writer(temporary)
    .cdrgam_cli_replace_path(temporary, path)
    invisible(path)
}

.cdrgam_cli_write_yaml <- function(value, path) {
    .cdrgam_cli_atomic_write(path, function(temporary) {
        yaml::write_yaml(value, temporary)
    })
}

# The yaml package reads a `null` mapping key as an empty name, which drops
# fields named `null`, such as a test's null value. Nulls are read as a
# sentinel string instead, then restored: as the name `null` when they are a
# key, and as NULL when they are a value.
.cdrgam_cli_yaml_null <- '\001cdrgam-yaml-null\001'

.cdrgam_cli_restore_yaml_null <- function(value) {
    sentinel <- .cdrgam_cli_yaml_null
    if (is.character(value) && sentinel %in% value) {
        if (length(value) == 1L) return(NULL)
        return(lapply(value, function(item) {
            if (identical(item, sentinel)) NULL else item
        }))
    }
    if (!is.list(value)) return(value)
    names <- names(value)
    for (index in seq_along(value)) {
        restored <- .cdrgam_cli_restore_yaml_null(value[[index]])
        if (is.null(restored)) {
            value[index] <- list(NULL)
        } else {
            value[[index]] <- restored
        }
    }
    if (!is.null(names)) {
        names[names == sentinel] <- 'null'
        names(value) <- names
    }
    value
}

.cdrgam_cli_read_yaml <- function(path) {
    tryCatch(
        .cdrgam_cli_restore_yaml_null(yaml::read_yaml(
            path, eval.expr=FALSE,
            handlers=list('null'=function(value) .cdrgam_cli_yaml_null)
        )),
        error=function(error) .cdrgam_cli_abort(paste0(
            path, ': ', conditionMessage(error)
        ))
    )
}

# The MD5 of a value's version-3 XDR serialization without its header. The
# header records the R version that wrote it, so hashing it would change every
# identity when R is upgraded. The header is "X\n", the format version, the
# writer and minimum reader R versions, and the length-prefixed native
# encoding.
.cdrgam_cli_hash <- function(value) {
    bytes <- serialize(value, NULL, xdr=TRUE, version=3L)
    encoding_length <- readBin(bytes[15:18], 'integer', size=4L, endian='big')
    body <- bytes[-seq_len(18L + encoding_length)]
    temporary <- tempfile('cdrgam-cli-hash-')
    on.exit(unlink(temporary), add=TRUE)
    writeBin(body, temporary)
    unname(tools::md5sum(temporary))
}

.cdrgam_cli_short_hash <- function(value, length=16L) {
    substr(.cdrgam_cli_hash(value), 1L, length)
}

.cdrgam_cli_source_hash <- function(path) {
    unname(tools::md5sum(path))
}

.cdrgam_cli_sha256 <- function(path) {
    path <- .cdrgam_cli_scalar_character(path, 'checksum path')
    if (!file.exists(path) || dir.exists(path)) {
        .cdrgam_cli_abort(paste0('Cannot checksum missing file ', sQuote(path)))
    }
    unname(digest::digest(path, algo='sha256', file=TRUE, serialize=FALSE))
}

.cdrgam_cli_timestamp <- function() {
    format(Sys.time(), '%Y-%m-%dT%H:%M:%S%z')
}

.cdrgam_cli_random_id <- function(prefix='project') {
    seed <- list(
        time=as.numeric(Sys.time()),
        pid=Sys.getpid(),
        random=stats::runif(4L)
    )
    paste0(prefix, '-', .cdrgam_cli_short_hash(seed, 24L))
}

.cdrgam_cli_null <- function(value, default) {
    if (is.null(value)) default else value
}
