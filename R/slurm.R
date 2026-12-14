.cdrgam_cli_resource_configuration <- function(configuration, overrides=list()) {
    value <- list(
        partition=configuration$slurm_partition,
        account=configuration$slurm_account,
        cpus=.cdrgam_cli_null(configuration$slurm_cpus, 1L),
        memory=configuration$slurm_memory,
        time=configuration$slurm_time,
        qos=configuration$slurm_qos
    )
    for (name in names(overrides)) value[[name]] <- overrides[[name]]
    value$cpus <- .cdrgam_cli_positive_integer(value$cpus, 'Slurm cpus')
    if (!is.null(value$gpus)) {
        value$gpus <- .cdrgam_cli_scalar_character(
            as.character(value$gpus), 'Slurm gpus'
        )
        if (!grepl('^([A-Za-z0-9_.-]+:)?[1-9][0-9]*$', value$gpus)) {
            .cdrgam_cli_abort(paste(
                'Slurm gpus must be a positive count, optionally preceded by',
                'a GPU type and a colon, such as 1 or a100:1'
            ))
        }
    }
    for (field in c('partition', 'account', 'memory', 'time', 'qos')) {
        if (!is.null(value[[field]])) {
            value[[field]] <- .cdrgam_cli_scalar_character(
                value[[field]], paste('Slurm', field)
            )
            if (grepl('[[:space:]]', value[[field]])) {
                .cdrgam_cli_abort(paste('Slurm', field, 'must not contain whitespace'))
            }
        }
    }
    value
}

.cdrgam_cli_require_slurm_platform <- function() {
    if (.cdrgam_cli_is_windows()) {
        .cdrgam_cli_abort(
            paste(
                'Direct Slurm execution is not supported on Windows;',
                'remove the Slurm fields to use local execution'
            )
        )
    }
    shell <- Sys.which('sh')
    if (!length(shell) || !nzchar(shell[[1L]])) {
        .cdrgam_cli_abort('Direct Slurm execution requires a POSIX sh executable')
    }
    invisible(TRUE)
}

.cdrgam_cli_resource_key <- function(resources) {
    .cdrgam_cli_short_hash(resources, length=20L)
}

.cdrgam_cli_scheduler_resources <- function(configuration, overrides=list()) {
    resource <- .cdrgam_cli_resource_configuration(configuration, overrides)
    resource$cpus <- 1L
    resource$memory <- '1G'
    resource$gpus <- NULL
    resource
}

.cdrgam_cli_slurm_directives <- function(
        name, output, resources, open_mode=NULL
) {
    directives <- c(
        paste0('#SBATCH --job-name=', name),
        paste0('#SBATCH --output=', output),
        paste0('#SBATCH --cpus-per-task=', resources$cpus)
    )
    if (!is.null(open_mode)) {
        directives <- c(directives, paste0('#SBATCH --open-mode=', open_mode))
    }
    for (field in c('memory', 'time', 'partition', 'account', 'qos')) {
        if (!is.null(resources[[field]])) {
            option <- switch(field, memory='mem', field)
            directives <- c(directives, paste0('#SBATCH --', option, '=', resources[[field]]))
        }
    }
    if (!is.null(resources$gpus)) {
        directives <- c(directives, paste0('#SBATCH --gres=gpu:', resources$gpus))
    }
    directives
}

.cdrgam_cli_slurm_exports <- function(configuration, cpus) {
    environment <- list(
        R_LIBS_USER=paste(.libPaths(), collapse=.Platform$path.sep),
        CDRGAM_ROOT=configuration$cdrgam_root,
        OMP_NUM_THREADS=as.character(cpus),
        OPENBLAS_NUM_THREADS=as.character(cpus),
        MKL_NUM_THREADS=as.character(cpus),
        R_ENVIRON_USER='/dev/null'
    )
    vapply(names(environment), function(name) {
        paste('export', paste0(name, '=', shQuote(environment[[name]])))
    }, character(1))
}

.cdrgam_cli_sbatch <- function(script_path, configuration) {
    sbatch <- getOption('cdrgam.cli.sbatch', Sys.which('sbatch'))
    if (!length(sbatch) || !nzchar(sbatch)) {
        .cdrgam_cli_abort('sbatch was not found on PATH')
    }
    result <- .cdrgam_cli_process_run(sbatch, c(
        '--parsable', '--chdir', configuration$cdrgam_root, script_path
    ))
    status <- if (is.null(result)) NA_integer_ else result$status
    output <- if (is.null(result)) character() else c(result$stdout, result$stderr)
    output <- output[nzchar(output)]
    submitted <- if (is.null(result)) '' else trimws(result$stdout)
    submitted <- strsplit(submitted, '\n', fixed=TRUE)[[1L]][[1L]]
    if (status != 0L || !grepl('^[0-9]+(;.*)?$', submitted)) {
        .cdrgam_cli_abort(paste0(
            'Slurm submission failed: ',
            paste(c(output, paste0('sbatch exit status ', status)), collapse='; ')
        ))
    }
    sub(';.*$', '', submitted)
}

.cdrgam_cli_scancel <- function(job_ids) {
    job_ids <- unique(stats::na.omit(as.character(job_ids)))
    if (!length(job_ids)) return(invisible(character()))
    scancel <- getOption('cdrgam.cli.scancel', Sys.which('scancel'))
    if (!length(scancel) || !nzchar(scancel)) {
        .cdrgam_cli_abort('scancel was not found on PATH')
    }
    result <- .cdrgam_cli_process_run(scancel, c('--quiet', job_ids))
    if (is.null(result) || !identical(result$status, 0L)) {
        detail <- if (is.null(result)) '' else paste(
            c(result$stdout, result$stderr), collapse='; '
        )
        .cdrgam_cli_abort(paste0(
            'Could not cancel Slurm job', if (length(job_ids) > 1L) 's' else '',
            ' ', paste(job_ids, collapse=', '),
            if (nzchar(detail)) paste0(': ', detail) else ''
        ))
    }
    invisible(job_ids)
}

.cdrgam_cli_scheduler_script <- function(
        configuration, script_path, log_path, resources
) {
    rscript <- file.path(R.home('bin'), 'Rscript')
    invocation <- paste(
        shQuote(rscript),
        '-e', shQuote('cdrgam.cli::cli_main(commandArgs(trailingOnly=TRUE))'),
        '--args scheduler --root', shQuote(configuration$cdrgam_root)
    )
    .cdrgam_cli_atomic_write(script_path, function(path) writeLines(c(
        '#!/bin/sh',
        .cdrgam_cli_slurm_directives(
            'cdrgam-scheduler',
            .cdrgam_cli_store_relative(configuration, log_path), resources
        ),
        '#SBATCH --requeue',
        '#SBATCH --signal=B:USR1@300',
        '', 'set -eu', '',
        .cdrgam_cli_slurm_exports(configuration, resources$cpus),
        '',
        'scheduler_pid=',
        'requeue_scheduler() {',
        '    trap - USR1',
        '    if scontrol requeue "$SLURM_JOB_ID"; then exit 0; fi',
        '    trap requeue_scheduler USR1',
        '}',
        'trap requeue_scheduler USR1',
        paste(invocation, '&'),
        'scheduler_pid=$!',
        'while true; do',
        '    status=0',
        '    wait "$scheduler_pid" || status=$?',
        '    if ! kill -0 "$scheduler_pid" 2>/dev/null; then exit "$status"; fi',
        'done'
    ), path, useBytes=TRUE))
    Sys.chmod(script_path, mode='0755')
    invisible(script_path)
}

.cdrgam_cli_submit_scheduler <- function(configuration, overrides=list()) {
    .cdrgam_cli_require_slurm_platform()
    resources <- .cdrgam_cli_scheduler_resources(configuration, overrides)
    private <- file.path(configuration$cdrgam_root, '.cdrgam')
    lock_path <- file.path(private, 'locks', 'scheduler.lock')
    .cdrgam_cli_with_lock(lock_path, {
        .cdrgam_cli_submit_scheduler_unlocked(
            configuration, private, resources, overrides
        )
    })
}

# Resubmits the root scheduler when it ended without a deliberate stop: its
# metadata still says it was submitted or running, but Slurm no longer has
# its job. A stop records `stopped` under the same lock, so a scheduler that
# was stopped deliberately is never restarted. Returns whether a scheduler
# was submitted.
.cdrgam_cli_recover_scheduler <- function(configuration) {
    private <- file.path(configuration$cdrgam_root, '.cdrgam')
    lock_path <- file.path(private, 'locks', 'scheduler.lock')
    .cdrgam_cli_with_lock(lock_path, {
        metadata_path <- file.path(private, 'scheduler.yml')
        existing <- tryCatch(.cdrgam_cli_read_yaml(metadata_path),
            error=function(error) NULL)
        if (is.null(existing) || is.null(existing$job_id) ||
                !(existing$state %in% c('submitted', 'running')) ||
                !identical(.cdrgam_cli_slurm_active(existing$job_id), FALSE)) {
            return(FALSE)
        }
        resources <- .cdrgam_cli_null(existing$resources,
            .cdrgam_cli_scheduler_resources(configuration))
        .cdrgam_cli_submit_scheduler_unlocked(
            configuration, private, resources, list()
        )
        TRUE
    })
}

.cdrgam_cli_submit_scheduler_unlocked <- function(
        configuration, private, resources, overrides
) {
    scheduler_directory <- file.path(private, 'scheduler')
    if (!dir.exists(scheduler_directory)) dir.create(scheduler_directory, recursive=TRUE)
    metadata_path <- file.path(private, 'scheduler.yml')
    existing <- if (file.exists(metadata_path)) {
        tryCatch(.cdrgam_cli_read_yaml(metadata_path), error=function(error) NULL)
    } else NULL
    if (!is.null(existing) && !is.null(existing$job_id)) {
        terminal <- existing$state %in% c('stopped', 'submission-failed')
        active <- if (terminal) FALSE else
            .cdrgam_cli_slurm_active(existing$job_id)
        if (!identical(active, FALSE)) {
            if (length(overrides) && !identical(resources, existing$resources)) {
                .cdrgam_cli_abort(paste(
                    'A root scheduler is already active with different resources.',
                    'Stop it before changing --partition or --scheduler-time.'
                ))
            }
            return(existing)
        }
    }
    scheduler_id <- .cdrgam_cli_random_id('scheduler')
    script_path <- file.path(scheduler_directory, paste0(scheduler_id, '.sh'))
    log_path <- file.path(scheduler_directory, paste0(scheduler_id, '-%j.log'))
    .cdrgam_cli_scheduler_script(configuration, script_path, log_path, resources)
    metadata <- list(
        schema=1L, state='submitting', scheduler_id=scheduler_id,
        script=.cdrgam_cli_store_relative(configuration, script_path),
        log_path=.cdrgam_cli_store_relative(configuration, log_path),
        resources=resources,
        submitted_at=.cdrgam_cli_timestamp()
    )
    .cdrgam_cli_write_yaml(metadata, metadata_path)
    job_id <- tryCatch(
        .cdrgam_cli_sbatch(script_path, configuration), error=function(error) error
    )
    if (inherits(job_id, 'error')) {
        metadata$state <- 'submission-failed'
        metadata$error <- conditionMessage(job_id)
        .cdrgam_cli_write_yaml(metadata, metadata_path)
        stop(job_id)
    }
    metadata$state <- 'submitted'
    metadata$job_id <- job_id
    metadata$log <- sub('%j', job_id, metadata$log_path, fixed=TRUE)
    .cdrgam_cli_write_yaml(metadata, metadata_path)
    metadata
}

.cdrgam_cli_worker_script <- function(
        configuration, worker_id, resource_key, endpoint, resources, script_path,
        log_path
) {
    rscript <- file.path(R.home('bin'), 'Rscript')
    invocation <- paste(
        'exec', shQuote(rscript),
        '-e', shQuote('cdrgam.cli::cli_main(commandArgs(trailingOnly=TRUE))'),
        '--args worker',
        '--worker-id', shQuote(worker_id),
        '--resource-key', shQuote(resource_key),
        '--controller-host', shQuote(endpoint$host),
        '--controller-port', shQuote(as.character(endpoint$port)),
        '--controller-token', shQuote(endpoint$token)
    )
    .cdrgam_cli_atomic_write(script_path, function(path) writeLines(c(
        '#!/bin/sh',
        .cdrgam_cli_slurm_directives(
            'cdrgam-worker',
            .cdrgam_cli_store_relative(configuration, log_path), resources,
            open_mode='truncate'
        ),
        '', 'set -eu', '',
        .cdrgam_cli_slurm_exports(configuration, resources$cpus),
        '', invocation
    ), path, useBytes=TRUE))
    Sys.chmod(script_path, mode='0755')
    invisible(script_path)
}

.cdrgam_cli_submit_worker <- function(configuration, endpoint, resource_key, resources) {
    .cdrgam_cli_require_slurm_platform()
    worker_id <- .cdrgam_cli_random_id('worker')
    directory <- file.path(configuration$cdrgam_root, '.cdrgam', 'workers', worker_id)
    if (!dir.exists(directory)) dir.create(directory, recursive=TRUE)
    script_path <- file.path(directory, 'slurm.sh')
    log_path <- .cdrgam_cli_worker_log_path(configuration, worker_id)
    log_directory <- dirname(log_path)
    if (!dir.exists(log_directory)) {
        suppressWarnings(dir.create(log_directory, recursive=TRUE))
    }
    if (!dir.exists(log_directory)) {
        .cdrgam_cli_abort('Could not create the worker log directory')
    }
    .cdrgam_cli_worker_script(
        configuration, worker_id, resource_key, endpoint, resources, script_path,
        log_path
    )
    job_id <- .cdrgam_cli_sbatch(script_path, configuration)
    list(
        worker_id=worker_id, resource_key=resource_key, resources=resources,
        status='submitted', job_id=job_id, path=directory,
        log=log_path,
        submitted_at=.cdrgam_cli_timestamp()
    )
}

.cdrgam_cli_worker_event <- function(worker_id, event, detail=NULL) {
    message(
        .cdrgam_cli_timestamp(), ' WORKER ', worker_id, ' ', event,
        if (is.null(detail) || !nzchar(detail)) '' else paste0(' ', detail)
    )
}

.cdrgam_cli_worker_idle_state <- function(
        started=NULL, now=Sys.time(), timeout=300
) {
    if (!is.numeric(timeout) || length(timeout) != 1L || is.na(timeout) ||
            !is.finite(timeout) || timeout <= 0) {
        .cdrgam_cli_abort('Worker idle timeout must be a positive number')
    }
    if (is.null(started)) started <- now
    elapsed <- max(0, as.numeric(difftime(now, started, units='secs')))
    list(
        started=started,
        elapsed=elapsed,
        remaining=max(0, timeout - elapsed),
        expired=elapsed >= timeout
    )
}

.cdrgam_cli_worker <- function(
        worker_id, resource_key, controller_host, controller_port,
        controller_token
) {
    endpoint <- list(
        host=controller_host, port=as.integer(controller_port), token=controller_token
    )
    configuration <- .cdrgam_cli_site(create_root=TRUE)
    # An unreachable scheduler gets 30 seconds to hand off to a replacement.
    # After that the worker resubmits it if it ended without a deliberate
    # stop, then keeps waiting until the handoff timeout. A worker that gives
    # up exits; the replacement reconciles its attempt from the registry.
    controller_call <- function(message, handoff_timeout=300) {
        started <- Sys.time()
        recovery_checked <- FALSE
        repeat {
            response <- tryCatch(
                .cdrgam_cli_controller_call(endpoint, message, retries=2L, timeout=30),
                error=function(error) error
            )
            if (!inherits(response, 'error')) return(response)
            replacement <- .cdrgam_cli_controller_read(configuration)
            if (!is.null(replacement)) endpoint <<- replacement
            elapsed <- as.numeric(difftime(Sys.time(), started, units='secs'))
            if (!recovery_checked && elapsed >= min(30, handoff_timeout / 2)) {
                recovery_checked <- TRUE
                recovered <- tryCatch(
                    .cdrgam_cli_recover_scheduler(configuration),
                    error=function(error) {
                        .cdrgam_cli_worker_event(worker_id, 'SCHEDULER_RECOVERY_FAILED',
                            conditionMessage(error))
                        FALSE
                    }
                )
                if (isTRUE(recovered)) {
                    .cdrgam_cli_worker_event(worker_id, 'SCHEDULER_RESUBMITTED')
                }
            }
            if (elapsed >= handoff_timeout) stop(response)
            Sys.sleep(1)
        }
    }
    .cdrgam_cli_worker_event(
        worker_id, 'START', paste0('resource=', resource_key)
    )
    idle_started <- NULL
    idle_timeout <- 300
    repeat {
        assignment <- controller_call(list(
            type='claim', worker_id=worker_id, resource_key=resource_key
        ))
        if (identical(assignment$action, 'stop')) break
        if (identical(assignment$action, 'wait')) {
            idle <- .cdrgam_cli_worker_idle_state(
                idle_started, timeout=idle_timeout
            )
            idle_started <- idle$started
            if (idle$expired) {
                .cdrgam_cli_worker_event(
                    worker_id, 'IDLE_TIMEOUT', paste0(
                        'no ready work for ', idle_timeout, ' seconds'
                    )
                )
                break
            }
            Sys.sleep(min(
                .cdrgam_cli_null(assignment$seconds, 1), idle$remaining
            ))
            next
        }
        if (!identical(assignment$action, 'run')) {
            .cdrgam_cli_abort('Scheduler returned an invalid worker action')
        }
        idle_started <- NULL
        submitted <- .cdrgam_cli_unpack_store_paths(
            readRDS(assignment$request_file), configuration
        )
        item <- submitted$graph$items[[assignment$work_key]]
        if (is.null(item)) .cdrgam_cli_abort('Assignment does not contain its work item')
        .cdrgam_cli_worker_event(
            worker_id, 'CLAIM', paste0(item$kind, ' ', item$name)
        )
        definitions <- submitted$graph$definitions[[item$project]]
        run_result <- NULL
        run_error <- tryCatch({
            run_result <- .cdrgam_cli_run_item(
                definitions, item, attempt_path=assignment$attempt
            )
            NULL
        }, error=identity)
        if (inherits(run_error, 'error')) {
            .cdrgam_cli_worker_event(
                worker_id, 'FAIL', paste0(
                    item$kind, ' ', item$name, ': ', conditionMessage(run_error)
                )
            )
            reported <- tryCatch({
                controller_call(list(
                    type='failed', worker_id=worker_id,
                    work_key=assignment$work_key, error=conditionMessage(run_error)
                ))
                TRUE
            }, error=function(error) FALSE)
            if (!reported) stop(run_error)
            next
        }
        if (run_result$status %in% c('nonconverged', 'unresolved')) {
            message <- .cdrgam_cli_null(
                run_result$message, 'Fit did not converge'
            )
            .cdrgam_cli_worker_event(
                worker_id, toupper(run_result$status), paste0(
                    item$kind, ' ', item$name, ': ', message
                )
            )
            reported <- tryCatch({
                controller_call(list(
                    type='failed', worker_id=worker_id,
                    work_key=assignment$work_key, error=message
                ))
                TRUE
            }, error=function(error) {
                warning(
                    'The fit was published, but the scheduler did not ',
                    'acknowledge its outcome; stopping this worker', call.=FALSE
                )
                FALSE
            })
            if (!reported) break
            next
        }
        reported <- tryCatch({
            controller_call(list(
                type='complete', worker_id=worker_id,
                work_key=assignment$work_key
            ))
            TRUE
        }, error=function(error) {
            warning(
                'The artifact was published, but the scheduler did not acknowledge ',
                'completion; stopping this worker', call.=FALSE
            )
            FALSE
        })
        if (reported) .cdrgam_cli_worker_event(
            worker_id, 'COMPLETE', paste(item$kind, item$name)
        )
        if (!reported) break
    }
    try(controller_call(list(
        type='stopped', worker_id=worker_id
    ), handoff_timeout=5), silent=TRUE)
    .cdrgam_cli_worker_event(worker_id, 'STOP')
    invisible(TRUE)
}
