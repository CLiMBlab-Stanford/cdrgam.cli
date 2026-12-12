library(cdrgam)
library(cdrgam.cli)

root_help <- paste(capture.output(
    stopifnot(identical(cli_main('--help'), 0L))
), collapse='\n')
short_help <- paste(capture.output(
    stopifnot(identical(cli_main('-h'), 0L))
), collapse='\n')
help_command <- paste(capture.output(
    stopifnot(identical(cli_main('help'), 0L))
), collapse='\n')
run_help <- paste(capture.output(
    stopifnot(identical(cli_main(c('run', '--help')), 0L))
), collapse='\n')
def_help <- paste(capture.output(
    stopifnot(identical(cli_main(c('def', '--help')), 0L))
), collapse='\n')
edit_help <- paste(capture.output(
    stopifnot(identical(cli_main(c('help', 'def', 'edit')), 0L))
), collapse='\n')
init_help <- paste(capture.output(
    stopifnot(identical(cli_main(c('help', 'def', 'init')), 0L))
), collapse='\n')
publish_help <- paste(capture.output(
    stopifnot(identical(cli_main(c('publish', '--help')), 0L))
), collapse='\n')
fetch_help <- paste(capture.output(
    stopifnot(identical(cli_main(c('fetch', '--help')), 0L))
), collapse='\n')
stopifnot(
    identical(root_help, short_help),
    identical(root_help, help_command),
    grepl('Usage: cdrgam <COMMAND>', root_help, fixed=TRUE),
    grepl('Commands:', root_help, fixed=TRUE),
    !grepl('scheduler', root_help, fixed=TRUE),
    !grepl('worker', root_help, fixed=TRUE),
    grepl('Usage: cdrgam run', run_help, fixed=TRUE),
    grepl('-P, --project PROJECT ...', run_help, fixed=TRUE),
    grepl('re: regex', run_help, fixed=TRUE),
    grepl('--dry-run', run_help, fixed=TRUE),
    grepl('edit', def_help, fixed=TRUE),
    grepl('init', def_help, fixed=TRUE),
    grepl('ls', def_help, fixed=TRUE),
    grepl('rm', def_help, fixed=TRUE),
    grepl('val', def_help, fixed=TRUE),
    grepl('Usage: cdrgam def edit [TARGET]', edit_help, fixed=TRUE),
    grepl('--source SOURCE', edit_help, fixed=TRUE),
    grepl('Usage: cdrgam def init PROJECT', init_help, fixed=TRUE),
    grepl('Usage: cdrgam publish [PROJECT]', publish_help, fixed=TRUE),
    grepl('Usage: cdrgam fetch LOCATION', fetch_help, fixed=TRUE)
)

temporary_parent <- tempfile('cdrgam-cli-test-')
dir.create(temporary_parent)
if (!nzchar(Sys.getenv('CDRGAM_TEST_KEEP', ''))) {
    on.exit(unlink(temporary_parent, recursive=TRUE), add=TRUE)
} else {
    message('Keeping test directory ', temporary_parent)
}
root <- file.path(temporary_parent, 'root')
cdrgam_cli_configure(root, concurrency=2L)
checkout <- root
options(cdrgam.cli.root=root)

internal <- function(name) getFromNamespace(name, 'cdrgam.cli')
# Job-state lookups use only the fake Slurm tools each test installs.
options(cdrgam.cli.scontrol='')
same_path <- function(left, right) {
    identical(
        internal('.cdrgam_cli_normalize_path')(left, must_work=FALSE),
        internal('.cdrgam_cli_normalize_path')(right, must_work=FALSE)
    )
}
under_path <- function(paths, root) {
    normalized_paths <- internal('.cdrgam_cli_normalize_path')(
        paths, must_work=FALSE
    )
    normalized_root <- internal('.cdrgam_cli_normalize_path')(
        root, must_work=FALSE
    )
    normalized_paths == normalized_root |
        startsWith(
            normalized_paths,
            paste0(normalized_root, .Platform$file.sep)
        )
}

if (.Platform$OS.type != 'windows') local({
    environment_names <- c(
        'CDRGAM_ROOT', 'XDG_CONFIG_HOME', 'XDG_DATA_HOME'
    )
    old_environment <- Sys.getenv(environment_names, unset=NA_character_)
    old_option <- getOption('cdrgam.cli.root')
    on.exit({
        for (name in environment_names) {
            value <- old_environment[[name]]
            if (is.na(value)) {
                Sys.unsetenv(name)
            } else {
                do.call(Sys.setenv, stats::setNames(list(value), name))
            }
        }
        options(cdrgam.cli.root=old_option)
    })
    isolated <- file.path(temporary_parent, 'clean-install')
    Sys.setenv(
        CDRGAM_ROOT='',
        XDG_CONFIG_HOME=file.path(isolated, 'config'),
        XDG_DATA_HOME=file.path(isolated, 'data')
    )
    options(cdrgam.cli.root=NULL)
    launcher <- file.path(isolated, 'bin', 'cdrgam')
    install_cli(launcher)
    automatic_root <- internal('.cdrgam_cli_default_root')()
    stopifnot(
        file.exists(launcher),
        file.exists(file.path(automatic_root, '.cdrgam', 'site.yml')),
        dir.exists(file.path(automatic_root, 'projects')),
        dir.exists(file.path(automatic_root, '.cdrgam', 'work'))
    )
})

default_root <- internal('.cdrgam_cli_default_root')()
stopifnot(
    same_path(default_root, tools::R_user_dir('cdrgam.cli', 'data'))
)

new_root <- file.path(temporary_parent, 'new-root')
cdrgam_cli_configure(new_root)
stopifnot(
    file.exists(file.path(new_root, '.cdrgam', 'site.yml')),
    dir.exists(file.path(new_root, 'projects')),
    dir.exists(file.path(new_root, '.cdrgam', 'work'))
)
options(cdrgam.cli.root=root)

selector_choices <- c(
    'brown-linear', 'natstor-linear', 'natstor-nonlinear', 'unrelated'
)
stopifnot(
    identical(
        internal('.cdrgam_cli_match_names')(
            're:^(brown|natstor)-linear$', selector_choices, 'model'
        ),
        c('brown-linear', 'natstor-linear')
    ),
    identical(
        internal('.cdrgam_cli_match_names')(
            're:natstor', selector_choices, 'model'
        ),
        c('natstor-linear', 'natstor-nonlinear')
    ),
    identical(
        internal('.cdrgam_cli_match_names')(
            'natstor-*', selector_choices, 'model'
        ),
        c('natstor-linear', 'natstor-nonlinear')
    ),
    identical(
        internal('.cdrgam_cli_match_names')(
            c('os*', 'spr*'), c('os-main', 'unrelated'), 'model', strict=FALSE
        ),
        'os-main'
    ),
    internal('.cdrgam_cli_log_selector_matches')(
        selector_choices, 're:^natstor-.*linear$', 'model'
    )
)
empty_regex_error <- tryCatch({
    internal('.cdrgam_cli_match_names')('re:', selector_choices, 'model')
    NA_character_
}, error=function(error) conditionMessage(error))
invalid_regex_error <- tryCatch({
    internal('.cdrgam_cli_match_names')('re:[', selector_choices, 'model')
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(
    grepl('empty regular expression', empty_regex_error, fixed=TRUE),
    grepl('invalid regular expression', invalid_regex_error, fixed=TRUE)
)
nonconverged_distributional_fit <- structure(list(
    converged=FALSE,
    optimizer=list(
        convergence=1L,
        message='test distributional nonconvergence',
        gradient=c(0.25, -0.5)
    ),
    distributional=list(evaluations=12L, gradient_norm=0.01)
), class=c('cdrgam_distributional_sparse', 'cdrgam_sparse', 'cdrgam'))
nonconverged_distributional_diagnostics <- internal(
    '.cdrgam_cli_core_diagnostics'
)(nonconverged_distributional_fit)
# Boundary smoothing parameters are published one record each and leave the
# outcome unchanged.
boundary_fit <- structure(list(
    sparse=list(
        convergence=list(
            converged=TRUE, code=0L, message='converged',
            hessian_positive_definite=TRUE,
            predicted_decrease=1.2e-5, predicted_decrease_floor=3.6e-3,
            newton_step_max=7e-4,
            hessian_boundary=data.frame(
                smoothing_parameter='s(cdr_term_2)1', log_sp=16.8,
                side='upper', curvature=2e-5, bound_log_sp=5.6,
                criterion_increase=2.66, status='bounded', evaluations=11L,
                stringsAsFactors=FALSE
            )
        ),
        condition_indicator=1
    ),
    cdrgam=list()
), class=c('cdrgam_sparse', 'cdrgam'))
boundary_diagnostics <- internal('.cdrgam_cli_core_diagnostics')(boundary_fit)
# The Newton summary is published beside the predicted decrease.
stopifnot(
    identical(boundary_diagnostics$predicted_decrease_floor, 3.6e-3),
    identical(boundary_diagnostics$newton_step_max, 7e-4)
)
stopifnot(
    identical(boundary_diagnostics$outcome, 'success'),
    identical(
        boundary_diagnostics$notes[[1L]]$code,
        'boundary_variance_components'
    ),
    identical(
        boundary_diagnostics$hessian_boundary[[1L]]$smoothing_parameter,
        's(cdr_term_2)1'
    ),
    identical(boundary_diagnostics$hessian_boundary[[1L]]$status, 'bounded')
)
idle_now <- as.POSIXct('2026-01-01 00:05:00', tz='UTC')
idle_started <- as.POSIXct('2026-01-01 00:00:00', tz='UTC')
idle_fresh <- internal('.cdrgam_cli_worker_idle_state')(
    now=idle_now, timeout=300
)
idle_waiting <- internal('.cdrgam_cli_worker_idle_state')(
    idle_started, idle_now - 1, timeout=300
)
idle_expired <- internal('.cdrgam_cli_worker_idle_state')(
    idle_started, idle_now, timeout=300
)
stopifnot(
    identical(nonconverged_distributional_diagnostics$converged, FALSE),
    identical(nonconverged_distributional_diagnostics$code, 1L),
    identical(nonconverged_distributional_diagnostics$gradient_norm, 0.5),
    identical(
        nonconverged_distributional_diagnostics$message,
        'test distributional nonconvergence'
    ),
    identical(idle_fresh$started, idle_now),
    !idle_fresh$expired,
    identical(idle_fresh$remaining, 300),
    !idle_waiting$expired,
    identical(idle_waiting$remaining, 1),
    idle_expired$expired,
    identical(idle_expired$remaining, 0),
    internal('.cdrgam_cli_absolute_path')('/tmp/example'),
    internal('.cdrgam_cli_absolute_path')('C:\\example'),
    internal('.cdrgam_cli_absolute_path')('\\\\server\\share'),
    internal('.cdrgam_cli_absolute_path')('~/example'),
    !internal('.cdrgam_cli_absolute_path')('~s(subject, bs = "re")'),
    !internal('.cdrgam_cli_absolute_path')('relative/example'),
    isTRUE(internal('.cdrgam_cli_process_alive')(Sys.getpid())),
    isTRUE(internal('.cdrgam_cli_process_alive')(
        Sys.getpid(), internal('.cdrgam_cli_process_started')()
    )),
    identical(internal('.cdrgam_cli_process_alive')(-1L), FALSE)
)
stopifnot(
    internal('.cdrgam_cli_attempt_active')(list(
        status='running', host=internal('.cdrgam_cli_host_name')(),
        pid=Sys.getpid(), process_started=internal('.cdrgam_cli_process_started')()
    )),
    !internal('.cdrgam_cli_attempt_active')(list(
        status='running', pid=Sys.getpid()
    )),
    !internal('.cdrgam_cli_attempt_active')(list(
        status='running', host='other-host', pid=Sys.getpid(),
        process_started=internal('.cdrgam_cli_process_started')()
    ))
)
# An attempt whose Slurm job has ended is inactive even if its recorded PID is
# alive, as after a worker killed for exceeding its memory request. When
# Slurm cannot answer, the process check decides.
if (.Platform$OS.type != 'windows') local({
    live_attempt <- list(
        status='running', host=internal('.cdrgam_cli_host_name')(),
        pid=Sys.getpid(), process_started=internal('.cdrgam_cli_process_started')(),
        job_id='424242'
    )
    fake_squeue <- function(body) {
        path <- tempfile('squeue-')
        writeLines(c('#!/bin/sh', body), path)
        Sys.chmod(path, mode='0755')
        path
    }
    previous <- options(
        cdrgam.cli.squeue=fake_squeue('exit 0'),
        cdrgam.cli.sacct=getOption('cdrgam.cli.sacct')
    )
    on.exit(options(previous), add=TRUE)
    ended <- internal('.cdrgam_cli_attempt_active')(live_attempt)
    options(cdrgam.cli.squeue=fake_squeue('echo 424242'))
    listed <- internal('.cdrgam_cli_attempt_active')(live_attempt)
    # squeue rejects a job the controller has purged, so the job has ended
    # whatever accounting says.
    options(
        cdrgam.cli.squeue=fake_squeue(c(
            'echo "slurm_load_jobs error: Invalid job id specified" >&2',
            'exit 1'
        )),
        cdrgam.cli.sacct=fake_squeue('echo "424242|RUNNING"')
    )
    purged <- internal('.cdrgam_cli_attempt_active')(live_attempt)
    # When squeue cannot answer at all, accounting decides.
    options(
        cdrgam.cli.squeue=fake_squeue(c(
            'echo "slurm_load_jobs error: Socket timed out" >&2', 'exit 1'
        )),
        cdrgam.cli.sacct=fake_squeue('echo "424242|OUT_OF_MEMORY"')
    )
    accounted_ended <- internal('.cdrgam_cli_attempt_active')(live_attempt)
    options(cdrgam.cli.sacct=fake_squeue('echo "424242|RUNNING"'))
    accounted_running <- internal('.cdrgam_cli_attempt_active')(live_attempt)
    options(cdrgam.cli.sacct=fake_squeue('exit 0'))
    unknown <- internal('.cdrgam_cli_attempt_active')(live_attempt)
    stopifnot(!ended, listed, !purged, !accounted_ended, accounted_running, unknown)
})
process_result <- internal('.cdrgam_cli_process_run')(
    file.path(R.home('bin'), 'Rscript'),
    c('--vanilla', '-e', 'cat("portable-process")')
)
stopifnot(
    identical(process_result$status, 0L),
    identical(process_result$stdout, 'portable-process')
)
pager_call <- NULL
pager_result <- internal('.cdrgam_cli_process_pager')(
    'pager', c('-R', 'example file.txt'),
    runner=function(command, arguments) {
        pager_call <<- list(command=command, arguments=arguments)
        0L
    }
)
stopifnot(
    identical(pager_result$status, 0L),
    identical(pager_call$command, 'pager'),
    identical(
        pager_call$arguments,
        vapply(c('-R', 'example file.txt'), shQuote, character(1))
    )
)
lock_test <- file.path(temporary_parent, 'locks', 'test.lock')
locked_value <- internal('.cdrgam_cli_with_lock')(lock_test, 42L)
stopifnot(identical(locked_value, 42L), file.exists(lock_test))
replacement <- file.path(temporary_parent, 'replace.txt')
writeLines('old', replacement)
replacement_source <- tempfile('.replace-', tmpdir=temporary_parent)
writeLines('new', replacement_source)
internal('.cdrgam_cli_replace_path')(replacement_source, replacement)
stopifnot(identical(readLines(replacement), 'new'), !file.exists(replacement_source))
replacement_directory <- file.path(temporary_parent, 'replace-directory')
dir.create(replacement_directory)
writeLines('old', file.path(replacement_directory, 'old.txt'))
replacement_directory_source <- tempfile('.replace-directory-', tmpdir=temporary_parent)
dir.create(replacement_directory_source)
writeLines('new', file.path(replacement_directory_source, 'new.txt'))
internal('.cdrgam_cli_replace_path')(
    replacement_directory_source, replacement_directory
)
stopifnot(
    file.exists(file.path(replacement_directory, 'new.txt')),
    !file.exists(file.path(replacement_directory, 'old.txt')),
    !dir.exists(replacement_directory_source),
    internal('.cdrgam_cli_within')(
        file.path(temporary_parent, 'child'), temporary_parent
    ),
    !internal('.cdrgam_cli_within')(
        paste0(temporary_parent, '-sibling'), temporary_parent
    )
)
if (.Platform$OS.type != 'windows') {
    symlink_target <- file.path(temporary_parent, 'outside')
    symlink_path <- file.path(temporary_parent, 'container', 'link')
    dir.create(symlink_target)
    dir.create(dirname(symlink_path))
    fs::link_create(symlink_target, symlink_path)
    stopifnot(!internal('.cdrgam_cli_within')(
        file.path(symlink_path, 'missing'), dirname(symlink_path)
    ))
}
old_os_type <- getOption('cdrgam.cli.os_type')
options(cdrgam.cli.os_type='windows')
windows_launcher <- internal('.cdrgam_cli_launcher_lines')(
    'C:/cdrgam instance', 'C:/R/library', 'C:/R/bin/Rscript.exe'
)
windows_process_probe <- internal('.cdrgam_cli_process_alive')(Sys.getpid())
windows_slurm <- tryCatch({
    internal('.cdrgam_cli_require_slurm_platform')()
    NULL
}, error=identity)
options(cdrgam.cli.os_type=old_os_type)
stopifnot(
    identical(windows_launcher[[1L]], '@echo off'),
    any(grepl('CDRGAM_ROOT', windows_launcher, fixed=TRUE)),
    any(grepl('--args %*', windows_launcher, fixed=TRUE)),
    isTRUE(windows_process_probe),
    inherits(windows_slurm, 'error')
)
reserved_name <- tryCatch({
    internal('.cdrgam_cli_name')('nul')
    NULL
}, error=identity)
stopifnot(inherits(reserved_name, 'error'))

invalid_name <- tryCatch(
    { cdrgam_cli_def('invalid_name'); NA_character_ },
    error=function(error) conditionMessage(error)
)
stopifnot(grepl('underscores are reserved', invalid_name, fixed=TRUE))

stopifnot(identical(cli_main(c('def', 'edit', 'test-project')), 0L))
project <- file.path(root, 'projects', 'test-project')
initial_git_status <- internal('.cdrgam_cli_git')(
    project, c('status', '--short')
)$stdout
stopifnot(
    dir.exists(project),
    dir.exists(file.path(project, '.git')),
    dir.exists(file.path(project, 'results')),
    dir.exists(file.path(project, 'code')),
    !any(grepl(
        '^/code/',
        readLines(file.path(project, '.gitignore'), warn=FALSE)
    )),
    grepl('definitions/project.yml', initial_git_status, fixed=TRUE),
    grepl('.gitignore', initial_git_status, fixed=TRUE),
    same_path(find_cdrgam_project('test-project'), project)
)
test_configuration <- internal('.cdrgam_cli_site')(checkout)
test_project_roots <- internal('.cdrgam_cli_project_roots')(test_configuration)
test_project_id <- yaml::read_yaml(
    file.path(project, 'definitions', 'project.yml')
)$project$id
registry_references <- c(
    file.path('projects', 'test-project', 'results', 'models', 'main'),
    paste0(
        'cdrgam-project://', test_project_id,
        '/results/models/main'
    )
)
registry_resolved <- internal('.cdrgam_cli_registry_resolve')(
    test_configuration, registry_references,
    project_roots=test_project_roots
)
strict_resolved <- vapply(registry_references, function(path) {
    internal('.cdrgam_cli_managed_resolve')(
        test_configuration, path, project_roots=test_project_roots
    )
}, character(1), USE.NAMES=FALSE)
unsafe_registry_path <- tryCatch({
    internal('.cdrgam_cli_registry_resolve')(
        test_configuration, '../outside', project_roots=test_project_roots
    )
    NA_character_
}, error=function(error) conditionMessage(error))
unknown_registry_project <- tryCatch({
    internal('.cdrgam_cli_registry_resolve')(
        test_configuration,
        'cdrgam-project://unknown/results/models/main',
        project_roots=test_project_roots
    )
    NA_character_
}, error=function(error) conditionMessage(error))
registry_log <- internal('.cdrgam_cli_registry_work_log_paths')(
    test_configuration, test_project_id, 'fit', 'main',
    project_roots=test_project_roots
)
legacy_registry_log <- internal('.cdrgam_cli_registry_work_log_paths')(
    test_configuration, 'test-project', 'fit', 'main',
    project_roots=test_project_roots
)
stopifnot(
    identical(unname(registry_resolved), unname(strict_resolved)),
    grepl('not a valid relative path', unsafe_registry_path, fixed=TRUE),
    grepl('unknown project.id', unknown_registry_project, fixed=TRUE),
    same_path(
        unname(registry_log),
        internal('.cdrgam_cli_work_log_path')(
            list(root=project), 'fit', 'main'
        )
    ),
    is.na(legacy_registry_log)
)

editor_script <- file.path(temporary_parent, 'editor')
writeLines(c('#!/bin/sh', 'touch "$1"', 'exit 0'), editor_script)
Sys.chmod(editor_script, mode='0755')
old_visual <- Sys.getenv('VISUAL', unset=NA_character_)
old_editor_environment <- Sys.getenv('EDITOR', unset=NA_character_)
old_editor <- getOption('editor')
if (.Platform$OS.type == 'windows') {
    Sys.unsetenv('VISUAL')
    Sys.unsetenv('EDITOR')
    options(editor=function(path) {
        Sys.setFileTime(path, Sys.time())
        invisible(path)
    })
} else Sys.setenv(VISUAL=editor_script)
stopifnot(identical(cli_main(c('def', 'edit', 'site')), 0L))
stopifnot(identical(cli_main(c('def', 'init', 'scaffold')), 0L))
stopifnot(identical(cli_main(c(
    'def', 'edit', 'scaffold', '--dataset', 'training'
)), 0L))
stopifnot(identical(cli_main(c(
    'def', 'edit', 'scaffold', '--model', 'main'
)), 0L))
stopifnot(file.exists(file.path(
    root, 'projects', 'scaffold', 'definitions', 'models', 'main.yml'
)))
stopifnot(identical(cli_main(c(
    'def', 'edit', 'scaffold', '--model', 'main'
)), 0L))
unlink(file.path(root, 'projects', 'scaffold'), recursive=TRUE)
if (is.na(old_visual)) Sys.unsetenv('VISUAL') else Sys.setenv(VISUAL=old_visual)
if (is.na(old_editor_environment)) {
    Sys.unsetenv('EDITOR')
} else Sys.setenv(EDITOR=old_editor_environment)
options(editor=old_editor)

typed_csv <- file.path(temporary_parent, 'typed.csv')
writeLines(c('id,value', '001,1.5', '002,2.5'), typed_csv)
typed_data <- getFromNamespace('.cdrgam_cli_read_source', 'cdrgam.cli')(list(
    resolved_path=typed_csv, format='csv', separator=',',
    types=list(id='character')
))
stopifnot(
    identical(typed_data$id, c('001', '002')),
    is.double(typed_data$value)
)
inferred_data <- getFromNamespace('.cdrgam_cli_read_source', 'cdrgam.cli')(list(
    resolved_path=typed_csv, format='csv', separator=','
))
stopifnot(is.integer(inferred_data$id), is.double(inferred_data$value))

simulation <- simulate_cdr(
    list(x=function(lag) exp(-2 * lag)), n_impulses=80, n_responses=100,
    duration=12, window=1.5, noise_sd=0.5, seed=731
)
simulation$responses$row_id <- seq_len(nrow(simulation$responses))
simulation$responses$filter_group <- 'included'
simulation$responses$filter_factor <- ifelse(
    simulation$responses$row_id <= 60L, 'first', 'second'
)
simulation$impulses$document <- rep(c('a', 'b'), length.out=nrow(simulation$impulses))
simulation$impulses$sentence <- rep(c(1L, 2L), each=2L,
    length.out=nrow(simulation$impulses))
simulation$impulses$position <- rep(c(1L, 2L, 3L), length.out=nrow(simulation$impulses))
simulation$responses$document <- rep(c('a', 'b'), length.out=nrow(simulation$responses))
simulation$responses$sentence <- rep(c(1L, 2L), each=2L,
    length.out=nrow(simulation$responses))
simulation$responses$position <- rep(c(1L, 2L, 3L), length.out=nrow(simulation$responses))
dir.create(file.path(project, 'data'))
saveRDS(simulation$impulses, file.path(project, 'data', 'impulses.rds'))
saveRDS(simulation$responses, file.path(project, 'data', 'responses.rds'))
validation_responses <- simulation$responses
validation_responses$document <- factor(
    validation_responses$document,
    levels=rev(unique(validation_responses$document))
)
validation_responses$document[
    validation_responses$row_id == 75L
] <- NA_character_
levels(validation_responses$document) <- c(
    levels(validation_responses$document), 'heldout'
)
validation_responses$document[
    validation_responses$row_id == 75L
] <- 'heldout'
saveRDS(
    validation_responses,
    file.path(project, 'data', 'validation-responses.rds')
)

dataset_definition <- list(
    schema=1L,
    sources=list(
        impulses=list(path='data/impulses.rds', format='rds'),
        responses=list(path='data/responses.rds', format='rds')
    ),
    columns=list(
        impulse_time='time', response_time='time', row_id='row_id',
        factor_interactions=list(
            item_id=c('document', 'sentence', 'position')
        )
    ),
    filters=list(
        list(column='row_id', fun='>', args=30L),
        list(factor='filter_factor', min=35L),
        list(column='row_id', fun='<=', args=90L),
        list(column='filter_group', fun='==', args='included'),
        list(column='filter_group', fun='!=', args='excluded')
    )
)
yaml::write_yaml(
    dataset_definition,
    file.path(project, 'definitions', 'datasets', 'training.yml')
)
validation_definition <- dataset_definition
validation_definition$sources$responses$path <-
    'data/validation-responses.rds'
yaml::write_yaml(
    validation_definition,
    file.path(project, 'definitions', 'datasets', 'validation.yml')
)
model_definition <- list(
    schema=1L,
    datasets=list(train='training', val='validation'),
    window=c(0, 1.5),
    knots_l=c(0, 0.1, 0.3, 0.8, 1.5),
    k_l=5L,
    bs_l='cr',
    formula=paste(
        "response ~ s(item_id, bs='re') +",
        'irf(x) - irf(1)'
    ),
    fit=list(
        family='gaussian', link='identity', method='REML',
        backend='mgcv', engine='gam'
    )
)
multiline_model <- model_definition
multiline_model$formula <- paste(
    'response ~',
    "  s(item_id, bs='re') +",
    '  irf(x) -',
    '  irf(1)',
    sep='\n'
)
single_line_model <- multiline_model
single_line_model$formula <- "response ~ s(item_id, bs='re') + irf(x) - irf(1)"
validated_multiline <- getFromNamespace(
    '.cdrgam_cli_validate_model', 'cdrgam.cli'
)(multiline_model, 'multiline.yml')
validated_single_line <- getFromNamespace(
    '.cdrgam_cli_validate_model', 'cdrgam.cli'
)(single_line_model, 'single-line.yml')
stopifnot(
    identical(validated_multiline$formula, validated_single_line$formula),
    !grepl('\n', validated_multiline$formula, fixed=TRUE)
)
# A model-level history cap is a validated IRF default passed to the core.
validate_model <- getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')
capped_model <- single_line_model
capped_model$max_events <- 4L
stopifnot(identical(validate_model(capped_model, 'capped.yml')$max_events, 4L),
    'max_events' %in% getFromNamespace(
        '.cdrgam_cli_irf_default_keys', 'cdrgam.cli'))
for (invalid in list(0L, 2.5, 'four')) {
    invalid_cap <- capped_model
    invalid_cap$max_events <- invalid
    stopifnot(inherits(try(validate_model(invalid_cap, 'invalid-cap.yml'),
        silent=TRUE), 'try-error'))
}
uncentered_model <- single_line_model
uncentered_model$fit$center_predictors <- FALSE
stopifnot(identical(getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
    uncentered_model, 'uncentered.yml'
)$fit$center_predictors, FALSE))
invalid_centering <- uncentered_model
invalid_centering$fit$center_predictors <- 'yes'
invalid_centering_error <- tryCatch({
    getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
        invalid_centering, 'invalid-centering.yml'
    )
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl(
    'fit.center_predictors must be true or false', invalid_centering_error, fixed=TRUE
))
legacy_history_model <- model_definition
legacy_history_model$fit$history_length <- 8L
legacy_history_error <- tryCatch({
    getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
        legacy_history_model, 'legacy-history.yml'
    )
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(
    grepl('history_length', legacy_history_error, fixed=TRUE),
    grepl('unknown field', legacy_history_error, fixed=TRUE)
)
poisson_block_model <- model_definition
poisson_block_model$fit <- list(
    family='poisson', link='log', backend='block', method='REML'
)
stopifnot(inherits(
    getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
        poisson_block_model, 'poisson-block.yml'
    ),
    'list'
))
poisson_sparse_model <- poisson_block_model
poisson_sparse_model$fit$backend <- 'sparse'
stopifnot(inherits(
    getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
        poisson_sparse_model, 'poisson-sparse.yml'
    ),
    'list'
))
gamma_sparse_model <- poisson_sparse_model
gamma_sparse_model$fit$family <- 'Gamma'
stopifnot(inherits(
    getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
        gamma_sparse_model, 'gamma-sparse.yml'
    ),
    'list'
))
probit_sparse_model <- poisson_sparse_model
probit_sparse_model$fit <- list(
    family='binomial', link='probit', backend='sparse', method='REML'
)
probit_sparse_error <- tryCatch({
    getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
        probit_sparse_model, 'probit-sparse.yml'
    )
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl('sparse currently supports', probit_sparse_error, fixed=TRUE))
distributional_model <- model_definition
distributional_model$formula <- list(
    location=model_definition$formula,
    scale='~ irf(x) - irf(1)'
)
distributional_model$fit <- list(
    family='gaulss', backend='block', engine='gam', method='REML'
)
validated_distributional <- getFromNamespace(
    '.cdrgam_cli_validate_model', 'cdrgam.cli'
)(distributional_model, 'location-scale.yml')
distributional_sparse <- distributional_model
distributional_sparse$fit$backend <- 'sparse'
validated_distributional_sparse <- getFromNamespace(
    '.cdrgam_cli_validate_model', 'cdrgam.cli'
)(distributional_sparse, 'location-scale-sparse.yml')
stopifnot(
    identical(names(validated_distributional$formula), c('location', 'scale')),
    identical(validated_distributional$fit$family, 'gaulss'),
    identical(validated_distributional_sparse$fit$backend, 'sparse')
)
invalid_distributional <- distributional_model
invalid_distributional$fit$family <- 'gaussian'
invalid_distributional_error <- tryCatch({
    getFromNamespace('.cdrgam_cli_validate_model', 'cdrgam.cli')(
        invalid_distributional, 'invalid-distributional.yml'
    )
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl(
    'distributional formula requires fit.family gaulss',
    invalid_distributional_error,
    fixed=TRUE
))
yaml::write_yaml(
    model_definition, file.path(project, 'definitions', 'models', 'decay.yml')
)
yaml::write_yaml(
    distributional_model,
    file.path(project, 'definitions', 'models', 'location-scale.yml')
)
second_model <- model_definition
yaml::write_yaml(
    second_model, file.path(project, 'definitions', 'models', 'decay-two.yml')
)
yaml::write_yaml(list(
    schema=1L, model='decay',
    kind='booklet', pages=1L
), file.path(project, 'definitions', 'visualizations', 'diagnostics.yml'))
yaml::write_yaml(list(
    schema=1L, models=c('decay', 'decay-two'),
    evaluation=list(dataset='val', row_id='row_id'), methods=c('mse', 'mae')
), file.path(project, 'definitions', 'comparisons', 'alternatives.yml'))

# Filename stems are authoritative, so redundant identity fields are invalid
# even when their value happens to match the stem.
expect_redundant_definition_name <- function(path, field) {
    original <- yaml::read_yaml(path)
    on.exit(yaml::write_yaml(original, path), add=TRUE)
    changed <- original
    changed[[field]] <- sub('\\.ya?ml$', '', basename(path))
    yaml::write_yaml(changed, path)
    message <- tryCatch({
        getFromNamespace('.cdrgam_cli_read_definitions', 'cdrgam.cli')(
            'test-project', checkout=checkout
        )
        NA_character_
    }, error=function(error) conditionMessage(error))
    stopifnot(
        grepl(field, message, fixed=TRUE),
        grepl('derived from the file name', message, fixed=TRUE),
        grepl('must be omitted', message, fixed=TRUE)
    )
}
expect_redundant_definition_name(
    file.path(project, 'definitions', 'datasets', 'training.yml'),
    'dataset'
)
expect_redundant_definition_name(
    file.path(project, 'definitions', 'models', 'decay.yml'),
    'model'
)
expect_redundant_definition_name(
    file.path(project, 'definitions', 'visualizations', 'diagnostics.yml'),
    'visualization'
)
expect_redundant_definition_name(
    file.path(project, 'definitions', 'comparisons', 'alternatives.yml'),
    'comparison'
)

# An externally invalid definition remains editable. Only the staged result is
# validated before it replaces the file.
training_path <- file.path(project, 'definitions', 'datasets', 'training.yml')
invalid_training <- yaml::read_yaml(training_path)
invalid_training$dataset <- 'training'
yaml::write_yaml(invalid_training, training_path)
cdrgam_cli_def(
    'test-project', type='dataset', name='training',
    editor=function(path) {
        value <- yaml::read_yaml(path)
        stopifnot(identical(value$dataset, 'training'))
        value$dataset <- NULL
        yaml::write_yaml(value, path)
    }
)
stopifnot(
    !('dataset' %in% names(yaml::read_yaml(training_path))),
    identical(
        getFromNamespace('.cdrgam_cli_read_definitions', 'cdrgam.cli')(
            'test-project', checkout=checkout
        )$datasets$training$dataset,
        'training'
    )
)
cancelled_path <- file.path(
    project, 'definitions', 'models', 'cancelled-invalid.yml'
)
cancelled_draft <- file.path(
    project, '.cdrgam', 'drafts', 'model', 'cancelled-invalid.yml'
)
writeLines(c('schema: 1', 'model: cancelled-invalid'), cancelled_path)
cancelled_hash <- unname(tools::md5sum(cancelled_path))
cdrgam_cli_def(
    'test-project', type='model', name='cancelled-invalid',
    editor=function(path) invisible(path)
)
stopifnot(
    identical(unname(tools::md5sum(cancelled_path)), cancelled_hash),
    !file.exists(cancelled_draft)
)
unlink(cancelled_path)

# Edit selectors may be globs or regular expressions over the existing
# definitions; each match opens in turn, and a literal name keeps creating.
opened <- character()
record_editor <- function(path) {
    opened <<- c(opened, paste(readLines(path), collapse='\n'))
    invisible(path)
}
model_texts <- vapply(list.files(
    file.path(project, 'definitions', 'models'), pattern='[.]ya?ml$', full.names=TRUE
), function(path) paste(readLines(path), collapse='\n'), character(1))
cdrgam_cli_def('test-project', type='model', name='*', editor=record_editor)
stopifnot(length(opened) == length(model_texts), setequal(opened, model_texts))
opened <- character()
cdrgam_cli_def('test-project', type='model', name='re:^decay$', editor=record_editor)
stopifnot(identical(opened, paste(readLines(file.path(
    project, 'definitions', 'models', 'decay.yml'
)), collapse='\n')))
stopifnot(
    grepl('matched nothing', tryCatch(cdrgam_cli_def(
        'test-project', type='model', name='nothing-*', editor=record_editor
    ), error=conditionMessage)),
    grepl('must be literal', tryCatch(cdrgam_cli_def(
        'test-project', type='model', name='decay-*', source='decay',
        editor=record_editor
    ), error=conditionMessage))
)

# Invalid edits do not replace the published definition. Their draft is
# reopened by the next edit and removed after successful publication.
model_path <- file.path(project, 'definitions', 'models', 'decay.yml')
model_draft <- file.path(project, '.cdrgam', 'drafts', 'model', 'decay.yml')
model_before <- unname(tools::md5sum(model_path))
cdrgam_cli_def(
    'test-project', type='model', name='decay',
    editor=function(path) invisible(path)
)
stopifnot(identical(unname(tools::md5sum(model_path)), model_before))
invalid_edit <- tryCatch({
    cdrgam_cli_def(
        'test-project', type='model', name='decay',
        editor=function(path) {
            value <- yaml::read_yaml(path)
            value$model <- 'renamed'
            yaml::write_yaml(value, path)
        }
    )
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(
    grepl('derived from the file name', invalid_edit, fixed=TRUE),
    grepl('must be omitted', invalid_edit, fixed=TRUE),
    grepl(basename(model_draft), invalid_edit, fixed=TRUE),
    identical(unname(tools::md5sum(model_path)), model_before),
    identical(yaml::read_yaml(model_draft)$model, 'renamed')
)
cdrgam_cli_def(
    'test-project', type='model', name='decay',
    editor=function(path) {
        value <- yaml::read_yaml(path)
        stopifnot(identical(value$model, 'renamed'))
        value$model <- NULL
        yaml::write_yaml(value, path)
    }
)
stopifnot(!file.exists(model_draft))
ambiguous_path <- file.path(
    project, 'definitions', 'models', 'ambiguous.yml'
)
ambiguous_draft <- file.path(
    project, '.cdrgam', 'drafts', 'model', 'ambiguous.yml'
)
ambiguous_error <- tryCatch({
    cdrgam_cli_def(
        'test-project', type='model', name='ambiguous',
        editor=function(path) {
            Sys.setFileTime(path, Sys.time())
            invisible(path)
        }
    )
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(
    grepl('missing datasets', ambiguous_error, fixed=TRUE),
    !file.exists(ambiguous_path),
    file.exists(ambiguous_draft)
)
cdrgam_cli_def(
    'test-project', type='model', name='ambiguous',
    editor=function(path) {
        value <- yaml::read_yaml(path)
        value$datasets$train <- 'training'
        yaml::write_yaml(value, path)
    }
)
stopifnot(file.exists(ambiguous_path), !file.exists(ambiguous_draft))
unlink(ambiguous_path)

# Project copying republishes user-owned definitions and code with a fresh
# project identity and no generated artifacts.
old_source_visual <- Sys.getenv('VISUAL', unset=NA_character_)
old_source_editor_environment <- Sys.getenv('EDITOR', unset=NA_character_)
old_source_editor <- getOption('editor')
if (.Platform$OS.type == 'windows') {
    Sys.unsetenv('VISUAL')
    Sys.unsetenv('EDITOR')
    options(editor=function(path) {
        Sys.setFileTime(path, Sys.time())
        invisible(path)
    })
} else Sys.setenv(VISUAL=editor_script)
writeLines('not a definition', file.path(project, 'results', 'analyses', 'sentinel.txt'))
writeLines('project source', file.path(project, 'code', 'sentinel.R'))
stopifnot(identical(cli_main(c(
    'def', 'edit', 'test-copy', '--source', 'test-project'
)), 0L))
copied_project <- file.path(root, 'projects', 'test-copy')
source_project_definition <- yaml::read_yaml(
    file.path(project, 'definitions', 'project.yml')
)
copied_project_definition <- yaml::read_yaml(
    file.path(copied_project, 'definitions', 'project.yml')
)
stopifnot(
    identical(copied_project_definition$project$name, 'test-copy'),
    !identical(
        copied_project_definition$project$id,
        source_project_definition$project$id
    ),
    file.exists(file.path(
        copied_project, 'definitions', 'models', 'decay.yml'
    )),
    identical(
        readLines(file.path(copied_project, 'code', 'sentinel.R'), warn=FALSE),
        'project source'
    ),
    !file.exists(file.path(copied_project, 'results', 'analyses', 'sentinel.txt')),
    !file.exists(file.path(copied_project, '.cdrgam'))
)
unlink(file.path(project, 'results', 'analyses', 'sentinel.txt'))
unlink(file.path(project, 'code', 'sentinel.R'))
existing_copy_error <- tryCatch({
    cli_main(c('def', 'edit', 'test-copy', '--source', 'test-project'))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl('already exists', existing_copy_error, fixed=TRUE))

# A source combined with a subordinate selector initializes an editable target
# without rewriting the source YAML. The target filename supplies its identity.
source_model_lines <- readLines(model_path, warn=FALSE)
writeLines(c(
    '# Formatting and comments survive source initialization.',
    source_model_lines
), model_path, useBytes=TRUE)
source_model_bytes <- readBin(
    model_path, what='raw', n=file.info(model_path)$size
)
cancelled_source_path <- file.path(
    project, 'definitions', 'models', 'decay-copy-cancelled.yml'
)
cancelled_source_draft <- file.path(
    project, '.cdrgam', 'drafts', 'model', 'decay-copy-cancelled.yml'
)
cdrgam_cli_def(
    'test-project', type='model', name='decay-copy-cancelled', source='decay',
    editor=function(path) invisible(path)
)
stopifnot(
    !file.exists(cancelled_source_path),
    !file.exists(cancelled_source_draft)
)
stopifnot(identical(cli_main(c(
    'def', 'edit', 'test-project', '--model',
    'decay-copy-a', 'decay-copy-b',
    '--source', 'decay'
)), 0L))
copied_model_paths <- file.path(
    project, 'definitions', 'models',
    paste0(c('decay-copy-a', 'decay-copy-b'), '.yml')
)
source_model <- yaml::read_yaml(model_path)
for (index in seq_along(copied_model_paths)) {
    copied_model <- yaml::read_yaml(copied_model_paths[[index]])
    copied_model_bytes <- readBin(
        copied_model_paths[[index]], what='raw',
        n=file.info(copied_model_paths[[index]])$size
    )
    stopifnot(
        identical(copied_model, source_model),
        identical(copied_model_bytes, source_model_bytes)
    )
}
source_editor_ran <- FALSE
cdrgam_cli_def(
    'test-project', type='model', name='decay-copy-edited', source='decay',
    editor=function(path) {
        source_editor_ran <<- TRUE
        value <- yaml::read_yaml(path)
        value$formula <- paste(value$formula, '+ 0')
        yaml::write_yaml(value, path)
    }
)
edited_copy <- yaml::read_yaml(file.path(
    project, 'definitions', 'models', 'decay-copy-edited.yml'
))
stopifnot(
    source_editor_ran,
    identical(edited_copy$formula, paste(source_model$formula, '+ 0'))
)
missing_source_error <- tryCatch({
    cli_main(c(
        'def', 'edit', 'test-project', '--model', 'missing-copy',
        '--source', 'missing'
    ))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(
    grepl('does not exist', missing_source_error, fixed=TRUE),
    !file.exists(file.path(
        project, 'definitions', 'models', 'missing-copy.yml'
    ))
)
existing_definition_error <- tryCatch({
    cli_main(c(
        'def', 'edit', 'test-project', '--model', 'decay-copy-a',
        '--source', 'decay'
    ))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl(
    'already exists', existing_definition_error, fixed=TRUE
))
copied_model_artifact <- file.path(project, 'results', 'models', 'decay-copy-b')
dir.create(copied_model_artifact)
writeLines('generated', file.path(copied_model_artifact, 'result.txt'))
result_guard_error <- tryCatch({
    cli_main(c(
        'def', 'rm', 'test-project', '--model', 'decay-copy-*'
    ))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl(
    'cdrgam purge -P test-project -m decay-copy-b',
    result_guard_error, fixed=TRUE
))
stopifnot(all(file.exists(copied_model_paths)))
purge_definitions <- internal('.cdrgam_cli_read_definitions')(
    'test-project', check_sources=FALSE, checkout=checkout
)
orphan_output <- file.path(project, 'results', 'models', 'decay-copy-a')
orphan_key <- paste(
    'fit', test_project_id, 'decay-copy-a', 'orphan-identity', sep=':'
)
orphan_item <- list(
    key=orphan_key, project='test-project', kind='fit', name='decay-copy-a',
    identity='orphan-identity', output=orphan_output,
    dependencies=character()
)
orphan_graph <- list(
    items=stats::setNames(list(orphan_item), orphan_key),
    targets=orphan_key,
    definitions=list(`test-project`=purge_definitions)
)
internal('.cdrgam_cli_registry_record_graph')(
    test_configuration, orphan_graph, 'purge-registry-only-test'
)
orphan_attempt <- file.path(
    project, '.cdrgam', 'work', 'fit_decay-copy-a',
    'orphan-identity', 'attempt'
)
dir.create(orphan_attempt, recursive=TRUE)
internal('.cdrgam_cli_registry_attempt')(
    test_configuration, orphan_item,
    list(
        status='failed', job_id=NULL, path=orphan_attempt,
        definitions=purge_definitions
    )
)
stopifnot(!file.exists(orphan_output), dir.exists(orphan_attempt))
cdrgam_cli_purge(
    projects='test-project', models='decay-copy-a', force=TRUE
)
orphan_count <- internal('.cdrgam_cli_registry_exec')(
    test_configuration,
    paste0(
        'SELECT COUNT(*) AS n FROM work_items WHERE work_key=',
        internal('.cdrgam_cli_sql_quote')(orphan_key)
    ),
    query=TRUE
)$n[[1L]]
stopifnot(orphan_count == 0L, !dir.exists(orphan_attempt))
# A failed attempt that the registry no longer references must still be
# removed with its model; otherwise the next run resumes it and its stale
# optimizer checkpoints.
unregistered_attempt <- file.path(
    project, '.cdrgam', 'work', 'fit_decay-copy-b',
    'unregistered-identity', 'attempt', '.cdrgam', 'autosimplify', 'steps',
    '002'
)
dir.create(unregistered_attempt, recursive=TRUE)
writeLines('stale', file.path(unregistered_attempt, 'optimizer-checkpoint.rds'))
unrelated_attempt <- file.path(
    project, '.cdrgam', 'work', 'fit_decay-copy-bb', 'identity', 'attempt'
)
dir.create(unrelated_attempt, recursive=TRUE)
work_purge_preview <- cdrgam_cli_purge(
    projects='test-project', models='decay-copy-b', force=FALSE
)
stopifnot(
    any(vapply(work_purge_preview, same_path, logical(1), right=file.path(
        project, '.cdrgam', 'work', 'fit_decay-copy-b'
    ))),
    !any(under_path(work_purge_preview, file.path(
        project, '.cdrgam', 'work', 'fit_decay-copy-bb'
    )))
)
cdrgam_cli_purge(
    projects='test-project', models='decay-copy-b', force=TRUE
)
stopifnot(
    !dir.exists(file.path(project, '.cdrgam', 'work', 'fit_decay-copy-b')),
    dir.exists(unrelated_attempt)
)
unlink(dirname(dirname(unrelated_attempt)), recursive=TRUE)
stopifnot(identical(cli_main(c(
    'def', 'rm', 'test-project', '--model', 'decay-copy-*'
)), 0L))
stopifnot(!any(file.exists(copied_model_paths)))
referenced_definition_error <- tryCatch({
    cli_main(c(
        'def', 'rm', 'test-project', '--dataset', 'training'
    ))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(
    grepl('referenced by: model', referenced_definition_error, fixed=TRUE),
    file.exists(file.path(
        project, 'definitions', 'datasets', 'training.yml'
    ))
)
stopifnot(identical(cli_main(c(
    'def', 'edit', 'test-project', '--dataset',
    'validation-copy-a', 'validation-copy-b',
    '--source', 'validation'
)), 0L))
validation_copy_paths <- file.path(
    project, 'definitions', 'datasets',
    paste0(c('validation-copy-a', 'validation-copy-b'), '.yml')
)
stopifnot(all(file.exists(validation_copy_paths)))
stopifnot(identical(cli_main(c(
    'def', 'rm', 'test-project', '--dataset', 'validation-copy-*'
)), 0L))
stopifnot(!any(file.exists(validation_copy_paths)))
if (is.na(old_source_visual)) {
    Sys.unsetenv('VISUAL')
} else {
    Sys.setenv(VISUAL=old_source_visual)
}
if (is.na(old_source_editor_environment)) {
    Sys.unsetenv('EDITOR')
} else Sys.setenv(EDITOR=old_source_editor_environment)
options(editor=old_source_editor)

listed <- cdrgam_cli_list('test-project')$`test-project`
stopifnot(
    identical(listed$datasets, c('training', 'validation')),
    setequal(listed$models, c('decay', 'decay-two', 'location-scale')),
    identical(listed$visualizations, 'diagnostics'),
    identical(listed$comparisons, 'alternatives')
)

list_definitions <- getFromNamespace(
    '.cdrgam_cli_list_definitions', 'cdrgam.cli'
)
project_list_output <- capture.output(stopifnot(identical(
    cli_main(c('def', 'ls')), 0L
)))
stopifnot(
    any(grepl('test-project', project_list_output, fixed=TRUE)),
    !any(grepl('training', project_list_output, fixed=TRUE))
)
all_definitions_output <- capture.output(
    all_definitions <- list_definitions('test-project', checkout=checkout)
)
selected_definitions_output <- capture.output(
    selected_definitions <- list_definitions(
        'test-project',
        list(dataset='train*', model=c('decay', 'location-*')),
        checkout=checkout
    )
)
stopifnot(
    identical(
        all_definitions$type,
        c(
            'project', 'dataset', 'dataset', 'model', 'model', 'model',
            'visualization', 'comparison'
        )
    ),
    identical(
        paste(selected_definitions$type, selected_definitions$name),
        c('dataset training', 'model decay', 'model location-scale')
    ),
    any(grepl('definitions/models/decay.yml', selected_definitions_output,
        fixed=TRUE)),
    length(all_definitions_output) > 1L,
    identical(cli_main(c(
        'def', 'ls', 'test-project', '--dataset', 'train*',
        '--model', 'decay', 'location-*'
    )), 0L)
)
models_only_output <- capture.output(stopifnot(identical(
    cli_main(c('def', 'ls', 'test-project', '--model')), 0L
)))
stopifnot(
    any(grepl('decay', models_only_output, fixed=TRUE)),
    any(grepl('location-scale', models_only_output, fixed=TRUE)),
    !any(grepl('training', models_only_output, fixed=TRUE))
)
old_del_error <- tryCatch({
    cli_main(c('def', 'del', 'test-project', '--model', 'decay'))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl(
    'Unknown command: cdrgam def del', old_del_error, fixed=TRUE
))

stopifnot(identical(cli_main(c('def', 'val', 'site')), 0L))
stopifnot(identical(cli_main(c(
    'def', 'val', 'test-project', '--model', 'decay', '--deep'
)), 0L))
broken_definition_path <- file.path(
    project, 'definitions', 'models',
    paste0(c('externally-broken-a', 'externally-broken-b'), '.yml')
)
for (index in seq_along(broken_definition_path)) yaml::write_yaml(
    list(schema=1L),
    broken_definition_path[[index]]
)
stopifnot(identical(cli_main(c(
    'def', 'val', 'test-project', '--dataset', 'training', 'validation'
)), 0L))
broken_definitions_error <- tryCatch({
    cli_main(c(
        'def', 'val', 'test-project', '--model', 'externally-*'
    ))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(all(vapply(
    c('externally-broken-a', 'externally-broken-b'),
    grepl, logical(1), x=broken_definitions_error, fixed=TRUE
)))
broken_project_error <- tryCatch({
    cli_main(c('def', 'val', 'test-project'))
    NA_character_
}, error=function(error) conditionMessage(error))
stopifnot(grepl(
    'missing required fields', broken_project_error, fixed=TRUE
))
unlink(broken_definition_path)

validation <- cdrgam_cli_validate('test-project', deep=TRUE)$`test-project`
stopifnot(
    validation$valid, validation$datasets == 2L, validation$models == 3L,
    validation$visualizations == 1L, validation$comparisons == 1L
)
training_definition_path <- file.path(
    project, 'definitions', 'datasets', 'training.yml'
)
relative_training_definition <- yaml::read_yaml(training_definition_path)
absolute_training_definition <- relative_training_definition
absolute_training_definition$sources$impulses$path <- file.path(
    project, 'data', 'impulses.rds'
)
yaml::write_yaml(absolute_training_definition, training_definition_path)
internal_absolute_error <- tryCatch({
    cdrgam_cli_validate('test-project', deep=FALSE)
    NA_character_
}, error=function(error) conditionMessage(error))
yaml::write_yaml(relative_training_definition, training_definition_path)
stopifnot(grepl(
    'must be relative to the project', internal_absolute_error, fixed=TRUE
))
loaded_definition <- getFromNamespace(
    '.cdrgam_cli_read_definitions', 'cdrgam.cli'
)('test-project')$datasets$training
loaded_definitions <- getFromNamespace(
    '.cdrgam_cli_read_definitions', 'cdrgam.cli'
)('test-project')
stopifnot(
    identical(loaded_definitions$datasets$training$dataset, 'training'),
    identical(loaded_definitions$models$decay$model, 'decay'),
    identical(
        loaded_definitions$visualizations$diagnostics$visualization,
        'diagnostics'
    ),
    identical(
        loaded_definitions$comparisons$alternatives$comparison,
        'alternatives'
    ),
    !('dataset' %in% names(yaml::read_yaml(training_definition_path))),
    !('model' %in% names(yaml::read_yaml(model_path)))
)
loaded_data <- getFromNamespace(
    '.cdrgam_cli_load_dataset', 'cdrgam.cli'
)(loaded_definition)
stopifnot(
    is.factor(loaded_data$impulses$item_id),
    is.factor(loaded_data$responses$item_id),
    nlevels(loaded_data$responses$item_id) == nrow(unique(
        loaded_data$responses[c('document', 'sentence', 'position')]
    ))
)

fit_plan <- cdrgam_cli_plan(projects='test-project', models='decay')
stopifnot(
    nrow(fit_plan) == 1L, fit_plan$kind == 'fit', fit_plan$state == 'missing',
    same_path(fit_plan$path, file.path(project, 'results', 'models', 'decay'))
)
regex_fit_plan <- cdrgam_cli_plan(
    projects='re:^test-project$', models='re:^decay(-two)?$'
)
stopifnot(
    nrow(regex_fit_plan) == 2L,
    identical(regex_fit_plan$kind, c('fit', 'fit')),
    setequal(regex_fit_plan$name, c('decay', 'decay-two'))
)
fit_identity <- fit_plan$identity
cdrgam_cli_run(projects='test-project', models='decay')
fit_manifest <- yaml::read_yaml(file.path(project, 'results', 'models', 'decay', 'manifest.yml'))
work_root <- file.path(project, '.cdrgam', 'work')
coefficient_table <- utils::read.csv(
    file.path(project, 'results', 'models', 'decay', 'coefficients.csv'),
    check.names=FALSE
)
smooth_table <- utils::read.csv(
    file.path(project, 'results', 'models', 'decay', 'smooths.csv'),
    check.names=FALSE
)
stopifnot(
    fit_manifest$identity == fit_identity,
    identical(fit_manifest$contract$kind, 'fit'),
    is.null(fit_manifest$contract$schema),
    is.null(fit_manifest$contract$definition$schema),
    is.null(fit_manifest$contract$inputs$training_data$definition$schema),
    is.null(fit_manifest$contract$cdrgam_implementation),
    is.null(fit_manifest$contract$inputs$training_data$cdrgam_implementation),
    !is.null(fit_manifest$execution$cdrgam$code_md5),
    !is.null(fit_manifest$execution$cdrgam_cli$code_md5),
    identical(
        unlist(fit_manifest$configuration$effective$preparation$window),
        c(0, 1.5)
    ),
    fit_manifest$configuration$effective$preparation$history == 'auto',
    isTRUE(fit_manifest$configuration$effective$preparation$drop.unused.levels),
    fit_manifest$configuration$effective$fitting$backend == 'mgcv',
    is.character(fit_manifest$result$formulas$user),
    grepl('response ~', fit_manifest$result$formulas$user, fixed=TRUE),
    file.exists(file.path(project, 'results', 'models', 'decay', 'booklet.pdf')),
    identical(fit_manifest$result$booklet$scope, 'population'),
    identical(names(coefficient_table),
        c('term', 'Estimate', 'Std. Error', 't value', 'Pr(>|t|)')),
    nrow(coefficient_table) < length(stats::coef(readRDS(
        file.path(project, 'results', 'models', 'decay', 'fit.rds')
    ))),
    identical(
        names(smooth_table),
        c('term', 'edf', 'Ref.df', 'F', 'p-value', 'test_status')
    ),
    all(nzchar(smooth_table$test_status)),
    dir.exists(file.path(work_root, 'fit_decay', fit_identity)),
    !dir.exists(file.path(root, '.cdrgam', 'works', 'test-project')),
    !dir.exists(file.path(project, 'results', 'models', 'decay', 'predictions'))
)

autosimplify_item <- internal('.cdrgam_cli_fit_item')(
    loaded_definitions, 'decay'
)
autosimplify_item$model$autosimplify <- internal(
    '.cdrgam_cli_validate_autosimplify'
)(list(max_steps=2L, conservatism=1), 'test autosimplify')
autosimplify_stage <- file.path(temporary_parent, 'autosimplify-fit')
dir.create(autosimplify_stage)
autosimplify_result <- internal('.cdrgam_cli_execute_fit')(
    autosimplify_item, autosimplify_stage
)
stopifnot(
    isTRUE(autosimplify_result$diagnostics$converged),
    identical(autosimplify_result$derivation$steps, 1L),
    file.exists(file.path(autosimplify_stage, 'fit.rds')),
    file.exists(file.path(autosimplify_stage, 'derived-config.yml')),
    file.exists(file.path(
        autosimplify_stage, '.cdrgam', 'autosimplify', 'chain.yml'
    )),
    internal('.cdrgam_cli_valid_derivation')(
        autosimplify_stage, autosimplify_result$derivation
    )
)
autosimplify_derived_path <- file.path(
    autosimplify_stage, 'derived-config.yml'
)
autosimplify_derived <- yaml::read_yaml(autosimplify_derived_path)
autosimplify_tampered <- autosimplify_derived
autosimplify_tampered$formula <- 'response ~ 1'
yaml::write_yaml(autosimplify_tampered, autosimplify_derived_path)
stopifnot(!internal('.cdrgam_cli_valid_derivation')(
    autosimplify_stage, autosimplify_result$derivation
))
yaml::write_yaml(autosimplify_derived, autosimplify_derived_path)
stopifnot(internal('.cdrgam_cli_valid_derivation')(
    autosimplify_stage, autosimplify_result$derivation
))

# Each finished autosimplification step is published provisionally; earlier
# steps move to model_history/, and an unresolved chain still yields a model.
local({
    namespace <- asNamespace('cdrgam.cli')
    replaced <- c(
        '.cdrgam_cli_execute_fit_once',
        '.cdrgam_cli_core_suggest_simplifications',
        '.cdrgam_cli_select_simplification',
        '.cdrgam_cli_render_step_booklet'
    )
    originals <- mget(replaced, envir=namespace)
    on.exit(for (name in replaced) {
        assignInNamespace(name, originals[[name]], 'cdrgam.cli')
    }, add=TRUE)
    item <- autosimplify_item
    item$output <- file.path(temporary_parent, 'staged-publication', 'model')
    stage <- file.path(temporary_parent, 'staged-publication', 'attempt-1')
    dir.create(stage, recursive=TRUE)
    seen <- list()
    fits <- 0L
    warning_diagnostics <- list(
        outcome='warning', converged=TRUE,
        reasons=list(list(code='indefinite_outer_hessian', message='Indefinite.'))
    )
    assignInNamespace('.cdrgam_cli_execute_fit_once', function(
            item, stage, model=item$model, data=NULL, render_booklet=TRUE
    ) {
        fits <<- fits + 1L
        seen[[fits]] <<- internal('.cdrgam_cli_read_manifest')(item$output)
        writeLines(paste('fit', fits), file.path(stage, 'fit.rds'))
        list(
            diagnostics=warning_diagnostics,
            formulas=list(effective=model$formula), .fit=fits
        )
    }, 'cdrgam.cli')
    assignInNamespace(
        '.cdrgam_cli_core_suggest_simplifications',
        function(fit, ...) structure(list(fit=fit), class='fake_report'),
        'cdrgam.cli'
    )
    assignInNamespace('.cdrgam_cli_select_simplification', function(report, policy) {
        if (report$fit > 1L) return(NULL)
        list(
            candidate=list(term='x', action='drop_term'),
            patch=internal('.cdrgam_cli_formula_patch')(
                'formula', item$model$formula, 'response ~ 1', 'test'
            )
        )
    }, 'cdrgam.cli')
    assignInNamespace(
        '.cdrgam_cli_render_step_booklet', function(fit, step) NULL, 'cdrgam.cli'
    )
    registerS3method('as.data.frame', 'fake_report', function(x, ...) {
        data.frame(term=character())
    })
    registerS3method('print', 'fake_report', function(x, ...) invisible(x))
    published <- 0L
    result <- internal('.cdrgam_cli_execute_fit')(
        item, stage, publish=function(build) {
            published <<- published + 1L
            internal('.cdrgam_cli_publish_directory')(
                build, item$output, loaded_definitions, item
            )
        }
    )
    stopifnot(
        identical(published, 2L),
        is.null(seen[[1L]]),
        identical(seen[[2L]]$status, 'provisional'),
        identical(seen[[2L]]$autosimplify_step, 1L),
        identical(seen[[2L]]$attempt, 'attempt-1'),
        identical(result$derivation$outcome, 'unresolved'),
        grepl('stopped after 2 fits: no allowed simplification',
            result$derivation$message, fixed=TRUE),
        grepl('model_history/', result$derivation$message, fixed=TRUE),
        identical(readLines(file.path(stage, 'fit.rds')), 'fit 2'),
        identical(readLines(file.path(
            stage, 'model_history', '001', 'fit.rds'
        )), 'fit 1'),
        file.exists(file.path(stage, 'model_history', '001', 'derived-config.yml')),
        !dir.exists(file.path(stage, '.cdrgam', 'autosimplify', 'steps')),
        identical(
            internal('.cdrgam_cli_publication_outputs')(stage)[
                startsWith(internal('.cdrgam_cli_publication_outputs')(stage),
                    'model_history')
            ],
            character()
        ),
        internal('.cdrgam_cli_valid_derivation')(stage, result$derivation)
    )
    unresolved_manifest <- list(
        schema=1L, status='complete', kind='fit', identity=item$identity,
        result=list(diagnostics=warning_diagnostics, derivation=result$derivation),
        outputs=list()
    )
    internal('.cdrgam_cli_write_yaml')(
        unresolved_manifest, file.path(stage, 'manifest.yml')
    )
    stopifnot(!internal('.cdrgam_cli_complete_artifact')(stage, item$identity))
})

prediction_plan <- cdrgam_cli_plan(
    projects='test-project', models='decay', predictions='val'
)
stopifnot(
    nrow(prediction_plan) == 2L,
    identical(prediction_plan$kind, c('fit', 'prediction')),
    prediction_plan$target[prediction_plan$kind == 'prediction'],
    endsWith(
        prediction_plan$path[prediction_plan$kind == 'prediction'],
        'models/decay/predictions/validation'
    )
)
cdrgam_cli_run(projects='test-project', models='decay', predictions='val')
prediction_path <- file.path(project, 'results', 'models', 'decay', 'predictions', 'validation')
predictions <- utils::read.csv(file.path(prediction_path, 'predictions.csv'))
expected_responses <- simulation$responses[
    simulation$responses$row_id > 60L & simulation$responses$row_id <= 90L,
    , drop=FALSE
]
stopifnot(
    nrow(predictions) == nrow(expected_responses),
    identical(predictions$row_id, expected_responses$row_id),
    all(is.finite(predictions$prediction)),
    all(is.finite(predictions$link_prediction)),
    all(is.finite(predictions$link_prediction_se)),
    max(abs(predictions$prediction - predictions$link_prediction)) < 1e-10,
    predictions$source_row[predictions$row_id == 75L] > 0L
)

cdrgam_cli_run(
    projects='test-project', models='location-scale', predictions='val'
)
distributional_path <- file.path(
    project, 'results', 'models', 'location-scale', 'predictions', 'validation'
)
distributional_predictions <- utils::read.csv(
    file.path(distributional_path, 'predictions.csv'),
    check.names=FALSE
)
distributional_manifest <- yaml::read_yaml(file.path(
    project, 'results', 'models', 'location-scale', 'manifest.yml'
))
stopifnot(
    identical(
        names(distributional_manifest$result$formulas$user),
        c('location', 'scale')
    ),
    all(c(
        'location_prediction', 'location_prediction_se',
        'location_link_prediction', 'location_link_prediction_se',
        'scale_prediction', 'scale_prediction_se',
        'scale_link_prediction', 'scale_link_prediction_se',
        'standard_deviation_prediction',
        'standard_deviation_prediction_se'
    ) %in% names(distributional_predictions)),
    all(is.finite(distributional_predictions$location_prediction)),
    all(distributional_predictions$scale_prediction > 0),
    max(abs(
        distributional_predictions$standard_deviation_prediction -
            1 / distributional_predictions$scale_prediction
    )) < 1e-10,
    max(abs(
        distributional_predictions$prediction -
            distributional_predictions$location_prediction
    )) < 1e-10
)

fallback <- cdrgam_cli_plan(
    projects='test-project', models='decay', predictions='validation'
)
stopifnot(
    fallback$identity[fallback$kind == 'prediction'] ==
        prediction_plan$identity[prediction_plan$kind == 'prediction']
)

visualization_plan <- cdrgam_cli_plan(
    projects='test-project', models='decay', visualizations='diagnostics'
)
stopifnot(
    nrow(visualization_plan) == 2L,
    sum(visualization_plan$target) == 1L,
    visualization_plan$kind[visualization_plan$target] == 'visualization'
)
cdrgam_cli_run(
    projects='test-project', models='decay', visualizations='diagnostics'
)
stopifnot(file.exists(file.path(
    project, 'results', 'visualizations',
    'diagnostics', 'booklet.pdf'
)))

effect_definition <- list(
    schema=1L, model='decay',
    query=list(
        terms=list(predictors='*'), composition='total',
        axes=list(
            lag=list(grid='fitted', n=31L),
            predictors=list(
                '*'=list(at=list(summary='mean', 'offset-sd'=1))
            )
        ),
        uncertainty=list(level=0.9, kind='pointwise')
    ),
    render=list(
        geometry='line',
        mappings=list(x='lag', y='estimate', color='term'),
        interval='ribbon', theme='paper', formats='pdf'
    )
)
effect_definition_path <- file.path(
    project, 'definitions', 'visualizations', 'effects.yml'
)
yaml::write_yaml(effect_definition, effect_definition_path)
effect_plan <- cdrgam_cli_plan(
    projects='test-project', visualizations='effects'
)
stopifnot(
    identical(effect_plan$kind, c('fit', 'visualization')),
    effect_plan$target[effect_plan$kind == 'visualization']
)
cdrgam_cli_run(projects='test-project', visualizations='effects')
# The visualization evaluates its effect from the fit and writes the
# plotted numbers beside the figure.
visualization_artifact <- file.path(
    project, 'results', 'visualizations', 'effects'
)
effect_artifact <- visualization_artifact
read_grid <- function(path, name='effect-grid.csv') {
    utils::read.csv(file.path(path, name))
}
effect_grid <- read_grid(effect_artifact)
stopifnot(
    nrow(effect_grid) == 31L,
    all(c('lag', 'x', 'estimate', 'se', 'lower', 'upper') %in% names(effect_grid)),
    file.exists(file.path(effect_artifact, 'effect-grid.csv')),
    file.exists(file.path(visualization_artifact, 'visualization.pdf')),
    file.exists(file.path(visualization_artifact, 'plot.rds'))
)

# Effect grids are not cached: a fresh visualization plans nothing else,
# and no effect directory exists in the work tree.
fresh_plan <- cdrgam_cli_plan(projects='test-project', visualizations='effects')
stopifnot(
    identical(fresh_plan$kind, c('fit', 'visualization')),
    all(fresh_plan$state[fresh_plan$kind == 'visualization'] == 'complete'),
    !length(Sys.glob(file.path(project, '.cdrgam', 'work', 'effect_*')))
)

# A reference subtracts the functional at reference axis values, and a test
# request writes joint Wald tests beside the effect grid.
contrast_definition <- effect_definition
contrast_definition$query$reference <- list(x=list(at=list(summary='mean')))
contrast_definition$query$test <- TRUE
contrast_definition_path <- file.path(
    project, 'definitions', 'visualizations', 'effect-contrast.yml'
)
yaml::write_yaml(contrast_definition, contrast_definition_path)
cdrgam_cli_run(projects='test-project', visualizations='effect-contrast')
contrast_artifact <- file.path(
    project, 'results', 'visualizations', 'effect-contrast'
)
contrast_grid <- read_grid(contrast_artifact)
contrast_tests <- utils::read.csv(file.path(contrast_artifact, 'effect-tests.csv'))
stopifnot(
    nrow(contrast_grid) == 31L,
    'x_reference' %in% names(contrast_grid),
    all(contrast_grid$x_reference < contrast_grid$x),
    nrow(contrast_tests) >= 1L,
    all(c('statistic', 'df', 'p_value', 'layer') %in% names(contrast_tests)),
    all(contrast_tests$df >= 1L)
)
unlink(contrast_definition_path)

surface_definition <- effect_definition
surface_definition$query$axes$lag$n <- 17L
surface_definition$query$axes$predictors <- list(
    x=list(quantiles=c(0.1, 0.3, 0.5, 0.7, 0.9))
)
surface_definition$render <- list(
    geometry='raster-contour',
    mappings=list(x='lag', y='predictor:x', fill='estimate'),
    interval='companion', theme='minimal', formats='pdf'
)
yaml::write_yaml(surface_definition, file.path(
    project, 'definitions', 'visualizations', 'effect-surface.yml'
))
cdrgam_cli_run(projects='test-project', visualizations='effect-surface')
surface_artifact <- file.path(
    project, 'results', 'visualizations', 'effect-surface'
)
stopifnot(
    file.exists(file.path(surface_artifact, 'visualization.pdf')),
    file.exists(file.path(
        surface_artifact, 'visualization-uncertainty.pdf'
    ))
)

# Presets expand to ordinary effect queries. The lag preset plots each
# univariate IRF at the mean plus one SD relative to the mean, with
# simultaneous intervals; the predictor preset holds lag at the term's peak.
yaml::write_yaml(list(
    schema=1L, model='decay', preset='irf-lag', options=list(n=21L),
    render=list(formats='pdf')
), file.path(project, 'definitions', 'visualizations', 'irf-lag.yml'))
yaml::write_yaml(list(
    schema=1L, model='decay', preset='irf-predictor',
    options=list(n=11L, hold=list(lag='peak'), values=list(range=c('mean - sd', 'mean + sd')))
), file.path(project, 'definitions', 'visualizations', 'irf-predictor.yml'))
cdrgam_cli_run(projects='test-project', visualizations=c('irf-lag', 'irf-predictor'))
preset_effects <- file.path(
    project, 'results', 'visualizations', c('irf-lag', 'irf-predictor')
)
lag_grid <- read_grid(preset_effects[[1L]])
predictor_grid <- read_grid(preset_effects[[2L]])
stopifnot(
    nrow(lag_grid) == 21L, identical(unique(lag_grid$term), 'x'),
    all(lag_grid$critical_value >= stats::qnorm(0.975)),
    isTRUE(all.equal(lag_grid$upper - lag_grid$estimate,
        lag_grid$critical_value * lag_grid$se)),
    length(unique(lag_grid$x)) == 1L, all(lag_grid$x > lag_grid$x_reference),
    nrow(predictor_grid) == 11L, length(unique(predictor_grid$lag)) == 1L,
    identical(predictor_grid$predictor_value, predictor_grid$x),
    file.exists(file.path(
        project, 'results', 'visualizations', 'irf-lag',
        'visualization.pdf'
    )),
    file.exists(file.path(
        project, 'results', 'visualizations', 'irf-predictor',
        'visualization.pdf'
    ))
)

# An effect whose values use a peak records it, with posterior draws when the
# core can simulate effects; one peak gives no strip under render.peaks auto.
predictor_peaks <- read_grid(preset_effects[[2L]], 'effect-peaks.csv')
simulating <- 'simulate_effect' %in% getNamespaceExports('cdrgam')
stopifnot(
    identical(predictor_peaks$term, 'x'), identical(predictor_peaks$source, 'x'),
    identical(predictor_peaks$direction, 'pos'),
    isTRUE(all.equal(predictor_peaks$lag, unique(predictor_grid$lag))),
    !file.exists(file.path(preset_effects[[1L]], 'effect-peaks.csv')),
    !simulating || (
        predictor_peaks$lower <= predictor_peaks$lag &&
            predictor_peaks$lag <= predictor_peaks$upper &&
            file.exists(file.path(preset_effects[[2L]], 'effect-peak-draws.csv')) &&
            nrow(read_grid(preset_effects[[2L]], 'effect-peak-draws.csv')) == 1000L
    ),
    !file.exists(file.path(
        project, 'results', 'visualizations', 'irf-predictor',
        'plot-peaks.rds'
    ))
)

# lag: peak-pointwise holds each predictor value at its own peak lag and
# records those lags with posterior intervals; the rendered figure adds a
# panel of the peak lag over the predictor.
yaml::write_yaml(list(
    schema=1L, model='decay',
    query=list(
        terms='x', axes=list(lag='peak-pointwise', predictors=list(
            x=list(grid='fitted', n=7L)
        )),
        uncertainty=list(peak_draws=50L), n=9L
    ),
    render=list(
        geometry='line', mappings=list(x='x', y='estimate', color='term'),
        formats='pdf'
    )
), file.path(project, 'definitions', 'visualizations', 'pointwise.yml'))
cdrgam_cli_run(projects='test-project', visualizations='pointwise')
pointwise_output <- file.path(
    project, 'results', 'visualizations', 'pointwise'
)
pointwise_effect <- pointwise_output
pointwise_grid <- read_grid(pointwise_effect)
pointwise_peaks <- read_grid(pointwise_effect, 'effect-pointwise-peaks.csv')
stopifnot(
    nrow(pointwise_grid) == 7L, nrow(pointwise_peaks) == 7L,
    isTRUE(all.equal(pointwise_grid$lag, pointwise_peaks$lag)),
    isTRUE(all.equal(pointwise_grid$x, pointwise_peaks$x)),
    all(is.finite(pointwise_grid$se)),
    !file.exists(file.path(pointwise_effect, 'effect-peaks.csv')),
    !simulating || all(
        pointwise_peaks$lower <= pointwise_peaks$lag &
            pointwise_peaks$lag <= pointwise_peaks$upper
    ),
    file.exists(file.path(pointwise_output, 'visualization.pdf')),
    file.exists(file.path(pointwise_output, 'plot-pointwise.rds'))
)

# uncertainty.kind simultaneous at lag: peak: each draw re-finds the peak,
# so the band includes the peak's uncertainty.
if ('sample_effect_coefficients' %in% getNamespaceExports('cdrgam')) {
    yaml::write_yaml(list(
        schema=1L, model='decay',
        query=list(
            terms='x', axes=list(lag='peak', predictors=list(
                x=list(grid='fitted', n=7L)
            )),
            uncertainty=list(kind='simultaneous', peak_draws=50L), n=9L
        ),
        render=list(
            geometry='line', mappings=list(x='x', y='estimate', color='term'),
            formats='pdf'
        )
    ), file.path(project, 'definitions', 'visualizations', 'posterior.yml'))
    cdrgam_cli_run(projects='test-project', visualizations='posterior')
    posterior_grid <- read_grid(file.path(
        project, 'results', 'visualizations', 'posterior'
    ))
    stopifnot(
        nrow(posterior_grid) == 7L,
        all(posterior_grid$lower <= posterior_grid$upper),
        all(is.finite(posterior_grid$critical_value)),
        all(is.finite(posterior_grid$lower)),
        file.exists(file.path(
            project, 'results', 'visualizations', 'posterior',
            'visualization.pdf'
        ))
    )
}

# A lines visualization: each line is its own effect, inheriting the
# definition's query, and the figure draws them together with their peak
# timeline, writing each line's plot data beside the figure.
lines_definition <- list(
    schema=1L, model='decay',
    query=list(n=9L, uncertainty=list(level=0.9), axes=list(lag='peak')),
    lines=list(
        list(term='x', id='by-x', axes=list(predictors=list(x=list(grid='fitted', n=5L)))),
        list(term='x', id='by-lag', label='x over lag',
            axes=list(lag=list(grid='fitted', n=6L)))
    ),
    render=list(geometry='line', formats='pdf')
)
yaml::write_yaml(lines_definition,
    file.path(project, 'definitions', 'visualizations', 'lines.yml'))
lines_one <- lines_definition
lines_one$lines <- lines_definition$lines[1L]
yaml::write_yaml(lines_one,
    file.path(project, 'definitions', 'visualizations', 'lines-one.yml'))
lines_plan <- cdrgam_cli_plan(projects='test-project', visualizations=c('lines', 'lines-one'))
stopifnot(
    identical(sort(lines_plan$kind), c('fit', 'visualization', 'visualization'))
)
cdrgam_cli_run(projects='test-project', visualizations=c('lines', 'lines-one'))
lines_output <- file.path(project, 'results', 'visualizations', 'lines')
lines_plot <- readRDS(file.path(lines_output, 'plot.rds'))
stopifnot(
    file.exists(file.path(lines_output, 'visualization.pdf')),
    file.exists(file.path(lines_output, 'plot-peaks.rds')),
    file.exists(file.path(lines_output, 'line-by-x-grid.csv')),
    file.exists(file.path(lines_output, 'line-by-lag-grid.csv')),
    identical(lines_plot$labels$x, 'x / lag'),
    is.null(lines_plot$scales$get_scales('colour')$name),
    setequal(unique(unlist(lapply(lines_plot$layers, function(layer) {
        if (is.data.frame(layer$data)) as.character(layer$data$line)
    }))), c('by-x', 'by-lag')),
    # The x axis crosses zero effect, so the zero line is drawn.
    any(vapply(lines_plot$layers, function(layer) inherits(layer$geom, 'GeomHline'),
        logical(1)))
)

# A fixed panel size renders the lines and their peak timeline with the file
# sized to fit; the main panel keeps the given size.
# SVG output needs a working Cairo device, which some R builds lack.
if (internal('.cdrgam_cli_svg_available')()) {
    panel_lines <- lines_definition
    panel_lines$render <- c(lines_definition$render, list(
        panel_width=3, panel_height=2
    ))
    panel_lines$render$formats <- 'svg'
    yaml::write_yaml(panel_lines,
        file.path(project, 'definitions', 'visualizations', 'lines-panel.yml'))
    cdrgam_cli_run(projects='test-project', visualizations='lines-panel')
    panel_svg <- file.path(project, 'results', 'visualizations', 'lines-panel',
        'visualization.svg')
    panel_head <- paste(readLines(panel_svg, n=3L), collapse=' ')
    panel_size <- as.numeric(c(
        sub('.*width="([0-9.]+)pt".*', '\\1', panel_head),
        sub('.*height="([0-9.]+)pt".*', '\\1', panel_head)
    )) / 72
    stopifnot(
        file.exists(file.path(dirname(panel_svg), 'plot-peaks.rds')),
        panel_size[[1L]] > 3, panel_size[[2L]] > 2 * 1.1
    )
    unlink(file.path(project, 'definitions', 'visualizations', 'lines-panel.yml'))
}

# A visualization whose definition was removed can still be purged by
# name: its results, work directory, log, and registry record go together.
unlink(file.path(project, 'definitions', 'visualizations', 'lines-one.yml'))
orphan_output <- file.path(project, 'results', 'visualizations', 'lines-one')
orphan_work <- file.path(project, '.cdrgam', 'work', 'visualization_lines-one')
stopifnot(dir.exists(orphan_output), dir.exists(orphan_work))
orphan_preview <- cdrgam_cli_purge(
    projects='test-project', visualizations='lines-one', work=TRUE, logs=TRUE,
    force=FALSE
)
stopifnot(
    dir.exists(orphan_output),
    any(vapply(orphan_preview, same_path, logical(1), right=orphan_output)),
    any(vapply(orphan_preview, same_path, logical(1), right=orphan_work))
)
cdrgam_cli_purge(
    projects='test-project', visualizations='lines-one', work=TRUE, logs=TRUE,
    force=TRUE
)
stopifnot(
    !dir.exists(orphan_output), !dir.exists(orphan_work),
    dir.exists(lines_output),
    grepl('matched nothing: lines-one', tryCatch(cdrgam_cli_purge(
        projects='test-project', visualizations='lines-one', force=TRUE
    ), error=conditionMessage))
)

comparison_plan <- cdrgam_cli_plan(
    projects='test-project', comparisons='alternatives'
)
stopifnot(
    comparison_plan$kind[nrow(comparison_plan)] == 'comparison',
    sum(comparison_plan$kind == 'prediction') == 2L,
    sum(comparison_plan$kind == 'fit') == 2L
)
cdrgam_cli_run(projects='test-project', comparisons='alternatives')
comparison_metrics <- utils::read.csv(file.path(
    project, 'results', 'comparisons', 'alternatives', 'metrics.csv'
))
stopifnot(
    nrow(comparison_metrics) == 2L,
    setequal(comparison_metrics$model, c('decay', 'decay-two')),
    all(c('mse', 'mae') %in% names(comparison_metrics)),
    all(is.finite(comparison_metrics$mse)),
    all(is.finite(comparison_metrics$mae))
)

# Publication archives contain only verified, dependency-closed artifacts.
# Fetch installs them atomically into a second root and reconstructs status
# from their manifests rather than copying the source root's registry.
invisible(internal('.cdrgam_cli_git')(
    project, c('config', 'user.name', 'CDR-GAM test')
))
invisible(internal('.cdrgam_cli_git')(
    project, c('config', 'user.email', 'cdrgam-test@example.invalid')
))
invisible(internal('.cdrgam_cli_git')(
    project, c('add', '--all', '--', '.')
))
archive_path <- file.path(temporary_parent, 'test-project-results.tar.gz')
publication <- cdrgam_cli_publish(
    'test-project', results='archive', archive=archive_path,
    models='decay', predictions='val', commit='Test publication',
    cdrgam_root=checkout
)
stopifnot(
    identical(publication$results$mode, 'archive'),
    grepl('^[0-9a-f]{64}$', publication$results$sha256),
    file.exists(archive_path),
    identical(
        internal('.cdrgam_cli_sha256')(archive_path),
        publication$results$sha256
    ),
    !internal('.cdrgam_cli_git_dirty')(project)
)
published_root <- file.path(temporary_parent, 'published-root')
published_checkout <- published_root
cdrgam_cli_configure(published_root, concurrency=1L)
fetched <- cdrgam_cli_fetch(
    project, project='fetched-project', results=archive_path,
    cdrgam_root=published_checkout
)
fetched_plan <- cdrgam_cli_plan(
    projects='fetched-project', models='decay',
    cdrgam_root=published_checkout
)
fetched_status <- cdrgam_cli_status(
    'fetched-project', cdrgam_root=published_checkout, use_pager=FALSE
)
stopifnot(
    same_path(fetched, file.path(
        published_root, 'projects', 'fetched-project'
    )),
    all(fetched_plan$state == 'complete'),
    any(
        fetched_status$kind == 'fit' & fetched_status$state == 'complete'
    )
)
options(cdrgam.cli.root=checkout)

status_text <- NULL
status <- cdrgam_cli_status(
    'test-project', pager=function(text) status_text <<- text
)
registry_indexes <- internal('.cdrgam_cli_registry_exec')(
    test_configuration, 'PRAGMA index_list(attempts)', query=TRUE
)$name
stopifnot(
    any(status$kind == 'fit' & status$name == 'decay' & status$state == 'complete'),
    any(status$kind == 'prediction' & status$state == 'complete'),
    'attempts_by_work_key' %in% registry_indexes,
    grepl('PROJECT', status_text, fixed=TRUE),
    grepl('Success', status_text, fixed=TRUE),
    grepl('Summary:', status_text, fixed=TRUE)
)
status_model_source <- readLines(model_path, warn=FALSE)
writeLines('invalid: [', model_path)
marker_only_status <- cdrgam_cli_status(
    'test-project', pager=function(text) invisible(text)
)
writeLines(status_model_source, model_path, useBytes=TRUE)
stopifnot(
    nrow(marker_only_status) == nrow(status),
    identical(marker_only_status$work_key, status$work_key)
)
fit_manifest_path <- file.path(project, 'results', 'models', 'decay', 'manifest.yml')
fit_manifest <- yaml::read_yaml(fit_manifest_path)
converged_manifest <- fit_manifest
fit_manifest$result$diagnostics$converged <- FALSE
# Cores that report `outcome` derive it from `converged`; keep them consistent.
if (!is.null(fit_manifest$result$diagnostics$outcome)) {
    fit_manifest$result$diagnostics$outcome <- 'nonconverged'
}
fit_manifest$result$diagnostics$message <- 'test convergence diagnostic'
yaml::write_yaml(fit_manifest, fit_manifest_path)
stopifnot(!internal('.cdrgam_cli_complete_artifact')(
    dirname(fit_manifest_path), fit_manifest$identity
))
checkpoint_value <- list(stage='optimization', marker='resume-me')
checkpoint_path <- file.path(dirname(fit_manifest_path), 'optimizer-checkpoint.rds')
saveRDS(checkpoint_value, checkpoint_path)
seed_graph <- internal('.cdrgam_cli_combined_graph')(
    projects='test-project', models='decay'
)
seed_item <- seed_graph$items[[1L]]
seeded_attempt <- internal('.cdrgam_cli_attempt_directory')(
    seed_graph$definitions[['test-project']], seed_item
)$path
stopifnot(identical(
    readRDS(file.path(seeded_attempt, 'optimizer-checkpoint.rds')),
    checkpoint_value
))
unlink(seeded_attempt, recursive=TRUE)
unlink(checkpoint_path)
internal('.cdrgam_cli_registry_state')(
    seed_graph$definitions[['test-project']]$site, seed_item, 'failed'
)
nonconverged_text <- NULL
nonconverged_status <- cdrgam_cli_status(
    'test-project', pager=function(text) nonconverged_text <<- text
)
stopifnot(
    nonconverged_status$display_state[
        nonconverged_status$kind == 'fit' & nonconverged_status$name == 'decay'
    ] == 'Nonconverged',
    grepl('Nonconverged fits', nonconverged_text, fixed=TRUE),
    grepl('test convergence diagnostic', nonconverged_text, fixed=TRUE)
)
internal('.cdrgam_cli_registry_state')(
    seed_graph$definitions[['test-project']]$site, seed_item, 'running'
)
retry_status <- cdrgam_cli_status(
    'test-project', pager=function(text) invisible(text)
)
stopifnot(
    retry_status$display_state[
        retry_status$kind == 'fit' & retry_status$name == 'decay'
    ] == 'Running'
)
running_logs <- cdrgam_cli_log(
    'test-project', models='decay', running=TRUE, lines=5L
)
stopifnot(length(running_logs) == 1L)
warning_manifest <- converged_manifest
warning_manifest$result$diagnostics$outcome <- 'warning'
warning_manifest$result$diagnostics$reasons <- list(list(
    code='indefinite_outer_hessian',
    message='test Hessian diagnostic'
))
yaml::write_yaml(warning_manifest, fit_manifest_path)
internal('.cdrgam_cli_registry_state')(
    seed_graph$definitions[['test-project']]$site, seed_item, 'complete'
)
warning_text <- NULL
warning_status <- cdrgam_cli_status(
    'test-project', pager=function(text) warning_text <<- text
)
stopifnot(
    warning_status$display_state[
        warning_status$kind == 'fit' & warning_status$name == 'decay'
    ] == 'Warning',
    grepl('Fits requiring review', warning_text, fixed=TRUE),
    grepl('test Hessian diagnostic', warning_text, fixed=TRUE),
    internal('.cdrgam_cli_complete_artifact')(
        dirname(fit_manifest_path), warning_manifest$identity
    ),
    grepl(
        'Fits requiring review',
        internal('.cdrgam_cli_status_report')(warning_status, color=TRUE),
        fixed=TRUE
    )
)
yaml::write_yaml(converged_manifest, fit_manifest_path)
lightweight_directory <- file.path(root, '.cdrgam', 'lightweight-artifact-test')
dir.create(lightweight_directory, recursive=TRUE)
writeLines('present but changed', file.path(lightweight_directory, 'output.txt'))
yaml::write_yaml(list(
    status='complete', kind='comparison', identity='lightweight-test',
    outputs=list(list(path='output.txt', md5='deliberately-wrong'))
), file.path(lightweight_directory, 'manifest.yml'))
stopifnot(
    !internal('.cdrgam_cli_complete_artifact')(
        lightweight_directory, 'lightweight-test'
    ),
    internal('.cdrgam_cli_complete_artifact')(
        lightweight_directory, 'lightweight-test', verify_hashes=FALSE
    )
)
unlink(lightweight_directory, recursive=TRUE)
internal('.cdrgam_cli_registry_state')(
    seed_graph$definitions[['test-project']]$site, seed_item, 'complete'
)
log_paths <- cdrgam_cli_log('test-project', models='decay', lines=5L)
stopifnot(length(log_paths) >= 3L, all(file.exists(log_paths)))
regex_log_paths <- cdrgam_cli_log(
    'test-project', models='re:^decay$', lines=5L
)
stopifnot(setequal(regex_log_paths, log_paths))
current_definitions <- internal('.cdrgam_cli_read_definitions')(
    'test-project', check_sources=FALSE, checkout=checkout
)
fit_log <- internal('.cdrgam_cli_work_log_path')(
    current_definitions, 'fit', 'decay'
)
fit_log_text <- paste(readLines(fit_log, warn=FALSE), collapse='\n')
stopifnot(
    fit_log %in% log_paths,
    grepl(' START fit decay ', fit_log_text, fixed=TRUE),
    grepl(' COMPLETE fit decay', fit_log_text, fixed=TRUE),
    !file.exists(file.path(project, 'results', 'models', 'decay', 'run.log'))
)
overwrite_item <- list(
    kind='fit', name='overwrite-test', identity='new-identity'
)
overwrite_log <- internal('.cdrgam_cli_work_log_path')(
    current_definitions, overwrite_item$kind, overwrite_item$name
)
dir.create(dirname(overwrite_log), recursive=TRUE, showWarnings=FALSE)
writeLines('stale attempt output', overwrite_log)
internal('.cdrgam_cli_start_work_log')(
    current_definitions, overwrite_item, '2000-01-01T00:00:00Z'
)
stopifnot(identical(
    readLines(overwrite_log, warn=FALSE),
    '2000-01-01T00:00:00Z START fit overwrite-test [new-identity]'
))
unlink(overwrite_log)
seen_logs <- NULL
paged_paths <- cdrgam_cli_log(
    'test-project', models='decay', predictions='val',
    pager=function(paths, labels) seen_logs <<- list(paths=paths, labels=labels)
)
stopifnot(
    identical(paged_paths, seen_logs$paths), length(paged_paths) == 1L,
    grepl('/prediction/', seen_logs$labels, fixed=TRUE)
)

launcher <- file.path(temporary_parent, 'bin', 'cdrgam')
install_cli(launcher, root=root)
stopifnot(
    file.exists(launcher),
    .Platform$OS.type == 'windows' || file.access(launcher, mode=1L) == 0L,
    any(grepl('CDRGAM_ROOT', readLines(launcher), fixed=TRUE)),
    any(grepl('R_LIBS_USER', readLines(launcher), fixed=TRUE))
)

protected_code <- file.path(project, 'code', 'protected.R')
writeLines('project source', protected_code)
project_preview <- cdrgam_cli_purge(projects='test-project', force=FALSE)
stopifnot(
    !any(vapply(project_preview, same_path, logical(1), right=protected_code)),
    !any(under_path(project_preview, file.path(project, 'code'))),
    file.exists(protected_code)
)
unlink(protected_code)

purge_preview_text <- NULL
preview <- cdrgam_cli_purge(
    projects='test-project', models='decay', force=FALSE, confirm=FALSE,
    pager=function(text) purge_preview_text <<- text
)
preview_results <- preview[!under_path(preview, work_root)]
stopifnot(
    same_path(preview_results, file.path(project, 'results', 'models', 'decay')),
    any(vapply(preview, same_path, logical(1), right=file.path(
        work_root, 'fit_decay'
    ))),
    any(vapply(preview, same_path, logical(1), right=file.path(
        work_root, 'prediction_decay_validation'
    ))),
    grepl('Selected generated artifacts:', purge_preview_text, fixed=TRUE),
    # The preview prints resolved paths, which can differ in form from the
    # constructed ones, so compare them as paths.
    any(vapply(
        trimws(unlist(strsplit(purge_preview_text, '\n', fixed=TRUE))),
        same_path, logical(1),
        right=file.path(project, 'results', 'models', 'decay')
    ))
)
prediction_preview <- cdrgam_cli_purge(
    projects='test-project', models='decay', predictions='val', force=FALSE
)
stopifnot(same_path(
    prediction_preview[!under_path(prediction_preview, work_root)],
    file.path(project, 'results', 'models', 'decay', 'predictions', 'validation')
))
stopifnot(
    any(vapply(prediction_preview, same_path, logical(1), right=file.path(
        work_root, 'prediction_decay_validation'
    ))),
    !any(vapply(prediction_preview, same_path, logical(1), right=file.path(
        work_root, 'fit_decay'
    )))
)
visualization_preview <- cdrgam_cli_purge(
    projects='test-project', visualizations='diagnostics', force=FALSE
)
stopifnot(same_path(
    visualization_preview[!under_path(visualization_preview, work_root)],
    file.path(project, 'results', 'visualizations', 'diagnostics')
))
comparison_preview <- cdrgam_cli_purge(
    projects='test-project', comparisons='alternatives', force=FALSE
)
stopifnot(same_path(
    comparison_preview[!under_path(comparison_preview, work_root)],
    file.path(project, 'results', 'comparisons', 'alternatives')
))
work_preview <- cdrgam_cli_purge(
    projects='test-project', work=TRUE, force=FALSE
)
stopifnot(
    any(vapply(work_preview, same_path, logical(1), right=work_root)),
    any(under_path(work_preview, file.path(project, 'results')))
)
# With a model selector, --work and --logs select only that model's archived
# artifacts and logs, never the whole work or log directory or files that
# belong to another model, including one whose name extends the selected name.
log_root <- file.path(project, '.cdrgam', 'logs')
scoped_files <- c(
    file.path(work_root, 'archive', 'fit_decay_0123abcd'),
    file.path(work_root, 'archive', 'fit_decay-two_0123abcd'),
    file.path(log_root, 'fit', 'decay.log'),
    file.path(log_root, 'fit', 'decay-two.log')
)
scoped_created <- scoped_files[!file.exists(scoped_files)]
for (path in scoped_created[!endsWith(scoped_created, '.log')]) {
    dir.create(path, recursive=TRUE)
}
for (path in scoped_created[endsWith(scoped_created, '.log')]) {
    dir.create(dirname(path), recursive=TRUE, showWarnings=FALSE)
    writeLines('log', path)
}
scoped_preview <- cdrgam_cli_purge(
    projects='test-project', models='decay', work=TRUE, logs=TRUE, force=FALSE
)
scoped_has <- function(path) {
    any(vapply(scoped_preview, same_path, logical(1), right=path))
}
stopifnot(
    !scoped_has(work_root),
    !scoped_has(log_root),
    !scoped_has(file.path(work_root, 'archive')),
    scoped_has(scoped_files[[1L]]),
    !scoped_has(scoped_files[[2L]]),
    scoped_has(scoped_files[[3L]]),
    !scoped_has(scoped_files[[4L]])
)
unlink(scoped_created, recursive=TRUE)

model_definition$formula <- paste0(model_definition$formula, ' + 0')
yaml::write_yaml(
    model_definition, file.path(project, 'definitions', 'models', 'decay.yml')
)
changed <- cdrgam_cli_plan(projects='test-project', models='decay')
stopifnot(changed$identity != fit_identity, changed$state == 'stale')
changed_graph <- getFromNamespace(
    '.cdrgam_cli_combined_graph', 'cdrgam.cli'
)(projects='test-project', models='decay')
configuration <- getFromNamespace(
    '.cdrgam_cli_site', 'cdrgam.cli'
)(checkout)
getFromNamespace('.cdrgam_cli_registry_record_graph', 'cdrgam.cli')(
    configuration, changed_graph, 'lifecycle-test'
)
registry_rows <- getFromNamespace(
    '.cdrgam_cli_registry_exec', 'cdrgam.cli'
)(configuration, paste(
    "SELECT work_key,project,kind,name FROM work_items",
    "WHERE project='test-project' AND kind='fit' AND name='decay'"
), query=TRUE)
stopifnot(
    nrow(registry_rows) == 1L,
    identical(registry_rows$work_key, names(changed_graph$items))
)
changed_item <- changed_graph$items[[1L]]
attempt_parent <- file.path(
    work_root, 'fit_decay', changed_item$identity
)
first_attempt <- file.path(attempt_parent, 'first')
second_attempt <- file.path(attempt_parent, 'second')
dir.create(first_attempt, recursive=TRUE)
yaml::write_yaml(list(
    schema=1L, status='failed', project='test-project', kind='fit',
    name='decay', identity=changed_item$identity
), file.path(first_attempt, 'attempt.yml'))
writeLines('superseded log', file.path(first_attempt, 'run.log'))
getFromNamespace('.cdrgam_cli_registry_attempt', 'cdrgam.cli')(
    configuration, changed_item,
    list(
        status='failed', job_id=NULL, path=first_attempt,
        definitions=changed_graph$definitions[['test-project']]
    )
)
dir.create(second_attempt)
yaml::write_yaml(list(
    schema=1L, status='failed', project='test-project', kind='fit',
    name='decay', identity=changed_item$identity
), file.path(second_attempt, 'attempt.yml'))
getFromNamespace('.cdrgam_cli_registry_attempt', 'cdrgam.cli')(
    configuration, changed_item,
    list(
        status='failed', job_id=NULL, path=second_attempt,
        definitions=changed_graph$definitions[['test-project']]
    )
)
attempt_rows <- getFromNamespace(
    '.cdrgam_cli_registry_exec', 'cdrgam.cli'
)(configuration, paste0(
    'SELECT attempt_id,path FROM attempts WHERE work_key=',
    getFromNamespace('.cdrgam_cli_sql_quote', 'cdrgam.cli')(changed_item$key)
), query=TRUE)
stopifnot(
    !dir.exists(first_attempt), dir.exists(second_attempt),
    nrow(attempt_rows) == 1L,
    identical(
        attempt_rows$path,
        getFromNamespace('.cdrgam_cli_project_relative', 'cdrgam.cli')(
            changed_graph$definitions[['test-project']], second_attempt
        )
    )
)

# Exercise the Slurm-hosted scheduler and its generic worker pool with local
# scheduler shims. The fit is reusable, so a worker claims only its prediction.
probe_socket <- tryCatch(serverSocket(sample.int(10000L, 1L) + 39999L),
    error=function(error) NULL)
can_bind_controller <- !is.null(probe_socket)
if (can_bind_controller) close(probe_socket)
if (can_bind_controller && .Platform$OS.type != 'windows') {
restored_model <- yaml::read_yaml(
    file.path(project, 'definitions', 'models', 'decay-two.yml')
)
yaml::write_yaml(restored_model, file.path(project, 'definitions', 'models', 'decay.yml'))
cdrgam_cli_run(projects='test-project', models='decay')
unlink(prediction_path, recursive=TRUE)
fake_bin <- file.path(temporary_parent, 'fake-bin')
dir.create(fake_bin)
fake_worker_log <- file.path(temporary_parent, 'fake-worker.log')
fake_submission_log <- file.path(temporary_parent, 'fake-submissions.log')
fake_exit_log <- file.path(temporary_parent, 'fake-exits.log')
fail_workers <- file.path(temporary_parent, 'fail-workers')
slow_squeue <- file.path(temporary_parent, 'slow-squeue')
writeLines(c(
    '#!/bin/sh',
    'script=',
    'for argument in "$@"; do script=$argument; done',
    paste('grep "^#SBATCH --job-name=" "$script" >>', shQuote(fake_submission_log)),
    paste0(
        'if grep -q "^#SBATCH --job-name=cdrgam-worker$" "$script" && [ -f ',
        shQuote(fail_workers), ' ]; then ( exit 0 ) & printf "%s\\n" "$!"; exit 0; fi'
    ),
    paste0(
        '( export SLURM_JOB_ID=$$ CDRGAM_CONTROLLER_HOST=127.0.0.1; ',
        'sh "$script"; status=$?; ',
        'if grep -q "^#SBATCH --job-name=cdrgam-worker$" "$script"; then ',
        'printf "%s\\n" "$status" >>', shQuote(fake_exit_log),
        '; fi; exit "$status" ) >>', shQuote(fake_worker_log), ' 2>&1 &'
    ),
    'printf "%s\\n" "$!"'
), file.path(fake_bin, 'sbatch'))
writeLines(c(
    '#!/bin/sh',
    'job=',
    'while [ "$#" -gt 0 ]; do',
    '  if [ "$1" = "-j" ]; then shift; job=$1; fi',
    '  shift',
    'done',
    paste0('if [ -f ', shQuote(slow_squeue), ' ]; then sleep 20; fi'),
    'old_ifs=$IFS',
    'IFS=,',
    'for candidate in $job; do',
    '  if kill -0 "$candidate" 2>/dev/null; then printf "%s\\n" "$candidate"; fi',
    'done',
    'IFS=$old_ifs'
), file.path(fake_bin, 'squeue'))
fake_sacct_state <- file.path(temporary_parent, 'fake-sacct-state')
writeLines(c(
    '#!/bin/sh',
    'job=',
    'while [ "$#" -gt 0 ]; do',
    '  if [ "$1" = "-j" ]; then shift; job=$1; fi',
    '  shift',
    'done',
    paste0('state=$(cat ', shQuote(fake_sacct_state), ' 2>/dev/null || echo COMPLETED)'),
    'old_ifs=$IFS',
    'IFS=,',
    'for candidate in $job; do printf "%s|%s\\n" "$candidate" "$state"; done',
    'IFS=$old_ifs'
), file.path(fake_bin, 'sacct'))
Sys.chmod(file.path(fake_bin, c('sbatch', 'squeue', 'sacct')), mode='0755')
old_path <- Sys.getenv('PATH')
Sys.setenv(PATH=paste(fake_bin, old_path, sep=.Platform$path.sep))
on.exit(Sys.setenv(PATH=old_path), add=TRUE)
cdrgam_cli_configure(
    root, concurrency=2L,
    slurm_partition='test', slurm_account='test', slurm_cpus=1L
)
writeLines('', slow_squeue)
accepted <- cdrgam_cli_run(
    projects='test-project', models='decay', predictions='val'
)
stopifnot(identical(accepted$status, 'accepted'))
for (attempt in seq_len(240L)) {
    if (file.exists(file.path(prediction_path, 'manifest.yml'))) break
    Sys.sleep(0.25)
}
if (!file.exists(file.path(prediction_path, 'manifest.yml'))) {
    stop(paste(
        'Fake Slurm worker did not publish:',
        paste(readLines(fake_worker_log, warn=FALSE), collapse='\n')
    ))
}
controller_path <- file.path(root, '.cdrgam', 'controller.yml')
for (attempt in seq_len(240L)) {
    endpoint <- internal('.cdrgam_cli_controller_read')(configuration)
    if (is.null(endpoint)) break
    stopped_scheduler <- tryCatch({
        internal('.cdrgam_cli_controller_call')(
            endpoint, list(type='shutdown', force=FALSE), retries=1L
        )
        TRUE
    }, error=function(error) FALSE)
    if (isTRUE(stopped_scheduler)) break
    Sys.sleep(0.25)
}
for (attempt in seq_len(240L)) {
    if (!file.exists(controller_path)) break
    Sys.sleep(0.25)
}
stopifnot(!file.exists(controller_path))
unlink(slow_squeue)
for (attempt in seq_len(40L)) {
    if (file.exists(fake_exit_log)) break
    Sys.sleep(0.1)
}
slurm_status <- cdrgam_cli_status('test-project')
stopifnot(any(
    slurm_status$kind == 'prediction' & slurm_status$state == 'complete'
))
submissions <- readLines(fake_submission_log, warn=FALSE)
stopifnot(
    any(submissions == '#SBATCH --job-name=cdrgam-scheduler'),
    any(submissions == '#SBATCH --job-name=cdrgam-worker'),
    !any(grepl('decay|prediction|test-project', submissions)),
    identical(readLines(fake_exit_log, warn=FALSE), '0')
)
worker_rows <- internal('.cdrgam_cli_registry_exec')(
    configuration, paste(
        'SELECT worker_id,scheduler_id,state FROM workers',
        'ORDER BY updated_at DESC LIMIT 1'
    ), query=TRUE
)
stopifnot(nrow(worker_rows) == 1L)
worker_log <- internal('.cdrgam_cli_worker_log_path')(
    configuration, worker_rows$worker_id[[1L]]
)
dir.create(dirname(worker_log), recursive=TRUE, showWarnings=FALSE)
writeLines(c(
    paste('2000-01-01T00:00:00Z WORKER', worker_rows$worker_id[[1L]], 'START'),
    paste('2000-01-01T00:00:01Z WORKER', worker_rows$worker_id[[1L]],
          'CLAIM prediction decay_validation'),
    paste('2000-01-01T00:00:02Z WORKER', worker_rows$worker_id[[1L]],
          'COMPLETE prediction decay_validation')
), worker_log)
seen_worker_logs <- NULL
worker_paths <- cdrgam_cli_log(
    worker=TRUE, cdrgam_root=checkout,
    pager=function(paths, labels) {
        seen_worker_logs <<- list(paths=paths, labels=labels)
    }
)
stopifnot(
    worker_log %in% worker_paths,
    any(grepl('worker/', seen_worker_logs$labels, fixed=TRUE))
)
worker_selector_error <- tryCatch(
    cdrgam_cli_log(
        projects='test-project', worker=TRUE, cdrgam_root=checkout,
        pager=function(paths, labels) invisible(paths)
    ),
    error=function(error) conditionMessage(error)
)
stopifnot(grepl('cannot be combined', worker_selector_error, fixed=TRUE))
worker_running_error <- tryCatch(
    cdrgam_cli_log(
        worker=TRUE, running=TRUE, cdrgam_root=checkout,
        pager=function(paths, labels) invisible(paths)
    ),
    error=function(error) conditionMessage(error)
)
stopifnot(grepl('cannot be combined', worker_running_error, fixed=TRUE))
available_worker_keys <- getFromNamespace(
    '.cdrgam_cli_available_worker_resource_keys', 'cdrgam.cli'
)(list(
    list(resource_key='shared', status='running', current_work_key='fit:a'),
    list(resource_key='shared', status='idle', current_work_key=NULL),
    list(resource_key='other', status='stopping', current_work_key=NULL)
))
stopifnot(identical(available_worker_keys, 'shared'))

# Worker exits that cannot succeed on retry fail the item instead of returning
# it to the queue indefinitely.
exit_states <- internal('.cdrgam_cli_slurm_exit_states')(c('101', '102'))
stopifnot(identical(unname(exit_states), c('COMPLETED', 'COMPLETED')))
writeLines('CANCELLED by 1000', fake_sacct_state)
stopifnot(identical(
    unname(internal('.cdrgam_cli_slurm_exit_states')('101')), 'CANCELLED'
))
unlink(fake_sacct_state)
# Without accounting, the controller's record of a recent job decides.
fake_scontrol <- file.path(temporary_parent, 'fake-scontrol')
writeLines(c(
    '#!/bin/sh',
    'if [ "$4" = 101 ]; then',
    '  echo "JobId=101 JobName=w JobState=OUT_OF_MEMORY Reason=OutOfMemory"; exit 0',
    'fi',
    'echo "slurm_load_jobs error: Invalid job id specified" >&2',
    'exit 1'
), fake_scontrol)
Sys.chmod(fake_scontrol, mode='0755')
local({
    previous <- options(cdrgam.cli.sacct='', cdrgam.cli.scontrol=fake_scontrol)
    on.exit(options(previous))
    controller_states <- internal('.cdrgam_cli_slurm_exit_states')(c('101', '102'))
    stopifnot(identical(controller_states, c('101'='OUT_OF_MEMORY', '102'=NA)))
    options(cdrgam.cli.scontrol='')
    stopifnot(is.null(internal('.cdrgam_cli_slurm_exit_states')('101')))
})
# Start times survive YAML and still identify the live process; values that
# earlier versions rounded to 8 significant digits remain recognized.
process_started <- internal('.cdrgam_cli_process_started')()
process_alive <- internal('.cdrgam_cli_process_alive')
started_path <- tempfile(fileext='.yml')
internal('.cdrgam_cli_write_yaml')(
    list(process_started=process_started), started_path
)
started_back <- internal('.cdrgam_cli_read_yaml')(started_path)$process_started
legacy_started <- signif(as.numeric(process_started), 8L)
stopifnot(
    is.character(process_started),
    identical(started_back, process_started),
    isTRUE(process_alive(Sys.getpid(), started_back)),
    isTRUE(process_alive(Sys.getpid(), legacy_started)),
    identical(process_alive(
        Sys.getpid(), sprintf('%.3f', as.numeric(process_started) - 5)
    ), FALSE),
    identical(process_alive(Sys.getpid(), legacy_started - 1000), FALSE)
)

exit_failure <- internal('.cdrgam_cli_worker_exit_failure')
stopifnot(
    grepl('ran out of memory', exit_failure('7', 'OUT_OF_MEMORY', 1L)),
    grepl('time limit', exit_failure('7', 'TIMEOUT', 1L)),
    grepl('failed', exit_failure('7', 'FAILED', 1L)),
    is.null(exit_failure('7', 'PREEMPTED', 1L)),
    is.null(exit_failure('7', NA_character_, 2L)),
    grepl('3 consecutive times', exit_failure('7', 'PREEMPTED', 3L)),
    grepl('state unknown', exit_failure('7', NA_character_, 3L))
)

# A stopped item stays stopped. Workers that exit before claiming keep the
# item queued, so the scheduler submits replacements until the stop arrives.
worker_submissions <- function() {
    if (!file.exists(fake_submission_log)) return(0L)
    sum(readLines(fake_submission_log, warn=FALSE) ==
        '#SBATCH --job-name=cdrgam-worker')
}
unlink(prediction_path, recursive=TRUE)
writeLines('', fail_workers)
before_stop <- worker_submissions()
cdrgam_cli_run(projects='test-project', models='decay', predictions='val')
for (attempt in seq_len(240L)) {
    if (worker_submissions() >= before_stop + 2L) break
    Sys.sleep(0.25)
}
stopifnot(worker_submissions() >= before_stop + 2L)
stopped_keys <- cdrgam_cli_stop(
    projects='test-project', models='decay', predictions='val'
)
stopifnot(length(stopped_keys) == 1L)
Sys.sleep(1)
after_stop <- worker_submissions()
Sys.sleep(6)
stopifnot(worker_submissions() <= after_stop + 1L)
stopped_state <- internal('.cdrgam_cli_registry_states')(configuration, stopped_keys)
stopifnot(identical(unname(stopped_state), 'stopped'))

# A stop recorded only in the registry, as after a forced stop that the
# scheduler did not receive, also holds.
cdrgam_cli_run(projects='test-project', models='decay', predictions='val')
for (attempt in seq_len(240L)) {
    if (worker_submissions() >= after_stop + 3L) break
    Sys.sleep(0.25)
}
internal('.cdrgam_cli_registry_state')(
    configuration, list(key=stopped_keys), 'stopped'
)
Sys.sleep(3)
registry_stop <- worker_submissions()
Sys.sleep(6)
stopifnot(worker_submissions() <= registry_stop + 1L)
unlink(fail_workers)
for (attempt in seq_len(240L)) {
    endpoint <- internal('.cdrgam_cli_controller_read')(configuration)
    if (is.null(endpoint)) break
    stopped_scheduler <- tryCatch({
        internal('.cdrgam_cli_controller_call')(
            endpoint, list(type='shutdown', force=TRUE), retries=1L
        )
        TRUE
    }, error=function(error) FALSE)
    if (isTRUE(stopped_scheduler)) break
    Sys.sleep(0.25)
}
for (attempt in seq_len(240L)) {
    if (!file.exists(controller_path)) break
    Sys.sleep(0.25)
}
stopifnot(!file.exists(controller_path))
} else {
    message(
        'Skipping Slurm controller test because it is unavailable on this platform'
    )
}

# Managed references remain valid after moving the complete store and updating
# only the selected root.
pre_move_plan <- cdrgam_cli_plan(
    projects='test-project', models='decay', cdrgam_root=checkout
)
stopifnot(nrow(pre_move_plan) == 1L)
pre_move_state <- pre_move_plan$state[[1L]]
controller_path <- file.path(root, '.cdrgam', 'controller.yml')
for (attempt in seq_len(240L)) {
    if (!file.exists(controller_path)) break
    Sys.sleep(0.25)
}
stopifnot(!file.exists(controller_path))
relocation_parent <- file.path(temporary_parent, 'relocated')
dir.create(relocation_parent)
moved_root <- file.path(relocation_parent, basename(root))
stopifnot(file.rename(root, moved_root))
root <- moved_root
checkout <- moved_root
options(cdrgam.cli.root=moved_root)
moved_configuration <- getFromNamespace(
    '.cdrgam_cli_site', 'cdrgam.cli'
)(checkout)
registry_paths <- getFromNamespace(
    '.cdrgam_cli_registry_exec', 'cdrgam.cli'
)(moved_configuration, paste(
    'SELECT artifact_path AS path FROM work_items',
    'UNION ALL SELECT path FROM attempts',
    'UNION ALL SELECT path FROM workers'
), query=TRUE)$path
if (!length(registry_paths)) stop(paste0(
    'Relocated registry was empty at ',
    getFromNamespace('.cdrgam_cli_registry_path', 'cdrgam.cli')(moved_configuration),
    '; files: ', paste(list.files(
        file.path(moved_root, '.cdrgam'), all.files=TRUE
    ), collapse=', ')
))
stopifnot(
    all(!grepl('^/', registry_paths)),
    all(!startsWith(registry_paths, root))
)
moved_status <- cdrgam_cli_status(
    'test-project', cdrgam_root=checkout, use_pager=FALSE
)
stopifnot(
    nrow(moved_status) > 0L,
    all(under_path(moved_status$artifact_path, moved_root)),
    all(
        is.na(moved_status$attempt_path) |
        under_path(moved_status$attempt_path, moved_root)
    )
)
moved_plan <- cdrgam_cli_plan(
    projects='test-project', models='decay', cdrgam_root=checkout
)
stopifnot(
    nrow(moved_plan) == 1L,
    identical(moved_plan$state[[1L]], pre_move_state),
    all(under_path(moved_plan$path, moved_root))
)

# Project-owned references follow the stable project ID, so renaming the
# directory does not invalidate artifacts, registry paths, or queued payloads.
moved_project <- file.path(moved_root, 'projects', 'test-project')
moved_definitions <- getFromNamespace(
    '.cdrgam_cli_read_definitions', 'cdrgam.cli'
)('test-project', check_sources=FALSE, checkout=checkout)
packed_project_path <- getFromNamespace(
    '.cdrgam_cli_pack_store_paths', 'cdrgam.cli'
)(list(
    path=file.path(moved_project, 'results', 'models', 'decay'),
    formula='~s(subject, bs = "re") + irf(1)'
), moved_configuration)
renamed_project <- file.path(moved_root, 'projects', 'renamed-project')
stopifnot(file.rename(moved_project, renamed_project))
unpacked_project_path <- getFromNamespace(
    '.cdrgam_cli_unpack_store_paths', 'cdrgam.cli'
)(packed_project_path, moved_configuration)$path
stopifnot(same_path(
    unpacked_project_path, file.path(renamed_project, 'results', 'models', 'decay')
))
stopifnot(identical(
    packed_project_path$formula, '~s(subject, bs = "re") + irf(1)'
))
renamed_plan <- cdrgam_cli_plan(
    projects='renamed-project', models='decay', cdrgam_root=checkout
)
stopifnot(
    nrow(renamed_plan) == 1L,
    identical(renamed_plan$state[[1L]], pre_move_state),
    under_path(renamed_plan$path, renamed_project)
)
renamed_status <- cdrgam_cli_status(
    'renamed-project', cdrgam_root=checkout, use_pager=FALSE
)
stopifnot(
    nrow(renamed_status) > 0L,
    all(renamed_status$project == 'renamed-project'),
    all(under_path(renamed_status$artifact_path, renamed_project))
)

cat('phase1: ok\n')
