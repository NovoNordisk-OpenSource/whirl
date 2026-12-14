#' Run a SAS script with the user supplied runner
#'
#' Called from `inst/documents/dummy.qmd` when the script is a `.sas` file.
#' The runner is set with the `sas_runner` option (see [whirl-options]) and
#' saved to the temporary directory of the session, since the option is not
#' available in the process rendering the Quarto document.
#'
#' @param script Path to the SAS script.
#' @param runner_file Path to the rds file holding the runner.
#' @return A list with elements `status`, `log`, `messages` and `session`.
#' @noRd
sas_run <- function(script, runner_file) {
  runner <- sas_get_runner(runner_file)
  sas_validate_result(runner(script))
}

#' @noRd
sas_get_runner <- function(runner_file) {
  runner <- if (file.exists(runner_file)) readRDS(runner_file) else NULL

  if (is.null(runner)) {
    stop(
      "No SAS runner configured. ",
      "Set the `whirl.sas_runner` option to a function that runs a SAS script.",
      call. = FALSE
    )
  }

  if (is.character(runner)) {
    # Support "pkg::fun" so the runner does not need to be serialised
    runner <- eval(str2lang(runner))
  }

  if (!is.function(runner)) {
    stop(
      "The `whirl.sas_runner` option must be a function or a string such as ",
      "\"pkg::fun\".",
      call. = FALSE
    )
  }

  runner
}

#' @noRd
sas_validate_result <- function(x) {
  if (!is.list(x) || is.null(x$log) || is.null(x$status)) {
    stop(
      "The SAS runner must return a list with elements `status` and `log`.",
      call. = FALSE
    )
  }

  x$status <- tolower(as.character(x$status)[[1]])
  if (!x$status %in% c("success", "warning", "error")) {
    stop(
      "The SAS runner returned an unknown status: ", x$status,
      ". Expected one of success, warning or error.",
      call. = FALSE
    )
  }

  x$log <- unlist(strsplit(paste(x$log, collapse = "\n"), "\n"))

  if (is.null(x$messages)) {
    # Default to the ERROR or WARNING lines of the log
    pattern <- switch(
      x$status,
      error = "^ERROR",
      warning = "^WARNING",
      success = NULL
    )
    x$messages <- if (is.null(pattern)) {
      character(0)
    } else {
      grep(pattern, x$log, value = TRUE)
    }
  }

  if (!length(x$messages) && x$status != "success") {
    x$messages <- paste("SAS script completed with status", x$status)
  }

  x$session <- sas_validate_session(x$session)

  x
}

#' Validate the optional SAS session info returned by the runner
#'
#' The session info is a list with the optional elements `platform` and
#' `options`, each a named vector or list of settings.
#' @noRd
sas_validate_session <- function(session) {
  if (is.null(session) || (is.list(session) && !length(session))) {
    return(NULL)
  }

  allowed <- c("platform", "options")
  if (!is.list(session) || !all(names(session) %in% allowed) ||
        is.null(names(session))) {
    stop(
      "The `session` element returned by the SAS runner must be a list ",
      "with the elements `platform` and/or `options`.",
      call. = FALSE
    )
  }

  for (i in names(session)) {
    x <- session[[i]]
    if (length(x) && (is.null(names(x)) || any(names(x) == ""))) {
      stop(
        "The `session$", i, "` element returned by the SAS runner must be ",
        "a named vector or list.",
        call. = FALSE
      )
    }
  }

  session
}

#' Save the SAS session info returned by the runner
#'
#' Saved to the temporary directory of the session and read with
#' [read_sas_session()] when creating the log.
#' @noRd
sas_save_session <- function(result, file) {
  saveRDS(object = result$session, file = file)
  invisible(result)
}

#' Read and format the SAS session info saved by [sas_save_session()]
#' @noRd
read_sas_session <- function(file) {
  session <- readRDS(file)

  list(
    platform = sas_enframe(session$platform, name = "setting"),
    options = sas_enframe(session$options, name = "option")
  )
}

#' @noRd
sas_enframe <- function(x, name) {
  if (!length(x)) {
    return(NULL)
  }

  x |>
    lapply(\(v) paste(as.character(v), collapse = ", ")) |>
    unlist() |>
    tibble::enframe(name = name, value = "value")
}

#' Print SAS code and log as markdown
#' @noRd
sas_print <- function(script, result) {
  code <- readLines(script, warn = FALSE)

  cat(
    "#### SAS code\n\n",
    "````sas", code, "````\n",
    "#### SAS log\n\n",
    "````", result$log, "````\n",
    sep = "\n"
  )

  invisible(result)
}

#' Signal the SAS status as R conditions
#'
#' Errors and warnings in the rendered markdown are used by [get_status()] to
#' derive the status of the script, so the SAS status is signalled as R
#' conditions.
#' @noRd
sas_signal_status <- function(result) {
  msg <- paste(result$messages, collapse = "\n")
  switch(
    result$status,
    error = stop(msg, call. = FALSE),
    warning = warning(msg, call. = FALSE),
    invisible(NULL)
  )
}

#' @noRd
is_sas_script <- function(script) {
  tolower(get_file_ext(script)) == "sas"
}
