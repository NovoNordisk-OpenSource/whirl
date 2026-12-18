#' Run a SAS script with the user supplied runner
#'
#' Called from `inst/documents/dummy.qmd` when the script is a `.sas` file.
#' The runner is set with the `sas_runner` option (see [whirl-options]) and
#' saved to the temporary directory of the session, since the option is not
#' available in the process rendering the Quarto document.
#'
#' @param script Path to the SAS script.
#' @param runner_file Path to the rds file holding the runner.
#' Warnings, messages and errors from the R code of the runner are captured
#' and stored in `runner$conditions`, so they can be shown in the log apart
#' from the SAS log. An error in the runner gives the status `error`.
#'
#' @return A list with elements `status`, `log`, `messages`, `session` and
#'   `runner`.
#' @noRd
sas_run <- function(script, runner_file) {
  runner_spec <- sas_read_runner(runner_file)
  runner <- sas_get_runner(runner_spec)
  info <- sas_describe_runner(runner_spec, runner = runner, script = script)

  conditions <- list()
  record <- function(type, cnd) {
    msg <- trimws(conditionMessage(cnd), which = "right")
    conditions[[length(conditions) + 1]] <<- list(type = type, message = msg)
  }

  output <- tryCatch(
    withCallingHandlers(
      runner(script),
      warning = function(w) {
        record("warning", w)
        tryInvokeRestart("muffleWarning")
      },
      message = function(m) {
        record("message", m)
        tryInvokeRestart("muffleMessage")
      }
    ),
    error = function(e) {
      record("error", e)
      NULL
    }
  )

  result <- if (is.null(output) && sas_runner_failed(conditions)) {
    # The runner failed, so SAS never returned a log
    list(status = "error", log = character(0), messages = character(0))
  } else {
    sas_validate_result(output)
  }

  result$runner <- info
  result$runner$conditions <- conditions
  result
}

#' @noRd
sas_runner_failed <- function(conditions) {
  any(vapply(conditions, \(x) x$type == "error", logical(1)))
}

#' @noRd
sas_read_runner <- function(runner_file) {
  if (file.exists(runner_file)) readRDS(runner_file) else NULL
}

#' @noRd
sas_get_runner <- function(runner) {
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

#' Describe the SAS runner for the log
#'
#' A runner given as `"pkg::fun"` or as a function from a package is shown by
#' name and package version. Other functions are shown by their source, which
#' does not include the values of variables the function has captured.
#' @param spec The `sas_runner` option as set by the user.
#' @param runner The resolved runner function.
#' @param script Path to the SAS script.
#' @noRd
sas_describe_runner <- function(spec, runner = sas_get_runner(spec), script) {
  name <- NULL
  package <- sas_runner_package(spec)

  if (is.character(spec)) {
    name <- spec
  } else if (!is.null(package)) {
    ns <- asNamespace(package)
    exported <- getNamespaceExports(package)
    found <- Filter(
      \(x) exists(x, envir = ns, inherits = FALSE) &&
        identical(get(x, envir = ns), runner),
      exported
    )
    name <- if (length(found)) {
      paste0(package, "::", found[[1]])
    } else {
      paste0("<function from ", package, ">")
    }
  }

  list(
    name = if (is.null(name)) "<user-defined function>" else name,
    package = package,
    version = if (!is.null(package)) as.character(utils::packageVersion(package)),
    call = sprintf(
      "%s(\"%s\")",
      if (is.null(name) || startsWith(name, "<")) "runner" else name,
      basename(script)
    ),
    source = if (is.null(package) && !is.character(spec)) {
      deparse(runner, control = "useSource")
    }
  )
}

#' Find the package the SAS runner comes from
#'
#' Works without loading the package, so it can be used outside the session
#' running the script.
#' @param spec The `sas_runner` option as set by the user.
#' @return The package name or `NULL`.
#' @noRd
sas_runner_package <- function(spec) {
  if (is.character(spec)) {
    expr <- tryCatch(str2lang(spec), error = function(e) NULL)
    if (is.call(expr) && as.character(expr[[1]]) %in% c("::", ":::")) {
      return(as.character(expr[[2]]))
    }
    return(NULL)
  }

  if (is.function(spec)) {
    env <- environment(spec)
    if (is.null(env)) {
      return("base") # primitives
    }
    if (isNamespace(env)) {
      return(getNamespaceName(env)[[1]])
    }
  }

  NULL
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

#' Save the SAS log, session and runner info returned by [sas_run()]
#'
#' Saved to the temporary directory of the session and read with
#' [read_sas_session()] when creating the log.
#' @noRd
sas_save_session <- function(result, file) {
  saveRDS(
    object = list(
      log = result$log,
      session = result$session,
      runner = result$runner
    ),
    file = file
  )
  invisible(result)
}

#' Read and format the SAS info saved by [sas_save_session()]
#' @noRd
read_sas_session <- function(file) {
  x <- readRDS(file)
  runner <- x$runner

  list(
    log = x$log,
    runner_output = sas_format_conditions(runner$conditions),
    platform = sas_enframe(x$session$platform, name = "setting"),
    options = sas_enframe(x$session$options, name = "option"),
    runner = sas_enframe(
      list(
        runner = runner$name,
        package = if (!is.null(runner$package)) {
          paste(runner$package, runner$version)
        },
        call = runner$call
      ) |>
        Filter(f = Negate(is.null)),
      name = "setting"
    ),
    runner_package = runner$package,
    runner_source = runner$source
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

#' Callout with a code block, as used for the SAS script in the log
#' @noRd
sas_callout <- function(title, lines, lang = "") {
  c(
    ":::{.callout-note collapse=false appearance=\"minimal\"}",
    paste("##", title),
    "",
    paste0("````", lang),
    lines,
    "````",
    "",
    ":::"
  ) |>
    paste(collapse = "\n") |>
    knitr::asis_output()
}

#' Format the conditions from the R code of the runner as lines
#' @noRd
sas_format_conditions <- function(conditions) {
  vapply(
    conditions,
    \(x) {
      type <- paste0(toupper(substr(x$type, 1, 1)), substring(x$type, 2))
      paste0(type, ": ", x$message)
    },
    character(1)
  )
}

#' Replay the output of the SAS runner
#'
#' Warnings and errors from the R code of the runner are signalled again, so
#' they are used by [get_status()] to derive the status. The output is shown
#' in the log from the saved conditions, see `sas_script.qmd`.
#' @noRd
sas_replay_runner <- function(result) {
  for (x in result$runner$conditions) {
    switch(
      x$type,
      message = NULL,
      warning = warning(paste("SAS runner:", x$message), call. = FALSE),
      error = stop(paste("SAS runner:", x$message), call. = FALSE)
    )
  }
  invisible(result)
}

#' Signal the SAS status as R conditions
#'
#' Errors and warnings in the rendered markdown are used by [get_status()] to
#' derive the status of the script, so the SAS status is signalled as R
#' conditions. When the runner failed the error is already signalled by
#' [sas_replay_runner()]. The markdown is only used for the status, the SAS
#' code and log are shown in the log from `sas_script.qmd`.
#' @noRd
sas_signal_status <- function(result) {
  if (sas_runner_failed(result$runner$conditions)) {
    return(invisible(NULL))
  }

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
