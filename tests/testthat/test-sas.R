# Stub runner mimicking a SAS Viya runner: the status is taken from the
# script name. The environment is set to baseenv() so the function can be
# serialised to the child sessions.
sas_stub_runner <- function(script) {
  status <- sub("^sas_(.*)\\.sas$", "\\1", basename(script))
  log <- c(
    "1    data work.class;",
    "NOTE: There were 19 observations read from the data set SASHELP.CLASS.",
    if (status == "warning") "WARNING: Variable y is uninitialized.",
    if (status == "error") "ERROR: File SASHELP.MISSING.DATA does not exist."
  )
  list(
    status = status,
    log = log,
    session = list(
      platform = c(version = "V.04.00", host = "stub-compute-host"),
      options = list(encoding = "utf-8", validvarname = "V7")
    )
  )
}
environment(sas_stub_runner) <- baseenv()

test_that("SAS scripts are run with the configured runner", {
  skip_if_no_quarto()
  withr::local_options(whirl.sas_runner = sas_stub_runner)

  res <- test_script(
    c("sas_success.sas", "sas_warning.sas", "sas_error.sas")
  ) |>
    run(summary_file = NULL, log_dir = withr::local_tempdir()) |>
    expect_no_error()

  res[["status"]] |>
    expect_equal(c("success", "warning", "error"))

  res[["result"]][[2]][["status"]][["warnings"]] |>
    expect_match("WARNING: Variable y is uninitialized.", fixed = TRUE)

  res[["result"]][[3]][["status"]][["errors"]] |>
    expect_match("ERROR: File SASHELP.MISSING.DATA", fixed = TRUE)
})

test_that("SAS log is included in the html log", {
  skip_if_no_quarto()
  withr::local_options(whirl.sas_runner = sas_stub_runner)
  log_dir <- withr::local_tempdir()

  test_script("sas_warning.sas") |>
    run(summary_file = NULL, log_dir = log_dir)

  html <- file.path(log_dir, "sas_warning_log.html") |>
    readLines(warn = FALSE) |>
    paste(collapse = "\n")

  html |>
    expect_match("There were 19 observations read", fixed = TRUE) |>
    expect_match("set sashelp.class;", fixed = TRUE)
})

test_that("SAS session info is included in the html log", {
  skip_if_no_quarto()
  withr::local_options(whirl.sas_runner = sas_stub_runner)
  log_dir <- withr::local_tempdir()

  res <- test_script("sas_success.sas") |>
    run(summary_file = NULL, log_dir = log_dir)

  res[["result"]][[1]][["session"]][["sas"]][["platform"]] |>
    expect_equal(
      tibble::tibble(
        setting = c("version", "host"),
        value = c("V.04.00", "stub-compute-host")
      )
    )

  html <- file.path(log_dir, "sas_success_log.html") |>
    readLines(warn = FALSE) |>
    paste(collapse = "\n")

  html |>
    expect_match("SAS session", fixed = TRUE) |>
    expect_match("stub-compute-host", fixed = TRUE) |>
    expect_match("SAS options", fixed = TRUE) |>
    expect_match("validvarname", fixed = TRUE) |>
    expect_match("Platform (R runner)", fixed = TRUE)
})

test_that("SAS log notes when the runner provides no session info", {
  skip_if_no_quarto()
  runner <- function(script) list(status = "success", log = "NOTE: done")
  environment(runner) <- baseenv()
  withr::local_options(whirl.sas_runner = runner)
  log_dir <- withr::local_tempdir()

  test_script("sas_success.sas") |>
    run(summary_file = NULL, log_dir = log_dir)

  html <- file.path(log_dir, "sas_success_log.html") |>
    readLines(warn = FALSE) |>
    paste(collapse = "\n")

  html |>
    expect_match("SAS session info was not provided by the runner", fixed = TRUE)

  grepl("SAS options", html, fixed = TRUE) |>
    expect_false()
})

test_that("R logs do not get SAS session sections", {
  skip_if_no_quarto()
  log_dir <- withr::local_tempdir()

  res <- test_script("success.R") |>
    run(summary_file = NULL, log_dir = log_dir)

  res[["result"]][[1]][["session"]][["sas"]] |>
    expect_null()

  html <- file.path(log_dir, "success_log.html") |>
    readLines(warn = FALSE) |>
    paste(collapse = "\n")

  grepl("(R runner)", html, fixed = TRUE) |>
    expect_false()
})

test_that("SAS session info is validated", {
  sas_validate_session(NULL) |>
    expect_null()

  sas_validate_session(list()) |>
    expect_null()

  sas_validate_session(list(platform = c(version = "9.4"))) |>
    expect_equal(list(platform = c(version = "9.4")))

  sas_validate_session("9.4") |>
    expect_error("must be a list")

  sas_validate_session(list(other = 1)) |>
    expect_error("must be a list")

  sas_validate_session(list(platform = c("9.4", "host"))) |>
    expect_error("named vector or list")

  sas_validate_result(
    list(status = "success", log = "", session = list(platform = "9.4"))
  ) |>
    expect_error("named vector or list")
})

test_that("SAS session info is saved and read as tables", {
  file <- withr::local_tempfile(fileext = ".rds")

  list(
    status = "success",
    log = "",
    session = list(
      platform = list(version = "9.4", hosts = c("a", "b"))
    )
  ) |>
    sas_save_session(file = file)

  res <- read_sas_session(file)

  res$platform |>
    expect_equal(
      tibble::tibble(setting = c("version", "hosts"), value = c("9.4", "a, b"))
    )

  res$options |>
    expect_null()

  sas_save_session(list(status = "success", log = ""), file = file)
  read_sas_session(file) |>
    expect_equal(list(platform = NULL, options = NULL))
})

test_that("SAS runner can be given as a string", {
  runner_file <- withr::local_tempfile(fileext = ".rds")
  saveRDS("base::identity", runner_file)
  whirl:::sas_get_runner(runner_file) |>
    expect_identical(base::identity)
})

test_that("SAS script fails when no runner is configured", {
  skip_if_no_quarto()
  withr::local_options(whirl.sas_runner = NULL)

  res <- test_script("sas_success.sas") |>
    run(summary_file = NULL, log_dir = withr::local_tempdir())

  res[["status"]] |>
    expect_equal("error")

  res[["result"]][[1]][["status"]][["errors"]] |>
    expect_match("No SAS runner configured", fixed = TRUE)
})

test_that("SAS runner result is validated", {
  sas_validate_result(list(status = "unknown", log = "")) |>
    expect_error("unknown status")

  sas_validate_result(list(log = "")) |>
    expect_error("must return a list")

  res <- sas_validate_result(
    list(status = "ERROR", log = "NOTE: a\nERROR: b\nERROR: c")
  )
  res$status |>
    expect_equal("error")
  res$messages |>
    expect_equal(c("ERROR: b", "ERROR: c"))

  sas_validate_result(list(status = "warning", log = "NOTE: a"))$messages |>
    expect_equal("SAS script completed with status warning")
})
