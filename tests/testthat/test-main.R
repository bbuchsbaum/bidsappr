# -- Helper: create a minimal app directory ------------------------------------

create_app_dir <- function(path, participant_code = NULL, group_code = NULL,
                           meta_code = NULL) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)

  lines <- character()
  if (!is.null(participant_code)) {
    lines <- c(lines, participant_code)
  } else {
    lines <- c(lines, "participant <- function(ctx) { invisible(TRUE) }")
  }
  if (!is.null(group_code)) {
    lines <- c(lines, "", group_code)
  }
  if (!is.null(meta_code)) {
    lines <- c(lines, "", meta_code)
  }

  writeLines(lines, file.path(path, "app.R"))
  invisible(path)
}


# -- Version and help ---------------------------------------------------------

test_that("main() with --version prints app name and exits 0", {
  withr::with_tempdir({
    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    out <- capture.output(
      status <- main(app_dir = app_dir, argv = c("--version"))
    )

    expect_equal(status, EXIT_SUCCESS)
    expect_true(any(grepl("myapp", out)))
    expect_true(any(grepl("0\\.0\\.0", out)))
  })
})

test_that("main() with --help shows usage and function-derived options", {
  withr::with_tempdir({
    app_dir <- file.path(getwd(), "testapp")
    create_app_dir(app_dir, participant_code = c(
      "participant <- function(ctx, smooth = 0, method = c('fast', 'slow')) {",
      "  invisible(TRUE)",
      "}"
    ))

    out <- capture.output(
      status <- main(app_dir = app_dir, argv = c("--help"))
    )

    expect_equal(status, EXIT_SUCCESS)
    full <- paste(out, collapse = "\n")
    expect_true(grepl("testapp", full))
    expect_true(grepl("bids_dir", full))
    expect_true(grepl("smooth", full))
    expect_true(grepl("fast, slow", full))
  })
})

test_that("main() with -h also triggers help", {
  withr::with_tempdir({
    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    out <- capture.output(
      status <- main(app_dir = app_dir, argv = c("-h"))
    )
    expect_equal(status, EXIT_SUCCESS)
    expect_true(any(grepl("Usage", out)))
  })
})

test_that("help still works when app load fails", {
  withr::with_tempdir({
    app_dir <- file.path(getwd(), "badapp")
    dir.create(app_dir)
    # No app.R -- load will fail

    out <- capture.output(
      status <- main(app_dir = app_dir, argv = c("--help"))
    )
    expect_equal(status, EXIT_SUCCESS)
    expect_true(any(grepl("badapp", out)))
  })
})


# -- Input validation ---------------------------------------------------------

test_that("main() errors when neither app_pkg nor app_dir given", {
  status <- main(argv = character())
  expect_equal(status, EXIT_USAGE_ERROR)
})

test_that("main() errors when both app_pkg and app_dir given", {
  status <- main(app_pkg = "foo", app_dir = "/tmp", argv = character())
  expect_equal(status, EXIT_USAGE_ERROR)
})

test_that("main() errors on missing base args", {
  withr::with_tempdir({
    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    status <- main(app_dir = app_dir, argv = c("--some-random-flag"))
    expect_equal(status, EXIT_USAGE_ERROR)
  })
})

test_that("main() errors on unknown analysis level", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "session"))
    expect_equal(status, EXIT_USAGE_ERROR)
  })
})


# -- App loading errors -------------------------------------------------------

test_that("main() errors when app.R is missing", {
  withr::with_tempdir({
    app_dir <- file.path(getwd(), "emptyapp")
    dir.create(app_dir)

    status <- main(app_dir = app_dir,
                   argv = c("/fake/bids", "/fake/out", "participant"))
    expect_equal(status, EXIT_APP_ERROR)
  })
})

test_that("main() errors when app.R has no participant()", {
  withr::with_tempdir({
    app_dir <- file.path(getwd(), "badapp")
    dir.create(app_dir)
    writeLines("helper <- function() 42", file.path(app_dir, "app.R"))

    status <- main(app_dir = app_dir,
                   argv = c("/fake/bids", "/fake/out", "participant"))
    expect_equal(status, EXIT_APP_ERROR)
  })
})


# -- Group level dispatch -----------------------------------------------------

test_that("main() returns EXIT_UNSUPPORTED_LEVEL when group requested but not defined", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "group",
                            "--skip_bids_validator"))
    expect_equal(status, EXIT_UNSUPPORTED_LEVEL)
  })
})

test_that("main() dispatches group() when analysis_level is group", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir,
      participant_code = "participant <- function(ctx) invisible(TRUE)",
      group_code = c(
        "group <- function(ctx, method = c('mean', 'median')) {",
        "  method <- match.arg(method)",
        "  writeLines(method, file.path(ctx$out_root(), 'group_ran.txt'))",
        "  invisible(TRUE)",
        "}"
      ))

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "group",
                            "--method", "median",
                            "--skip_bids_validator"))
    expect_equal(status, EXIT_SUCCESS)
    marker <- file.path(out_dir, "myapp", "group_ran.txt")
    expect_true(file.exists(marker))
    expect_equal(readLines(marker), "median")
  })
})


# -- Participant-level dispatch -----------------------------------------------

test_that("main() dispatches participant() and writes derivatives metadata", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir, participant_code = c(
      "participant <- function(ctx, smooth = 0) {",
      "  for (sub in ctx$subjects()) {",
      "    ctx$write_tsv(",
      "      ctx$out_file(sub = sub, desc = 'qc', suffix = 'metrics', ext = '.tsv'),",
      "      data.frame(metric = 'smooth', value = smooth)",
      "    )",
      "  }",
      "  invisible(TRUE)",
      "}"
    ))

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "participant",
                            "--smooth", "6"))
    expect_equal(status, EXIT_SUCCESS)

    # Check dataset_description.json
    desc_path <- file.path(out_dir, "myapp", "dataset_description.json")
    expect_true(file.exists(desc_path))
    dd <- jsonlite::read_json(desc_path)
    expect_equal(dd$DatasetType, "derivative")
    expect_equal(dd$GeneratedBy[[1]]$Name, "myapp")

    # Check that TSV outputs were written for both subjects
    tsvs <- list.files(file.path(out_dir, "myapp"), pattern = "\\.tsv$",
                       recursive = TRUE)
    expect_equal(length(tsvs), 2L)
  })
})

test_that("main() passes user params correctly", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir, participant_code = c(
      "participant <- function(ctx, method = c('fast', 'slow'), flag = FALSE) {",
      "  writeLines(paste(method, flag),",
      "             file.path(ctx$out_root(), 'params.txt'))",
      "  invisible(TRUE)",
      "}"
    ))

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "participant",
                            "--method", "slow", "--flag"))
    expect_equal(status, EXIT_SUCCESS)
    params <- readLines(file.path(out_dir, "myapp", "params.txt"))
    expect_equal(params, "slow TRUE")
  })
})


# -- Participant label filtering ----------------------------------------------

test_that("main() respects --participant_label", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir, subjects = c("01", "02", "03"))

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir, participant_code = c(
      "participant <- function(ctx) {",
      "  writeLines(paste(ctx$subjects(), collapse = ','),",
      "             file.path(ctx$out_root(), 'subs.txt'))",
      "  invisible(TRUE)",
      "}"
    ))

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "participant",
                            "--participant_label", "01,03"))
    expect_equal(status, EXIT_SUCCESS)
    subs <- readLines(file.path(out_dir, "myapp", "subs.txt"))
    expect_equal(subs, "01,03")
  })
})


# -- Validation ---------------------------------------------------------------

test_that("main() fails validation when dataset_description.json missing", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    dir.create(file.path(bids_dir, "sub-01"), recursive = TRUE)
    # No dataset_description.json

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "participant"))
    expect_equal(status, EXIT_VALIDATION_ERROR)
  })
})

test_that("main() skips validation with --skip_bids_validator", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    dir.create(file.path(bids_dir, "sub-01"), recursive = TRUE)
    # No dataset_description.json, but skip validation

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "participant",
                            "--skip_bids_validator"))
    expect_equal(status, EXIT_SUCCESS)
  })
})


# -- Error handling in dispatch -----------------------------------------------

test_that("main() catches errors from participant() and returns EXIT_APP_ERROR", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir, participant_code = c(
      "participant <- function(ctx) {",
      "  stop('Something went wrong!')",
      "}"
    ))

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "participant"))
    expect_equal(status, EXIT_APP_ERROR)
  })
})


# -- App metadata from directory-based apps -----------------------------------

test_that("main() uses app_meta() from directory-based app", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir,
      participant_code = "participant <- function(ctx) invisible(TRUE)",
      meta_code = c(
        "app_meta <- function() {",
        "  list(how_to_acknowledge = 'Please cite us.')",
        "}"
      ))

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "participant"))
    expect_equal(status, EXIT_SUCCESS)

    dd <- jsonlite::read_json(
      file.path(out_dir, "myapp", "dataset_description.json"))
    expect_equal(dd$HowToAcknowledge, "Please cite us.")
  })
})


# -- Flag-form base args ------------------------------------------------------

test_that("main() supports flag-form base arguments", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    status <- main(app_dir = app_dir,
                   argv = c("--bids-dir", bids_dir,
                            "--output-dir", out_dir,
                            "--analysis-level", "participant"))
    expect_equal(status, EXIT_SUCCESS)
  })
})


# -- Analysis level aliases ---------------------------------------------------

test_that("main() accepts 'subject' as alias for 'participant'", {
  withr::with_tempdir({
    bids_dir <- file.path(getwd(), "bids")
    out_dir  <- file.path(getwd(), "output")
    create_minimal_bids(bids_dir)

    app_dir <- file.path(getwd(), "myapp")
    create_app_dir(app_dir)

    status <- main(app_dir = app_dir,
                   argv = c(bids_dir, out_dir, "subject"))
    expect_equal(status, EXIT_SUCCESS)
  })
})


# -- Internal helpers ---------------------------------------------------------

test_that("load_app_dir() errors on missing directory", {
  expect_error(load_app_dir("/nonexistent/path"), "No such file")
})

test_that("load_app_dir() errors on missing app.R", {
  withr::with_tempdir({
    dir.create("emptydir")
    expect_error(load_app_dir("emptydir"), "No app.R")
  })
})

test_that("load_app_dir() loads participant and group from app.R", {
  withr::with_tempdir({
    dir.create("testapp")
    writeLines(c(
      "participant <- function(ctx) invisible(TRUE)",
      "group <- function(ctx) invisible(TRUE)"
    ), "testapp/app.R")

    result <- load_app_dir("testapp")
    expect_true(is.function(result$participant))
    expect_true(is.function(result$group))
    expect_true(is.environment(result$env))
  })
})

test_that("load_app_dir() returns NULL group when not defined", {
  withr::with_tempdir({
    dir.create("testapp")
    writeLines("participant <- function(ctx) invisible(TRUE)",
               "testapp/app.R")

    result <- load_app_dir("testapp")
    expect_true(is.function(result$participant))
    expect_null(result$group)
  })
})

test_that("format_spec_help() renders option descriptions", {
  spec <- list(
    list(name = "smooth", cli = "smooth", type = "double", default = 6),
    list(name = "method", cli = "method", type = "choice",
         default = "fast", choices = c("fast", "slow")),
    list(name = "debug", cli = "debug", type = "bool", default = FALSE),
    list(name = "input", cli = "input", type = "string",
         default = NULL, required = TRUE)
  )

  lines <- format_spec_help(spec)
  expect_equal(length(lines), 4L)
  expect_true(grepl("smooth", lines[1]))
  expect_true(grepl("default: 6", lines[1]))
  expect_true(grepl("fast, slow", lines[2]))
  expect_true(grepl("default: off", lines[3]))
  expect_true(grepl("required", lines[4]))
})
