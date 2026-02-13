test_that("ctx_new creates valid context", {
  tmp_bids <- file.path(tempdir(), "test_bids_ctx")
  tmp_out <- file.path(tempdir(), "test_out_ctx")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "0.1.0"
  )

  expect_s3_class(ctx, "bidsapp_ctx")
  expect_equal(ctx$app_name, "testapp")
  expect_equal(ctx$app_version, "0.1.0")
  expect_equal(ctx$analysis_level, "participant")
})

test_that("ctx$subjects() returns correct subjects", {
  tmp_bids <- file.path(tempdir(), "test_bids_subs")
  tmp_out <- file.path(tempdir(), "test_out_subs")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids, subjects = c("01", "02", "03"))

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  expect_equal(ctx$subjects(), c("01", "02", "03"))
})

test_that("ctx$subjects() respects participant_label filter", {
  tmp_bids <- file.path(tempdir(), "test_bids_filter")
  tmp_out <- file.path(tempdir(), "test_out_filter")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids, subjects = c("01", "02", "03"))

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0",
                 participant_label = c("01", "03"))
  expect_equal(ctx$subjects(), c("01", "03"))
})

test_that("ctx$sessions() returns sessions", {
  tmp_bids <- file.path(tempdir(), "test_bids_ses")
  tmp_out <- file.path(tempdir(), "test_out_ses")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids, subjects = c("01"), sessions = c("pre", "post"))

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  expect_equal(ctx$sessions(), c("post", "pre"))
})

test_that("ctx$out_file produces BIDS-compliant paths", {
  tmp_bids <- file.path(tempdir(), "test_bids_out")
  tmp_out <- file.path(tempdir(), "test_out_out")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")

  path <- ctx$out_file(sub = "01", desc = "qc", suffix = "metrics", ext = ".tsv")
  expect_true(grepl("sub-01", path))
  expect_true(grepl("sub-01_desc-qc_metrics\\.tsv$", path))
  expect_true(grepl("testapp", path))
})

test_that("ctx$out_root returns derivatives root", {
  tmp_bids <- file.path(tempdir(), "test_bids_root")
  tmp_out <- file.path(tempdir(), "test_out_root")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  expect_true(grepl("testapp$", ctx$out_root()))
})

test_that("ctx$write_tsv creates file", {
  tmp_bids <- file.path(tempdir(), "test_bids_tsv")
  tmp_out <- file.path(tempdir(), "test_out_tsv")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  path <- ctx$out_file(sub = "01", suffix = "metrics", ext = ".tsv")
  ctx$write_tsv(path, data.frame(x = 1:3, y = letters[1:3]))

  expect_true(file.exists(path))
  df <- utils::read.table(path, header = TRUE, sep = "\t", stringsAsFactors = FALSE)
  expect_equal(nrow(df), 3)
})

test_that("ctx$write_json creates file", {
  tmp_bids <- file.path(tempdir(), "test_bids_json")
  tmp_out <- file.path(tempdir(), "test_out_json")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  path <- file.path(ctx$out_root(), "test.json")
  ctx$write_json(path, list(a = 1, b = "hello"))

  expect_true(file.exists(path))
  dat <- jsonlite::read_json(path)
  expect_equal(dat$a, 1)
  expect_equal(dat$b, "hello")
})

test_that("ctx$files returns data.frame of BIDS files", {
  tmp_bids <- file.path(tempdir(), "test_bids_files")
  tmp_out <- file.path(tempdir(), "test_out_files")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids, subjects = c("01", "02"))

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  fls <- ctx$files(suffix = "bold")

  expect_s3_class(fls, "data.frame")
  expect_true("path" %in% names(fls))
  expect_true("subject" %in% names(fls))
  expect_equal(nrow(fls), 2)
})

test_that("ctx$log_info outputs to stderr", {
  tmp_bids <- file.path(tempdir(), "test_bids_log")
  tmp_out <- file.path(tempdir(), "test_out_log")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  msg <- capture.output(ctx$log_info("test message"), type = "message")
  expect_true(any(grepl("INFO.*test message", msg)))
})

test_that("print.bidsapp_ctx works", {
  tmp_bids <- file.path(tempdir(), "test_bids_print")
  tmp_out <- file.path(tempdir(), "test_out_print")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- ctx_new(tmp_bids, tmp_out, "participant", "testapp", "0.1.0")
  out <- capture.output(print(ctx))
  expect_true(any(grepl("bidsapp_ctx", out)))
  expect_true(any(grepl("testapp", out)))
})
