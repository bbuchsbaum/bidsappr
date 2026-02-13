test_that("default_meta returns correct structure", {
  meta <- bidsappr:::default_meta("testpkg")
  expect_equal(meta$name, "testpkg")
  expect_equal(meta$bids_version, "1.10.0")
})

test_that("merge_meta overlays correctly", {
  a <- list(name = "orig", bids_version = "1.10.0")
  b <- list(name = "override", extra = "value")

  result <- bidsappr:::merge_meta(a, b)
  expect_equal(result$name, "override")
  expect_equal(result$bids_version, "1.10.0")
  expect_equal(result$extra, "value")
})

test_that("merge_meta handles NULL overlay", {
  a <- list(name = "orig")
  result <- bidsappr:::merge_meta(a, NULL)
  expect_equal(result, a)
})

test_that("write_derivative_description creates valid JSON", {
  tmp_bids <- file.path(tempdir(), "test_bids_deriv")
  tmp_out <- file.path(tempdir(), "test_out_deriv")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- bidsappr::ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "1.2.3"
  )

  meta <- bidsappr:::default_meta("testapp")
  write_derivative_description(ctx, meta)

  desc_path <- file.path(ctx$out_root(), "dataset_description.json")
  expect_true(file.exists(desc_path))

  dd <- jsonlite::read_json(desc_path)
  expect_equal(dd$Name, "testapp")
  expect_equal(dd$BIDSVersion, "1.10.0")
  expect_equal(dd$DatasetType, "derivative")
})

test_that("GeneratedBy is always an array", {
  tmp_bids <- file.path(tempdir(), "test_bids_gb")
  tmp_out <- file.path(tempdir(), "test_out_gb")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- bidsappr::ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "1.0.0"
  )

  meta <- bidsappr:::default_meta("testapp")
  write_derivative_description(ctx, meta)

  # Read raw JSON to check GeneratedBy is an array
  raw <- readLines(file.path(ctx$out_root(), "dataset_description.json"))
  json_text <- paste(raw, collapse = "\n")

  dd <- jsonlite::fromJSON(json_text, simplifyVector = FALSE)
  expect_true(is.list(dd$GeneratedBy))
  expect_length(dd$GeneratedBy, 1)
  expect_equal(dd$GeneratedBy[[1]]$Name, "testapp")
  expect_equal(dd$GeneratedBy[[1]]$Version, "1.0.0")
})

test_that("HowToAcknowledge included when provided", {
  tmp_bids <- file.path(tempdir(), "test_bids_ack")
  tmp_out <- file.path(tempdir(), "test_out_ack")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- bidsappr::ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "1.0.0"
  )

  meta <- list(name = "testapp", bids_version = "1.10.0",
               how_to_acknowledge = "Please cite us.")
  write_derivative_description(ctx, meta)

  dd <- jsonlite::read_json(file.path(ctx$out_root(), "dataset_description.json"))
  expect_equal(dd$HowToAcknowledge, "Please cite us.")
})

test_that("generated_by_extra merges into GeneratedBy", {
  tmp_bids <- file.path(tempdir(), "test_bids_extra")
  tmp_out <- file.path(tempdir(), "test_out_extra")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- bidsappr::ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "1.0.0"
  )

  meta <- list(
    name = "testapp", bids_version = "1.10.0",
    generated_by_extra = list(Repository = "https://example.com")
  )
  write_derivative_description(ctx, meta)

  dd <- jsonlite::fromJSON(
    file.path(ctx$out_root(), "dataset_description.json"),
    simplifyVector = FALSE
  )
  expect_equal(dd$GeneratedBy[[1]]$Repository, "https://example.com")
})
