test_that("validate passes on valid minimal BIDS", {
  tmp_bids <- file.path(tempdir(), "test_bids_valid")
  tmp_out <- file.path(tempdir(), "test_out_valid")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  create_minimal_bids(tmp_bids)

  ctx <- bidsappr::ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "0.1.0"
  )

  v <- bidsappr:::validate_minimal_bids(ctx)
  expect_true(v$ok)
})

test_that("validate fails on missing dataset_description.json", {
  tmp_bids <- file.path(tempdir(), "test_bids_nodd")
  tmp_out <- file.path(tempdir(), "test_out_nodd")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  dir.create(file.path(tmp_bids, "sub-01"), recursive = TRUE)

  ctx <- bidsappr::ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "0.1.0"
  )

  v <- bidsappr:::validate_minimal_bids(ctx)
  expect_false(v$ok)
  expect_true(grepl("dataset_description", v$error))
})

test_that("validate fails on empty dataset", {
  tmp_bids <- file.path(tempdir(), "test_bids_empty")
  tmp_out <- file.path(tempdir(), "test_out_empty")
  on.exit(unlink(c(tmp_bids, tmp_out), recursive = TRUE), add = TRUE)

  dir.create(tmp_bids, recursive = TRUE)
  jsonlite::write_json(
    list(Name = "Empty", BIDSVersion = "1.10.0"),
    file.path(tmp_bids, "dataset_description.json"),
    auto_unbox = TRUE
  )

  ctx <- bidsappr::ctx_new(
    bids_dir = tmp_bids, output_dir = tmp_out,
    analysis_level = "participant",
    app_name = "testapp", app_version = "0.1.0"
  )

  v <- bidsappr:::validate_minimal_bids(ctx)
  expect_false(v$ok)
  expect_true(grepl("sub-", v$error))
})
