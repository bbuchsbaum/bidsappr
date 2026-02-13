test_that("parse_base_args handles positional form", {
  result <- bidsappr:::parse_base_args(c("/bids", "/out", "participant", "--verbose"))
  expect_equal(result$bids_dir, "/bids")
  expect_equal(result$output_dir, "/out")
  expect_equal(result$analysis_level, "participant")
  expect_equal(result$rest, "--verbose")
})

test_that("parse_base_args handles flag form", {
  result <- bidsappr:::parse_base_args(c(
    "--input-dataset", "/bids",
    "--output-location", "/out",
    "--analysis-level", "participant"
  ))
  expect_equal(result$bids_dir, "/bids")
  expect_equal(result$output_dir, "/out")
  expect_equal(result$analysis_level, "participant")
})

test_that("parse_base_args handles equals form", {
  result <- bidsappr:::parse_base_args(c(
    "--bids-dir=/bids",
    "--output-dir=/out",
    "--analysis-level=group"
  ))
  expect_equal(result$bids_dir, "/bids")
  expect_equal(result$output_dir, "/out")
  expect_equal(result$analysis_level, "group")
})

test_that("parse_base_args returns NULL on missing args", {
  result <- bidsappr:::parse_base_args(c("--input-dataset", "/bids"))
  expect_null(result)
})

test_that("normalize_analysis_level works", {
  expect_equal(bidsappr:::normalize_analysis_level("participant"), "participant")
  expect_equal(bidsappr:::normalize_analysis_level("subject"), "participant")
  expect_equal(bidsappr:::normalize_analysis_level("PARTICIPANT"), "participant")
  expect_equal(bidsappr:::normalize_analysis_level("group"), "group")
  expect_equal(bidsappr:::normalize_analysis_level("GROUP"), "group")
  expect_true(is.na(bidsappr:::normalize_analysis_level("invalid")))
})

test_that("take_flag extracts values correctly", {
  argv <- c("--input-dataset", "/bids", "--other", "val")
  expect_equal(bidsappr:::take_flag(argv, c("--input-dataset")), "/bids")
  expect_null(bidsappr:::take_flag(argv, c("--missing")))
})

test_that("take_flag handles equals form", {
  argv <- c("--input-dataset=/bids", "--other=val")
  expect_equal(bidsappr:::take_flag(argv, c("--input-dataset")), "/bids")
})

test_that("drop_consumed removes flags", {
  argv <- c("--input-dataset", "/bids", "--verbose", "--output-dir=/out")
  result <- bidsappr:::drop_consumed(argv, c("--input-dataset", "--output-dir"))
  expect_equal(result, "--verbose")
})
