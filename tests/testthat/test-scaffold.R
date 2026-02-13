test_that("new_app creates directory structure", {
  tmp <- file.path(tempdir(), "test_newapp")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  suppressMessages(new_app(tmp, app_name = "mytest"))

  expect_true(dir.exists(tmp))
  expect_true(dir.exists(file.path(tmp, "R")))
  expect_true(dir.exists(file.path(tmp, "inst")))
  expect_true(dir.exists(file.path(tmp, "tests", "testthat")))
  expect_true(dir.exists(file.path(tmp, "docker")))
})

test_that("new_app generates valid DESCRIPTION", {
  tmp <- file.path(tempdir(), "test_newapp_desc")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  suppressMessages(new_app(tmp, app_name = "mytest"))

  desc_lines <- readLines(file.path(tmp, "DESCRIPTION"))
  expect_true(any(grepl("^Package: mytest$", desc_lines)))
  expect_true(any(grepl("bidsappr", desc_lines)))
})

test_that("new_app generates executable inst/run", {
  tmp <- file.path(tempdir(), "test_newapp_run")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  suppressMessages(new_app(tmp, app_name = "mytest"))

  run_path <- file.path(tmp, "inst", "run")
  expect_true(file.exists(run_path))

  run_lines <- readLines(run_path)
  expect_true(any(grepl("#!/usr/bin/env Rscript", run_lines)))
  expect_true(any(grepl("bidsappr::main", run_lines)))
  expect_true(any(grepl("mytest", run_lines)))

  # Check executable permission
  info <- file.info(run_path)
  # Mode should have execute bit
  expect_true(as.integer(info$mode) > 0)
})

test_that("new_app generates participant.R with participant function", {
  tmp <- file.path(tempdir(), "test_newapp_part")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  suppressMessages(new_app(tmp, app_name = "mytest"))

  part_lines <- readLines(file.path(tmp, "R", "participant.R"))
  expect_true(any(grepl("participant.*function.*ctx", part_lines)))
  expect_true(any(grepl("@export", part_lines)))
})

test_that("new_app generates Dockerfile", {
  tmp <- file.path(tempdir(), "test_newapp_docker")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  suppressMessages(new_app(tmp, app_name = "mytest"))

  docker_path <- file.path(tmp, "docker", "Dockerfile")
  expect_true(file.exists(docker_path))

  docker_lines <- readLines(docker_path)
  expect_true(any(grepl("FROM rocker", docker_lines)))
  expect_true(any(grepl("bidsappr", docker_lines)))
  expect_true(any(grepl("ENTRYPOINT", docker_lines)))
})

test_that("new_app generates smoke test", {
  tmp <- file.path(tempdir(), "test_newapp_smoke")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  suppressMessages(new_app(tmp, app_name = "mytest"))

  test_path <- file.path(tmp, "tests", "testthat", "test-smoke.R")
  expect_true(file.exists(test_path))

  test_lines <- readLines(test_path)
  expect_true(any(grepl("test_that", test_lines)))
  expect_true(any(grepl("participant", test_lines)))
})
