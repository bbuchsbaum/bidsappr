test_that("is_missing_formal detects missing formals", {
  f <- function(x, y = 1) NULL
  fmls <- formals(f)
  expect_true(bidsappr:::is_missing_formal("x", fmls))
  expect_false(bidsappr:::is_missing_formal("y", fmls))
})

test_that("safe_default handles atomic values", {
  expect_equal(bidsappr:::safe_default(1), 1)
  expect_equal(bidsappr:::safe_default("a"), "a")
  expect_equal(bidsappr:::safe_default(TRUE), TRUE)
  expect_null(bidsappr:::safe_default(NULL))
})

test_that("safe_default handles c() calls", {
  expr <- quote(c("a", "b"))
  expect_equal(bidsappr:::safe_default(expr), c("a", "b"))

  expr2 <- quote(c(1, 2, 3))
  expect_equal(bidsappr:::safe_default(expr2), c(1, 2, 3))
})

test_that("safe_default returns NULL for complex expressions", {
  expr <- quote(some_function())
  expect_null(bidsappr:::safe_default(expr))
})

test_that("infer_type correctly identifies types", {
  expect_equal(bidsappr:::infer_type(TRUE), "bool")
  expect_equal(bidsappr:::infer_type(FALSE), "bool")
  expect_equal(bidsappr:::infer_type(1.5), "double")
  expect_equal(bidsappr:::infer_type(1L), "int")
  expect_equal(bidsappr:::infer_type("hello"), "string")
  expect_equal(bidsappr:::infer_type(c("a", "b")), "choice")
  expect_equal(bidsappr:::infer_type(c(1.0, 2.0)), "double_vec")
})

test_that("fun_to_arg_spec extracts params correctly", {
  f <- function(ctx, x = 1.0, flag = TRUE, method = c("mean", "median")) NULL
  spec <- bidsappr:::fun_to_arg_spec(f)

  expect_length(spec, 3)
  expect_equal(spec[[1]]$name, "x")
  expect_equal(spec[[1]]$type, "double")
  expect_equal(spec[[1]]$default, 1.0)

  expect_equal(spec[[2]]$name, "flag")
  expect_equal(spec[[2]]$type, "bool")
  expect_equal(spec[[2]]$default, TRUE)

  expect_equal(spec[[3]]$name, "method")
  expect_equal(spec[[3]]$type, "choice")
  expect_equal(spec[[3]]$default, "mean")
  expect_equal(spec[[3]]$choices, c("mean", "median"))
})

test_that("fun_to_arg_spec handles required params", {
  f <- function(ctx, required_param) NULL
  spec <- bidsappr:::fun_to_arg_spec(f)

  expect_length(spec, 1)
  expect_equal(spec[[1]]$name, "required_param")
  expect_true(spec[[1]]$required)
  expect_null(spec[[1]]$default)
})

test_that("fun_to_arg_spec drops ctx and ...", {
  f <- function(ctx, ..., x = 1) NULL
  spec <- bidsappr:::fun_to_arg_spec(f)

  expect_length(spec, 1)
  expect_equal(spec[[1]]$name, "x")
})

test_that("global_arg_spec returns expected structure", {
  spec <- bidsappr:::global_arg_spec()
  nms <- vapply(spec, `[[`, character(1), "name")
  expect_true("participant_label" %in% nms)
  expect_true("session_label" %in% nms)
  expect_true("verbose" %in% nms)
  expect_true("n_cpus" %in% nms)
})
