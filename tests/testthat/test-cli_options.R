test_that("canon_key converts kebab to snake", {
  expect_equal(bidsappr:::canon_key("smooth-fwhm"), "smooth_fwhm")
  expect_equal(bidsappr:::canon_key("already_snake"), "already_snake")
  expect_equal(bidsappr:::canon_key("multi-word-key"), "multi_word_key")
})

test_that("coerce_value handles bool", {
  expect_true(bidsappr:::coerce_value("bool", "true"))
  expect_true(bidsappr:::coerce_value("bool", "yes"))
  expect_true(bidsappr:::coerce_value("bool", "1"))
  expect_false(bidsappr:::coerce_value("bool", "false"))
  expect_false(bidsappr:::coerce_value("bool", "no"))
  expect_false(bidsappr:::coerce_value("bool", "0"))
  expect_true(bidsappr:::coerce_value("bool", TRUE))
})

test_that("coerce_value handles numeric types", {
  expect_equal(bidsappr:::coerce_value("int", "42"), 42L)
  expect_equal(bidsappr:::coerce_value("double", "3.14"), 3.14)
})

test_that("coerce_value handles string", {
  expect_equal(bidsappr:::coerce_value("string", "hello"), "hello")
})

test_that("coerce_value handles choice", {
  expect_equal(bidsappr:::coerce_value("choice", "a", c("a", "b")), "a")
  expect_error(bidsappr:::coerce_value("choice", "c", c("a", "b")))
})

test_that("coerce_value handles string_vec", {
  expect_equal(bidsappr:::coerce_value("string_vec", "01,02,03"), c("01", "02", "03"))
})

test_that("coerce_value handles double_vec", {
  expect_equal(bidsappr:::coerce_value("double_vec", "1.0,2.5,3.0"), c(1.0, 2.5, 3.0))
})

test_that("parse_options handles --key=value", {
  spec <- list(
    list(name = "x", cli = "x", type = "double", default = 0)
  )
  result <- bidsappr:::parse_options(c("--x=5.0"), spec)
  expect_true(result$ok)
  expect_equal(result$user_params$x, 5.0)
})

test_that("parse_options handles --key value", {
  spec <- list(
    list(name = "x", cli = "x", type = "string", default = "def")
  )
  result <- bidsappr:::parse_options(c("--x", "hello"), spec)
  expect_true(result$ok)
  expect_equal(result$user_params$x, "hello")
})

test_that("parse_options handles --flag / --no-flag", {
  spec <- list(
    list(name = "verbose", cli = "verbose", type = "bool", default = TRUE)
  )
  result <- bidsappr:::parse_options(c("--no-verbose"), spec)
  expect_true(result$ok)
  expect_false(result$globals$verbose)

  result2 <- bidsappr:::parse_options(c("--verbose"), spec)
  expect_true(result2$ok)
  expect_true(result2$globals$verbose)
})

test_that("parse_options handles kebab-case aliases", {
  spec <- list(
    list(name = "smooth_fwhm", cli = "smooth_fwhm", type = "double", default = 0)
  )
  result <- bidsappr:::parse_options(c("--smooth-fwhm=6"), spec)
  expect_true(result$ok)
  expect_equal(result$user_params$smooth_fwhm, 6)
})

test_that("parse_options errors on unknown option", {
  spec <- list(
    list(name = "x", cli = "x", type = "string", default = "a")
  )
  result <- bidsappr:::parse_options(c("--nonexistent", "val"), spec)
  expect_false(result$ok)
  expect_true(grepl("Unknown", result$error))
})

test_that("parse_options validates required params", {
  spec <- list(
    list(name = "required_thing", cli = "required_thing", type = "string", default = NULL, required = TRUE)
  )
  result <- bidsappr:::parse_options(character(), spec)
  expect_false(result$ok)
  expect_true(grepl("Required", result$error))
})

test_that("parse_options splits globals and user_params", {
  spec <- list(
    list(name = "verbose", cli = "verbose", type = "bool", default = TRUE),
    list(name = "my_param", cli = "my_param", type = "double", default = 1.0)
  )
  result <- bidsappr:::parse_options(c("--my-param=5"), spec)
  expect_true(result$ok)
  expect_true("verbose" %in% names(result$globals))
  expect_true("my_param" %in% names(result$user_params))
  expect_equal(result$user_params$my_param, 5)
})

test_that("check_param_collisions catches conflicts", {
  global <- list(list(name = "verbose", cli = "verbose", type = "bool", default = TRUE))
  user <- list(list(name = "verbose", cli = "verbose", type = "bool", default = FALSE))
  expect_error(bidsappr:::check_param_collisions(global, user), "collide")
})

test_that("check_param_collisions passes with no conflicts", {
  global <- list(list(name = "verbose", cli = "verbose", type = "bool", default = TRUE))
  user <- list(list(name = "my_param", cli = "my_param", type = "string", default = "a"))
  expect_silent(bidsappr:::check_param_collisions(global, user))
})
