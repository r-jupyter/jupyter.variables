test_that("variables() lists the calling environment", {
  f <- function(b, a = 2, ...) {
    x <- 1:3
    force(a)
    variables()
  }
  out <- f(stop("not evaluated"))
  expect_identical(out$name, c("a", "b", "x"))
  expect_identical(out$type, c("dbl", "promise", "int [3]"))
  expect_identical(out$value, c("2", "stop(\"not evaluated\")", "1 2 3"))
  expect_identical(is.na(out$size), c(FALSE, TRUE, FALSE))
})

test_that("variables() lists hidden variables when asked", {
  env <- new.env()
  env$.a <- 1
  env$b <- 2
  expect_identical(variables(env)$name, "b")
  expect_identical(variables(env, hidden = TRUE)$name, c(".a", "b"))
})

test_that("variables() of an empty environment has no rows", {
  out <- variables(new.env())
  expect_identical(dim(out), c(0L, 4L))
  expect_identical(names(out), c("name", "type", "value", "size"))
})

test_that("variables() checks its arguments", {
  expect_error(variables(1), "environment")
  expect_error(variables(hidden = NA), "TRUE or FALSE")
})
