# What code defines, then what it uses, without operators.
linked <- function(text) {
  names <- code_names(text)
  uses <- setdiff(grep("^[[:alpha:].]", names$uses, value = TRUE), "if")
  paste0(toString(names$defines), " <- ", toString(uses))
}

test_that("assignments define, and the rest uses", {
  expect_identical(linked("x <- y"), "x <- y")
  expect_identical(linked("y -> x; z = x"), "x, z <- y")
  expect_identical(linked("x <- x + 1"), "x <- x")
  expect_identical(linked("'x' <- 1"), "x <- ")
  expect_identical(
    linked("for (i in xs) total <- total + i"),
    "i, total <- xs, total"
  )
  expect_identical(linked("if (a) b <- c1 else d"), "b <- a, c1, d")
  expect_identical(linked("x[i, ]"), " <- x, i")
  expect_identical(linked("x |> f(y)"), " <- f, x, y")
})

test_that("changing a part uses and defines", {
  expect_identical(linked("x$a <- y"), "x <- y, x")
  expect_identical(linked("names(x)[i] <- 'a'"), "x <- i, x")
  expect_identical(linked("x <- list(); x$a <- 1"), "x <- list")
  expect_identical(linked("x %<>% f()"), "x <- f, x")
})

test_that("functions have their own variables", {
  expect_identical(
    linked("f <- function(a, b = k) { z <- a + g; h(z) }"),
    "f <- k, g, h"
  )
  expect_identical(linked("f <- function() n <<- n + 1"), "n, f <- n")
  expect_identical(
    linked("f <- function() { n <- 0; function() n <<- n + 1 }"),
    "f <- "
  )
  expect_identical(linked("local({ a <- b; a })"), " <- b")
  expect_identical(linked("sapply(xs, \\(x) x + k)"), " <- sapply, xs, k")
  expect_identical(linked("f <- function() { x$a <- 1; x }"), "f <- x")
})

test_that("names that aren't variables are left out", {
  expect_identical(
    linked("library(dplyr); pkg::f(x$name, y@slot); quote(z); a ~ b"),
    " <- x, y"
  )
  expect_identical(linked(""), " <- ")
})

test_that("frontends get the names of cells, and none for what isn't R", {
  out <- answer(
    '{"nodes": [], "code": [
       {"id": "a", "text": "x <- y"}, {"id": "b", "text": "%%html <b>"}]}'
  )
  expect_identical(
    out$code,
    list(
      list(id = "a", defines = list("x"), uses = list("y")),
      list(id = "b", defines = list(), uses = list())
    )
  )
  expect_null(answer('{"nodes": []}')$code)
  expect_null(answer('{"nodes": [], "code": []}')$code)
})

test_that("reading code doesn't run it", {
  local_global("jv_test", 1)
  code_names("jv_test <- 2; stop('no')")
  expect_identical(get("jv_test", globalenv()), 1)
})
