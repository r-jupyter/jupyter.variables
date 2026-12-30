# A preview as a data frame would print: a vector of the cells of each column.
previewed <- function(x) {
  columns <- preview(x)$content
  out <- lapply(columns, function(column) unlist(column$values))
  names(out) <- vapply(columns, `[[`, "", "name")
  out
}

preview_text_of <- function(x) preview(x)$text

test_that("data frames show their first rows", {
  out <- preview(mtcars)
  expect_identical(out$kind, "table")
  expect_identical(c(out$rows, out$columns), c(32L, 11L))
  expect_identical(out$row_names[[1]], "Mazda RX4")
  expect_length(out$content, 11L)
  mpg <- out$content[[1]]
  expect_identical(c(mpg$name, mpg$type, mpg$kind), c("mpg", "dbl", "number"))
  expect_identical(mpg$values[1:2], list("21.0", "21.0"))

  large <- as.data.frame(matrix(0, 100, 60))
  out <- preview(large)
  expect_identical(c(out$rows, out$columns), c(100L, 60L))
  expect_length(out$content, 50L)
  expect_length(out$content[[1]]$values, 50L)
  expect_null(out$row_names)

  expect_identical(preview(mtcars[0, ])$content[[1]]$values, list())
  expect_identical(preview(data.frame())$content, list())
})

test_that("cells are short text, and missing ones are known", {
  df <- data.frame(
    n = c(1.5, NA),
    s = c("a\nb", NA),
    f = factor(c("u", "v")),
    d = as.Date(c("2026-01-02", NA)),
    b = c(TRUE, NA)
  )
  df$l <- list(1:3, "x")
  df$p <- as.POSIXlt(c("2026-01-02 03:04:05", NA), tz = "UTC")
  df$t <- data.frame(a = 1:2)
  expect_identical(
    previewed(df),
    list(
      n = c("1.5", "NA"),
      s = c("a b", "NA"),
      f = c("u", "v"),
      d = c("2026-01-02", "NA"),
      b = c("TRUE", "NA"),
      l = c("int [3]", "\"x\""),
      p = c("2026-01-02 03:04:05", "NA"),
      t = c("\u2026", "\u2026")
    )
  )
  missing <- lapply(preview(df)$content, `[[`, "missing")
  expect_identical(missing[[1]], list(1L))
  expect_null(missing[[3]])
  long <- previewed(data.frame(x = strrep("a", 1000)))$x
  expect_identical(nchar(long), max_text + 1L)
})

test_that("a class whose methods fail shows what it is made of", {
  local_mocked_s3_method("format", "jv_unformatted", function(x, ...) {
    stop("no")
  })
  local_mocked_s3_method("[", "jv_unformatted", function(x, i) {
    structure(unclass(x)[i], class = "jv_unformatted")
  })
  df <- data.frame(id = 1:2)
  df$bad <- structure(c(1, 2), class = "jv_unformatted")
  expect_identical(previewed(df)$bad, c("1", "2"))
})

test_that("matrices and named vectors are tables", {
  m <- matrix(1:4, 2, dimnames = list(c("r1", "r2"), NULL))
  out <- preview(m)
  expect_identical(out$row_names, list("r1", "r2"))
  expect_identical(
    previewed(m),
    list(`[, 1]` = c("1", "2"), `[, 2]` = c("3", "4"))
  )

  out <- preview(c(a = 1, b = 2))
  expect_identical(c(out$rows, out$columns), c(2L, 1L))
  expect_identical(out$row_names, list("a", "b"))
  expect_identical(preview(table(c("u", "u", "v")))$row_names, list("u", "v"))
})

test_that("vectors and strings are text", {
  expect_identical(preview_text_of(1:3), "1 2 3")
  expect_identical(preview_text_of(c("a", NA)), "\"a\" NA")
  expect_identical(preview_text_of("a\n  b"), "a\n  b")
  expect_identical(preview_text_of(NA_character_), "NA")
  expect_identical(preview_text_of(factor("u")), "u\n\nLevels: u")
  expect_identical(preview_text_of(integer()), "")
  expect_identical(preview_text_of(NULL), "NULL")
  expect_identical(preview_text_of("\xff"), "<ff>")
  expect_true(preview(1:1000)$truncated)
  long <- preview(strrep("a", 1e6))
  expect_identical(nchar(long$text), preview_chars)
  expect_true(long$truncated)
})

test_that("functions show their source", {
  f <- eval(parse(
    text = "function(x) {\n  # kept\n  x\n}",
    keep.source = TRUE
  ))
  expect_identical(preview_text_of(f), "function(x) {\n  # kept\n  x\n}")
  expect_match(preview_text_of(utils::removeSource(f)), "^function")
  expect_match(preview_text_of(sum), "sum")
  expect_identical(preview_text_of(quote(a + b)), "a + b")
})

test_that("lists and objects have an outline", {
  x <- list(a = 1, b = list(c = "u", d = list(e = list(f = 1))), g = 1:3)
  expect_identical(
    strsplit(preview_text_of(x), "\n")[[1]],
    c(
      "a: dbl 1",
      "b: list [2] c = \"u\", d = list [1]",
      "  c: chr \"u\"",
      "  d: list [1] e = list [1]",
      "    e: list [1] f = 1",
      "g: int [3] 1 2 3"
    )
  )
  expect_match(preview_text_of(as.list(1:80)), "\u2026 30 more$")
  many <- preview(rep(list(as.list(1:40)), 40))
  expect_true(many$truncated)
  expect_match(
    preview_text_of(lm(mpg ~ wt, mtcars)),
    "coefficients: dbl [2]",
    fixed = TRUE
  )
})

test_that("previews evaluate nothing, and follow no cycle", {
  env <- new.env()
  env$self <- env
  delayedAssign("later", stop("evaluated"), assign.env = env)
  makeActiveBinding("active", function() stop("evaluated"), env)
  out <- preview_text_of(env)
  expect_match(out, "later: promise stop(\"evaluated\")", fixed = TRUE)
  expect_length(strsplit(out, "\n")[[1]], 3L)
})

test_that("plots of ggplot2 show their code", {
  skip_if_not_installed("ggplot2", "4.0.0")
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point(size = 2) +
    ggplot2::facet_wrap("cyl")
  lines <- strsplit(preview_text_of(p), "\n")[[1]]
  expect_identical(lines[[1]], "aes(x = wt, y = mpg) +")
  expect_match(lines[[2]], "^  .*geom_point\\(size = 2\\) \\+$")
  expect_identical(lines[[3]], "  facet_wrap")
  expect_match(preview_text_of(attr(p, "layers")[[1]]), "size = 2")
})

test_that("previews don't make R copy variables when they change", {
  env <- new.env()
  env$x <- as.numeric(1:1e5)
  modify <- quote({
    x[1L] <- 0
  })
  eval(modify, env)
  before <- rlang::obj_address(env$x)
  visit(env, "x", preview)
  eval(modify, env)
  expect_identical(rlang::obj_address(env$x), before)
})

test_that("previews don't make the strings that R makes when asked", {
  kept <- function(x) {
    gc(full = TRUE)
    before <- sum(gc(full = TRUE)[, 2L])
    preview(x)
    sum(gc(full = TRUE)[, 2L]) - before
  }
  x <- as.character(1:1e6)
  expect_lt(kept(x), 4)
  df <- structure(
    list(s = as.character(1:1e6 + 0L)),
    class = "data.frame",
    row.names = .set_row_names(1e6)
  )
  expect_lt(kept(df), 4)
})

test_that("tables that are queries aren't run", {
  x <- structure(list(a = 1), class = c("duckplyr_df", "data.frame"))
  expect_identical(preview_text_of(x), "a: not computed yet")
})

test_that("frontends get a preview with the variables, and its updates", {
  kernel <- local_frontend()
  local_global("jv_test", list(a = 1))
  ask <- function(path) {
    answer(sprintf(
      '{"request": "r", "nodes": [{"path": ["global"], "count": 1}],
        "preview": {"path": %s}, "watch": "page"}',
      path
    ))
  }
  out <- ask('["global", "jv_test"]')$preview
  expect_identical(out$path, list("global", "jv_test"))
  expect_identical(c(out$status, out$text), c("ok", "a: dbl 1"))
  expect_identical(ask('["global", "nothing"]')$preview$status, "gone")
  expect_null(answer('{"nodes": [{"path": ["global"]}]}')$preview)

  ask('["global", "jv_test", "1"]')
  assign("jv_test", list(a = 2), envir = globalenv())
  updates$budget <- 1
  updates_send()
  latest <- sent(kernel)[[length(sent(kernel))]]
  expect_identical(latest$method, "update")
  expect_identical(latest$preview$text, "2")
})
