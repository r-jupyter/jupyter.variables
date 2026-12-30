test_that("promises, active bindings and missing arguments aren't evaluated", {
  f <- function(given, missing, ...) environment()
  env <- f(stop("evaluated"))
  makeActiveBinding("active", function() stop("evaluated"), env)
  variables <- describe_children(env, hidden = TRUE)$variables
  expect_identical(
    vapply(variables, `[[`, "", "kind"),
    c("dots", "active", "promise", "missing")
  )
  for (name in c("...", "active", "given", "missing", "nothing")) {
    expect_null(resolve_path(env, name))
  }
  expect_true(rlang::env_binding_are_lazy(env, "given"))
})

test_that("the code of promises and active bindings shows", {
  value <- function(env, name) {
    variables <- describe_children(env)$variables
    found <- Filter(function(v) v$name == name, variables)[[1L]]
    c(found$type, found$value)
  }
  f <- function(given, default = nrow(given) * 2) environment()
  env <- f(stop("evaluated"))
  expect_identical(value(env, "given"), c("promise", 'stop("evaluated")'))
  expect_identical(value(env, "default"), c("promise", "nrow(given) * 2"))
  g <- function(x) f(x)
  expect_identical(value(g(stop("evaluated")), "given"), c("promise", "x"))
  # Data as code, as do.call() gives.
  expect_identical(
    value(do.call(f, list(mtcars[1:2])), "given"),
    c("promise", "mpg, cyl")
  )
  long <- bquote(sum(.(as.numeric(1:1e6))))
  shown <- describe_children(do.call(f, list(long)))$variables[[2L]]
  expect_true(shown$truncated)
  expect_lte(nchar(shown$value), max_text)

  makeActiveBinding("active", function() stop("evaluated"), env)
  expect_identical(
    value(env, "active"),
    c("active binding", 'function () stop("evaluated")')
  )

  # substitute() does nothing in the global environment.
  delayedAssign("jv_lazy", stop("evaluated"), assign.env = globalenv())
  withr::defer(rm("jv_lazy", envir = globalenv()))
  expect_identical(
    value(globalenv(), "jv_lazy"),
    c("promise", "")
  )
  expect_true(rlang::env_binding_are_lazy(globalenv(), "jv_lazy"))
})

test_that("listing variables doesn't make R copy them when they change", {
  env <- new.env()
  address <- function() rlang::obj_address(.subset2(env, "x"))
  evalq(x <- as.numeric(1:3), env)
  evalq(x[1] <- 0, env)
  before <- address()
  describe_children(env)
  evalq(x[2] <- 0, env)
  expect_identical(address(), before)
})

test_that("vectors have a type and their first elements", {
  expect_identical(described(1:3)$type, "int [3]")
  expect_identical(described(1:3)$value, "1 2 3")
  expect_identical(described(1:3)$kind, "vector")
  expect_null(described(1:3)$truncated)

  long <- described(1:1e6 + 0)
  expect_identical(long$type, "dbl [1000000]")
  expect_true(long$truncated)

  expect_identical(described(pi)$value, "3.1416")
  expect_identical(described(pi)$type, "dbl")
  expect_identical(described("a\"b")$value, "\"a\\\"b\"")
  expect_identical(described(NA_character_)$value, "NA")
  expect_identical(described(character())$type, "chr [0]")
  expect_identical(described(NULL)$kind, "null")
  expect_identical(described(factor(c("u", "v")))$value, "u v")
  expect_identical(described(as.Date("2026-12-29"))$value, "2026-12-29")
  expect_identical(
    described(as.POSIXlt("2026-12-29", tz = "UTC"))$value,
    "2026-12-29"
  )
})

test_that("each kind is what frontends expect", {
  kind <- function(x) described(x)$kind
  expect_identical(kind(TRUE), "boolean")
  expect_identical(kind(1L), "number")
  expect_identical(kind("a"), "string")
  expect_identical(kind(raw(1)), "bytes")
  expect_identical(kind(list(1)), "list")
  expect_identical(kind(mtcars), "table")
  expect_identical(kind(matrix(1:4, 2)), "table")
  expect_identical(kind(sum), "function")
  expect_identical(kind(new.env()), "environment")
  expect_identical(kind(quote(a + b)), "code")
  expect_identical(kind(y ~ x), "code")
  expect_identical(kind(structure(list(1), class = "a")), "object")
})

test_that("text is valid, on one line and bounded", {
  expect_identical(described("\xff")$value, "\"<ff>\"")
  long <- described(strrep("x", 1e5))
  expect_identical(nchar(long$value), 100L)
  expect_true(long$truncated)
  f <- function(
    x,
    y = {
      1
    }
  ) {
    NULL
  }
  expect_identical(described(f)$value, "function(x, y = { 1 })")
  expect_identical(described(sum)$value, "function(..., na.rm = FALSE)")
})

test_that("lists and data frames hold their elements", {
  x <- list(a = 1, "b", c = 1:3, d = quote(u + v))
  expect_identical(described(x)$value, "a = 1, \"b\", c = int [3], d = u + v")
  expect_identical(
    held(x),
    c("a dbl 1", "[[2]] chr \"b\"", "c int [3] 1 2 3", "d call u + v")
  )
  df <- data.frame(x = 1:2, y = c("a", "b"))
  expect_identical(described(df)$type, "data.frame [2 \u00d7 2]")
  expect_identical(described(df)$value, "x, y")
  expect_identical(held(df), c("x int [2] 1 2", "y chr [2] \"a\" \"b\""))
})

test_that("vectors hold their elements, and matrices their columns", {
  expect_false(described(1)$has_children)
  expect_identical(held(1), character())
  expect_identical(held(c(a = 1, 2)), c("a dbl 1", "[2] dbl 2"))
  expect_identical(
    held(factor(c("u", "v"))),
    c("[1] factor u", "[2] factor v")
  )
  m <- matrix(1:4, 2, dimnames = list(NULL, c("a", "")))
  expect_identical(held(m), c("a int [2] 1 2", "[, 2] int [2] 3 4"))
  expect_identical(resolve_path(m, "2"), list(3:4))
  expect_null(resolve_path(m, "3"))
})

test_that("a class's own methods aren't trusted", {
  registerS3method("length", "jv_bad", function(x) stop("length"))
  registerS3method("[[", "jv_bad", function(x, i) stop("[["))
  registerS3method("names", "jv_bad", function(x) stop("names"))
  registerS3method("format", "jv_bad", function(x, ...) stop("format"))
  x <- structure(list(a = 1), class = "jv_bad")
  expect_identical(described(x)$type, "jv_bad")
  expect_identical(held(x), "a dbl 1")
  y <- structure(1:3, class = "jv_bad")
  expect_identical(described(y)$kind, "other")
  expect_identical(described(y)$type, "jv_bad")
})

test_that("S4, S7, R6 and reference class objects hold their fields", {
  env <- environment()
  methods::setClass("JvS4", slots = c(k = "numeric"), where = env)
  s4 <- methods::new("JvS4", k = 1)
  expect_identical(described(s4)$kind, "object")
  expect_identical(held(s4), "k dbl 1")
  expect_identical(resolve_path(s4, "k"), list(1))

  JvRef <- methods::setRefClass("JvRef", fields = "u", where = env)
  expect_identical(held(JvRef$new(u = 1)), "u dbl 1")

  skip_if_not_installed("R6")
  r6 <- R6::R6Class(
    "JvR6",
    public = list(u = 1),
    active = list(w = function() stop("evaluated")),
    cloneable = FALSE
  )$new()
  expect_identical(described(r6)$type, "JvR6")
  expect_identical(
    held(r6),
    c("u dbl 1", "w active binding function () stop(\"evaluated\")")
  )
  expect_identical(described(r6)$value, "u, w")

  skip_if_not_installed("S7")
  JvS7 <- S7::new_class(
    "JvS7",
    package = NULL,
    properties = list(
      a = S7::class_numeric,
      computed = S7::new_property(getter = function(self) stop("evaluated"))
    )
  )
  expect_identical(held(JvS7(a = 1)), "a dbl 1")
})

test_that("only the elements asked for are described", {
  out <- describe_children(as.list(1:1000), start = 10, count = 2)
  expect_identical(out$total, 1000L)
  expect_identical(vapply(out$variables, `[[`, "", "key"), c("11", "12"))
  expect_length(describe_children(1:3, start = 5)$variables, 0L)
})

test_that("keys of large vectors aren't in scientific notation", {
  out <- describe_children(1:2e5, start = 99999, count = 1)
  expect_identical(out$variables[[1]]$key, "100000")
})

test_that("sizes are object.size()'s, or a minimum when they take long", {
  expect_identical(described(mtcars)$size, as.numeric(object.size(mtcars)))
  strings <- described(as.character(1:2e5))
  expect_true(strings$size_is_minimum)
  expect_gte(strings$size, 8 * 2e5)
  expect_true(size_of(list(1), deadline = -Inf)$minimum)
  expect_null(described(new.env())$size)
})

test_that("methods and private fields of R6 objects are apart", {
  skip_if_not_installed("R6")
  x <- R6::R6Class(
    "JvR6",
    public = list(b = 1, callback = NULL, run = function() 1),
    private = list(.secret = 2, go = function() 3, late = NULL)
  )$new()
  x$callback <- function(z) z
  expect_identical(
    held(x),
    c(
      "b dbl 1",
      "callback function function(z)",
      "methods methods [2] clone, run",
      "private private [3] .secret, late, go"
    )
  )
  expect_identical(described(x)$value, "b, callback")
  private <- resolve_path(x, "<private>")[[1L]]
  expect_identical(
    held(private),
    c(".secret dbl 2", "late NULL NULL", "go function function()")
  )
  expect_identical(resolve_path(x, c("<private>", ".secret")), list(2))
  expect_null(resolve_path(x, c("<private>", "nothing")))
  methods <- resolve_path(x, "<methods>")[[1L]]
  expect_identical(
    held(methods),
    c("clone function function(deep = FALSE)", "run function function()")
  )
  # Not an R6 object, whatever its class says.
  env <- structure(new.env(), class = "R6")
  delayedAssign(".__enclos_env__", stop("evaluated"), assign.env = env)
  expect_identical(held(env), character())
})

test_that("typed fields of reference classes have their value", {
  env <- environment()
  JvTyped <- methods::setRefClass(
    "JvTyped",
    fields = list(
      u = "numeric",
      v = "list",
      computed = function(value) stop("evaluated")
    ),
    methods = list(hey = function() u),
    where = env
  )
  x <- JvTyped$new(u = 1, v = list(2, 3))
  x$hey
  out <- held(x)
  expect_identical(out[2:3], c("u dbl 1", "v list [2] 2, 3"))
  expect_match(out[[1]], "^computed active binding")
  expect_match(out[[4]], "^methods methods .*hey")
  expect_identical(resolve_path(x, c("v", "2")), list(3))
  expect_null(resolve_path(x, "computed"))
})

test_that("S7 objects over a base type have properties and elements", {
  skip_if_not_installed("S7")
  extend <- function(parent) {
    S7::new_class(
      "JvData",
      parent = parent,
      package = NULL,
      properties = list(
        unit = S7::class_character,
        computed = S7::new_property(getter = function(self) stop("evaluated"))
      )
    )
  }
  x <- extend(S7::class_double)(c(a = 1, b = 2), unit = "m")
  expect_identical(described(x)$kind, "object")
  expect_identical(described(x)$value, "1 2")
  expect_identical(held(x), c("@unit chr \"m\"", "a dbl 1", "b dbl 2"))
  expect_identical(resolve_path(x, "@unit"), list("m"))
  expect_identical(resolve_path(x, "2"), list(2))
  expect_null(resolve_path(x, "3"))
  expect_null(resolve_path(x, "@computed"))

  x <- extend(S7::class_list)(list(1:3), unit = "m")
  expect_identical(held(x), c("@unit chr \"m\"", "[[1]] int [3] 1 2 3"))
  x <- extend(S7::class_function)(function(x) x, unit = "m")
  expect_identical(described(x)$value, "function(x)")
  expect_identical(held(x), "@unit chr \"m\"")
})

test_that("strings that R makes when asked aren't all made", {
  # as.character() of numbers is deferred, and keeps the strings that are
  # read: about 70 bytes each.
  env <- new.env()
  env$x <- as.character(1:1e5 + 0L)
  used <- function() sum(gc()[, 1L] * c(56, 8))
  before <- used()
  out <- describe_children(env)$variables[[1L]]
  describe_children(env$x)
  expect_lt(used() - before, 2e6)
  expect_true(out$size_is_minimum)
})

test_that("what a package hasn't loaded yet isn't loaded", {
  env <- new.env()
  code <- quote(lazyLoadDBfetch(key, datafile, compressed, envhook))
  eval(bquote(delayedAssign("f", .(code), assign.env = env)))
  out <- describe_children(env)$variables[[1L]]
  expect_identical(out$kind, "promise")
  expect_identical(out$type, "not loaded yet")
  expect_identical(out$value, "")
  expect_true(rlang::env_binding_are_lazy(env, "f"))
})

test_that("tables that are queries aren't run", {
  # As duckplyr's, whose row names and columns run the query when they are read.
  lazy <- structure(
    list(a = 1:3, b = 4:6),
    class = c("duckplyr_df", "data.frame"),
    row.names = 1:3
  )
  out <- described(lazy)
  expect_identical(out$kind, "table")
  expect_identical(out$type, "duckplyr_df [? \u00d7 2]")
  expect_identical(out$value, "a, b")
  expect_null(out$size)
  expect_identical(held(lazy), c("a not computed yet", "b not computed yet"))
  expect_null(resolve_path(lazy, "1"))
  expect_true(described(list(1, lazy))$size_is_minimum)

  skip_if_not_installed("duckplyr")
  query <- duckplyr::duckdb_tibble(a = 1:3, .prudence = "lavish")
  query <- dplyr::filter(query, a > 1)
  has_run <- function() {
    rel <- getNamespace("duckdb")$rel_from_altrep_df
    is.null(tryCatch(
      rel(query, allow_materialized = FALSE),
      error = function(cnd) NULL
    ))
  }
  described(query)
  held(query)
  held(list(query))
  described(list(query))
  expect_false(has_run())
  nrow(query)
  expect_true(has_run())
})
