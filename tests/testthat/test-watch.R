# A function of the global environment, watched while the test runs.
local_watched <- function(fun, ..., .local_envir = parent.frame()) {
  environment(fun) <- globalenv()
  assign("jv_fun", fun, envir = globalenv())
  withr::defer(rm("jv_fun", envir = globalenv()), envir = .local_envir)
  suppressMessages(watch_function("jv_fun", ...))
  frames$budget <- frames_burst
}

# The scopes, and the variables of the first one, in each update.
frames_seen <- function(kernel) {
  out <- character()
  scope <- "global"
  for (data in sent(kernel)) {
    if (identical(data$method, "scopes")) {
      scope <- data$scopes[[1L]]$name
    } else if (identical(data$method, "update")) {
      variables <- data$nodes[[1L]]$variables
      out <- c(
        out,
        paste(
          c(
            scope,
            vapply(variables, function(v) paste0(v$name, "=", v$value), "")
          ),
          collapse = " "
        )
      )
    }
  }
  out
}

test_that("statements() finds what runs in the frame", {
  code <- quote({
    a
    for (i in x) {
      b
    }
    if (c) {
      d
    } else {
      e
    }
    quote({
      f
    })
    g <- function() {
      h
    }
    tryCatch(
      {
        i
      },
      error = identity
    )
  })
  found <- vapply(
    statements(code),
    function(at) deparse1(code[[at]], collapse = ""),
    ""
  )
  expect_true(all(c("a", "b", "d", "e", "i") %in% found))
  expect_false(any(c("f", "h") %in% found))
  expect_length(statements(quote(x + 1)), 0L)
})

test_that("the panel follows the frame of a watched function", {
  kernel <- local_frontend()
  local_watched(function(n, unused) {
    total <- 0
    for (i in 1:n) {
      total <- total + i
    }
    total
  })
  watch()
  expect_identical(jv_fun(2L, stop("evaluated")), 3)
  seen <- frames_seen(kernel)
  expect_identical(seen[[1]], 'jv_fun() n=2 unused=stop("evaluated")')
  expect_match(seen, "i=2 n=2 total=1 ", all = FALSE)
  expect_match(seen, "i=2 n=2 total=3 ", all = FALSE)
  # Then the global environment again.
  scopes <- Filter(function(x) identical(x$method, "scopes"), sent(kernel))
  expect_length(scopes, 2L)
  expect_identical(scopes[[1]]$scopes[[1]]$kind, "frame")
  expect_identical(scopes[[2]]$scopes[[1]]$id, "global")
  expect_length(frames$running, 0L)
})

test_that("each call has its scope, and errors end it", {
  kernel <- local_frontend()
  local_watched(function(n) {
    if (n == 0) {
      stop("bottom")
    }
    jv_fun(n - 1)
  })
  watch()
  expect_error(jv_fun(2), "bottom")
  ids <- lapply(sent(kernel), function(x) {
    if (identical(x$method, "scopes")) vapply(x$scopes, `[[`, "", "id")
  })
  expect_identical(max(lengths(ids)), 4L)
  expect_identical(ids[[length(ids) - 1L]], "global")
  expect_length(frames$running, 0L)
})

test_that("frames that didn't say they were done are forgotten", {
  kernel <- local_frontend()
  local_watched(function() {
    on.exit(NULL)
    1
  })
  watch()
  jv_fun()
  expect_length(frames$running, 1L)
  watch()
  expect_length(frames$running, 0L)
  expect_identical(
    utils::tail(methods_sent(kernel), 2L),
    c("scopes", "list-result")
  )
})

test_that("a watched function works without a panel", {
  local_watched(function(x) {
    x * 2
  })
  expect_identical(jv_fun(2), 4)
  expect_length(frames$running, 0L)
})

test_that("functions are the same once unwatched", {
  fun <- function(x) x + 1
  watch_function(fun)
  watch_function(fun, delay = 0.1)
  expect_s4_class(fun, "traceable")
  expect_identical(fun(1), 2)
  unwatch_function(fun)
  expect_false(isS4(fun))
  expect_identical(fun, function(x) x + 1, ignore_srcref = TRUE)
})

test_that("functions of packages can be watched", {
  kernel <- local_frontend()
  watch()
  watch_function(tools::toTitleCase)
  withr::defer(unwatch_function(tools::toTitleCase))
  frames$budget <- frames_burst
  expect_identical(tools::toTitleCase("green words"), "Green Words")
  expect_match(frames_seen(kernel), "^toTitleCase\\(\\)", all = FALSE)
})

test_that("only functions with a name can be watched", {
  expect_error(watch_function(function(x) x), "name of a function")
  expect_error(watch_function(jv_nothing), "no function `jv_nothing`")
  expect_error(watch_function(sum), "Primitive")
  expect_error(watch_function(mean, delay = -1), "delay")
})

test_that("S3 methods can be watched, and generics", {
  kernel <- local_frontend()
  local_global("jv_area", function(shape) UseMethod("jv_area"))
  local_global("jv_area.square", function(shape) {
    side <- shape$side
    side^2
  })
  local_global("jv_area.big", function(shape) {
    NextMethod()
  })
  watch()
  frames$budget <- frames_burst
  evalq(jupyter.variables::watch_function(jv_area.square), globalenv())
  shape <- structure(list(side = 2), class = c("big", "square"))
  expect_identical(jv_area(shape), 4)
  expect_match(frames_seen(kernel), "^jv_area.square\\(\\)", all = FALSE)
})

test_that("registered S3 methods are watched, then not", {
  kernel <- local_frontend()
  model <- stats::lm(mpg ~ wt, mtcars)
  table <- get(".__S3MethodsTable__.", envir = baseenv())
  watch()
  # R looks it up in the table of print()'s namespace. It may have before.
  utils::capture.output(print(model))
  for (i in 1:2) {
    watch_function(stats:::print.lm)
    expect_true(isS4(table$print.lm))
    before <- length(frames_seen(kernel))
    frames$budget <- frames_burst
    utils::capture.output(print(model))
    expect_gt(length(frames_seen(kernel)), before)

    unwatch_function(stats:::print.lm)
    expect_false(isS4(table$print.lm))
    before <- length(frames_seen(kernel))
    utils::capture.output(print(model))
    expect_length(frames_seen(kernel), before)
  }
})
