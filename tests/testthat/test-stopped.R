# R stops at a browser prompt, with the frames of the caller of this function
# and of `more` calls around it, as the kernel gives them.
stop_here <- function(kernel, more = 0L) {
  n <- sys.nframe() - 1L
  calls <- lapply(seq(n, n - more), function(i) {
    list(call = sys.call(i), env = sys.frame(i))
  })
  kernel$browser_prompt(calls)
}

scope_names <- function(kernel) {
  scopes <- Filter(function(x) identical(x$method, "scopes"), sent(kernel))
  lapply(scopes, function(x) vapply(not_attached(x$scopes), `[[`, "", "name"))
}

test_that("a stop sends the frames, and each step what changed", {
  kernel <- local_frontend()
  watch()
  inner <- function(x, unused) {
    y <- 1
    stop_here(kernel, more = 1L)
    y <- 2
    stop_here(kernel, more = 1L)
  }
  outer <- function(a) inner(a, stop("evaluated"))
  outer(5)
  kernel$browser_prompt(NULL)

  expect_identical(
    scope_names(kernel),
    list(c("inner()", "outer()", "Global environment"), "Global environment")
  )
  expect_identical(
    frames_seen(kernel)[1:2],
    c(
      'inner() unused=stop("evaluated") x=a y=1',
      'inner() unused=stop("evaluated") x=a y=2'
    )
  )
  # The frame that called it is in the same update.
  update <- Filter(function(x) identical(x$method, "update"), sent(kernel))[[1]]
  expect_identical(update$nodes[[2]]$variables[[1]]$value, "5")
  expect_length(frames$stopped, 0L)
})

test_that("a frame keeps its id while R steps, and it isn't used again", {
  kernel <- local_frontend()
  watch()
  f <- function() {
    stop_here(kernel)
    first <- names(frames$stopped)
    stop_here(kernel)
    c(first, names(frames$stopped))
  }
  one <- f()
  kernel$browser_prompt(NULL)
  two <- f()
  expect_identical(one[[1]], one[[2]])
  expect_false(one[[1]] == two[[1]])
})

test_that("an environment has one scope, and the global one its own", {
  kernel <- local_frontend()
  watch()
  env <- new.env()
  kernel$browser_prompt(list(
    list(call = quote(eval(quote(browser()), env)), env = env),
    list(call = quote(local(browser())), env = env),
    list(call = quote(eval(quote(f()))), env = globalenv())
  ))
  expect_identical(
    scope_names(kernel)[[1]],
    c("eval()", "Global environment")
  )
})

test_that("browser() at top level changes nothing", {
  kernel <- local_frontend()
  watch()
  before <- length(sent(kernel))
  kernel$browser_prompt(list())
  kernel$browser_prompt(NULL)
  expect_length(sent(kernel), before)
})

test_that("nothing is sent when nobody watches", {
  kernel <- local_frontend()
  before <- length(sent(kernel))
  f <- function() stop_here(kernel)
  f()
  expect_length(sent(kernel), before)
  kernel$browser_prompt(NULL)
})

test_that("a stop is always sent, whatever the updates took", {
  kernel <- local_frontend()
  watch()
  frames$budget <- -1e6
  withr::defer(frames$budget <- frames_burst)
  f <- function() stop_here(kernel)
  f()
  expect_length(scope_names(kernel), 1L)
  kernel$browser_prompt(NULL)
})

test_that("frames are named after the function", {
  expect_identical(call_name(quote(f(x, 1))), "f()")
  expect_identical(call_name(quote(pkg::f(x))), "pkg::f()")
  expect_identical(call_name(quote(obj$method(x))), "obj$method()")
  expect_identical(call_name(quote((function(x) x)(1))), "<anonymous>()")
  expect_identical(call_name(as.call(list(function(x) x, 1))), "<anonymous>()")
  expect_identical(call_name(NULL), "<anonymous>()")
})
