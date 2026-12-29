watch <- function(id = "page", path = '["global"]') {
  receive(sprintf(
    '{"method": "list", "request": "r", "watch": "%s",
      "nodes": [{"path": %s}]}',
    id,
    path
  ))
}

# What R does after a top-level expression, whatever it took before.
expression_ends <- function(budget = updates_burst) {
  updates$budget <- budget
  updates$checked <- elapsed()
  expect_true(updates_on_task(quote(x), NULL, TRUE, TRUE))
}

methods_sent <- function(kernel) {
  unlist(lapply(sent(kernel), `[[`, "method"))
}

test_that("frontends get updates only if they ask for them", {
  kernel <- local_frontend()
  receive('{"method": "list", "request": "r", "nodes": [{"path": ["global"]}]}')
  expect_false(updates_callback %in% getTaskCallbackNames())

  watch()
  expect_true(updates_callback %in% getTaskCallbackNames())
  receive('{"method": "unwatch", "watch": "other"}')
  expect_true(updates_callback %in% getTaskCallbackNames())
  receive('{"method": "unwatch", "watch": "page"}')
  expect_false(updates_callback %in% getTaskCallbackNames())
})

test_that("R sends what changed after an expression", {
  kernel <- local_frontend()
  local_global("jv_test", list(1))
  watch(path = '["global", "jv_test"]')
  expression_ends()
  expect_identical(methods_sent(kernel), "list-result")

  assign("jv_test", list(1, 2), envir = globalenv())
  expression_ends()
  expression_ends()
  expect_identical(methods_sent(kernel), c("list-result", "update"))
  update <- sent(kernel)[[3]]
  expect_identical(update$watch, "page")
  expect_identical(update$nodes[[1]]$path, list("global", "jv_test"))
  expect_identical(update$nodes[[1]]$total, 2L)
})

test_that("updates wait when they take too long", {
  kernel <- local_frontend()
  local_global("jv_test", 1)
  watch()
  assign("jv_test", 2, envir = globalenv())
  expression_ends(budget = -1)
  expect_identical(methods_sent(kernel), "list-result")
  # Time passes.
  updates$checked <- elapsed() - 60
  updates_on_task()
  expect_identical(methods_sent(kernel), c("list-result", "update"))
  expect_lte(updates$budget, updates_burst)
})

test_that("each page gets its own updates, and the latest are kept", {
  kernel <- local_frontend()
  local_global("jv_test", 1)
  for (id in c("a", "b", "c", "d", "a", "e")) {
    watch(id)
  }
  expect_named(updates$views, c("c", "d", "a", "e"))

  # Another page connects: they all ask again.
  announce_variables(kernel)
  expect_length(updates$views, 0L)
  expect_false(updates_callback %in% getTaskCallbackNames())
})

test_that("updates leave no reference to variables", {
  kernel <- local_frontend()
  local_global("jv_test", c(1, 2, 3))
  watch()
  evalq(jv_test[1] <- 5, globalenv())
  address <- function() rlang::obj_address(globalenv()$jv_test)
  before <- address()
  expression_ends()
  evalq(jv_test[1] <- 6, globalenv())
  expect_identical(address(), before)
})
