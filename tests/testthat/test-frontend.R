test_that("the comm opens only for frontends that speak the protocol", {
  kernel <- local_frontend(announce = FALSE)
  expect_length(kernel$comms("r-jupyter.variables"), 0L)
  announce_variables(kernel, protocols = 2L)
  expect_length(kernel$comms("r-jupyter.variables"), 0L)

  announce_variables(kernel)
  expect_length(kernel$comms("r-jupyter.variables"), 1L)

  # Another page: a new comm, and the previous one closes.
  announce_variables(kernel)
  comms <- kernel$comms("r-jupyter.variables")
  expect_length(comms, 2L)
  expect_true(comms[[1]]$closed)
})

test_that("the comm opens with the scopes", {
  kernel <- local_frontend()
  open <- sent(kernel)[[1]]
  expect_identical(open$version, 1L)
  expect_type(open$session, "character")
  expect_identical(
    open$scopes[1L],
    list(list(id = "global", name = "Global environment", kind = "global"))
  )
})

test_that("R answers requests on the comm", {
  kernel <- local_frontend()
  local_global("jv_test", 1)
  frontend_on_message(list(
    content = list(
      data = jsonlite::fromJSON(
        '{"method": "list", "request": "r1", "nodes": [{"path": ["global"]}]}'
      )
    )
  ))
  out <- sent(kernel)[[2]]
  expect_identical(out$method, "list-result")
  expect_identical(out$request, "r1")
  expect_identical(out$status, "ok")
  names <- vapply(out$nodes[[1]]$variables, `[[`, "", "name")
  expect_true("jv_test" %in% names)
})

test_that("requests R can't read get an error, others nothing", {
  kernel <- local_frontend()
  message <- function(data) list(content = list(data = data))
  frontend_on_message(message(list(method = "list", request = "r1", nodes = 1)))
  out <- sent(kernel)[[2]]
  expect_identical(out$status, "error")
  expect_match(out$message, "nodes")
  frontend_on_message(message(list(method = "later")))
  expect_length(sent(kernel), 2L)
})

test_that("paths are read whatever jsonlite makes of them", {
  local_global("jv_test", list(a = list(b = 1:3)))
  status <- function(json) {
    vapply(answer(json)$nodes, `[[`, "", "status")
  }
  # The same length: a matrix.
  expect_identical(
    status(
      '{"nodes": [{"path": ["global", "jv_test"]},
                  {"path": ["global", "nothing"]}]}'
    ),
    c("ok", "gone")
  )
  # Several lengths: a list.
  out <- answer(
    '{"nodes": [{"path": ["global", "jv_test"], "count": 1},
                {"path": ["global", "jv_test", "1", "1"], "start": 1},
                {"path": ["nowhere"]}, {"path": ["global", "jv_test", "x"]}]}'
  )$nodes
  expect_identical(
    vapply(out, `[[`, "", "status"),
    c("ok", "ok", "gone", "gone")
  )
  expect_identical(out[[1]]$path, list("global", "jv_test"))
  expect_identical(out[[2]]$total, 3L)
  expect_identical(
    vapply(out[[2]]$variables, `[[`, "", "name"),
    c("[2]", "[3]")
  )
  expect_identical(answer('{"nodes": []}')$nodes, list())
})

test_that("answers are JSON", {
  local_global("jv_test", list(1, "\xff", NA, NULL, Inf))
  json <- jsonlite::toJSON(
    answer('{"nodes": [{"path": ["global", "jv_test"]}]}'),
    auto_unbox = TRUE,
    null = "null"
  )
  expect_true(jsonlite::validate(json))
})

test_that("the search path is browsed too", {
  kernel <- local_frontend()
  scopes <- sent(kernel)[[1]]$scopes
  ids <- vapply(scopes, `[[`, "", "id")
  kinds <- vapply(scopes, `[[`, "", "kind")
  expect_identical(kinds[[match("package:stats", ids)]], "package")
  expect_identical(kinds[[match("package:base", ids)]], "package")

  local_attach <- function(what, .local_envir = parent.frame()) {
    attach(what, name = "jv_data", warn.conflicts = FALSE)
    withr::defer(detach("jv_data"), envir = .local_envir)
  }
  local_attach(list(u = 1))
  local_attach(list(u = 2))
  out <- answer(
    '{"nodes": [{"path": ["jv_data"]}, {"path": ["jv_data.1"]}]}'
  )$nodes
  value <- function(node) node$variables[[1]]$value
  expect_identical(vapply(out, value, ""), c("2", "1"))

  # Frontends hear of what is attached.
  watch()
  scopes <- Filter(function(x) identical(x$method, "scopes"), sent(kernel))
  names <- vapply(scopes[[1]]$scopes, `[[`, "", "name")
  expect_identical(sum(names == "jv_data"), 2L)
})
