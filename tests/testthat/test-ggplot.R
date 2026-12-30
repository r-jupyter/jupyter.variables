test_that("plots show their mapping and layers", {
  skip_if_not_installed("ggplot2", "4.0.0")
  aes <- ggplot2::aes
  value <- function(x) described(x)$value
  p <- ggplot2::ggplot(mtcars, aes(wt, mpg)) +
    ggplot2::geom_point(aes(colour = factor(cyl)), size = 3) +
    ggplot2::geom_smooth(method = "lm")
  expect_identical(
    value(p),
    "aes(x = wt, y = mpg) + geom_point + geom_smooth"
  )
  expect_identical(
    value(p + ggplot2::facet_wrap(~am)),
    "aes(x = wt, y = mpg) + geom_point + geom_smooth + facet_wrap"
  )
  expect_identical(value(ggplot2::ggplot()), "ggplot()")

  layers <- resolve_path(p, "layers")[[1L]]
  values <- vapply(describe_children(layers)$variables, `[[`, "", "value")
  expect_match(values[[1]], "geom_point(aes(colour", fixed = TRUE)
  expect_match(values[[2]], "geom_smooth(method = \"lm\")", fixed = TRUE)
  expect_identical(
    resolve_path(p, c("layers", "1", "aes_params", "1")),
    list(3)
  )
  names <- vapply(describe_children(layers[[1]])$variables, `[[`, "", "name")
  expect_identical(names[[length(names)]], "methods")
  expect_false("super" %in% names)
})

test_that("what only looks like a plot is described anyway", {
  plot <- structure(list(), class = "ggplot2::ggplot")
  expect_identical(described(plot)$type, "ggplot2::ggplot")
  layer <- structure(new.env(), class = "LayerInstance")
  delayedAssign("constructor", stop("evaluated"), assign.env = layer)
  expect_identical(described(layer)$value, "constructor")
})
