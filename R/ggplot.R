# What plots of ggplot2 and their layers say of themselves: code that looks like
# what made them. They are read as they are stored, without ggplot2's functions.

# The code of a plot or a layer, or NULL for anything else, or for one that
# isn't stored as expected.
ggplot_code <- function(x) {
  if (inherits(x, "LayerInstance") && is.environment(x)) {
    code <- ordinary_value(x, "constructor")
    if (is.call(code)) code_text(code)
  } else if (inherits(x, "ggplot2::ggplot")) {
    plot_code(x)
  }
}

# As aes(x = wt, y = mpg) + geom_point + facet_wrap.
plot_code <- function(x) {
  layers <- attr(x, "layers", TRUE)
  if (typeof(layers) != "list") {
    return(NULL)
  }
  n <- raw_length(layers)
  shown <- vapply(
    seq_len(min(n, max_elements)),
    function(i) layer_name(.subset2(layers, i)),
    ""
  )
  parts <- c(mapping_code(attr(x, "mapping", TRUE)), shown)
  facet <- class(attr(x, "facet", TRUE))[[1L]]
  if (startsWith(facet, "Facet") && facet != "FacetNull") {
    parts <- c(parts, tolower(sub("^Facet", "facet_", facet)))
  }
  text(paste(parts, collapse = " + "), n > max_elements)
}

mapping_code <- function(mapping) {
  if (typeof(mapping) != "list" || !raw_length(mapping)) {
    return("ggplot()")
  }
  names <- names(mapping)
  parts <- vapply(
    seq_along(names),
    function(i) {
      value <- .subset2(mapping, i)
      if (rlang::is_quosure(value)) {
        value <- rlang::quo_get_expr(value)
      }
      paste(names[[i]], "=", code_text(value)$text)
    },
    ""
  )
  sprintf("aes(%s)", paste(parts, collapse = ", "))
}

# The function that made a layer, such as geom_point.
layer_name <- function(layer) {
  code <- if (is.environment(layer)) ordinary_value(layer, "constructor")
  if (!is.call(code)) {
    return("layer")
  }
  fun <- code[[1L]]
  if (is.call(fun) && length(fun) == 3L) {
    # ggplot2::geom_point
    fun <- fun[[3L]]
  }
  if (is.name(fun)) as.character(fun) else "layer"
}
