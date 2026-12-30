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
  parts <- c(mapping_code(attr(x, "mapping", TRUE)), shown, facet_name(x))
  text(paste(parts, collapse = " + "), n > max_elements)
}

facet_name <- function(x) {
  facet <- class(attr(x, "facet", TRUE))[[1L]]
  if (startsWith(facet, "Facet") && facet != "FacetNull") {
    tolower(sub("^Facet", "facet_", facet))
  }
}

# The code of a plot, with a line for each layer and its arguments, or that of
# a layer. NULL as for ggplot_code().
ggplot_lines <- function(x) {
  if (inherits(x, "LayerInstance") && is.environment(x)) {
    return(layer_lines(x))
  }
  layers <- if (inherits(x, "ggplot2::ggplot")) attr(x, "layers", TRUE)
  if (typeof(layers) != "list") {
    return(NULL)
  }
  parts <- list(mapping_code(attr(x, "mapping", TRUE)))
  for (i in seq_len(min(raw_length(layers), preview_lines))) {
    layer <- .subset2(layers, i)
    lines <- layer_lines(layer)
    parts <- c(parts, list(if (is.null(lines)) layer_name(layer) else lines))
  }
  parts <- c(parts, as.list(facet_name(x)))
  last <- length(parts)
  unlist(lapply(seq_along(parts), function(i) {
    lines <- parts[[i]]
    if (i < last) {
      lines[[length(lines)]] <- paste(lines[[length(lines)]], "+")
    }
    if (i > 1L) paste0("  ", lines) else lines
  }))
}

layer_lines <- function(layer) {
  code <- if (is.environment(layer)) ordinary_value(layer, "constructor")
  if (is.call(code)) deparse(code, nlines = max_lines)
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
