#' The variables of an environment
#'
#' Lists the variables of an environment, with their type, their size and a
#' summary of their value: what the Variables panel of JupyterLab shows, with
#' the [jupyterlab-r-variables](https://github.com/r-jupyter/jupyterlab-r-variables)
#' extension.
#'
#' Listing variables never evaluates them: promises, such as the arguments of
#' a function that it hasn't used yet, and active bindings are listed as such,
#' with their code as value. R doesn't give the code of promises of the global
#' environment.
#'
#' Called in a function, or at the prompt of [browser()], it lists the
#' variables of that function's frame.
#'
#' @param env An environment. By default, the one `variables()` is called
#'   from: the global environment in a notebook cell.
#' @param hidden Whether to list the variables whose name starts with a dot.
#' @return A data frame with a row for each variable, sorted by name, and
#'   columns:
#'   - `name`;
#'   - `type`, such as `"int [10]"` or `"data.frame [32 × 11]"`;
#'   - `value`, a summary of at most 100 characters;
#'   - `size`, in bytes, as [utils::object.size()] gives it. It is a lower
#'     bound for large lists and character vectors, which take long to
#'     measure, and `NA` for what has no size of its own, such as
#'     environments.
#' @examples
#' x <- 1:10
#' cars <- head(mtcars)
#' delayedAssign("later", stop("not evaluated"))
#' variables()
#'
#' f <- function(a, b = 2) {
#'   variables()
#' }
#' f(stop("not evaluated either"))
#' @export
variables <- function(env = parent.frame(), hidden = FALSE) {
  if (!is.environment(env)) {
    stop("`env` must be an environment.", call. = FALSE)
  }
  if (!isTRUE(hidden) && !isFALSE(hidden)) {
    stop("`hidden` must be TRUE or FALSE.", call. = FALSE)
  }
  described <- describe_children(env, count = Inf, hidden = hidden)$variables
  data.frame(
    name = vapply(described, `[[`, "", "name"),
    type = vapply(described, `[[`, "", "type"),
    value = vapply(described, `[[`, "", "value"),
    size = vapply(described, function(x) x$size %||% NA_real_, 0)
  )
}
