# Describes values: what the protocol sends of a variable, or of what a value
# holds (PROTOCOL.md of jupyterlab-r-variables, "Variables").
#
# The rules:
# - promises and active bindings are never evaluated;
# - the cost is bounded: only the first elements are formatted, and sizes stop
#   being exact when they take long;
# - looking has no effect on the session. Values are read with .subset2(),
#   which doesn't dispatch, and no reference to a variable is left behind,
#   which would make R copy it the next time the user modifies it.
#   rlang::env_get() leaves one. What a frontend expanded can be copied once;
# - methods of the user's classes are only called to format() the first
#   elements of a vector with a class, such as a date, and may fail.

max_text <- 100L
max_elements <- 20L
max_lines <- 10L

# What x holds, from `start` (0 is the first), at most `count` of them:
# a list with `total`, `start` and `variables`.
describe_children <- function(x, start = 0, count = 200, hidden = FALSE) {
  items <- children(x, hidden)
  total <- items$total
  start <- min(max(start, 0), total)
  n <- min(count, total - start)
  deadline <- proc.time()[["elapsed"]] + 0.25
  list(
    total = total,
    start = start,
    variables = lapply(start + seq_len(n), function(i) {
      out <- c(
        list(key = items$key(i), name = clean_text(items$name(i))),
        items$describe(i, deadline)
      )
      out[!vapply(out, is.null, NA)]
    })
  )
}

# The value at the end of a path of keys, in a list, or NULL when there is
# nothing there anymore, or it isn't evaluated.
resolve_path <- function(x, path) {
  for (key in path) {
    found <- child_at(x, key)
    if (is.null(found)) {
      return(NULL)
    }
    x <- found[[1L]]
  }
  list(x)
}

# How x holds other values, "none" when it doesn't.
container <- function(x) {
  if (is.function(x)) {
    "none"
  } else if (is.environment(x)) {
    "environment"
  } else if (isS4(x)) {
    "S4"
  } else if (inherits(x, "S7_object") && typeof(x) == "object") {
    "S7"
  } else if (typeof(x) %in% c("list", "expression")) {
    "list"
  } else if (typeof(x) %in% atomic_types) {
    if (is_matrix(x)) "matrix" else "atomic"
  } else {
    "none"
  }
}

atomic_types <- c(
  "logical",
  "integer",
  "double",
  "complex",
  "character",
  "raw"
)

# What a value holds: how many, and by position their key, which finds them
# again, their name and their description.
children <- function(x, hidden = FALSE) {
  switch(
    container(x),
    environment = children_environment(x, hidden),
    S4 = {
      slots <- methods::slotNames(x)
      children_named(slots, function(name) methods::slot(x, name))
    },
    S7 = children_named(s7_names(x), function(name) attr(x, name, TRUE)),
    list = {
      n <- raw_length(x)
      names <- attr(x, "names", TRUE)
      children_indexed(n, names, "[[%d]]", function(i) .subset2(x, i))
    },
    matrix = {
      dim <- attr(x, "dim", TRUE)
      names <- attr(x, "dimnames", TRUE)[[2L]]
      list(
        total = dim[[2L]],
        key = function(i) index_key(i),
        name = function(i) element_name(names, i, "[, %d]"),
        # Only the head of each column is taken out of the matrix.
        describe = function(i, deadline) {
          head <- column_head(x, i, min(dim[[1L]], max_elements + 1L))
          describe_atomic(head, dim[[1L]])
        }
      )
    },
    atomic = {
      # A vector of one element is its only element.
      n <- length(x)
      names <- if (is.object(x)) NULL else attr(x, "names", TRUE)
      children_indexed(
        if (n > 1L) n else 0L,
        names,
        "[%d]",
        function(i) element_at(x, i)
      )
    },
    none = list(total = 0L)
  )
}

children_environment <- function(env, hidden) {
  env <- bare_environment(env)
  names <- ls(env, all.names = hidden, sorted = FALSE)
  names <- names[order(tolower(clean_text(names)), names, method = "radix")]
  lazy <- active <- logical()
  ordinary <- setdiff(names, "...")
  if (length(ordinary)) {
    lazy <- rlang::env_binding_are_lazy(env, ordinary)
    active <- rlang::env_binding_are_active(env, ordinary)
  }
  list(
    total = length(names),
    key = function(i) names[[i]],
    name = function(i) names[[i]],
    describe = function(i, deadline) {
      name <- names[[i]]
      if (name == "...") {
        describe_unevaluated("dots", "...")
      } else if (lazy[[name]]) {
        describe_unevaluated("promise", "promise", promise_code(env, name))
      } else if (active[[name]]) {
        describe_unevaluated(
          "active",
          "active binding",
          activeBindingFunction(name, env)
        )
      } else if (is_missing_arg(env, name)) {
        describe_unevaluated("missing", "missing argument")
      } else {
        describe(function() .subset2(env, name), deadline)
      }
    }
  )
}

# Objects of reference classes are S4 objects around their environment.
bare_environment <- function(env) {
  if (isS4(env)) as.environment(env) else env
}

children_named <- function(names, get) {
  list(
    total = length(names),
    key = function(i) names[[i]],
    name = function(i) names[[i]],
    describe = function(i, deadline) {
      describe(function() get(names[[i]]), deadline)
    }
  )
}

children_indexed <- function(n, names, unnamed, get) {
  list(
    total = n,
    key = function(i) index_key(i),
    name = function(i) element_name(names, i, unnamed),
    describe = function(i, deadline) describe(function() get(i), deadline)
  )
}

index_key <- function(i) format(i, scientific = FALSE, trim = TRUE)

element_name <- function(names, i, unnamed) {
  name <- if (is.null(names)) "" else names[[i]]
  if (is.na(name) || !nzchar(name)) {
    gsub("%d", index_key(i), unnamed, fixed = TRUE)
  } else {
    name
  }
}

# The value of x with a key, in a list, or NULL.
child_at <- function(x, key) {
  type <- container(x)
  if (type == "environment") {
    x <- bare_environment(x)
    if (
      identical(key, "...") ||
        !exists(key, envir = x, inherits = FALSE) ||
        rlang::env_binding_are_lazy(x, key) ||
        rlang::env_binding_are_active(x, key) ||
        is_missing_arg(x, key)
    ) {
      return(NULL)
    }
    return(list(.subset2(x, key)))
  }
  if (type == "S4") {
    return(if (key %in% methods::slotNames(x)) list(methods::slot(x, key)))
  }
  if (type == "S7") {
    return(if (key %in% s7_names(x)) list(attr(x, key, TRUE)))
  }
  i <- suppressWarnings(as.numeric(key))
  if (is.na(i) || i < 1 || i != trunc(i)) {
    return(NULL)
  }
  switch(
    type,
    list = if (i <= raw_length(x)) list(.subset2(x, i)),
    matrix = {
      dim <- attr(x, "dim", TRUE)
      if (i <= dim[[2L]]) list(column_head(x, i, dim[[1L]]))
    },
    atomic = if (i <= length(x)) list(element_at(x, i))
  )
}

# Whether an argument of a function's frame was not given. Reading it is not
# an error, but using it is. Never called for promises.
is_missing_arg <- function(env, name) {
  tryCatch(
    rlang::is_missing(.subset2(env, name)),
    error = function(cnd) TRUE
  )
}

# The first rows of a column of a matrix.
column_head <- function(x, j, n) {
  .subset(x, (j - 1) * attr(x, "dim", TRUE)[[1L]] + seq_len(n))
}

element_at <- function(x, i) {
  if (is.object(x)) {
    tryCatch(x[i], error = function(cnd) .subset(x, i))
  } else {
    .subset2(x, i)
  }
}

is_matrix <- function(x) length(attr(x, "dim", TRUE)) == 2L

# The length of what is stored: classes can have a length() of their own.
raw_length <- function(x) {
  if (is.object(x) && typeof(x) == "list") length(unclass(x)) else length(x)
}

# The properties stored in an S7 object. Those that are computed are not
# attributes, so none is evaluated.
s7_names <- function(x) {
  setdiff(names(attributes(x)), c("class", "_S7_class", "_S7_version"))
}

# With its code, if it has some: a promise's expression, or the function of an
# active binding.
describe_unevaluated <- function(kind, type, code = NULL) {
  value <- tryCatch(
    if (is.null(code)) {
      text("")
    } else if (is.language(code) || is.function(code)) {
      code_text(code)
    } else {
      # A constant, or data that do.call() put there.
      value_of(code)
    },
    error = function(cnd) text("")
  )
  out <- list(
    kind = kind,
    type = type,
    value = value$text,
    has_children = FALSE
  )
  if (value$truncated) {
    out$truncated <- TRUE
  }
  out
}

# The expression of a promise, without evaluating it. NULL in the global
# environment, where substitute() does nothing: R code has no other way that
# leaves no reference to the other variables.
promise_code <- function(env, name) {
  if (!identical(env, globalenv())) {
    eval(call("substitute", as.name(name), env))
  }
}

# The value that get() reads: its kind, type, value and size, and whether it
# holds others. A function rather than the value, so that nothing tryCatch()
# keeps refers to it: R would copy it the next time it changes.
describe <- function(get, deadline = Inf) {
  tryCatch(describe_value(get(), deadline), error = function(cnd) {
    type <- clean_text(class(get())[[1L]])
    list(kind = "other", type = type, value = "", has_children = FALSE)
  })
}

describe_value <- function(x, deadline) {
  size <- size_of(x, deadline)
  value <- value_of(x)
  list(
    kind = kind_of(x),
    type = clean_text(type_of(x)),
    value = value$text,
    truncated = if (value$truncated) TRUE,
    size = size$bytes,
    size_is_minimum = if (isTRUE(size$minimum)) TRUE,
    has_children = has_children(x)
  )
}

# The head of a vector with n elements.
describe_atomic <- function(head, n) {
  value <- atomic_text(head, n)
  list(
    kind = "vector",
    type = sprintf("%s [%s]", atomic_label(head), index_key(n)),
    value = value$text,
    truncated = if (value$truncated) TRUE,
    has_children = n > 1L
  )
}

has_children <- function(x) {
  switch(
    container(x),
    none = FALSE,
    environment = length(ls(x, sorted = FALSE)) > 0L,
    S4 = length(methods::slotNames(x)) > 0L,
    S7 = length(s7_names(x)) > 0L,
    list = raw_length(x) > 0L,
    matrix = length(x) > 0L,
    atomic = length(x) > 1L
  )
}

# What frontends know of a value, in any language.
kind_of <- function(x) {
  if (is.null(x)) {
    return("null")
  }
  if (is.function(x)) {
    return("function")
  }
  if (inherits(x, "data.frame")) {
    return("table")
  }
  switch(
    container(x),
    environment = if (is.object(x)) "object" else "environment",
    S4 = ,
    S7 = "object",
    list = if (is.object(x)) "object" else "list",
    matrix = "table",
    atomic = if (length(x) != 1L || is.object(x)) {
      "vector"
    } else {
      switch(
        typeof(x),
        logical = "boolean",
        character = "string",
        raw = "bytes",
        "number"
      )
    },
    none = if (is.language(x)) "code" else "other"
  )
}

atomic_label <- function(x) {
  switch(
    typeof(x),
    logical = "lgl",
    integer = "int",
    double = "dbl",
    complex = "cpl",
    character = "chr",
    typeof(x)
  )
}

type_of <- function(x) {
  if (is.null(x)) {
    return("NULL")
  }
  type <- container(x)
  class <- class(x)[[1L]]
  dims <- function(...) {
    paste0("[", paste(index_key(c(...)), collapse = " \u00d7 "), "]")
  }
  if (inherits(x, "data.frame")) {
    rows <- .row_names_info(x, 2L)
    return(paste(class, dims(rows, raw_length(x))))
  }
  if (type %in% c("atomic", "matrix")) {
    label <- if (is.object(x)) class else atomic_label(x)
    dim <- attr(x, "dim", TRUE)
    if (!is.null(dim)) {
      return(paste(label, dims(dim)))
    }
    return(if (length(x) == 1L) label else paste(label, dims(length(x))))
  }
  if (type == "list" && !is.object(x)) {
    return(paste(typeof(x), dims(length(x))))
  }
  class
}

# A summary of a value: list(text, truncated).
value_of <- function(x) {
  if (is.null(x)) {
    return(text("NULL"))
  }
  if (is.function(x)) {
    return(text(signature_text(x)))
  }
  if (inherits(x, "data.frame")) {
    return(names_text(attr(x, "names", TRUE)))
  }
  if (inherits(x, "POSIXlt")) {
    x <- as.POSIXct(x)
  }
  switch(
    container(x),
    environment = {
      name <- environmentName(x)
      if (nzchar(name)) {
        text(name)
      } else {
        names_text(sort(ls(x, sorted = FALSE), method = "radix"))
      }
    },
    S4 = names_text(methods::slotNames(x)),
    S7 = names_text(s7_names(x)),
    list = list_text(x),
    matrix = ,
    atomic = {
      head <- seq_len(min(length(x), max_elements + 1L))
      head <- if (is.object(x)) x[head] else .subset(x, head)
      atomic_text(head, length(x))
    },
    none = if (is.language(x)) {
      code_text(x)
    } else {
      text("")
    }
  )
}

text <- function(x, truncated = FALSE) {
  x <- clean_text(paste(x, collapse = " "))
  x <- trimws(gsub("[[:space:]]+", " ", x))
  if (nchar(x) > max_text) {
    x <- substr(x, 1L, max_text)
    truncated <- TRUE
  }
  list(text = x, truncated = truncated)
}

code_text <- function(x) {
  lines <- deparse(x, width.cutoff = 100L, nlines = max_lines)
  text(lines, length(lines) == max_lines)
}

names_text <- function(names) {
  n <- length(names)
  # At least a character and a separator each.
  text(paste(utils::head(names, max_text), collapse = ", "), n > max_text)
}

signature_text <- function(f) {
  args <- args(f)
  if (is.null(args)) {
    return("function(...)")
  }
  lines <- deparse(args, nlines = 20L)
  signature <- paste(trimws(lines), collapse = " ")
  sub("[[:space:]]*NULL$", "", sub("^function \\(", "function(", signature))
}

# The elements of a list: values when they are one element, or their type.
list_text <- function(x) {
  n <- raw_length(x)
  names <- attr(x, "names", TRUE)
  parts <- vapply(
    seq_len(min(n, max_elements)),
    function(i) {
      element <- .subset2(x, i)
      scalar <- typeof(element) %in%
        atomic_types &&
        length(element) == 1L &&
        !is.object(element)
      value <- if (scalar) {
        atomic_text(element, 1L)$text
      } else if (is.language(element) && !is.expression(element)) {
        code_text(element)$text
      } else {
        type_of(element)
      }
      name <- if (is.null(names)) "" else names[[i]]
      if (is.na(name) || !nzchar(name)) value else paste(name, "=", value)
    },
    ""
  )
  text(paste(parts, collapse = ", "), n > max_elements)
}

# The first elements of a vector with n of them.
atomic_text <- function(head, n) {
  head <- if (is.object(head)) {
    head[seq_len(min(length(head), max_elements))]
  } else {
    .subset(head, seq_len(min(length(head), max_elements)))
  }
  parts <- if (is.factor(head)) {
    as.character(head)
  } else if (is.object(head)) {
    trimws(suppressMessages(suppressWarnings(format(head))))
  } else if (is.character(head)) {
    long <- clean_text(head)
    long <- substr(long, 1L, max_text + 1L)
    ifelse(is.na(head), "NA", encodeString(long, quote = "\""))
  } else {
    vapply(head, format, "", digits = 5L)
  }
  text(paste(parts, collapse = " "), n > max_elements)
}

# Valid UTF-8, as JSON needs.
clean_text <- function(x) {
  x <- enc2utf8(as.character(x))
  invalid <- !validUTF8(x)
  if (any(invalid)) {
    x[invalid] <- iconv(x[invalid], "UTF-8", "UTF-8", sub = "byte")
  }
  x
}

# The size of a value: `bytes`, and whether it is a `minimum`, when measuring
# it all would take long: object.size() visits each string and each element of
# lists. NULL for environments, whose content isn't counted.
size_of <- function(x, deadline = Inf) {
  if (is.environment(x) || typeof(x) %in% c("externalptr", "weakref")) {
    return(NULL)
  }
  late <- proc.time()[["elapsed"]] > deadline
  # `bytes` is the memory of the vectors visited until the budget is spent.
  counter <- new.env(parent = emptyenv())
  counter$budget <- if (late) 0 else 1e4
  counter$bytes <- 0
  count_bytes(x, counter)
  if (counter$budget < 0) {
    list(bytes = counter$bytes, minimum = TRUE)
  } else {
    list(bytes = as.numeric(utils::object.size(x)), minimum = FALSE)
  }
}

# Not a closure in size_of(): it would keep a reference to the value.
count_bytes <- function(x, counter) {
  type <- typeof(x)
  if (type %in% c("list", "expression")) {
    n <- raw_length(x)
    counter$budget <- counter$budget - n
    counter$bytes <- counter$bytes + 48 + 8 * n
    for (i in seq_len(n)) {
      if (counter$budget < 0) {
        break
      }
      count_bytes(.subset2(x, i), counter)
    }
  } else if (type %in% atomic_types) {
    n <- length(x)
    if (type == "character") {
      counter$budget <- counter$budget - n / 10
    }
    counter$bytes <- counter$bytes + 48 + n * element_bytes[[type]]
  }
  invisible()
}

element_bytes <- c(
  logical = 4,
  integer = 4,
  double = 8,
  complex = 16,
  # A pointer each: the strings aren't counted.
  character = 8,
  raw = 1
)
