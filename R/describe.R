# Describes values: what the protocol sends of a variable, or of what a value
# holds (PROTOCOL.md of jupyterlab-r-variables, "Variables").
#
# The rules:
# - promises and active bindings are never evaluated;
# - the cost is bounded: only the first elements are formatted, and sizes stop
#   being exact when they take long, or would read more than about a thousand
#   strings: vectors that compute their elements when asked, by ALTREP, keep
#   those that were read;
# - looking has no effect on the session. Values are read with .subset2(),
#   which doesn't dispatch, and no reference to a variable is left behind,
#   which would make R copy it the next time the user modifies it.
#   rlang::env_get() leaves one, and so do the closures of children(): what a
#   frontend expanded can be copied once, not what it previews, unless that is a
#   list or an object;
# - methods of the user's classes are only called to format() the first
#   elements of a vector with a class, such as a date, and may fail.

max_text <- 100L
max_elements <- 20L
max_lines <- 10L

# What x holds, from `start` (0 is the first), at most `count` of them:
# a list with `total`, `start` and `variables`. Sizes are measured until the
# deadline.
describe_children <- function(
  x,
  start = 0,
  count = 200,
  hidden = FALSE,
  deadline = proc.time()[["elapsed"]] + 0.25
) {
  items <- children(x, hidden)
  total <- items$total
  start <- min(max(start, 0), total)
  n <- min(count, total - start)
  force(deadline)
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

# Calls f with the value at the end of a path of keys, and returns what it
# does. NULL when there is nothing there anymore, or it isn't evaluated.
#
# The value goes from function to function, as an argument: in a list, or in
# a function's result, it would keep a reference, and R would copy it the next
# time it changes.
visit <- function(x, path, f) {
  if (length(path)) visit_child(x, path[[1L]], path[-1L], f) else f(x)
}

# How x holds other values, "none" when it doesn't.
container <- function(x) {
  if (inherits(x, "jupyter_variables_group")) {
    "group"
  } else if (is_lazy_table(x)) {
    "lazy_table"
  } else if (is_s7_data(x)) {
    "S7_data"
  } else if (is.function(x)) {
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
    group = children_bindings(.subset2(x, "env"), .subset2(x, "names")),
    S7_data = children_s7_data(x),
    lazy_table = {
      names <- attr(x, "names", TRUE)
      list(
        total = length(names),
        key = function(i) index_key(i),
        name = function(i) element_name(names, i, "[[%d]]"),
        describe = function(i, deadline) {
          describe_unevaluated("promise", "not computed yet")
        }
      )
    },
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

# Data frames of duckplyr are queries, that asking for a number of rows, or for
# the length of a column, runs. R can't tell if one has run already.
is_lazy_table <- function(x) {
  inherits(x, "duckplyr_df")
}

children_environment <- function(env, hidden) {
  object <- env
  env <- bare_environment(env)
  names <- sort_names(ls(env, all.names = hidden, sorted = FALSE))
  groups <- object_groups(object)
  names <- setdiff(names, groups$methods$names)
  fields <- children_bindings(env, names)
  if (!length(groups)) {
    return(fields)
  }
  # Fields first, then what is set apart.
  n <- length(names)
  list(
    total = n + length(groups),
    key = function(i) {
      if (i <= n) names[[i]] else group_key(names(groups)[[i - n]])
    },
    name = function(i) if (i <= n) names[[i]] else names(groups)[[i - n]],
    describe = function(i, deadline) {
      if (i <= n) {
        fields$describe(i, deadline)
      } else {
        describe_group(groups[[i - n]], names(groups)[[i - n]])
      }
    }
  )
}

sort_names <- function(names) {
  names[order(tolower(clean_text(names)), names, method = "radix")]
}

# The bindings of an environment that have these names, in this order.
children_bindings <- function(env, names) {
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
        describe_promise(promise_code(env, name))
      } else if (active[[name]]) {
        stored <- typed_field(env, name)
        if (is.null(stored)) {
          describe_unevaluated(
            "active",
            "active binding",
            activeBindingFunction(name, env)
          )
        } else {
          describe(function() .subset2(env, stored), deadline)
        }
      } else if (is_missing_arg(env, name)) {
        describe_unevaluated("missing", "missing argument")
      } else {
        describe(function() .subset2(env, name), deadline)
      }
    }
  )
}

# What objects set apart from their public fields: their methods, and what is
# private, each an environment and names in it. An empty list for other
# environments.
object_groups <- function(x) {
  groups <- list()
  if (isS4(x)) {
    env <- as.environment(x)
    groups$methods <- group(env, method_names(env, is_ref_method))
  } else if (inherits(x, "ggproto")) {
    # `super` is a function too, that finds the parent.
    groups$methods <- group(x, method_names(x, is_function))
  } else if (inherits(x, "R6")) {
    groups$methods <- group(x, method_names(x, is_r6_method))
    enclosure <- ordinary_value(x, ".__enclos_env__")
    private <- if (is.environment(enclosure)) {
      ordinary_value(enclosure, "private")
    }
    if (is.environment(private)) {
      names <- sort_names(ls(private, all.names = TRUE, sorted = FALSE))
      methods <- method_names(private, is_r6_method)
      groups$private <- group(private, c(setdiff(names, methods), methods))
    }
  }
  groups[vapply(groups, function(g) length(g$names) > 0L, NA)]
}

group <- function(env, names) {
  structure(list(env = env, names = names), class = "jupyter_variables_group")
}

# Not the name of a field, or one that would be hard to write.
group_key <- function(name) paste0("<", name, ">")

describe_group <- function(group, name) {
  value <- names_text(group$names)
  list(
    kind = "environment",
    type = sprintf("%s [%d]", name, length(group$names)),
    value = value$text,
    truncated = if (value$truncated) TRUE,
    has_children = TRUE
  )
}

method_names <- function(env, is_method) {
  names <- sort_names(ls(env, all.names = TRUE, sorted = FALSE))
  names[vapply(names, function(name) is_method(env, name), NA)]
}

# R6 locks its methods, and not fields that hold a function.
is_r6_method <- function(env, name) {
  is_ordinary(env, name) &&
    bindingIsLocked(name, env) &&
    is.function(.subset2(env, name))
}

is_function <- function(env, name) {
  is_ordinary(env, name) && is.function(.subset2(env, name))
}

is_ref_method <- function(env, name) {
  is_ordinary(env, name) && inherits(.subset2(env, name), "refMethodDef")
}

# Whether a variable can be read without evaluating anything.
is_ordinary <- function(env, name) {
  !identical(name, "...") &&
    exists(name, envir = env, inherits = FALSE) &&
    !rlang::env_binding_are_lazy(env, name) &&
    !rlang::env_binding_are_active(env, name)
}

ordinary_value <- function(env, name) {
  if (is_ordinary(env, name)) .subset2(env, name)
}

# Fields that a reference class declares with a type are active bindings, made
# by R to check the type. This is the name of the variable that has the value,
# or NULL for other active bindings.
typed_field <- function(env, name) {
  if (inherits(activeBindingFunction(name, env), "defaultBindingFunction")) {
    stored <- paste0(".->", name)
    if (is_ordinary(env, stored)) stored
  }
}

# Objects of reference classes are S4 objects around their environment.
bare_environment <- function(env) {
  if (isS4(env)) as.environment(env) else env
}

# S7 objects that extend a vector or a list: their properties, then the
# elements. S7 writes properties with an @.
children_s7_data <- function(x) {
  names <- s7_data_names(x)
  n <- length(names)
  elements <- children_s7_elements(x)
  list(
    total = n + elements$total,
    key = function(i) {
      if (i <= n) paste0("@", names[[i]]) else elements$key(i - n)
    },
    name = function(i) {
      if (i <= n) paste0("@", names[[i]]) else elements$name(i - n)
    },
    describe = function(i, deadline) {
      if (i <= n) {
        describe(function() attr(x, names[[i]], TRUE), deadline)
      } else {
        elements$describe(i - n, deadline)
      }
    }
  )
}

# Whether x is an S7 object that extends a base type, with properties.
is_s7_data <- function(x) {
  inherits(x, "S7_object") &&
    typeof(x) != "object" &&
    !is.environment(x) &&
    !inherits(x, "data.frame") &&
    length(s7_data_names(x)) > 0L
}

# The attributes that its class declares: others, such as names, are the
# vector's. None when S7 isn't loaded, as for an object that was just read.
s7_data_names <- function(x) {
  if (!isNamespaceLoaded("S7")) {
    return(character())
  }
  class <- S7::S7_class(x)
  intersect(names(S7::prop(class, "properties")), names(attributes(x)))
}

# The elements of what it extends, read in place: without its class, it would
# be a copy.
children_s7_elements <- function(x) {
  if (is.function(x) || is.language(x)) {
    return(list(total = 0L))
  }
  unnamed <- if (typeof(x) == "list") "[[%d]]" else "[%d]"
  children_indexed(
    raw_length(x),
    attr(x, "names", TRUE),
    unnamed,
    function(i) .subset2(x, i)
  )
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

# visit() for what x holds with a key.
visit_child <- function(x, key, path, f) {
  type <- container(x)
  if (type == "group") {
    if (key %in% .subset2(x, "names")) {
      visit_binding(.subset2(x, "env"), key, path, f)
    }
  } else if (type == "environment") {
    groups <- object_groups(x)
    found <- match(key, group_key(names(groups)))
    if (length(groups) && !is.na(found)) {
      visit(groups[[found]], path, f)
    } else {
      visit_binding(bare_environment(x), key, path, f)
    }
  } else if (type == "S7_data") {
    if (startsWith(key, "@")) {
      key <- substring(key, 2L)
      if (key %in% s7_data_names(x)) {
        visit(attr(x, key, TRUE), path, f)
      }
    } else if (is_index(key, children_s7_elements(x)$total)) {
      visit(.subset2(x, as.numeric(key)), path, f)
    }
  } else if (type == "S4") {
    if (key %in% methods::slotNames(x)) {
      visit(methods::slot(x, key), path, f)
    }
  } else if (type == "S7") {
    if (key %in% s7_names(x)) {
      visit(attr(x, key, TRUE), path, f)
    }
  } else if (type == "list") {
    if (is_index(key, raw_length(x))) {
      visit(.subset2(x, as.numeric(key)), path, f)
    }
  } else if (type == "matrix") {
    dim <- attr(x, "dim", TRUE)
    if (is_index(key, dim[[2L]])) {
      visit(column_head(x, as.numeric(key), dim[[1L]]), path, f)
    }
  } else if (type == "atomic") {
    if (is_index(key, length(x))) {
      visit(element_at(x, as.numeric(key)), path, f)
    }
  }
}

# Whether a key is that of one of n elements.
is_index <- function(key, n) {
  i <- suppressWarnings(as.numeric(key))
  !is.na(i) && i >= 1 && i <= n && i == trunc(i)
}

# visit() for a variable.
visit_binding <- function(env, name, path, f) {
  if (
    !identical(name, "...") &&
      exists(name, envir = env, inherits = FALSE) &&
      rlang::env_binding_are_active(env, name)
  ) {
    name <- typed_field(env, name)
  }
  if (!is.null(name) && is_ordinary(env, name) && !is_missing_arg(env, name)) {
    visit(.subset2(env, name), path, f)
  }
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

# Packages load their functions and data when they are first used, by promises
# whose code says nothing of them.
describe_promise <- function(code) {
  if (is.call(code) && identical(code[[1L]], quote(lazyLoadDBfetch))) {
    describe_unevaluated("promise", "not loaded yet")
  } else {
    describe_unevaluated("promise", "promise", code)
  }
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
    S7_data = TRUE,
    lazy_table = length(attr(x, "names", TRUE)) > 0L,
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
    S7 = ,
    S7_data = "object",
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

dims_text <- function(...) {
  paste0("[", paste(c(...), collapse = " \u00d7 "), "]")
}

type_of <- function(x) {
  if (is.null(x)) {
    return("NULL")
  }
  type <- container(x)
  class <- class(x)[[1L]]
  dims <- function(...) dims_text(index_key(c(...)))
  if (type == "lazy_table") {
    return(paste(class, dims_text("?", length(attr(x, "names", TRUE)))))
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
  code <- ggplot_code(x)
  if (!is.null(code)) {
    return(code)
  }
  switch(
    container(x),
    environment = {
      name <- environmentName(x)
      if (nzchar(name)) {
        text(name)
      } else {
        # What an object is, more than what it does.
        names <- ls(x, sorted = FALSE)
        fields <- setdiff(names, object_groups(x)$methods$names)
        names_text(sort_names(if (length(fields)) fields else names))
      }
    },
    S4 = names_text(methods::slotNames(x)),
    S7 = names_text(s7_names(x)),
    S7_data = if (typeof(x) %in% c("list", "expression")) {
      list_text(x)
    } else if (typeof(x) %in% atomic_types) {
      n <- length(x)
      atomic_text(.subset(x, seq_len(min(n, max_elements + 1L))), n)
    } else {
      code_text(x)
    },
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
      value <- element_text(.subset2(x, i))
      name <- if (is.null(names)) "" else names[[i]]
      if (is.na(name) || !nzchar(name)) value else paste(name, "=", value)
    },
    ""
  )
  text(paste(parts, collapse = ", "), n > max_elements)
}

element_text <- function(x) {
  scalar <- typeof(x) %in%
    atomic_types &&
    length(x) == 1L &&
    !is.object(x)
  if (scalar) {
    atomic_text(x, 1L)$text
  } else if (is.language(x) && !is.expression(x)) {
    code_text(x)$text
  } else {
    type_of(x)
  }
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
  if (
    is.environment(x) ||
      typeof(x) %in% c("externalptr", "weakref") ||
      is_lazy_table(x)
  ) {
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
  if (is_lazy_table(x)) {
    # object.size() of what holds it would run it.
    counter$budget <- -1
  } else if (type %in% c("list", "expression")) {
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
      # object.size() reads each string, which vectors that make theirs when
      # asked (ALTREP: as.character(1:n), files read lazily) then keep.
      counter$budget <- counter$budget - 10 * n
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
