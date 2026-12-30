# Previews: more of one value than its summary, as the frontend shows next to
# the variables (PROTOCOL.md, "Previews"). The rules of describe.R hold: str()
# or print() would call the methods of any class, evaluate the queries of
# duckplyr, and read all of some vectors.

preview_rows <- 50L
preview_columns <- 50L
preview_elements <- 200L
preview_lines <- 200L
preview_chars <- 10000L
preview_depth <- 3L

# The preview of what is at a path, for a frontend.
preview_at <- function(path) {
  found <- list_visit(path, preview)
  c(
    list(path = as.list(path)),
    if (is.null(found)) list(status = "gone") else c(list(status = "ok"), found)
  )
}

# Tables and vectors with names as a table, others as text: code, a whole
# string, the elements of a vector, or the outline of what a value holds.
preview <- function(x) {
  type <- container(x)
  if (type == "lazy_table") {
    return(preview_outline(x))
  }
  if (inherits(x, "data.frame")) {
    return(preview_data_frame(x))
  }
  if (inherits(x, "POSIXlt")) {
    x <- as.POSIXct(x)
    type <- "atomic"
  }
  code <- ggplot_lines(x)
  if (!is.null(code)) {
    return(preview_text(code))
  }
  switch(
    type,
    matrix = preview_matrix(x),
    atomic = preview_vector(x),
    none = if (is.function(x) || is.language(x)) {
      preview_text(code_lines(x))
    } else {
      preview_text(value_of(x)$text)
    },
    preview_outline(x)
  )
}

preview_text <- function(lines, truncated = FALSE) {
  if (length(lines) > preview_lines) {
    lines <- lines[seq_len(preview_lines)]
    truncated <- TRUE
  }
  text <- paste(clean_text(lines), collapse = "\n")
  if (nchar(text) > preview_chars) {
    text <- substr(text, 1L, preview_chars)
    truncated <- TRUE
  }
  c(list(kind = "text", text = text), if (truncated) list(truncated = TRUE))
}

# As it was written, when R kept that.
code_lines <- function(x) {
  source <- attr(x, "srcref", TRUE)
  lines <- if (is.function(x) && inherits(source, "srcref")) {
    # The file may be gone.
    tryCatch(as.character(source), error = function(cnd) NULL)
  }
  if (length(lines)) lines else deparse(x, nlines = preview_lines + 1L)
}

preview_data_frame <- function(x) {
  rows <- .row_names_info(x, 2L)
  # Only when they aren't automatic.
  row_names <- .row_names_info(x, 0L)
  preview_table(
    rows,
    raw_length(x),
    attr(x, "names", TRUE),
    if (is.character(row_names)) row_names,
    function(i, n) .subset2(x, i)
  )
}

preview_matrix <- function(x) {
  dim <- attr(x, "dim", TRUE)
  names <- attr(x, "dimnames", TRUE)
  preview_table(
    dim[[1L]],
    dim[[2L]],
    names[[2L]],
    names[[1L]],
    function(i, n) column_head(x, i, n),
    "[, %d]"
  )
}

preview_vector <- function(x) {
  n <- length(x)
  names <- attr(x, "names", TRUE)
  if (is.null(names) && length(attr(x, "dim", TRUE)) == 1L) {
    names <- attr(x, "dimnames", TRUE)[[1L]]
  }
  if (!is.null(names)) {
    return(preview_table(n, 1L, "", names, function(i, n) x, ""))
  }
  if (is.character(x) && n == 1L && !is.object(x)) {
    if (is.na(x)) {
      return(preview_text("NA"))
    }
    x <- clean_text(x)
    # One more than shows, to tell that there are more.
    return(preview_text(substr(x, 1L, preview_chars + 1L)))
  }
  shown <- min(n, preview_elements)
  values <- cells(x, shown)$values
  if (is.character(x) && !is.object(x)) {
    present <- !is.na(.subset(x, seq_len(shown)))
    values[present] <- encodeString(values[present], quote = "\"")
  }
  levels <- if (is.factor(x)) attr(x, "levels", TRUE)
  preview_text(
    c(
      paste(values, collapse = " "),
      if (length(levels)) {
        all <- length(levels) <= preview_elements
        levels <- levels[seq_len(min(length(levels), preview_elements))]
        c("", paste(c("Levels:", levels, if (!all) "\u2026"), collapse = " "))
      }
    ),
    n > shown
  )
}

# The first rows and columns of a table, by column. `column` gives a column,
# or at least its first n elements.
preview_table <- function(
  rows,
  columns,
  names,
  row_names,
  column,
  unnamed = "[[%d]]"
) {
  n <- min(rows, preview_rows)
  out <- list(
    kind = "table",
    rows = rows,
    columns = columns,
    content = lapply(seq_len(min(columns, preview_columns)), function(i) {
      c(
        list(name = clean_text(element_name(names, i, unnamed))),
        preview_column(function() column(i, n), n)
      )
    })
  )
  if (!is.null(row_names)) {
    out$row_names <- as.list(clean_text(.subset(row_names, seq_len(n))))
  }
  out
}

# A function rather than the column, as for describe(). A class whose methods
# fail shows what it is made of.
preview_column <- function(get, n) {
  values <- tryCatch(cells(get(), n), error = function(cnd) {
    cells(.subset(get(), seq_len(n)), n)
  })
  c(
    column_type(get()),
    list(values = as.list(values$values)),
    # From 0, as positions are in the protocol.
    if (length(values$missing)) {
      list(missing = as.list(values$missing - 1L))
    }
  )
}

column_type <- function(x) {
  if (is_matrix(x) || inherits(x, "data.frame")) {
    return(list(type = clean_text(type_of(x)), kind = "table"))
  }
  if (is.object(x)) {
    return(list(type = clean_text(class(x)[[1L]]), kind = "other"))
  }
  kind <- switch(
    typeof(x),
    logical = "boolean",
    integer = ,
    double = ,
    complex = "number",
    character = "string",
    list = "list",
    "other"
  )
  list(type = atomic_label(x), kind = kind)
}

# The first n elements as text, each short and on one line, and which are
# missing. Only those are read.
cells <- function(x, n) {
  if (is_matrix(x) || inherits(x, "data.frame")) {
    return(list(values = rep("\u2026", n)))
  }
  if (typeof(x) == "list" && !inherits(x, "POSIXlt")) {
    values <- vapply(
      seq_len(n),
      function(i) element_text(.subset2(x, i)),
      ""
    )
    return(list(values = short_text(values)))
  }
  head <- if (is.object(x)) x[seq_len(n)] else .subset(x, seq_len(n))
  if (inherits(head, "POSIXlt")) {
    head <- as.POSIXct(head)
  }
  values <- if (is.character(head) || is.factor(head)) {
    as.character(head)
  } else if (is.object(head)) {
    trimws(suppressMessages(suppressWarnings(format(head))))
  } else {
    format(head, digits = 7L, trim = TRUE)
  }
  if (length(values) != n) {
    stop("format() must give a string for each element.", call. = FALSE)
  }
  missing <- which(is.na(head))
  values[is.na(values)] <- "NA"
  list(values = short_text(values), missing = missing)
}

# As text(), for each string.
short_text <- function(x) {
  x <- gsub("[[:space:]]+", " ", clean_text(x))
  long <- nchar(x) > max_text
  x[long] <- paste0(substr(x[long], 1L, max_text), "\u2026")
  x
}

# What a value holds, and what that holds, a line each, as str() would show
# them. Environments in it aren't followed: they can hold each other.
preview_outline <- function(x) {
  outline <- new.env(parent = emptyenv())
  outline$lines <- list()
  outline$truncated <- FALSE
  outline_add(outline, x, 1L)
  preview_text(unlist(outline$lines), outline$truncated)
}

outline_add <- function(outline, x, depth) {
  left <- preview_lines - length(outline$lines)
  # No sizes: they aren't shown.
  held <- describe_children(x, count = min(left, 50L), deadline = 0)
  indent <- strrep("  ", depth - 1L)
  for (variable in held$variables) {
    if (length(outline$lines) >= preview_lines) {
      outline$truncated <- TRUE
      return(invisible())
    }
    line <- paste0(
      indent,
      gsub("[[:space:]]+", " ", variable$name),
      ": ",
      variable$type,
      if (nzchar(variable$value)) " ",
      variable$value,
      if (isTRUE(variable$truncated)) "\u2026"
    )
    outline$lines <- c(outline$lines, line)
    if (variable$has_children && depth < preview_depth) {
      visit(x, variable$key, outline_into(outline, depth + 1L))
    }
  }
  missing <- held$total - length(held$variables)
  if (missing > 0) {
    outline$lines <- c(
      outline$lines,
      sprintf("%s\u2026 %s more", indent, index_key(missing))
    )
  }
  invisible()
}

# Apart from outline_add(): it would keep a reference to the value there.
outline_into <- function(outline, depth) {
  function(x) {
    if (!container(x) %in% outline_ends) {
      outline_add(outline, x, depth)
    }
  }
}

outline_ends <- c("environment", "lazy_table", "atomic", "matrix", "none")
