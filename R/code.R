# Which variables code defines, and which it uses, for frontends to link
# variables to cells (PROTOCOL.md, "Cells"). The code is read, never run.
#
# It is a guess, as R only knows when the code runs: what assign() or source()
# make isn't seen, and in `subset(cars, cyl == 4)`, `cyl` is used, as it would be
# if `cars` had no such column.

# For each cell of a request, its id and the names. None for a cell R can't
# read, such as one of another language.
code_links <- function(code) {
  if (!is.data.frame(code) || !is.character(code$id)) {
    return(NULL)
  }
  lapply(seq_len(nrow(code)), function(i) {
    names <- tryCatch(code_names(code$text[[i]]), error = function(cnd) NULL)
    list(
      id = code$id[[i]],
      defines = as.list(names$defines),
      uses = as.list(names$uses)
    )
  })
}

# The variables of the global environment that code defines or changes, and those
# it uses before it defines them.
code_names <- function(text) {
  found <- new.env(parent = emptyenv())
  found$defines <- character()
  found$uses <- character()
  for (expr in parse(text = text, keep.source = FALSE)) {
    code_walk(expr, found)
  }
  list(defines = clean_text(found$defines), uses = clean_text(found$uses))
}

# `local` has the names of the function that the code is in, or is NULL outside
# of functions.
code_walk <- function(expr, found, local = NULL) {
  if (is.name(expr)) {
    code_use(as.character(expr), found, local)
  } else if (is.call(expr)) {
    fun <- expr[[1L]]
    switch(
      if (is.name(fun)) as.character(fun) else "",
      "<-" = ,
      "=" = {
        code_walk(expr[[3L]], found, local)
        code_assign(expr[[2L]], found, local)
      },
      "<<-" = {
        code_walk(expr[[3L]], found, local)
        # Of the function around it, or global.
        code_assign(expr[[2L]], found, local, super = TRUE)
      },
      "%<>%" = {
        code_walk(expr[[3L]], found, local)
        code_walk(expr[[2L]], found, local)
        code_assign(expr[[2L]], found, local)
      },
      "function" = {
        args <- as.list(expr[[2L]])
        inner <- c(local, names(args), code_locals(expr[[3L]]), "")
        code_walk_all(args, found, inner)
        code_walk(expr[[3L]], found, inner)
      },
      "local" = {
        code_walk_all(expr[-1L], found, c(local, code_locals(expr), ""))
      },
      "for" = {
        code_walk(expr[[3L]], found, local)
        code_assign(expr[[2L]], found, local)
        code_walk(expr[[4L]], found, local)
      },
      "$" = ,
      "@" = code_walk(expr[[2L]], found, local),
      "::" = ,
      ":::" = ,
      "~" = ,
      "quote" = ,
      "library" = ,
      "require" = NULL,
      {
        code_walk(fun, found, local)
        code_walk_all(expr[-1L], found, local)
      }
    )
  }
  invisible()
}

# Arguments can be empty, as in x[1, ].
code_walk_all <- function(exprs, found, local) {
  for (i in seq_along(exprs)) {
    if (!identical(exprs[[i]], quote(expr = ))) {
      code_walk(exprs[[i]], found, local)
    }
  }
}

code_use <- function(name, found, local) {
  if (nzchar(name) && !name %in% c(local, found$defines)) {
    found$uses <- union(found$uses, name)
  }
}

# Assigns to a name, or changes a part of one, as names(x)[2] <- "a" does.
code_assign <- function(target, found, local, super = FALSE) {
  part <- is.call(target)
  while (is.call(target)) {
    if (!as.character(target[[1L]])[[1L]] %in% c("$", "@")) {
      code_walk_all(target[-(1:2)], found, local)
    }
    target <- target[[2L]]
  }
  name <- as.character(target)
  if (part) {
    code_use(name, found, local)
  }
  if (is.null(local) || (super && !name %in% local)) {
    found$defines <- union(found$defines, name)
  }
}

# The names that the code of a function assigns, not those of the functions in
# it.
code_locals <- function(expr) {
  if (!is.call(expr)) {
    return(character())
  }
  fun <- if (is.name(expr[[1L]])) as.character(expr[[1L]]) else ""
  if (fun == "function") {
    return(character())
  }
  target <- if (fun %in% c("<-", "=", "for")) expr[[2L]]
  c(
    if (is.name(target) || is.character(target)) as.character(target),
    unlist(lapply(as.list(expr), function(x) {
      if (is.call(x)) code_locals(x)
    }))
  )
}
