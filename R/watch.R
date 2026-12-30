#' Watch the variables of a function while it runs
#'
#' After `watch_function(f)`, the Variables panel of JupyterLab shows the
#' variables of `f` each time it runs, and follows them: before each statement
#' of `f`, in its loops and conditions too, R sends what they are. When `f`
#' returns, the panel shows what it did before. `unwatch_function(f)` makes `f`
#' the function it was.
#'
#' It uses [trace()], so it replaces `f` with a modified copy, and any other
#' tracing of it. Nothing is evaluated for the panel: arguments that `f` hasn't
#' used yet show as promises.
#'
#' While the panel isn't visible, a watched function only runs slightly slower.
#' While it is, the updates can take half a second, then about half of the
#' time: when there are too many statements, the panel skips some. Use `delay`
#' to slow the function down and see them all.
#'
#' The panel can't ask R for anything while a cell runs: what the variables of
#' the function hold can't be expanded.
#'
#' @section Generics and methods:
#' Watching a generic shows its own frame, which ends, or waits, when it calls
#' a method. Watch the method to follow what it does: `area.square`, or
#' `stats:::print.lm`, which R then watches wherever it is called from. Methods
#' of S4 and S7 generics, and of R6 objects, have no name of their own and can't
#' be watched yet.
#'
#' @param what A function, by its name: `f`, `"f"`, `pkg::f` or `pkg:::f`.
#' @param delay Seconds to wait before each statement, if the panel is visible.
#' @return The name of the function, invisibly.
#' @examples
#' fit <- function(n) {
#'   total <- 0
#'   for (i in seq_len(n)) {
#'     total <- total + i
#'   }
#'   total
#' }
#' watch_function(fit)
#' fit(10)
#' unwatch_function(fit)
#' @export
watch_function <- function(what, delay = 0) {
  target <- watch_target(substitute(what), parent.frame())
  if (!is.numeric(delay) || length(delay) != 1L || !isTRUE(delay >= 0)) {
    stop("`delay` must be a number of seconds.", call. = FALSE)
  }
  fun <- get(target$name, envir = target$where, mode = "function")
  if (is.primitive(fun)) {
    stop("Primitive functions can't be watched.", call. = FALSE)
  }
  registered <- s3_registered(target, fun)
  if (methods::is(fun, "traceable")) {
    fun <- fun@original
  }
  # The function's name in the panel, and how to find the steps from any
  # environment.
  step <- bquote(
    getNamespace("jupyter.variables")$frame_step(
      environment(),
      .(target$name),
      .(delay)
    )
  )
  done <- quote(
    getNamespace("jupyter.variables")$frame_done(environment())
  )
  at <- statements(body(fun))
  args <- list(
    target$name,
    tracer = step,
    exit = done,
    print = FALSE,
    where = target$where
  )
  if (length(at)) {
    # The deepest first: a step moves what is in its statement.
    args$at <- at[order(-lengths(at))]
  }
  suppressMessages(do.call(trace, args, quote = TRUE))
  s3_register(registered, target)
  invisible(target$name)
}

#' @rdname watch_function
#' @export
unwatch_function <- function(what) {
  target <- watch_target(substitute(what), parent.frame())
  registered <- s3_registered(
    target,
    get(target$name, envir = target$where, mode = "function")
  )
  suppressMessages(
    do.call(untrace, list(target$name, where = target$where))
  )
  s3_register(registered, target)
  invisible(target$name)
}

# The name of a function, and the environment that has it.
watch_target <- function(what, env) {
  if (
    is.call(what) &&
      (identical(what[[1L]], quote(`::`)) ||
        identical(what[[1L]], quote(`:::`)))
  ) {
    name <- as.character(what[[3L]])
    where <- asNamespace(as.character(what[[2L]]))
  } else if (is.name(what) || (is.character(what) && length(what) == 1L)) {
    name <- as.character(what)
    where <- env
  } else {
    stop("`what` must be the name of a function.", call. = FALSE)
  }
  while (!exists(name, envir = where, mode = "function", inherits = FALSE)) {
    if (identical(where, emptyenv())) {
      stop(sprintf("There is no function `%s`.", name), call. = FALSE)
    }
    where <- parent.env(where)
  }
  list(name = name, where = where)
}

# Where a function is registered as an S3 method: the tables of the namespaces
# of the generics, and its name there. trace() only knows of the table of the
# function's own namespace: a method of another package's generic, such as
# stats:::print.lm, would not be watched, or stay so.
s3_registered <- function(target, fun) {
  names <- target$name
  if (isNamespace(target$where) && !isBaseNamespace(target$where)) {
    info <- getNamespaceInfo(target$where, "S3methods")
    mine <- which(info[, 3L] == target$name)
    names <- union(names, paste(info[mine, 1L], info[mine, 2L], sep = "."))
  }
  out <- list()
  for (namespace in loadedNamespaces()) {
    table <- get0(
      ".__S3MethodsTable__.",
      envir = asNamespace(namespace),
      inherits = FALSE
    )
    for (name in names) {
      # Registered methods can be promises, which this evaluates, while the
      # function is still the one that was registered.
      if (identical(get0(name, envir = table, inherits = FALSE), fun)) {
        out <- c(out, list(list(table = table, name = name)))
      }
    }
  }
  out
}

s3_register <- function(registered, target) {
  fun <- get(target$name, envir = target$where, mode = "function")
  for (method in registered) {
    assign(method$name, fun, envir = method$table)
  }
  invisible()
}

# Calls whose arguments are code that runs in the frame, as written. Others
# may use their arguments as code, as quote() does.
transparent <- c(
  "{",
  "(",
  "if",
  "for",
  "while",
  "repeat",
  "<-",
  "=",
  "<<-",
  "invisible",
  "return",
  "suppressMessages",
  "suppressWarnings",
  "system.time",
  "try",
  "tryCatch",
  "withCallingHandlers"
)

# Where the statements of blocks are in the body of a function, as trace()
# takes them.
statements <- function(code, path = integer()) {
  if (!is.call(code) || !is.name(code[[1L]])) {
    return(list())
  }
  name <- as.character(code[[1L]])
  if (!name %in% transparent) {
    return(list())
  }
  out <- list()
  for (i in seq_along(code)[-1L]) {
    if (identical(code[[i]], quote(expr = ))) {
      next
    }
    if (name == "{") {
      out <- c(out, list(c(path, i)))
    }
    out <- c(out, statements(code[[i]], c(path, i)))
  }
  out
}

# The frames of the watched functions that run, the innermost first, as
# scopes, with ids that are never used again.
frames <- new.env(parent = emptyenv())
frames$running <- list()
# The frames where R is stopped, at a browser prompt: see stopped.R.
frames$stopped <- list()
frames$count <- 0L
# The ids of the scopes that frontends know.
frames$sent <- "global"

max_frames <- 10L

# As the budget of updates.R, larger: watching a function is asking for it.
frames_burst <- 0.5
frames_share <- 0.5
frames$budget <- frames_burst
frames$checked <- 0

# A call that jumped out may not have said that it was done.
frames_running <- function() {
  if (length(frames$running)) {
    calls <- sys.frames()
    alive <- vapply(
      frames$running,
      function(frame) {
        any(vapply(calls, identical, NA, frame$env))
      },
      NA
    )
    frames$running <- frames$running[alive]
  }
  utils::head(frames$running, max_frames)
}

# Called by a watched function, before each statement.
frame_step <- function(env, name, delay = 0) {
  if (!length(updates$views) || is.null(frontend$comm)) {
    return(invisible())
  }
  tryCatch(
    {
      latest <- if (length(frames$running)) frames$running[[1L]]$env
      if (!identical(latest, env)) {
        frame_enter(env, name)
      }
      frames_send()
    },
    error = function(cnd) NULL
  )
  if (delay > 0) {
    Sys.sleep(delay)
  }
  invisible()
}

frame_enter <- function(env, name) {
  known <- frames_find(frames$running, env)
  if (length(known)) {
    # Back from the calls it made.
    frames$running <- frames$running[seq(known[[1L]], length(frames$running))]
    return(invisible())
  }
  frames$running <- c(frame_new(env, paste0(name, "()")), frames$running)
  invisible()
}

# A frame, in a list, named by a new id.
frame_new <- function(env, name) {
  frames$count <- frames$count + 1L
  frame <- list(name = name, kind = "frame", env = env)
  stats::setNames(list(frame), paste0("frame-", frames$count))
}

# Where the frames of an environment are in a list of frames.
frames_find <- function(list, env) {
  which(vapply(list, function(frame) identical(frame$env, env), NA))
}

# Called by a watched function when it exits.
frame_done <- function(env) {
  tryCatch(
    {
      done <- frames_find(frames$running, env)
      if (length(done)) {
        frames$running <- frames$running[-done]
        frames_send()
      }
    },
    error = function(cnd) NULL
  )
  invisible()
}

# Tells frontends the scopes, if they changed.
frames_send_scopes <- function(scopes) {
  if (!identical(names(scopes), frames$sent)) {
    frames$sent <- names(scopes)
    frontend_send(list(method = "scopes", scopes = scopes_sent(scopes)))
  }
  invisible()
}

# Sends the frames to all frontends that watch, on top of what they asked
# for: they can't ask for a frame that wasn't there. With `always`, even if the
# last times left no time for it.
frames_send <- function(always = FALSE) {
  start <- elapsed()
  frames$budget <- min(
    frames_burst,
    frames$budget + frames_share * (start - frames$checked)
  )
  frames$checked <- start
  if (frames$budget <= 0 && !always) {
    return(invisible(FALSE))
  }
  scopes <- scopes()
  frames_send_scopes(scopes)
  roots <- lapply(
    names(Filter(function(scope) scope$kind == "frame", scopes)),
    function(id) list(path = id, start = 0, count = 200)
  )
  for (id in names(updates$views)) {
    view <- updates$views[[id]]
    view$nodes <- c(roots, view$nodes)
    nodes <- list_nodes(view)
    if (!identical(nodes, view$sent)) {
      updates$views[[id]]$sent <- nodes
      frontend_send(list(method = "update", watch = id, nodes = nodes))
    }
  }
  frames$budget <- frames$budget - (elapsed() - start)
  invisible(TRUE)
}
