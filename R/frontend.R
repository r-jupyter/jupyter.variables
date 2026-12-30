# The session comm of the variables protocol (PROTOCOL.md of
# jupyterlab-r-variables): frontends ask what a scope, or a value in it,
# holds, and R answers.
#
# Frontends ask when a cell has run, and only while they show variables. A
# frontend can also ask for updates while code runs: see updates.R. The comm
# opens only for frontends that announce
# the protocol. There is one per kernel, opened again for frontends that
# connect later: frontends use the newest.

variables_target <- "r-jupyter.variables"
variables_protocol_version <- 1L
max_count <- 1000L

frontend <- new.env(parent = emptyenv())

# Where variables are: the environments that paths start from, by id. The
# frames come first: those where R is stopped (stopped.R), or else those of the
# watched functions that run (watch.R). The search path comes last.
scopes <- function() {
  c(
    if (length(frames$stopped)) frames$stopped else frames_running(),
    list(
      global = list(
        name = "Global environment",
        kind = "global",
        env = globalenv()
      )
    ),
    scopes_attached()
  )
}

# What is attached: the packages, and other environments of the search path.
# Two can have the same name.
scopes_attached <- function() {
  names <- search()[-1L]
  scopes <- lapply(seq_along(names), function(i) {
    list(
      name = clean_text(names[[i]]),
      kind = if (startsWith(names[[i]], "package:")) "package" else "attached",
      env = as.environment(i + 1L)
    )
  })
  names(scopes) <- make.unique(vapply(scopes, `[[`, "", "name"))
  scopes
}

# The scopes, as frontends get them.
scopes_sent <- function(scopes) {
  unname(Map(
    function(id, scope) list(id = id, name = scope$name, kind = scope$kind),
    names(scopes),
    scopes
  ))
}

frontend_start <- function() {
  frontend_stop()
  if (!hera::xeusr_has_capability("comm")) {
    return(invisible(FALSE))
  }
  frontend$session <- new_session_id()
  frontend$stop_announce <- hera::frontend_on_announce(frontend_announced)
  frontend$stop_browser <- hera::on_browser_prompt(frames_on_browser)
  if (frontend_speaks()) {
    frontend_open()
  }
  invisible(TRUE)
}

frontend_stop <- function() {
  if (!is.null(frontend$stop_announce)) {
    frontend$stop_announce()
    frontend$stop_announce <- NULL
  }
  if (!is.null(frontend$stop_browser)) {
    frontend$stop_browser()
    frontend$stop_browser <- NULL
  }
  frames$stopped <- list()
  updates_stop()
  if (!is.null(frontend$comm)) {
    frontend$comm$close()
    frontend$comm <- NULL
  }
  invisible()
}

# Whether a frontend announced the protocol, with a version R speaks.
frontend_speaks <- function() {
  tryCatch(
    hera::frontend_has(
      variables_target,
      protocol = variables_protocol_version
    ),
    error = function(cnd) FALSE
  )
}

# Called with what a frontend announces, each time it does.
frontend_announced <- function(capabilities, connection) {
  protocols <- unlist(capabilities[[variables_target]]$protocols)
  if (variables_protocol_version %in% protocols) {
    frontend_open()
  }
  invisible()
}

# Identifies the kernel's process. Not from R's random numbers, which would
# change the user's.
new_session_id <- function() {
  sprintf(
    "%x%x",
    Sys.getpid(),
    as.integer((as.numeric(Sys.time()) * 1000) %% .Machine$integer.max)
  )
}

# Opens a new comm, and closes the previous one.
frontend_open <- function() {
  previous <- frontend$comm
  comm <- hera::comm_new(variables_target, description = "variables")
  comm$on_message(frontend_on_message)
  scopes <- scopes()
  frames$sent <- names(scopes)
  comm$open(
    data = list(
      version = variables_protocol_version,
      session = frontend$session,
      scopes = scopes_sent(scopes)
    )
  )
  frontend$comm <- comm
  # Frontends ask again on the new comm.
  updates_stop()
  if (!is.null(previous)) {
    previous$close()
  }
  invisible(comm)
}

# A page may have closed the comm.
frontend_send <- function(data) {
  if (!is.null(frontend$comm)) {
    tryCatch(
      frontend$comm$send(data = data),
      xeusr_comm_closed = function(cnd) NULL
    )
  }
  invisible()
}

# Messages from frontends, handled between cells.
frontend_on_message <- function(message) {
  data <- message$content$data
  if (identical(data$method, "list")) {
    # The frames that were there are gone.
    frames_send_scopes(scopes())
    frontend_send(tryCatch(
      list_result(data),
      error = function(cnd) {
        list(
          method = "list-result",
          request = data$request,
          status = "error",
          message = clean_text(conditionMessage(cnd))
        )
      }
    ))
  } else if (identical(data$method, "unwatch")) {
    updates_unwatch(data$watch)
  }
  invisible()
}

list_result <- function(data) {
  view <- list(
    nodes = nodes_of(data$nodes),
    hidden = isTRUE(data$hidden),
    preview = preview_path(data$preview)
  )
  content <- view_content(view)
  updates_watch(data$watch, view, content)
  code <- code_links(data$code)
  c(
    list(method = "list-result", request = data$request, status = "ok"),
    content,
    if (!is.null(code)) list(code = code)
  )
}

# What a frontend gets for what it shows: the nodes, and the preview, if it
# asked for one.
view_content <- function(view) {
  c(
    list(nodes = lapply(view$nodes, list_node, view$hidden)),
    if (length(view$preview)) list(preview = view_preview(view$preview))
  )
}

# The variables still show when a preview fails.
view_preview <- function(path) {
  tryCatch(preview_at(path), error = function(cnd) {
    list(
      path = as.list(path),
      status = "error",
      message = clean_text(conditionMessage(cnd))
    )
  })
}

preview_path <- function(preview) {
  path <- if (is.list(preview)) preview$path
  if (is.character(path)) path
}

# visit() for a path of the protocol, which starts with a scope.
list_visit <- function(path, f) {
  scope <- if (length(path)) scopes()[[path[[1L]]]]
  if (!is.null(scope)) {
    visit(scope$env, path[-1L], f)
  }
}

list_node <- function(node, hidden) {
  found <- list_visit(node$path, function(x) {
    describe_children(
      x,
      start = node$start,
      count = min(node$count, max_count),
      hidden = hidden
    )
  })
  c(
    list(path = as.list(node$path)),
    if (is.null(found)) list(status = "gone") else c(list(status = "ok"), found)
  )
}

# The nodes of a request, as a list of lists. The kernel reads messages with
# jsonlite's simplification: the array of objects is a data frame, and its
# paths a matrix when they all have the same length.
nodes_of <- function(nodes) {
  if (!is.data.frame(nodes)) {
    if (length(nodes)) {
      stop("`nodes` must be an array of objects.", call. = FALSE)
    }
    return(list())
  }
  field <- function(name, i, default) {
    value <- nodes[[name]][i]
    if (is.numeric(value) && !is.na(value)) value else default
  }
  lapply(seq_len(nrow(nodes)), function(i) {
    path <- nodes$path
    path <- if (is.matrix(path)) path[i, ] else path[[i]]
    if (!is.character(path)) {
      stop("`path` must be an array of strings.", call. = FALSE)
    }
    list(
      path = path,
      start = field("start", i, 0),
      count = max(field("count", i, 200), 0)
    )
  })
}
