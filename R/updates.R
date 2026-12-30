# Updates while code runs (PROTOCOL.md, "Updates while code runs").
#
# The kernel reads no message while a cell runs, so frontends can't ask. R
# sends them what they last asked for, when it changed, after each top-level
# expression of the cell: a task callback runs then, when R evaluates nothing
# else. It must not run from R_CheckUserInterrupt(), in the middle of an
# evaluation.

# How long updates can take: this many seconds at once, and this share of the
# time that passes. Expressions that follow each other quickly all update
# small workspaces, and describing a large one doesn't slow the cell down.
updates_burst <- 0.05
updates_share <- 0.1

updates_callback <- "jupyter.variables"

updates <- new.env(parent = emptyenv())
# What each frontend shows, by the id it gave, the latest last.
updates$views <- list()

# A page that closes doesn't say so. The others ask again after each cell.
max_views <- 4L

# A frontend asked for `view`, whose content is now `content`, and for its
# updates.
updates_watch <- function(id, view, content) {
  if (!is.character(id) || length(id) != 1L || is.na(id) || !nzchar(id)) {
    return(invisible())
  }
  view$sent <- content
  views <- updates$views
  views[[id]] <- NULL
  views[[id]] <- view
  updates$views <- utils::tail(views, max_views)
  # Each time, as user code can remove it.
  if (!updates_callback %in% getTaskCallbackNames()) {
    updates$budget <- updates_burst
    updates$checked <- elapsed()
    addTaskCallback(updates_on_task, name = updates_callback)
  }
  invisible()
}

updates_unwatch <- function(id) {
  if (is.character(id) && length(id) == 1L) {
    updates$views[[id]] <- NULL
  }
  if (!length(updates$views)) {
    updates_stop()
  }
  invisible()
}

updates_stop <- function() {
  updates$views <- list()
  if (updates_callback %in% getTaskCallbackNames()) {
    removeTaskCallback(updates_callback)
  }
  invisible()
}

# R calls it with the expression and its value, which it doesn't look at.
updates_on_task <- function(...) {
  tryCatch(
    {
      frames_send_scopes(scopes())
      updates_send()
    },
    error = function(cnd) NULL
  )
  TRUE
}

# Sends what changed to the frontends, if the last updates left time for it.
updates_send <- function() {
  start <- elapsed()
  updates$budget <- min(
    updates_burst,
    updates$budget + updates_share * (start - updates$checked)
  )
  updates$checked <- start
  if (updates$budget <= 0) {
    return(invisible(FALSE))
  }
  for (id in names(updates$views)) {
    updates_send_view(id, updates$views[[id]])
  }
  updates$budget <- updates$budget - (elapsed() - start)
  invisible(TRUE)
}

# Sends what a view shows, if it changed.
updates_send_view <- function(id, view) {
  content <- view_content(view)
  if (!identical(content, view$sent)) {
    updates$views[[id]]$sent <- content
    frontend_send(c(list(method = "update", watch = id), content))
  }
  invisible()
}

elapsed <- function() {
  proc.time()[["elapsed"]]
}
