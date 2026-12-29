# Where R is stopped: at each prompt of browser(), the frames are sent as
# scopes, innermost first, with their variables, before the user is asked
# what to do (PROTOCOL.md, "Debugging"). The kernel reads no message until the
# cell has run: frontends can't ask what the variables hold.

# Called at each browser prompt, with the calls that led there, and with NULL
# when R goes on: see hera::on_browser_prompt().
frames_on_browser <- function(calls) {
  known <- c(frames$stopped, frames$running)
  frames$stopped <- list()
  if (is.null(frontend$comm)) {
    return(invisible())
  }
  for (call in calls) {
    if (length(frames$stopped) == max_frames) {
      break
    }
    # Code that eval() runs in an environment has it too, and there is a scope
    # for the global one.
    if (
      identical(call$env, globalenv()) ||
        length(frames_find(frames$stopped, call$env))
    ) {
      next
    }
    frame <- known[frames_find(known, call$env)]
    if (!length(frame)) {
      frame <- frame_new(call$env, call_name(call$call))
    }
    frames$stopped <- c(frames$stopped, frame[1L])
  }
  if (length(updates$views)) {
    # Someone waits for it, once: it isn't a loop to keep fast.
    frames_send(always = TRUE)
  }
  invisible()
}

# The function that a call calls, as the name of its scope: arguments can be
# long, and calls made by do.call() hold their values.
call_name <- function(call) {
  fun <- if (is.call(call)) call[[1L]]
  named <- is.call(fun) &&
    is.name(fun[[1L]]) &&
    as.character(fun[[1L]]) %in% c("::", ":::", "$", "@")
  name <- if (is.name(fun) || is.character(fun)) {
    as.character(fun)
  } else if (named) {
    deparse(fun, nlines = 1L)
  } else {
    "<anonymous>"
  }
  paste0(clean_text(name), "()")
}
