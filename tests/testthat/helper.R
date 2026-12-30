# The description of one value, as a variable of an environment.
described <- function(x) {
  env <- new.env()
  assign("x", x, envir = env)
  describe_children(env)$variables[[1L]]
}

# What a value holds, one string for each: name, type and value.
held <- function(x, ...) {
  variables <- describe_children(x, ...)$variables
  vapply(variables, function(v) trimws(paste(v$name, v$type, v$value)), "")
}

# A mock kernel, with the protocol started. With `announce`, a frontend
# announced the protocol first.
local_frontend <- function(announce = TRUE, .local_envir = parent.frame()) {
  kernel <- hera::local_mock_kernel(.local_envir = .local_envir)
  if (announce) {
    announce_variables(kernel)
  }
  frontend_start()
  withr::defer(frontend_stop(), envir = .local_envir)
  kernel
}

announce_variables <- function(kernel, protocols = 1L) {
  kernel$frontend_announce(list(
    "r-jupyter.variables" = list(protocols = as.list(protocols))
  ))
}

sent <- function(kernel) {
  comms <- kernel$comms("r-jupyter.variables")
  lapply(kernel$sent(comms[[length(comms)]]), `[[`, "data")
}

# The answer to a request written in JSON, as the kernel reads it.
answer <- function(json) {
  list_result(jsonlite::fromJSON(json))
}

# A variable of the global environment, while the calling test runs.
local_global <- function(name, value, .local_envir = parent.frame()) {
  global <- globalenv()
  assign(name, value, envir = global)
  withr::defer(rm(list = name, envir = global), envir = .local_envir)
}

# A message of a frontend, written in JSON.
receive <- function(json) {
  frontend_on_message(list(content = list(data = jsonlite::fromJSON(json))))
}

# A page asks for a node, and for its updates.
watch <- function(id = "page", path = '["global"]') {
  receive(sprintf(
    '{"method": "list", "request": "r", "watch": "%s",
      "nodes": [{"path": %s}]}',
    id,
    path
  ))
}

methods_sent <- function(kernel) {
  unlist(lapply(sent(kernel), `[[`, "method"))
}

# The scopes, and the variables of the first one, in each update.
frames_seen <- function(kernel) {
  out <- character()
  scope <- "global"
  for (data in sent(kernel)) {
    if (identical(data$method, "scopes")) {
      scope <- data$scopes[[1L]]$name
    } else if (identical(data$method, "update")) {
      variables <- data$nodes[[1L]]$variables
      out <- c(
        out,
        paste(
          c(
            scope,
            vapply(variables, function(v) paste0(v$name, "=", v$value), "")
          ),
          collapse = " "
        )
      )
    }
  }
  out
}

# The scopes that aren't on the search path, which depends on the tests' session.
not_attached <- function(scopes) {
  Filter(function(scope) scope$kind %in% c("frame", "global"), scopes)
}
