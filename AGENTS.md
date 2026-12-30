# AGENTS.md

Instructions for coding agents and contributors.

## What this is

The R package `jupyter.variables`: describes the variables of an R session, and
shares them with frontends, through the
[xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel and
[hera](https://github.com/r-jupyter/hera). The JupyterLab extension
[jupyterlab-r-variables](https://github.com/r-jupyter/jupyterlab-r-variables)
shows them, and defines the protocol in its PROTOCOL.md.

- `R/describe.R`: describes values, and what they hold. It knows nothing of
  comms: a debugger or inspection could use it too.
- `R/preview.R`: more of one value: the first rows of a table, code, or an
  outline. With the rules of describe.R, so never `str()` or `print()`.
- `R/code.R`: the variables that the code of cells defines and uses.
- `R/ggplot.R`: the summaries of plots and layers of ggplot2.
- `R/frontend.R`: the comm of the protocol, which answers the requests of
  frontends. The scopes, such as the global environment, are in `scopes()`.
- `R/updates.R`: what R sends while a cell runs, after each top-level
  expression, within a time budget.
- `R/watch.R`: `watch_function()`, which inserts steps in a function with
  `trace()`. Each sends the frames of the watched functions that run, as scopes.
- `R/stopped.R`: the frames where R is stopped, at a prompt of `browser()`, sent
  as scopes too.
- `R/variables.R`: `variables()`, the same descriptions in a data frame.

## Build and check

```r
devtools::document()
devtools::test()
devtools::check()
```

Format with [Air](https://posit-dev.github.io/air/) (`air format .`); CI
checks it. Run R with `LANGUAGE=en`, so that messages are in English.

`src/__tests__/answers.json` in jupyterlab-r-variables is what this package
sends: update it when descriptions change.

## Invariants

- **Looking changes nothing.** Never evaluate a promise, an active binding or a
  computed property. Test bindings before reading them.
- **No reference to a variable is left behind**, or R copies it the next time it
  is modified: read values with `.subset2()`, not `rlang::env_get()`, and don't
  define closures or call `tryCatch()` in a function that has a value as an
  argument. `visit()` passes what is at a path to a function rather than
  returning it in a list, which would keep one. Byte-compiled code behaves differently: check with the installed
  package, as `R CMD check` does, not only with `load_all()`.
- **Bounded cost.** Only the first elements of a value are formatted, and only
  the variables asked for are described. Never call `unclass()` on an atomic
  vector: it copies it.
- **ALTREP vectors stay lazy.** Read a few elements, with `.subset()`, never all
  of them: `object.size()` reads every string. `.Internal(inspect())` doesn't show
  the strings that a deferred vector keeps: measure memory. For a duckplyr
  data frame, `nrow()` or the length of a column runs a query.
- **Classes aren't trusted.** Use `.subset2()`, `attr(x, , TRUE)` and `typeof()`
  rather than generics. `format()` is called on the first elements of a vector
  with a class, and a failure is a description, not an error.
- Frontends ask. On its own, R only sends the updates they asked for, from a
  task callback, which is there only while a frontend watches. Never describe
  variables in the middle of an evaluation, as from an interrupt check.
- The kernel reads comm messages with jsonlite's simplification: `nodes_of()`
  undoes it.
- It must load and work outside a kernel.
- `R (>= 4.6.0)` in DESCRIPTION and the oldest R in
  `.github/workflows/R-CMD-check.yaml` change together.
