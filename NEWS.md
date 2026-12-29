# jupyter.variables (development version)

* `variables()` lists the variables of an environment, with their type, size
  and a summary of their value, without evaluating promises or active
  bindings.

* Frontends with the JupyterLab extension jupyterlab-r-variables show the
  variables of the global environment, and what they hold, over the variables
  protocol (r-jupyter/roadmap#4).

* While a cell runs, the panel follows: R sends what changed after each
  top-level expression, if the panel is visible.

* `watch_function()` shows the variables of a function in the panel while it
  runs, before each of its statements. `unwatch_function()` stops it.

* When R stops at `browser()`, or in a function under `debug()`, the panel shows
  the variables of its frame, and of those that called it, and follows each
  step. What they hold can't be expanded until the cell has run. It needs
  xeus-r 1.1.0 (#2).

* Promises and active bindings show their code, still without evaluating them.
