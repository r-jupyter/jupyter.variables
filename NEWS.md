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

* The panel also browses the search path: the attached packages, and what
  `attach()` added. What a package loads when it is first used shows as not
  loaded yet.

* Objects show better (#4): the methods and the private fields of R6 objects are
  apart from their public fields, fields that a reference class declares with a
  type have their value, and S7 objects that extend a base type have their
  properties.

* The size of character vectors of more than about 1000 strings is a lower bound.
  Measuring it reads all the strings, which vectors that make them when asked
  (ALTREP) then keep.

* Listing data frames of duckplyr doesn't run their query: they show their
  columns, as not computed yet.

* The panel previews the selected variable: the first rows of a data frame or a
  matrix, the source of a function, a whole string, the elements of a vector, the
  code of a plot, or the outline of a list or an object.

* The panel links a variable to the cells that define and use it. R reads their
  code for that, without running it.

* Plots of ggplot2 show as their mapping and layers, and layers as the call that
  made them. Methods of ggproto objects are apart.
