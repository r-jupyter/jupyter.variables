# jupyter.variables <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/r-jupyter/jupyter.variables/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-jupyter/jupyter.variables/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Browse the variables of an R session in JupyterLab: their type, size and a
summary of their value, and what is in lists, data frames, environments and
objects. For notebooks and consoles of the
[xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel.

> [!NOTE]
> An experiment, discussed in
> [r-jupyter/roadmap#4](https://github.com/r-jupyter/roadmap/issues/4).

## Use

With the JupyterLab extension
[jupyterlab-r-variables](https://github.com/r-jupyter/jupyterlab-r-variables)
installed, load the package in a notebook:

```r
library(jupyter.variables)
```

and open the **Variables** panel, on the right. It shows the variables of the
global environment, and follows them as cells run.

When R stops at `browser()`, or in a function under `debug()`, the panel shows the
variables of that function, and follows each step. What they hold can't be expanded
until the cell has run.

Without the extension, `variables()` lists the same in a data frame, for any
environment:

```r
cars <- head(mtcars)
x <- 1:10
delayedAssign("later", stop("not evaluated"))
variables()
#>    name                type                                                  value size
#> 1  cars data.frame [6 × 11] mpg, cyl, disp, hp, drat, wt, qsec, vs, am, gear, carb 2968
#> 2 later             promise                                                          NA
#> 3     x            int [10]                                   1 2 3 4 5 6 7 8 9 10   96
```

In a function, or at the prompt of `browser()`, it lists the variables of the
function's frame, with the arguments that aren't evaluated yet.

## Looking changes nothing

- Promises and active bindings are listed, never evaluated.
- Listing variables leaves no reference to them, so that R doesn't copy a large
  vector the next time you modify it.
- The cost is bounded: values are summaries of the first elements, and sizes
  are lower bounds when measuring them would take long.
- The panel asks for variables when a cell has run, and only while it is
  visible. Nothing runs along with your code.

## Installation

```r
pak::pak("r-jupyter/jupyter.variables")
```

It needs xeus-r 1.0.0 and the development version of hera, or later. Following
`browser()` needs xeus-r 1.1.0.
