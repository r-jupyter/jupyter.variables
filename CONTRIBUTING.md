# Developing jupyter.variables

Follow the [tidyverse style guide](https://style.tidyverse.org/) for R
code and the workflows in [R Packages](https://r-pkgs.org/) for package
development.

- Format R code with [Air](https://posit-dev.github.io/air/), configured
  in `air.toml`. CI checks the formatting.
- Use roxygen2 with Markdown for documentation. Regenerate and commit
  `man/` and `NAMESPACE` when their source changes.
- Write focused testthat tests for each function as it is added. Tests
  run outside a kernel, with `hera::local_mock_kernel()`.
- Run `R CMD check` on a built source tarball before release.

[AGENTS.md](AGENTS.md) has the design of the code, and what must stay true.
