
<!-- README.md is generated from README.Rmd. Please edit that file -->

# styler.targetrwe

## Installation

You can install the released version of styler.targetrwe from the Target
RWE miniCRAN.

``` r
local({
  r <- getOption("repos")
  options(repos = c(r, "Target RWE miniCRAN" = "cran.novisci.com"))
})
install.packages("styler.targetrwe")
```

## Example

This is a basic example of how to style code with it.

``` r
library(styler.targetrwe)
text <- "x <- 4
y = 3
a;
"

targetrwe_dev_style_text(text)
#> x <- 4
#> y <- 3
#> a
```

## Development

### Setting up pre-commit hooks

This repository uses [pre-commit](https://pre-commit.com/) for automated
code checks (linting, documentation, etc.).

To install the git hooks so they run automatically on commit:

``` bash
pre-commit install
```

Or to run checks only on push (instead of every commit):

``` bash
pre-commit install --hook-type pre-push
```

To run checks manually:

``` bash
# Run all checks
pre-commit run --all-files

# Run a specific check (e.g., lintr)
pre-commit run lintr --all-files
```

The `--all-files` flag runs checks on all files in the repository.
Without it, pre-commit only checks staged files.

Available checks are listed in `.pre-commit-config.yaml`.
