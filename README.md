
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
