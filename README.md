# regguide

<!-- badges: start -->
[![R-CMD-check](https://github.com/register-guide/regguide/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/register-guide/regguide/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The [Register Guide](https://registerguide.org) shows how to do
register-based research in R on Statistics Denmark's research machines.
regguide holds the R code of the guide's pages as scripts, one per page, so
you can open the code in R on those machines instead of copying it from the
website.

## Installation

``` r
install.packages("regguide")
```

## Use

``` r
library(regguide)

scripts()                            # the pages that have a script
script("joins")                      # open the code of a page in a new RStudio tab
script("joins", path = "joins.R")    # or write it to a file
script()                             # pick the page from a list
```

The page name is the last part of the page's web address:
`registerguide.org/joins.html` is `"joins"`.

Each script starts with the page it comes from and the guide version. Read
the page next to the script: why each step is there, and the warnings, are on
the page, not in the script. A `recipe` script is written to run top to bottom
once the paths point at your own files; an `examples` script is a set of
separate examples.

## How the scripts are made

The scripts in `inst/scripts/` are generated from a checkout of the guide with
`Rscript data-raw/build-scripts.R path/to/registers-guide`. A page gets a
script when its front matter has `script: recipe` or `script: examples`; the
rules for each kind of code block are at the top of `data-raw/build-scripts.R`.
To change a script, change the page in the
[guide's repository](https://github.com/register-guide/registers-guide).

## License

The code is under the MIT license, (c) Register Guide authors. The guide's text
is under CC BY 4.0 and is not part of this package.
