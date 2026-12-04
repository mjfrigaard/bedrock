

<!-- README.md is generated from README.qmd. Please edit that file -->

# bedrock

`bedrock` is a Shiny app that lists the Linux system libraries your R
packages need. Pick a distribution, point it at a repository or a list
of packages, and it returns the shell commands that install those
libraries.

## Installation

``` r
# install.packages("pak")
pak::pak("mjfrigaard/bedrock")
```

## Usage

``` r
bedrock::launch_app()
```

See `vignette("bedrock")` for a walkthrough of the app and
`vignette("how-it-works")` for the functions behind it.

## Acknowledgments

This app was inspired by
[r-system-deps-shiny](https://github.com/sol-eng/r-system-deps-shiny)
from the Posit Solutions Engineering team.
