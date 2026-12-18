# chronofix <a href="https://github.com/epic-ic/chronofix"><img src="man/figures/hex-chronofix.png" align="right" width="150" style="padding: 20px;"></a>

<!-- badges: start -->
[![R-CMD-check](https://github.com/epic-ic/chronofix/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/epic-ic/chronofix/actions/workflows/R-CMD-check.yaml)
[![codecov.io](https://codecov.io/github/epic-ic/chronofix/coverage.svg?branch=main)](https://codecov.io/github/epic-ic/chronofix?branch=main)
<!-- badges: end -->

`chronofix` is a tool for joint estimation of multiple (epidemiological) delays from line list data, while identifying erroneous dates and inferring missing or erroneous dates, under a Bayesian framework.

## Installation

Please install from our [r-universe](https://epic-ic.r-universe.dev/). `chronofix` uses random number generation from the `monty` package so you will need that installed too.

```r
install.packages(c("chronofix", "monty"),
                 repos = c("https://epic-ic.r-universe.dev",
                           "https://mrc-ide.r-universe.dev",
                           "https://cloud.r-project.org"))
```

If you prefer, you can install from GitHub with `remotes`:

```r
remotes::install_github("mrc-ide/monty", upgrade = FALSE)
remotes::install_github("epic-ic/chronofix", upgrade = FALSE)
```

## Getting started

For a full walkthrough, including preparing your data, setting up the model and interpreting the results, see the [Guide to chronofix](https://epic-ic.github.io/chronofix/articles/chronofix.html).

## License

MIT © Imperial College of Science, Technology and Medicine

