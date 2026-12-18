# chronofix [![](reference/figures/hex-chronofix.png)](https://github.com/epic-ic/chronofix)

`chronofix` is a tool for joint estimation of multiple (epidemiological)
delays from line list data, while identifying erroneous dates and
inferring missing or erroneous dates, under a Bayesian framework.

## Installation

Please install from our [r-universe](https://epic-ic.r-universe.dev/).
`chronofix` uses random number generation from the `monty` package so
you will need that installed too.

``` r

install.packages(c("chronofix", "monty"),
                 repos = c("https://epic-ic.r-universe.dev",
                           "https://mrc-ide.r-universe.dev",
                           "https://cloud.r-project.org"))
```

If you prefer, you can install from GitHub with `remotes`:

``` r

remotes::install_github("mrc-ide/monty", upgrade = FALSE)
remotes::install_github("epic-ic/chronofix", upgrade = FALSE)
```

## Getting started

For a full walkthrough, including preparing your data, setting up the
model and interpreting the results, see the [Guide to
chronofix](https://epic-ic.github.io/chronofix/articles/chronofix.html).

## License

MIT © Imperial College of Science, Technology and Medicine
