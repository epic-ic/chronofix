# Setup control parameters

Setup control parameters for use with
[chronofix_mcmc](https://epic-ic.github.io/chronofix/reference/chronofix_mcmc.md)

## Usage

``` r
chronofix_mcmc_control(
  n_steps = 1000,
  burnin = 0,
  thinning_factor = 1,
  n_chains = 1,
  parallel = FALSE,
  n_workers = 1,
  progress = NULL,
  lower_quantile = 0.01,
  upper_quantile = 0.99,
  earliest_possible_date = NULL,
  latest_possible_date = NULL,
  date_buffer = 30
)
```

## Arguments

- n_steps:

  The number of steps to run in each MCMC chain

- burnin:

  The number of steps at the beginning of each chain to discard as
  burnin

- thinning_factor:

  A thinning factor applied to the chains. If given,
  every`thinning_factor`'th step is retained

- n_chains:

  The number of chains to run

- parallel:

  Logical, indicating whether or not to run chains in parallel

- n_workers:

  Number of workers to use for parallelisation when `parallel = TRUE`.
  Ideally should be a divisor of `n_chains` (optimally it should be
  equal to `n_chains`), but should not be more than the number of cores
  available on your computer.

- progress:

  Optional logical, indicating if we should print a progress bar while
  running. If `NULL`, we use the value of the option
  `chronofix.progress` if set, otherwise we show the progress bar (as it
  is typically wanted). Alternatively, you can provide a string
  indicating the progress bar type. Options are `fancy` (equivalent to
  `TRUE`), `none` (equivalent to `FALSE`) and `simple` (a very simple
  text-mode progress indicator designed to play nicely with logging; it
  does not use special codes to clear the line).

- lower_quantile:

  Lower quantile used for initialisation of true dates

- upper_quantile:

  Upper quantile used for initialisation of true dates

- earliest_possible_date:

  The earliest possible date (in YYYY-MM-DD format). Dates will not be
  estimated as occurring earlier than this date. If `NULL` (the
  default), then it will be determined by the earliest date in the data
  and `date_buffer`.

- latest_possible_date:

  The latest possible date (in YYYY-MM-DD format). Dates will not be
  estimated as occurring later than this date. If `NULL` (the default),
  then it will be determined by the latest date in the data and
  `date_buffer`.

- date_buffer:

  The date buffer in terms of days to determine the earliest and/or
  latest possible dates from the data. If `earliest_possible_date` is
  not specified then the earliest possible date will be taken as
  `date_buffer` days before the earliest date in the data. Similarly, if
  `latest_possible_date` is not specified then the latest possible date
  will be taken as `date_buffer` days after the latest date in the data.

## Value

List of control parameters
