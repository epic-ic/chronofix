# Run MCMC

Run MCMC

## Usage

``` r
chronofix_mcmc(
  data,
  delay_map,
  hyperparameters = chronofix_hyperparameters(),
  initial = chronofix_mcmc_initial(),
  control = chronofix_mcmc_control()
)
```

## Arguments

- data:

  A `chronofix_data` object as prepared using
  [chronofix_prepare_data](https://epic-ic.github.io/chronofix/reference/chronofix_prepare_data.md).
  Alternatively, a data.frame containing line list data with an `id`
  colum (containing unique individual identifiers), an optional `group`
  column (identifying the group for each individual if such groups
  exist) and the remaining columns featuring the dates of events in
  `"%Y-%m-%d"` format (e.g. `"2015-06-21"`). If your data has a
  different column names for the id or group columns, or if it uses a
  different date format then your data should be prepared with
  [chronofix_prepare_data](https://epic-ic.github.io/chronofix/reference/chronofix_prepare_data.md).

- delay_map:

  Delays information

- hyperparameters:

  A
  [chronofix_hyperparameters](https://epic-ic.github.io/chronofix/reference/chronofix_hyperparameters.md)
  object which sets the hyperparameters of the prior distributions of
  the parameters

- initial:

  A
  [chronofix_mcmc_initial](https://epic-ic.github.io/chronofix/reference/chronofix_mcmc_initial.md)
  object which sets the initial values for the parameters

- control:

  A
  [chronofix_mcmc_control](https://epic-ic.github.io/chronofix/reference/chronofix_mcmc_control.md)
  object which controls how the MCMC is run

## Value

A `chronofix_mcmc_samples` object. This is a list containing:

- `data`: the input `data`

- `delay_map`: the input `delay_map`

- `pars`: a 2d array with (named) rows representing fitted parameters
  and columns representing samples (after removal of burn-in, thinning
  and combining chains), such that `pars[i, j]` is the fitted estimate
  of the `i`th parameter from the `j`th sample

- `density`: a vector of the log-posterior densities where `density[j]`
  is the log-posterior density of the `j`th sample

- `augmented_data`: a list of two 3d arrays, `estimated_dates` and
  `error_indicators`. For the `i`th individual, `j`th event and `k`th
  sample, `estimated_dates[i, j, k]` is the estimated true date and
  `error_indicators[i, j, k]` is the error indicator (`TRUE` means the
  observed date is flagged as an error, `FALSE` means the observed date
  is flagged as correct, `NA` means the observed date is missing)

- `full_chains`: a `chronofix_mcmc_samples` object itself, in which
  `pars` is a 3d array where `pars[i, j, k]` is the fitted estimate of
  the `i`th parameter from the `j`th sample of the `k`th chain, and
  `density` is a 2d array such that `density[j, k]` is the posterior
  log-density of the `j`th sample from the `k`th chain. These are
  provided so that e.g. full-chain diagnostics can be calculated or
  traceplots or ranplots can be produced for the full chains. The
  `augmented_data` and `full_chain` objects within this are NULL.
