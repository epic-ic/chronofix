# Guide to chronofix

## Overview

Line lists record the dates of key events for each individual in an
outbreak, such as symptom onset, hospitalisation and death. The delays
between these events (ex. time from symptom onset to hospitalisation)
are important for outbreak response, but line lists often contain
missing dates and recording errors, such as mistyped dates. These can
distort time series data and bias delay estimates if they are ignored,
while cleaning the data manually can be time-consuming, subjective and
the uncertainty in corrections is not accounted for in subsequent
analyses.

`chronofix` addresses these issues by:

- **identifying recorded dates that are likely to be wrong** by
  calculating a probability of error for each recorded date,
- **inferring the true dates**, both for missing dates and dates that
  are likely to be wrong,
- **estimating delay distributions** between events.

By jointly estimating correct dates and delays together, uncertainty
about which dates are wrong is carried through to the delay estimates.

### How it works

`chronofix` uses a Bayesian framework fitted by Markov Chain Monte Carlo
(MCMC). In brief:

- Each individual belongs to a **group**, which determines which events
  they experience and the delays between them. These delays are
  described by a **delay_map** (see below).
- Each delay can be either a gamma or log-normal distribution.
- Each recorded date is either **correct** (recorded date matches the
  true event date), **erroneous** or **missing**. A single error
  probability is shared across all recorded dates.
- The true event dates are unknown and estimated alongside the delay
  parameters and the probability of error.

Full details are given in our paper [TODO: cite
paper](https://epic-ic.github.io/chronofix/articles/LINK).

### Workflow

A typical analysis has the following steps, which this vignette will
work through:

1.  **Prepare the line list** with
    [`chronofix_prepare_data()`](https://epic-ic.github.io/chronofix/reference/chronofix_prepare_data.md)
    if the line list is not already in the expected format.
2.  **Define the delays** to estimate using a delay map.
3.  **Choose the priors, initial values and MCMC settings** with
    [`chronofix_hyperparameters()`](https://epic-ic.github.io/chronofix/reference/chronofix_hyperparameters.md),
    [`chronofix_mcmc_initial()`](https://epic-ic.github.io/chronofix/reference/chronofix_mcmc_initial.md),
    [`chronofix_mcmc_control()`](https://epic-ic.github.io/chronofix/reference/chronofix_mcmc_control.md).
4.  **Fit the model** with
    [`chronofix_mcmc()`](https://epic-ic.github.io/chronofix/reference/chronofix_mcmc.md).
5.  **Check convergence** using the `posterior` or `coda` packages.
6.  **Get the results:**
    - delay estimates: using
      [`chronofix_summarise_delays()`](https://epic-ic.github.io/chronofix/reference/chronofix_summarise_delays.md)
      and
      [`chronofix_plot_delays()`](https://epic-ic.github.io/chronofix/reference/chronofix_plot_delays.md)
    - corrected line list: using
      [`chronofix_linelist()`](https://epic-ic.github.io/chronofix/reference/chronofix_linelist.md)
    - results for an individual: using
      [`chronofix_summarise_individual()`](https://epic-ic.github.io/chronofix/reference/chronofix_summarise_individual.md)
      and
      [`chronofix_plot_individual()`](https://epic-ic.github.io/chronofix/reference/chronofix_plot_individual.md)

``` r

library(chronofix)
```

## 1. Prepare the line list

### Example data

We illustrate `chronofix` using some example line list data simulated
with epidemiological pathways relevant to an Ebola Virus Disease
epidemic. In this line list each individual has a unique identifier `id`
and is allocated to a `group` which identifies the pathway for the
individual. The remaining columns represent the observed dates for
events. Some observed dates may be missing (recorded as `NA`) because
either the event is not relevant to the pathway of the group for that
individual, or because the date for a relevant event was not recorded.

``` r

data <- read.csv("example_data.csv")
head(data, 10)
#>    id              group      onset hospitalisation     report      death  discharge
#> 1   1  hospitalised-dead 2025-10-11            <NA> 2025-10-28 2025-10-28       <NA>
#> 2   2 hospitalised-alive 2025-09-06      2025-09-13 2025-09-17       <NA> 2025-10-05
#> 3   3 hospitalised-alive 2025-01-31      2025-02-07       <NA>       <NA> 2025-03-01
#> 4   4  hospitalised-dead 2025-03-03            <NA> 2025-03-15 2025-03-19       <NA>
#> 5   5  hospitalised-dead 2025-07-31      2025-05-07 2025-08-07 2025-08-14       <NA>
#> 6   6  hospitalised-dead 2025-11-24      2025-04-14 2025-12-05 2025-12-08       <NA>
#> 7   7     community-dead 2025-05-25            <NA> 2025-06-10 2025-06-06       <NA>
#> 8   8 hospitalised-alive 2025-02-22      2025-02-27       <NA>       <NA>       <NA>
#> 9   9    community-alive 2025-01-20            <NA> 2025-01-29       <NA>       <NA>
#> 10 10 hospitalised-alive       <NA>      2025-08-07       <NA>       <NA> 2025-12-24
```

### Preparing the data

The data can be prepared for use with `chronofix` with the
`chronofix_prepare_data` function. This allows users to specify

- `format` - the date format. The default is “%Y-%m-%d”
  (e.g. “2015-06-21”). For guidance on formats see
  [`help(strptime)`](https://rdrr.io/r/base/strptime.html).
- `id` - the name of the column to use for unique individual identifiers
  (defaults to `"id"`)
- `group` - the name of the column to use for groups (defaults to
  `"group"`)

``` r

data <- chronofix_prepare_data(data, format = "%Y-%m-%d", 
                               id = "id", group = "group")
```

If your line list data conforms to the defaults then it does not need to
run through this function to be ready for use (it will be checked
subsequently that the data are correctly set up for use).

## 2. Define the delays

### The delay map

In our example we assume that the events for the individuals in each
group are linked by delays as illustrated by the DAGs (directed acyclic
graphs) in this diagram.

![](figs/Four_pathways.png)

The information about the delays represented by the DAGs is communicated
to `chronofix` by a “delay map”. This is a data frame where each row
indicates a delay to be modelled. The delay map has the following
columns:

- `from` - the name of the event that the delay is from
- `to` - the name of the event that the delay is to
- `group` - a list column that indicates the group or groups that the
  delay is relevant to. A vector of group names in a cell indicates that
  the delay distribution (and its parameters) are shared between the
  specified groups.
- `distribution` - the name of the distribution for the delay. Currently
  supported options are `"gamma"` or `"log-normal"`.

In this vignette, groups are different epidemiological pathways (for
example, “hospitalised and died”), but they do not have to be. Different
groups can have exactly the same events and delays but be defined by
other attributes, such as age or location. Listing the same delay in
separate rows for each group gives each group its own delay estimates,
while listing several groups in a single row means they share one delay
distribution.

For our example here we construct a delay map based on the DAGs. We will
assume that the onset-to-report delay distribution is shared across all
groups (one row listing all four groups), while onset-to-hospitalisation
has different distributions for the “hospitalised-alive” and
“hospitalised-dead” groups (two separate rows). We additionally assume
that all delays are gamma-distributed, except for
hospitalisation-to-death and hospitalisation-to-discharge which are both
assumed to be log-normally distributed.

``` r

delay_map <- data.frame(
    from = c("onset", "onset", "onset",
             "hospitalisation", "onset", "hospitalisation"),
    to = c("report", "death", "hospitalisation",
           "discharge", "hospitalisation", "death"),
    group = I(list(c("community-alive", "community-dead",
                     "hospitalised-alive", "hospitalised-dead"),
                   "community-dead", "hospitalised-alive", "hospitalised-alive",
                   "hospitalised-dead", "hospitalised-dead")),
    distribution = c("gamma", "gamma", "gamma", "log-normal",
                     "gamma", "log-normal")
)
```

| from | to | group | distribution |
|:---|:---|:---|:---|
| onset | report | community-alive, community-dead, hospitalised-alive, hospitalised-dead | gamma |
| onset | death | community-dead | gamma |
| onset | hospitalisation | hospitalised-alive | gamma |
| hospitalisation | discharge | hospitalised-alive | log-normal |
| onset | hospitalisation | hospitalised-dead | gamma |
| hospitalisation | death | hospitalised-dead | log-normal |

## 3. Priors, initial values and MCMC settings

### What chronofix estimates

`chronofix` estimates the following parameters:

- the **probability of error**: the probability that any recorded date
  is wrong (shared across all dates)
- for each **gamma-distributed delay**: its **mean** and **shape**
- for each **log-normally distributed delay**: the **mean** and
  **precision** of the log delay

`chronofix` also estimates the true date of every event, but these do
not need priors or initial values to be set by the user.

### Priors

The prior distributions are set for each parameter using
[`chronofix_hyperparameters()`](https://epic-ic.github.io/chronofix/reference/chronofix_hyperparameters.md):

| Parameter | Prior Distribution | Arguments | Default |
|:---|:---|:---|:---|
| Probability of error | Beta | `prob_error_shape1`, `prob_error_shape2` | Beta(1, 1) |
| Gamma delay: shape | Gamma (shape, rate) | `gamma_shape_prior_shape`, `gamma_shape_prior_rate` | Gamma(1, 1) |
| Gamma delay: mean | Inverse-gamma (shape, scale) | `gamma_mean_prior_shape`, `gamma_mean_prior_scale` | Inverse-gamma(1, 1) |
| Log-normal delay: mean of log-delay | Normal (mean, precision) | `log_normal_meanlog_prior_mean`, `log_normal_meanlog_prior_precision` | Normal(0, 1) |
| Log-normal delay: precision of log-delay | Gamma (shape, rate) | `log_normal_precisionlog_prior_shape`, `log_normal_precisionlog_prior_rate` | Gamma(1, 1) |

``` r

hyperparameters <- chronofix_hyperparameters(
  prob_error_shape1 = 1,
  prob_error_shape2 = 1,
  gamma_shape_prior_shape = 1,
  gamma_shape_prior_rate = 1,
  gamma_mean_prior_shape = 1,
  gamma_mean_prior_scale = 1,
  log_normal_meanlog_prior_mean = 0,
  log_normal_meanlog_prior_precision = 1,
  log_normal_precisionlog_prior_shape = 1,
  log_normal_precisionlog_prior_rate = 1
)
```

Or, as the above uses the default parameters, you can simply run:

``` r

hyperparameters <- chronofix_hyperparameters()
```

### Initial values

To set the MCMC starting values for each parameter, use
`chronofix_mcmc_initial`.

``` r

initial <- chronofix_mcmc_initial(
  initial_delay_shape = 1,          # gamma delays: shape
  initial_delay_mean = 5,           # gamma delays: mean
  initial_delay_meanlog = 1,        # log-normal delays: mean of log-delay
  initial_delay_precisionlog = 1,   # log-normal delays: precision of log-delay
  initial_prob_error = 0.1          # probability of error
)
```

The initial delay distributions are also used to choose starting values
for the true dates (see `lower_quantile` and `upper_quantile` in MCMC
settings). If the MCMC has converged, results should not depend on the
initial values, so they only need to be roughly plausible.

### MCMC settings

We set up control parameters for the MCMC using
`chronofix_mcmc_control`.

``` r

control <- chronofix_mcmc_control(
  # length and number of chains
  n_steps = 1000,
  burnin = 500,
  thinning_factor = 2,
  n_chains = 4,
  # running the chains
  parallel = TRUE,
  n_workers = 2,
  progress = NULL,
  # initialising the true dates
  lower_quantile = 0.01,
  upper_quantile = 0.99,
  # allowed range of true dates
  earliest_possible_date = NULL,
  latest_possible_date = NULL,
  date_buffer = 30
)
```

Here we can set:

- **Length and number of chains:**
  - `n_steps`: the number of steps to run
  - `burnin`: the number of initial steps to be discarded as burn-in
  - `thinning_factor`: every nth step to keep after burn-in

  Here, 4 chains × (1,000 − 500) / 2 gives 1,000 posterior samples.
  These are short runs so that the vignette builds quickly, but real
  analyses usually need longer chains (see “check convergence” below).
- **Running the chains:**
  - `parallel`: whether chains are run in parallel or not
  - `n_workers`: the number of parallel workers (e.g. cores) to use
  - `progress`: controls the progress bar
- **Initialising the true dates:**
  - `lower_quantile` and `upper_quantile`: the range of each initial
    delay distribution considered plausible when choosing starting
    values for the true dates
- **Allowed range of true dates:**
  - `date_buffer`: by default, true dates can fall this many days before
    the earliest or after the latest recorded date
  - `earliest_possible_date` and `latest_possible_date` set this date
    range directly instead (in YYYY-MM-DD format).

## 4. Fit the model

### Running the MCMC

When we have all our objects set up correctly, we run the MCMC using
`chronofix_mcmc`.

``` r

set.seed(1)
samples <- chronofix_mcmc(data, delay_map, 
                          hyperparameters = hyperparameters,
                          initial = initial,
                          control = control)
```

## 5. Check convergence

### Conversion to formats compatible with the `posterior` or `coda` packages

For MCMC diagnostics, we suggest using suitable functions from the
`posterior` or `coda` packages. We implement methods to allow conversion
of the `samples` object for these two packages.

For the `posterior` package you can use
[`posterior::as_draws_df`](https://mc-stan.org/posterior/reference/draws_df.html)
or
[`posterior::as_draws_array`](https://mc-stan.org/posterior/reference/draws_array.html)
to convert to `draws` objects and then use
e.g. [`posterior::summarise_draws`](https://mc-stan.org/posterior/reference/draws_summary.html)
to provide a table of summary statistics and MCMC diagnostics.

``` r

samples_df <- posterior::as_draws_df(samples)
  
posterior::summarise_draws(samples_df)
#> # A tibble: 13 × 10
#>    variable               mean  median     sd    mad     q5    q95  rhat ess_bulk ess_tail
#>    <chr>                 <dbl>   <dbl>  <dbl>  <dbl>  <dbl>  <dbl> <dbl>    <dbl>    <dbl>
#>  1 prob_error           0.0734  0.0703 0.0267 0.0263 0.0344  0.120 0.998    1104.    1085.
#>  2 delay1_shape         5.55    5.39   1.95   1.81   2.60    9.01  1.00      422.     651.
#>  3 delay1_mean         10.6    10.5    1.17   1.06   8.81   12.7   1.00      513.     718.
#>  4 delay2_shape         2.11    1.93   1.05   0.928  0.789   4.06  1.00      581.     880.
#>  5 delay2_mean         12.4    11.8    3.68   3.19   7.50   19.4   0.999     837.     901.
#>  6 delay3_shape         3.94    3.67   1.83   1.64   1.50    7.47  1.00      802.     806.
#>  7 delay3_mean          6.87    6.72   1.52   1.29   4.77    9.37  0.998     873.     915.
#>  8 delay4_meanlog       2.92    2.95   0.290  0.254  2.39    3.33  1.00      788.     789.
#>  9 delay4_precisionlog  2.74    2.37   1.64   1.41   0.735   5.95  1.01      548.     724.
#> 10 delay5_shape         2.87    2.65   1.51   1.43   0.921   5.71  1.01      511.     463.
#> 11 delay5_mean          5.87    5.64   1.87   1.74   3.25    9.25  1.00      492.     797.
#> 12 delay6_meanlog       2.14    2.17   0.267  0.234  1.68    2.52  1.00      620.     820.
#> 13 delay6_precisionlog  2.84    2.59   1.39   1.27   1.04    5.49  1.000     809.     890.
```

The `posterior` draws formats are also compatible with the `bayesplot`
package for creating e.g. trace or rank plots. Note the `full_chains`
object within a `chronofix_mcmc_samples` object is itself a
`chronofix_mcmc_samples` object, so we can convert this too. For
instance, we can create a trace plot of the full chains (with the
burn-in shaded in grey) and a rank plot of the samples.

``` r

full_chains_df <- posterior::as_draws_df(samples$full_chains)
bayesplot::color_scheme_set("viridis")
bayesplot::mcmc_trace(full_chains_df, n_warmup = control$burnin)
```

![](chronofix_files/figure-html/unnamed-chunk-13-1.png)

``` r

bayesplot::mcmc_rank_overlay(samples_df)
```

![](chronofix_files/figure-html/unnamed-chunk-13-2.png)

Trace plots should look like overlapping, well-mixed chains, and rank
plots for the different chains should overlap and be roughly flat. If
not, run the chains for longer.

If you prefer to use the `coda` package you can use
[`coda::as.mcmc.list`](https://rdrr.io/pkg/coda/man/mcmc.list.html) to
convert to an `mcmc.list` object. For example,
[`coda::effectiveSize()`](https://rdrr.io/pkg/coda/man/effectiveSize.html)
gives the effective sample size of each parameter, where larger values
are better.

``` r

samples_mcmc_list <- coda::as.mcmc.list(samples)

coda::effectiveSize(samples_mcmc_list)
#>          prob_error        delay1_shape         delay1_mean        delay2_shape         delay2_mean 
#>           1058.4669            424.8603            521.9781            604.8692            919.2325 
#>        delay3_shape         delay3_mean      delay4_meanlog delay4_precisionlog        delay5_shape 
#>            876.5538           1005.0221            732.2148            637.4098            651.5285 
#>         delay5_mean      delay6_meanlog delay6_precisionlog 
#>            489.3320            611.0299            798.5909
```

## 6. Results

### Delay estimates

To produce posterior summary statistics of the parameters of the delay
distributions, the `chronofix_summarise_delays` function produces a data
frame with rows for the mean and CV (coefficient of variation) for each
delay and additionally rows for native distribution parameters: shape
and scale for gamma-distributed delays or meanlog and sdlog for
log-normally distributed delays. For each parameter the summary
statistics are:

- `Posterior_Mean`
- `Posterior_Median`
- `Lower_95_CrI` and `Upper_95_CrI`: the lower and upper bounds of the
  95% credible interval

``` r

delay_summary <- chronofix_summarise_delays(samples)
knitr::kable(delay_summary)
```

| Group | Delay | Distribution | Parameter | Posterior_Mean | Posterior_Median | Lower_95_CrI | Upper_95_CrI |
|:---|:---|:---|:---|---:|---:|---:|---:|
| Community Alive, Community Dead, Hospitalised Alive, Hospitalised Dead | Onset to Report | Gamma | Mean | 10.570 | 10.518 | 8.537 | 13.181 |
| Community Alive, Community Dead, Hospitalised Alive, Hospitalised Dead | Onset to Report | Gamma | CV | 0.446 | 0.431 | 0.321 | 0.651 |
| Community Alive, Community Dead, Hospitalised Alive, Hospitalised Dead | Onset to Report | Gamma | Shape | 5.547 | 5.389 | 2.359 | 9.717 |
| Community Alive, Community Dead, Hospitalised Alive, Hospitalised Dead | Onset to Report | Gamma | Scale | 2.175 | 1.947 | 1.067 | 4.706 |
| Community Dead | Onset to Death | Gamma | Mean | 12.391 | 11.826 | 6.799 | 21.090 |
| Community Dead | Onset to Death | Gamma | CV | 0.756 | 0.720 | 0.466 | 1.203 |
| Community Dead | Onset to Death | Gamma | Shape | 2.108 | 1.929 | 0.691 | 4.614 |
| Community Dead | Onset to Death | Gamma | Scale | 7.552 | 6.131 | 2.333 | 21.391 |
| Hospitalised Alive | Onset to Hospitalisation | Gamma | Mean | 6.869 | 6.724 | 4.571 | 10.054 |
| Hospitalised Alive | Onset to Hospitalisation | Gamma | CV | 0.549 | 0.522 | 0.345 | 0.870 |
| Hospitalised Alive | Onset to Hospitalisation | Gamma | Shape | 3.936 | 3.672 | 1.320 | 8.396 |
| Hospitalised Alive | Onset to Hospitalisation | Gamma | Scale | 2.206 | 1.845 | 0.801 | 5.441 |
| Hospitalised Alive | Hospitalisation to Discharge | Log-Normal | Mean | 25.406 | 23.761 | 14.352 | 46.459 |
| Hospitalised Alive | Hospitalisation to Discharge | Log-Normal | CV | 0.848 | 0.724 | 0.399 | 2.188 |
| Hospitalised Alive | Hospitalisation to Discharge | Log-Normal | Meanlog | 2.917 | 2.947 | 2.257 | 3.428 |
| Hospitalised Alive | Hospitalisation to Discharge | Log-Normal | Sdlog | 0.696 | 0.649 | 0.384 | 1.325 |
| Hospitalised Dead | Onset to Hospitalisation | Gamma | Mean | 5.866 | 5.645 | 2.822 | 10.246 |
| Hospitalised Dead | Onset to Hospitalisation | Gamma | CV | 0.661 | 0.614 | 0.393 | 1.205 |
| Hospitalised Dead | Onset to Hospitalisation | Gamma | Shape | 2.875 | 2.652 | 0.688 | 6.475 |
| Hospitalised Dead | Onset to Hospitalisation | Gamma | Scale | 2.705 | 2.136 | 0.816 | 8.097 |
| Hospitalised Dead | Hospitalisation to Death | Log-Normal | Mean | 11.030 | 10.735 | 6.590 | 17.588 |
| Hospitalised Dead | Hospitalisation to Death | Log-Normal | CV | 0.758 | 0.686 | 0.418 | 1.516 |
| Hospitalised Dead | Hospitalisation to Death | Log-Normal | Meanlog | 2.138 | 2.166 | 1.534 | 2.588 |
| Hospitalised Dead | Hospitalisation to Death | Log-Normal | Sdlog | 0.653 | 0.621 | 0.402 | 1.093 |

#### Plotting the estimated delay distributions

[`chronofix_plot_delays()`](https://epic-ic.github.io/chronofix/reference/chronofix_plot_delays.md)
plots the estimated distribution of each delay. By default, panels are
arranged in rows according to the groups or combination of groups that
each delay applies to, as specified in the `group` column of the delay
map. Set `facet_by_group = FALSE` to show all delays in a single grid
instead.

In each panel, the dashed line is the posterior predictive density: the
delay distribution averaged over the posterior samples, which represents
our best estimate of the distribution of delays. Uncertainty around this
can be shown in two ways.

##### Ribbon style

With `plot_style = "ribbon"` (the default), the shaded area shows the
pointwise 95% credible interval of the density:

``` r

chronofix_plot_delays(samples, plot_style = "ribbon")
```

![](chronofix_files/figure-html/unnamed-chunk-16-1.png)

##### Spaghetti style

With `plot_style = "spaghetti"`, each faint line is the delay
distribution from a single posterior sample:

``` r

chronofix_plot_delays(samples, plot_style = "spaghetti")
```

![](chronofix_files/figure-html/unnamed-chunk-17-1.png)

Wider ribbons, or more spread-out lines, indicate greater uncertainty,
for example for delays in groups with fewer individuals.

##### Plot separately

By default, all panels share the same x-axis so that delays can be
compared directly. If you would prefer that each panel has its own
scale, set `share_x_axis = FALSE`. To plot only some delays or groups,
use `select_delay` (e.g. `select_delay = "onset to hospitalisation"`) or
`select_group` (e.g. `select_group = "hospitalised-alive"`).

``` r

chronofix_plot_delays(samples, select_delay = "onset to report", plot_style = "spaghetti")
```

![](chronofix_files/figure-html/unnamed-chunk-18-1.png)

### Reconstructed line list

[`chronofix_linelist()`](https://epic-ic.github.io/chronofix/reference/chronofix_linelist.md)
produces a reconstructed line list, saved as an xlsx (default) or csv
file. In it:

- missing dates are filled in with their most likely true date
- dates very likely to be wrong (posterior probability of error of at
  least 0.95) are replaced with their most likely true date
- dates that may be wrong are left unchanged but highlighted (possible
  error: 0.05–0.5; likely error: 0.5–0.95)

These thresholds can be changed with `error_thresholds`.

``` r

chronofix_linelist(samples, filename = "reconstructed_linelist.xlsx")
```

In the xlsx file, cells are colour coded by status (e.g. missing,
possible error, likely error or highly likely error), and a “Legend”
sheet explains the colours (colour coding is not available in csv
files).

There are two other optional arguments:

- `show_p_error = TRUE` shows the posterior probability of error for
  each recorded date in additional columns (hidden by default).
- `observed_dates_tab = TRUE` adds an “Observed Dates” sheet to xlsx
  files containing the original recorded dates, for comparison.

The function also returns the reconstructed line list as a data frame,
if you want to work with it in R.

### Results for an individual

You may want to take a closer look at the posterior estimated date
distributions for a given individual. This can be done using
`chronofix_summarise_individual`, using the unique `id` for the
individual that you want to summarise. This outputs a list, containing
sublists for each event relevant to the given individual’s group, these
sublists contain:

- `observed`: the observed date of that event for the individual.
- `prob_error`: the proportion of samples in which the observed date was
  flagged as an error. This will be `NA` if the observed date was
  missing.
- `estimated`: a data.frame listing the unique possible
  `Estimated dates` in the posterior samples, and the corresponding
  `Posterior weight`.

``` r

chronofix_summarise_individual(samples, id = 5)
#> ℹ id: 5
#> ℹ group: hospitalised-dead
#> $onset
#> $onset$prob_error
#> [1] 0.001
#> 
#> $onset$observed
#> [1] "2025-07-31"
#> 
#> $onset$estimated
#>   Estimated date Posterior weight
#> 1     2025-07-28            0.001
#> 2     2025-07-31            0.999
#> 
#> 
#> $hospitalisation
#> $hospitalisation$prob_error
#> [1] 1
#> 
#> $hospitalisation$observed
#> [1] "2025-05-07"
#> 
#> $hospitalisation$estimated
#>    Estimated date Posterior weight
#> 1      2025-07-31            0.021
#> 2      2025-08-01            0.060
#> 3      2025-08-02            0.097
#> 4      2025-08-03            0.113
#> 5      2025-08-04            0.126
#> 6      2025-08-05            0.116
#> 7      2025-08-06            0.106
#> 8      2025-08-07            0.102
#> 9      2025-08-08            0.092
#> 10     2025-08-09            0.066
#> 11     2025-08-10            0.047
#> 12     2025-08-11            0.033
#> 13     2025-08-12            0.015
#> 14     2025-08-13            0.005
#> 15     2025-08-14            0.001
#> 
#> 
#> $report
#> $report$prob_error
#> [1] 0.002
#> 
#> $report$observed
#> [1] "2025-08-07"
#> 
#> $report$estimated
#>   Estimated date Posterior weight
#> 1     2025-08-07            0.998
#> 2     2025-08-10            0.001
#> 3     2025-08-13            0.001
#> 
#> 
#> $death
#> $death$prob_error
#> [1] 0.004
#> 
#> $death$observed
#> [1] "2025-08-14"
#> 
#> $death$estimated
#>   Estimated date Posterior weight
#> 1     2025-08-08            0.001
#> 2     2025-08-11            0.001
#> 3     2025-08-14            0.996
#> 4     2025-08-16            0.001
#> 5     2025-08-19            0.001
```

Alternatively this information can be plotted with
`chronofix_plot_individual`.

``` r

chronofix_plot_individual(samples, id = 5)
```

![](chronofix_files/figure-html/unnamed-chunk-21-1.png)

## Other examples

### Grouping by other attributes

Groups do not have to be different epidemiological pathways. Here, all
individuals follow the same pathway (onset, report, hospitalisation and
discharge), but we want to know whether delays differ between younger
and older patients. We therefore define two groups by age, `"under-50"`
and `"50-plus"`, which share the same DAG.

``` r

data_age <- read.csv("example_data_age.csv")
head(data_age, 10)
#>    id    group      onset hospitalisation     report  discharge
#> 1   1  50-plus 2025-11-22      2025-11-29 2025-12-04 2025-12-13
#> 2   2  50-plus       <NA>      2025-11-28 2025-12-04       <NA>
#> 3   3 under-50       <NA>      2025-09-21 2025-09-20 2025-10-12
#> 4   4  50-plus 2025-04-28      2025-05-07 2025-05-07 2025-05-17
#> 5   5  50-plus 2025-06-09      2025-06-15       <NA> 2025-07-06
#> 6   6  50-plus       <NA>      2025-09-03 2025-09-08 2025-10-02
#> 7   7 under-50 2025-02-19      2025-02-25 2025-02-28       <NA>
#> 8   8  50-plus 2025-05-21      2025-05-28       <NA> 2025-06-07
#> 9   9 under-50 2025-10-07      2025-10-15       <NA>       <NA>
#> 10 10 under-50 2025-02-09      2025-02-17 2025-02-18 2025-03-08
```

In the delay map, each group gets its own row for every delay we want to
estimate separately. Here, onset-to-hospitalisation and
hospitalisation-to-discharge are estimated separately for each age
group, while onset-to-report is assumed to be the same for both, so both
groups are listed together in a single row.

``` r

delay_map_age <- data.frame(
  from = c("onset",
           "onset", "onset",
           "hospitalisation", "hospitalisation"),
  to = c("report",
         "hospitalisation", "hospitalisation",
         "discharge", "discharge"),
  group = I(list(c("50-plus", "under-50"),
                 "under-50", "50-plus",
                 "under-50", "50-plus")),
  distribution = c("gamma",
                   "gamma", "gamma",
                   "log-normal", "log-normal")
)
```

| from            | to              | group             | distribution |
|:----------------|:----------------|:------------------|:-------------|
| onset           | report          | 50-plus, under-50 | gamma        |
| onset           | hospitalisation | under-50          | gamma        |
| onset           | hospitalisation | 50-plus           | gamma        |
| hospitalisation | discharge       | under-50          | log-normal   |
| hospitalisation | discharge       | 50-plus           | log-normal   |

The model is then fitted in exactly the same way as before, and the
results report separate delay estimates for each age group.

``` r

samples_age <- chronofix_mcmc(data_age, delay_map_age,
                              hyperparameters = hyperparameters,
                              initial = initial,
                              control = control)
```

### Models without groups

It is possible that your line list data does not have groups, such that
for all individuals the same events are expected to occur and the same
DAG defines the modelled delays between the events.

In this case, the setup is simplified. We illustrate this using new
example line list data, where essentially all individuals have the same
events and DAG as the “hospitalised-alive” group above. Note that the
`data` does not have a `group` column.

``` r

data_no_groups <- read.csv("example_data_no_groups.csv")
head(data_no_groups, 10)
#>    id      onset hospitalisation     report  discharge
#> 1   1       <NA>      2025-11-29 2025-12-04       <NA>
#> 2   2 2025-07-06            <NA> 2025-12-24 2025-08-06
#> 3   3       <NA>      2025-12-05 2025-12-07 2025-12-19
#> 4   4 2025-06-14      2025-06-21       <NA> 2025-07-17
#> 5   5 2025-11-22      2025-11-30 2025-12-04 2025-12-19
#> 6   6 2025-02-13      2025-02-21       <NA>       <NA>
#> 7   7       <NA>            <NA> 2025-09-19 2025-09-30
#> 8   8 2025-06-09      2025-06-16       <NA> 2025-07-14
#> 9   9 2025-04-14      2025-04-21       <NA> 2025-05-05
#> 10 10 2025-01-13      2025-01-19 2025-01-18 2025-02-13
```

Likewise the delay map does not have a group column either.

``` r

delay_map_no_groups <- data.frame(
  from = c("onset", "onset", "hospitalisation"),
  to = c("report", "hospitalisation", "discharge"),
  distribution = c("gamma", "gamma", "log-normal")
)
```

Otherwise there is no difference in the setup resulting from the lack of
groups in the line list data.

``` r

samples_no_groups <- chronofix_mcmc(data_no_groups, delay_map_no_groups,
                                    hyperparameters = hyperparameters,
                                    initial = initial,
                                    control = control)
```
