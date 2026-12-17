##' Run MCMC
##'
##' @title Run MCMC
##'
##' @param data A `chronofix_data` object as prepared using
##'    [chronofix::chronofix_prepare_data]. Alternatively, a data.frame
##'    containing line list data with an `id` colum (containing unique individual
##'    identifiers), an optional `group` column (identifying the group for each
##'    individual if such groups exist) and the remaining columns featuring the
##'    dates of events in `"%Y-%m-%d"` format (e.g. `"2015-06-21"`). If your 
##'    data has a different column names for the id or group columns, or if it
##'    uses a different date format then your data should be prepared with
##'    [chronofix::chronofix_prepare_data].
##'
##' @param delay_map Delays information
##' 
##' @param hyperparameters A [chronofix::chronofix_hyperparameters] object which
##'   sets the hyperparameters of the prior distributions of the parameters
##'
##' @param initial A [chronofix::chronofix_mcmc_initial] object which sets the
##'   initial values for the parameters
##' 
##' @param control A [chronofix::chronofix_mcmc_control] object which controls
##'   how the MCMC is run
##'
##' @return A `chronofix_mcmc_samples` object. This is a list containing:
##' 
##'  * `data`: the input `data`
##'  
##'  * `delay_map`: the input `delay_map`
##'   
##'  * `pars`: a 2d array with (named) rows representing fitted parameters and
##'    columns representing samples (after removal of burn-in, thinning and
##'    combining chains), such that `pars[i, j]` is the fitted 
##'    estimate of the `i`th parameter from the `j`th sample
##'
##' * `density`: a vector of the log-posterior densities where `density[j]` is
##'   the log-posterior density of the `j`th sample
##'
##' * `augmented_data`: a list of two 3d arrays, `estimated_dates` and
##'   `error_indicators`. For the `i`th individual, `j`th event and `k`th 
##'   sample, `estimated_dates[i, j, k]` is the estimated true date and 
##'   `error_indicators[i, j, k]` is the error indicator (`TRUE` means the 
##'   observed date is flagged as an error, `FALSE` means the observed date
##'   is flagged as correct, `NA` means the observed date is missing)
##'   
##' * `full_chains`: a `chronofix_mcmc_samples` object itself, in which `pars`
##'   is a 3d array where `pars[i, j, k]` is the fitted estimate of the `i`th
##'   parameter from the `j`th sample of the `k`th chain, and `density` is a 2d
##'   array such that `density[j, k]` is the posterior log-density of the `j`th
##'   sample from the `k`th chain. These are provided so that e.g. full-chain
##'   diagnostics can be calculated or traceplots or ranplots can be produced
##'   for the full chains. The `augmented_data` and `full_chain` objects
##'   within this are NULL.
##'
##' @export
chronofix_mcmc <- function(data,
                           delay_map,
                           hyperparameters = chronofix_hyperparameters(),
                           initial = chronofix_mcmc_initial(),
                           control = chronofix_mcmc_control()) {
  
  assert_is(hyperparameters, "chronofix_hyperparameters")
  assert_is(initial, "chronofix_mcmc_initial")
  assert_is(control, "chronofix_mcmc_control")
  
  data <- chronofix_prepare_data(data)
  
  model <- chronofix_model(data, delay_map, hyperparameters, control)
  
  pars_initial <- mcmc_pars_initialise(model, initial)
  pars <- matrix(pars_initial, length(model$parameters), 
                 control$n_chains)
  
  parameters <- model$parameters
  
  rng <- initial_rng(control$n_chains)
  
  runner <- if (control$parallel) 
    runner_callr(control$n_workers, control$progress) else
      runner_serial(control$progress)
  res <- runner$run(pars, model, control, rng)
  
  samples <- combine_chains(res, data, delay_map)
  
  samples <- flatten_chains(samples)
  
  ## Add row names to the augmented data
  id <- attr(data, "id")
  group <- attr(data, "group")
  rownames(samples$augmented_data$estimated_dates) <- data[[id]]
  colnames(samples$augmented_data$estimated_dates) <- 
    setdiff(names(data), c(id, group))
  rownames(samples$augmented_data$error_indicators) <- data[[id]]
  colnames(samples$augmented_data$error_indicators) <- 
    setdiff(names(data), c(id, group))
  
  samples
  
}

##' Setup control parameters for use with [chronofix_mcmc]
##'
##' @title Setup control parameters
##'
##' @param n_steps The number of steps to run in each MCMC chain
##' 
##' @param burnin The number of steps at the beginning of each chain to discard
##'   as burnin
##'
##' @param thinning_factor A thinning factor applied to the chains. If given,
##'   every`thinning_factor`'th step is retained 
##'
##' @param n_chains The number of chains to run
##' 
##' @param parallel Logical, indicating whether or not to run chains in parallel
##'
##' @param n_workers Number of workers to use for parallelisation when 
##'   `parallel = TRUE`. Ideally should be a divisor of `n_chains` (optimally 
##'   it should be equal to `n_chains`), but should not be more than the number
##'   of cores available on your computer.
##' 
##' @param progress Optional logical, indicating if we should print a
##'   progress bar while running.  If `NULL`, we use the value of the
##'   option `chronofix.progress` if set, otherwise we show the progress
##'   bar (as it is typically wanted).  Alternatively, you can provide
##'   a string indicating the progress bar type.  Options are `fancy`
##'   (equivalent to `TRUE`), `none` (equivalent to `FALSE`) and
##'   `simple` (a very simple text-mode progress indicator designed to
##'   play nicely with logging; it does not use special codes to clear
##'   the line).
##'
##' @param lower_quantile Lower quantile used for initialisation of true dates
##' 
##' @param upper_quantile Upper quantile used for initialisation of true dates
##' 
##' @param earliest_possible_date The earliest possible date (in YYYY-MM-DD 
##'   format). Dates will not be estimated as occurring earlier than this date.
##'   If `NULL` (the default), then it will be determined by the 
##'   earliest date in the data and `date_buffer`.
##'   
##' @param latest_possible_date The latest possible date (in YYYY-MM-DD 
##'   format). Dates will not be estimated as occurring later than this date.
##'   If `NULL` (the default), then it will be determined by the latest
##'   date in the data and `date_buffer`.
##'   
##' @param date_buffer The date buffer in terms of days to determine the
##'   earliest and/or latest possible dates from the data. If 
##'   `earliest_possible_date` is not specified then the earliest possible date
##'   will be taken as `date_buffer` days before the earliest date in the data.
##'   Similarly, if `latest_possible_date` is not specified then the latest
##'   possible date will be taken as `date_buffer` days after the latest date in
##'   the data.
##' 
##' @return List of control parameters
##'
##' @export
chronofix_mcmc_control <- function(n_steps = 1000,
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
                                   date_buffer = 30) {
  
  validate_mcmc_steps(n_steps, burnin, thinning_factor)
  
  control <- list(n_steps = n_steps,
                  burnin = burnin,
                  thinning_factor = thinning_factor,
                  n_chains = n_chains,
                  parallel = parallel,
                  n_workers = n_workers,
                  progress = progress,
                  lower_quantile = lower_quantile,
                  upper_quantile = upper_quantile,
                  earliest_possible_date = earliest_possible_date,
                  latest_possible_date = latest_possible_date,
                  date_buffer = date_buffer)
  
  class(control) <- "chronofix_mcmc_control"
  control
  
}


validate_mcmc_steps <- function(n_steps, burnin, thinning_factor,
                                call = parent.frame()) {
  assert_scalar_size(n_steps, call = call)
  assert_scalar_size(burnin, allow_zero = TRUE, call = call)
  if (burnin >= n_steps) {
    cli::cli_abort("'burnin' must be smaller than 'n_steps'",
                   arg = "burnin", call = call)
  }
  assert_scalar_size(thinning_factor, allow_zero = FALSE, call = call)
  if ((n_steps - burnin) %% thinning_factor != 0) {
    cli::cli_abort(
      "'thinning_factor' must be a divisor of ('n_steps' - 'burnin')",
      call = call)
  }
}

##' Setup initial parameter values for use with [chronofix_mcmc]
##'
##' @title Setup initial parameter values
##'
##' @param initial_delay_shape The initial value for the shape parameter of
##'   gamma-distributed delays
##' 
##' @param initial_delay_mean The initial value for the mean of
##'   gamma-distributed delays
##'
##' @param initial_delay_meanlog The initial value for the mean on the log-scale
##'   of log-normal-distributed delays
##'
##' @param initial_delay_precisionlog The initial value for the precision on the
##'  log-scale of log-normal-distributed delays
##'
##' @param initial_prob_error The initial value for the probability of error  
##' 
##' @return A `chronofix_mcmc_initial` object
##'
##' @export
chronofix_mcmc_initial <- function(initial_delay_shape = 1,
                                   initial_delay_mean = 5,
                                   initial_delay_meanlog = 1,
                                   initial_delay_precisionlog = 1,
                                   initial_prob_error = 0.1) {
  
  initial <- list(initial_delay_shape = initial_delay_shape,
                  initial_delay_mean = initial_delay_mean,
                  initial_delay_meanlog = initial_delay_meanlog,
                  initial_delay_precisionlog = initial_delay_precisionlog,
                  initial_prob_error = initial_prob_error)
  
  class(initial) <- "chronofix_mcmc_initial"
  initial
}


mcmc_pars_initialise <- function(model, initial) {
  
  pars_initial <- numeric(length(model$parameters))
  pars_initial[model$parameters == "prob_error"] <- initial$initial_prob_error
  pars_initial[endsWith(model$parameters, "shape")] <- 
    initial$initial_delay_shape
  pars_initial[endsWith(model$parameters, "mean")] <- initial$initial_delay_mean
  pars_initial[endsWith(model$parameters, "meanlog")] <- 
    initial$initial_delay_meanlog
  pars_initial[endsWith(model$parameters, "precisionlog")] <- 
    initial$initial_delay_precisionlog
  
  pars_initial
}


initial_rng <- function(n_chains, seed = NULL) {
  lapply(rng_distributed_state(n_nodes = n_chains, seed = seed),
         function(s) monty::monty_rng_create(seed = s))
}


rng_distributed_state <- function(seed = NULL, n_nodes = 1L) {
  rng <- monty::monty_rng_create(seed = seed)
  ret <- vector("list", n_nodes)
  for (i in seq_len(n_nodes)) {
    ret[[i]] <- monty::monty_rng_state(rng)
    if (i < n_nodes) {
      monty::monty_rng_long_jump(rng)
    }
  }
  ret
}


##' @importFrom abind abind
combine_chains <- function(res, data, delay_map) {
  
  history <- lapply(res, "[[", "history")
  pars <- abind::abind(lapply(history, "[[", "pars"), along = 3)
  density <- abind::abind(lapply(history, "[[", "density"), along = 2)
  
  initial <- abind::abind(lapply(res, "[[", "initial"), along = 2)
  
  augmented_data <- lapply(history, "[[", "augmented_data")
  estimated_dates <- 
    abind::abind(lapply(augmented_data, "[[", "estimated_dates"), along = 4)
  error_indicators <- 
    abind::abind(lapply(augmented_data, "[[", "error_indicators"), along = 4)
  augmented_data <- list(estimated_dates = estimated_dates,
                         error_indicators = error_indicators)
  
  full_chains <- lapply(history, "[[", "full_chains")
  pars_full <- abind::abind(lapply(full_chains, "[[", "pars"), along = 3)
  density_full <- abind::abind(lapply(full_chains, "[[", "density"), along = 2)
  full_chains <- chronofix_samples(pars_full, density_full, initial, data,
                                   delay_map)
  
  
  chronofix_samples(pars, density, initial, data, delay_map, 
                    augmented_data, full_chains)
}


flatten_chains <- function(samples) {
  d <- dim(samples$pars)
  par_nms <- rownames(samples$pars)
  n_pars <- d[[1]]
  n_samples <- d[[2]]
  n_chains <- d[[3]]
  
  chain <- rep(seq_len(n_chains), each = n_samples)
  
  samples$pars <- array(samples$pars, c(n_pars, n_samples * n_chains),
                        dimnames = list(par_nms, NULL))
  samples$density <- c(samples$density)
  samples$augmented_data$estimated_dates <-
    array(samples$augmented_data$estimated_dates,
          c(dim(samples$augmented_data$estimated_dates)[1:2],
            n_samples * n_chains))
  samples$augmented_data$error_indicators <-
    array(samples$augmented_data$error_indicators,
          c(dim(samples$augmented_data$error_indicators)[1:2],
            n_samples * n_chains))
  
  attr(samples, "chain") <- chain
  
  samples
}


chronofix_samples <- function(pars, density, initial, data, delay_map,
                              augmented_data = NULL, full_chains = NULL,
                              flatten_chains = FALSE) {
  rownames(initial) <- rownames(pars)
  samples <- list(pars = pars,
                  density = density,
                  initial = initial,
                  data = data,
                  delay_map = delay_map,
                  augmented_data = augmented_data,
                  full_chains = full_chains)
  class(samples) <- "chronofix_mcmc_samples"
  samples
}
