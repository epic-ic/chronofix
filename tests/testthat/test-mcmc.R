test_that("Can run mcmc with one chain", {
  set.seed(1)
  toy <- toy_data()
  data <- toy$data$observed_data
  delay_map <- toy$delay_map
  
  hyperparameters <- chronofix_hyperparameters()
  initial <- chronofix_mcmc_initial()
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 1)
  
  samples <- chronofix_mcmc(data, delay_map, hyperparameters, initial, control)
  
  expect_true(inherits(samples, "chronofix_mcmc_samples"))
  
  ## 2 parameters per delay plus prob_error
  expect_equal(dim(samples$pars), c(2 * nrow(delay_map) + 1, 50))
  ## 40 individuals x 5 dates x 50 samples
  expect_equal(dim(samples$augmented_data$error_indicators), c(40, 5, 50))
  expect_equal(dim(samples$augmented_data$estimated_dates), c(40, 5, 50))
})


test_that("Can run mcmc with multiple chains", {
  set.seed(1)
  toy <- toy_data()
  data <- toy$data$observed_data
  delay_map <- toy$delay_map
  
  hyperparameters <- chronofix_hyperparameters()
  initial <- chronofix_mcmc_initial()
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 3)
  
  samples <- chronofix_mcmc(data, delay_map, hyperparameters, initial, control)
  
  expect_true(inherits(samples, "chronofix_mcmc_samples"))
  
  ## 2 parameters per delay plus prob_error
  expect_equal(dim(samples$pars), c(2 * nrow(delay_map) + 1, 150))
  ## 40 individuals x 5 dates x 150 samples (3 chains of 50 samples)
  expect_equal(dim(samples$augmented_data$error_indicators), c(40, 5, 150))
  expect_equal(dim(samples$augmented_data$estimated_dates), c(40, 5, 150))
})


test_that("Can run mcmc in parallel", {
  set.seed(1)
  toy <- toy_data()
  data <- toy$data$observed_data
  delay_map <- toy$delay_map
  
  hyperparameters <- chronofix_hyperparameters()
  initial <- chronofix_mcmc_initial()
  
  set.seed(1)
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 2)
  samples <- chronofix_mcmc(data, delay_map, hyperparameters, initial, control)
  
  set.seed(1)
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 2,
                                    parallel = TRUE, n_workers = 2)
  samples2 <- chronofix_mcmc(data, delay_map, hyperparameters, initial, control)
  
  expect_identical(samples, samples2)
})


test_that("Can run mcmc with progress bar", {
  set.seed(1)
  toy <- toy_data()
  data <- toy$data$observed_data
  delay_map <- toy$delay_map
  
  hyperparameters <- chronofix_hyperparameters()
  initial <- chronofix_mcmc_initial()
  
  set.seed(1)
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 2,
                                    progress = "fancy")
  
  res <- evaluate_promise(
    chronofix_mcmc(data, delay_map, hyperparameters, initial, control))
  expect_match(res$messages, "Sampled 100 steps across 2 chains in",
               all = FALSE)
  
  set.seed(1)
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 2,
                                    parallel = TRUE, n_workers = 2,
                                    progress = "fancy")
  res <- evaluate_promise(
    chronofix_mcmc(data, delay_map, hyperparameters, initial, control))
  expect_match(res$messages, "Sampled 100 steps across 2 chains in",
               all = FALSE)
})


test_that("Can run mcmc with single group and single delay", {
  set.seed(1)
  toy <- toy_data(single_group = "community-alive")
  data <- toy$data$observed_data
  delay_map <- toy$delay_map
  
  hyperparameters <- chronofix_hyperparameters()
  initial <- chronofix_mcmc_initial()
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 3)
  
  samples <- chronofix_mcmc(data, delay_map, hyperparameters, initial, control)
  
  expect_true(inherits(samples, "chronofix_mcmc_samples"))
  
  ## 2 parameters per delay plus prob_error
  expect_equal(dim(samples$pars), c(2 * nrow(delay_map) + 1, 150))
  ## 10 individuals x 2 dates x 150 samples (3 chains of 50 samples)
  expect_equal(dim(samples$augmented_data$error_indicators), c(10, 2, 150))
  expect_equal(dim(samples$augmented_data$estimated_dates), c(10, 2, 150))
})


test_that("Can run mcmc with data prepared with chronofix_prepare_data", {
  set.seed(1)
  toy <- toy_data()
  data <- toy$data$observed_data
  delay_map <- toy$delay_map
  
  hyperparameters <- chronofix_hyperparameters()
  initial <- chronofix_mcmc_initial()
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 3)
  
  ## First run with the data with default id and group column names
  set.seed(1)
  samples <- chronofix_mcmc(data, delay_map, hyperparameters, initial, control)
  
  ## Now change the id and group column names
  names(data)[names(data) == "id"] <- "number"
  names(data)[names(data) == "group"] <- "set"
  
  ## Error produced without running chronofix_prepare_data
  expect_error(
    chronofix_mcmc(data, delay_map, hyperparameters, initial, control),
    "Did not find column `id` in `data`",
    fixed = TRUE)
  
  data <- chronofix_prepare_data(data, id = "number", group = "set")
  set.seed(1)
  samples2 <- chronofix_mcmc(data, delay_map, hyperparameters, initial, control)
  
  ## will be identical except for data
  samples$data <- NULL
  samples$full_chains$data <- NULL
  samples2$data <- NULL
  samples2$full_chains$data <- NULL
  expect_identical(samples, samples2)
})


test_that("chronofix_mcmc_control validates mcmc steps correctly", {
  expect_no_error(
    chronofix_mcmc_control(n_steps = 1000, burnin = 500, thinning_factor = 50))
  
  expect_error(
    chronofix_mcmc_control(n_steps = -1, burnin = 0, thinning_factor = 1),
    "'n_steps' must be at least 0")
  
  expect_error(
    chronofix_mcmc_control(n_steps = 10.5, burnin = 0, thinning_factor = 1),
    "Expected 'n_steps' to be integer")
  
  expect_error(
    chronofix_mcmc_control(n_steps = 1000, burnin = -1, thinning_factor = 1),
    "'burnin' must be at least 0")
  
  expect_error(
    chronofix_mcmc_control(n_steps = 1000, burnin = 0.5, thinning_factor = 1),
    "Expected 'burnin' to be integer")
  
  expect_error(
    chronofix_mcmc_control(n_steps = 1000, burnin = 2000, thinning_factor = 1),
    "'burnin' must be smaller than 'n_steps'")
  
  expect_error(
    chronofix_mcmc_control(n_steps = 1000, burnin = 0, thinning_factor = 0),
    "'thinning_factor' must be at least 1")
  
  expect_error(
    chronofix_mcmc_control(n_steps = 1000, burnin = 0, thinning_factor = 1.5),
    "Expected 'thinning_factor' to be integer")
  
  expect_error(
    chronofix_mcmc_control(n_steps = 1000, burnin = 0, thinning_factor = 3),
    "'thinning_factor' must be a divisor")
})


test_that("chronofix_mcmc requires correct inputs", {
  set.seed(1)
  toy <- toy_data()
  data <- toy$data$observed_data
  delay_map <- toy$delay_map
  
  hyperparameters <- chronofix_hyperparameters()
  initial <- chronofix_mcmc_initial()
  control <- chronofix_mcmc_control(n_steps = 50, n_chains = 3)
  
  expect_error(chronofix_mcmc(data, delay_map, NULL, initial, control),
               paste("Expected 'hyperparameters' to be a", 
                     "'chronofix_hyperparameters' object"))
  expect_error(chronofix_mcmc(data, delay_map, hyperparameters, NULL, control),
               paste("Expected 'initial' to be a", 
                     "'chronofix_mcmc_initial' object"))
  expect_error(chronofix_mcmc(data, delay_map, hyperparameters, initial, NULL),
               paste("Expected 'control' to be a", 
                     "'chronofix_mcmc_control' object"))
})
