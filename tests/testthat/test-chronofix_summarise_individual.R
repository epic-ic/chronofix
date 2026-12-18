test_that("chronofix_summarise_individual requires samples to be chronofix_mcmc_samples", {
  expect_error(
    chronofix_summarise_individual(
      samples = NULL, id = 1
    ),
    "Expected 'samples' to be a 'chronofix_mcmc_samples' object",
  )
})


test_that("chronofix_summarise_individual requires samples to be chronofix_mcmc_samples", {
  mock_samples <- make_mock_samples()
  expect_error(
    chronofix_summarise_individual(
      samples = mock_samples, id = 5000
    ),
    "No individual with `id` value of 5000",
  )
})


test_that("chronofix_summarise_individual returns posterior individual summaries", {
  mock_samples <- make_mock_samples()
  
  ## individual is community-dead
  res <- suppressMessages(chronofix_summarise_individual(mock_samples, 9))
  expect_equal(names(res), c("onset", "report", "death"))
  
  expect_equal(res$onset$prob_error, 0.5)
  expect_equal(res$onset$observed, as.character(mock_samples$data$onset[9]))
  
  estimated_dates <- 
    data.frame(Estimated_date = 
                 as.character(mock_samples$data$onset[9] + c(0, 1, 2)),
               Posterior_weight = c(0.5, 0.25, 0.25))
  names(estimated_dates) <- c("Estimated date", "Posterior weight")
  expect_equal(res$onset$estimated, estimated_dates)
})
