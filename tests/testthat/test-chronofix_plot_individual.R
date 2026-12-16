test_that("chronofix_plot_individual requires samples to be chronofix_mcmc_samples", {
  expect_error(
    chronofix_plot_individual(
      samples = NULL, id = 1
    ),
    "Expected 'samples' to be a 'chronofix_mcmc_samples' object",
  )
})


test_that("chronofix_plot_individual requires samples to be chronofix_mcmc_samples", {
  mock_samples <- make_mock_samples()
  expect_error(
    chronofix_plot_individual(
      samples = mock_samples, id = 5000
    ),
    "No individual with `id` value of 5000",
  )
})


test_that("chronofix_plot_individual generates a correct standard ggplot", {
  mock_samples <- make_mock_samples()
  p <- chronofix_plot_individual(samples = mock_samples, id = 9)
  expect_s3_class(p, "ggplot")
})
