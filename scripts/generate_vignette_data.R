set.seed(1)

group_names <- c("community-alive", "community-dead",
                 "hospitalised-alive", "hospitalised-dead")

delay_info <- data.frame(
  from = c("onset", "onset", "onset",
           "hospitalisation", "onset", "hospitalisation"),
  to = c("report", "death", "hospitalisation",
         "discharge", "hospitalisation", "death"),
  group = I(list(
    group_names,      ## all groups
    group_names[2],   ## community-dead
    group_names[3],   ## hospitalised-alive
    group_names[3],   ## hospitalised-alive
    group_names[4],   ## hospitalised-dead
    group_names[4]    ## hospitalised-dead
  )),
  distribution = c("gamma", "gamma", "gamma", "gamma",
                   "log-normal", "log-normal")
)

# Define the delay parameters data frame
delay_info$mean <- c(10, 15, 7, 20, 7, 12)
delay_info$cv <- c(0.3, 0.4, 0.2, 0.5, 0.2, 0.3)

# Define other parameters
n_per_group <- rep(10, length(unique(delay_info$group)))
error_params <- list(prop_missing_data = 0.2, prob_error = 0.05)
date_range <- as.integer(as.Date(c("2025-01-01", "2025-12-31")))
format <- "%Y-%m-%d"

sim_data <- chronofix_simulate_data(
  n_per_group = n_per_group,
  group_names = group_names,
  delay_info = delay_info,
  error_params = error_params,
  date_range = date_range,
  format = format
)

data <- sim_data$observed_data

write.csv(data, "vignettes/example_data.csv", row.names = FALSE)
