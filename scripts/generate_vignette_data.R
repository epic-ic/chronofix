set.seed(1)

## Setup and generate the main vignette data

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
  distribution = c("gamma", "gamma", "gamma", "log-normal",
                   "gamma", "log-normal")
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

## randomly reorder
k <- sample(seq_len(sum(n_per_group)), 40)
data <- data[k, ]
data$id <- seq_len(sum(n_per_group))

write.csv(data, "vignettes/example_data.csv", row.names = FALSE)


## Setup and generate the single group (hospitalised-alive) vignette data

set.seed(1)

delay_info_single <- data.frame(
  from = c("onset", "onset", "hospitalisation"),
  to = c("report", "hospitalisation", "discharge"),
  group = "community-alive",
  distribution = c("gamma", "gamma", "log-normal")
)

# Define the delay parameters data frame
delay_info_single$mean <- c(10, 7, 20)
delay_info_single$cv <- c(0.3, 0.2, 0.5)

# Define other parameters
n_per_group <- 40
error_params <- list(prop_missing_data = 0.2, prob_error = 0.05)
date_range <- as.integer(as.Date(c("2025-01-01", "2025-12-31")))
format <- "%Y-%m-%d"

sim_data_single <- chronofix_simulate_data(
  n_per_group = n_per_group,
  group_names = "community-alive",
  delay_info = delay_info_single,
  error_params = error_params,
  date_range = date_range,
  format = format
)

data_single <- sim_data_single$observed_data
data_single$group <- NULL

write.csv(data_single, 
          "vignettes/example_data_no_groups.csv", row.names = FALSE)

## Setup and generate the age-group vignette data

set.seed(1)

group_names_age <- c("50-plus", "under-50")

delay_info_age <- data.frame(
  from = c("onset", "onset", "onset", "hospitalisation", "hospitalisation"),
  to = c("report", "hospitalisation", "hospitalisation",
         "discharge", "discharge"),
  group = I(list(group_names_age,
                 group_names_age[1], group_names_age[2],
                 group_names_age[1], group_names_age[2])),
  distribution = c("gamma", "gamma", "gamma", "log-normal", "log-normal")
)

delay_info_age$mean <- c(10, 6, 9, 15, 22)
delay_info_age$cv <- c(0.3, 0.2, 0.2, 0.5, 0.5)

sim_data_age <- chronofix_simulate_data(
  n_per_group = c(20, 20),
  group_names = group_names_age,
  delay_info = delay_info_age,
  error_params = list(prop_missing_data = 0.2, prob_error = 0.05),
  date_range = as.integer(as.Date(c("2025-01-01", "2025-12-31"))),
  format = "%Y-%m-%d"
)

data_age <- sim_data_age$observed_data
k <- sample(seq_len(nrow(data_age)))
data_age <- data_age[k, ]
data_age$id <- seq_len(nrow(data_age))

write.csv(data_age, "vignettes/example_data_age.csv", row.names = FALSE)
