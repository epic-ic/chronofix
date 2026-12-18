##' Summarise the estimated dates for an individual
##'
##' @title Summarise an individual
##'
##' @param samples A `chronofix_mcmc_samples` object as generated
##'   by `chronofix_mcmc()`
##'   
##' @param id The id of the individual to be summarised
##' 
##' @return A list summarising the posterior estimates for the given individual.
##'   The list will contain sublists named for each event relevant to the
##'   individual's group, with these sublists containing for that event for the
##'   given individual:
##'   
##'  * `observed`: the observed date in the date format used in your data.
##'
##' * `prob_error`: the proportion of samples in which the observed date was
##'   flagged as an error. This will be `NA` if the observed date was missing.
##'
##' * `estimated`: a data.frame with columns `Estimated dates`, listing the
##'   unique possible estimated true dates in the posterior samples, and 
##'   `Posterior weight`, containing the posterior weights corresponding to each
##'   possible estimated true date
##'   
##' @export
chronofix_summarise_individual <- function(samples, id) {
  
  assert_is(samples, "chronofix_mcmc_samples")
  
  id_col <- attr(samples$data, "id")
  group_col <- attr(samples$data, "group")
  format <- attr(samples$data, "format")
  
  which_id <-  which(samples$data[[id_col]] == id)
  if (length(which_id) == 0) {
    cli::cli_abort("No individual with {.col {id_col}} value of {.val {id}}")
  }
  
  cli::cli_alert_info(paste0(id_col, ": ", id))
  
  if (!is.null(group_col)) {
    group <- samples$data[[group_col]][which_id]
    cli::cli_alert_info(paste0(group_col, ": ", group))
  }
  
  error_indicators <- 
    samples$augmented_data$error_indicators[as.character(id), , ]
  relevant_dates <- rownames(error_indicators)[!is.na(error_indicators[, 1])]
  
  f <- function(date) {
    prob_error <- sum(error_indicators[date, ]) / ncol(error_indicators)
    
    observed_date <- 
      format(as.Date(samples$data[[date]][which_id]), format = format)
    
    estimated_dates <- 
      floor(samples$augmented_data$estimated_dates[as.character(id), date, ])
    tab <- table(as.Date(estimated_dates))
    tab <- as.data.frame(tab / sum(tab))
    tab[, 1] <- format(as.Date(tab[, 1]), format = format)
    names(tab) <- c("Estimated date", "Posterior weight")
    
    list(prob_error = prob_error,
         observed = observed_date,
         estimated = tab)
  }
  
  x <- lapply(relevant_dates, f)
  names(x) <- relevant_dates
  
  x
}
