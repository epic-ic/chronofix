date_to_int <- function(date, origin = "1970-01-01") {
  int <- as.integer(as.Date(date) - as.Date(origin))
  
  d <- dim(date)
  if (!is.null(d)) {
    int <- array(int, d)
  }
  
  int
}


int_to_date <- function(int, origin = "1970-01-01") {
  int + as.Date(origin)
}


data_frame_to_array <- function(df) {
  array(unlist(df), dim(df))
}


squote <- function(x) {
  sprintf("'%s'", x)
}


visFALSE <- function(x) {
  !is.na(x) & x == FALSE
}

#' Clean group names from delay map
#' @param raw_group The group element from a delay_map row
#' @noRd
clean_group_name <- function(raw_group) {
  raw_group <- as.character(raw_group)
  
  if (length(raw_group) == 1 && grepl("^c\\(", raw_group)) {
    raw_group <- gsub("^c\\(|\\)$", "", raw_group)
    raw_group <- gsub("[\"']", "", raw_group)
    raw_group <- trimws(strsplit(raw_group, ",")[[1]])
  }
  
  clean_group <- paste(raw_group, collapse = ", ")
  clean_group <- gsub("[-_]", " ", clean_group)
  
  tools::toTitleCase(clean_group)
}

#' Clean event names from delay map
#' @param raw_event The from/to element from a delay_map row
#' @noRd
clean_event_name <- function(raw_event) {
  clean_name <- gsub("[-_]", " ", as.character(raw_event))
  tools::toTitleCase(clean_name)
}

vnapply <- function(...) {
  vapply(..., FUN.VALUE = 1)
}

vcapply <- function(...) {
  vapply(..., FUN.VALUE = "")
}

suggested_package_status <- function(pkg) {
  status <- ifelse(pkg %in% loadedNamespaces(), "loaded", "missing")
  i <- status == "missing"
  if (any(i)) {
    status[i] <- ifelse(pkg[i] %in% .packages(TRUE), "installed", "missing")
  }
  set_names(status, pkg)
}


set_names <- function(x, nms) {
  if (length(nms) == 1 && length(x) != 1) {
    nms <- rep_len(nms, length(x))
  }
  names(x) <- nms
  x
}


get_r_rng_state <- function() {
  if (exists(".Random.seed", globalenv(), inherits = FALSE)) {
    get(".Random.seed", globalenv(), inherits = FALSE)
  } else {
    NULL
  }
}


is_testing <- function() {
  identical(Sys.getenv("TESTTHAT"), "true")
}

dir_create <- function(path) {
  dir.create(path, FALSE, TRUE)
}


callr_safe_result <- function(rs, grace = 2, dt = 0.1) {
  for (i in seq(0, grace, by = dt)) {
    if (!rs$is_alive()) {
      break
    }
    Sys.sleep(dt)
  }
  ## Failure here will throw and propagate nicely to the controlling
  ## process.
  rs$get_result()
}
