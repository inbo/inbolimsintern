# =====================================================================
# R/r_session_setup_fast.R
# Fast startup wrapper without dplyr or Pandoc lookups.
# =====================================================================

#' Initialize LIMS R session with minimal package overhead
#'
#' @param args Character vector of command-line arguments: `c(odbc, call_id, user)`.
#' @return Named list with `conn`, `user_name`, `call_id`, `params`, and `env`.
#' @export
r_session_setup_fast <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (length(args) < 3L) {
    stop("At least 3 arguments required: odbc, call_id, user")
  }

  odbc      <- as.character(args[1])
  call_id   <- as.numeric(args[2])
  user_name <- as.character(args[3])

  # Base R replacement for dplyr::case_when() so dplyr never needs to load
  env_name <- if (grepl("PRD", odbc, fixed = TRUE)) {
    "PRD"
  } else if (grepl("UAT", odbc, fixed = TRUE)) {
    "UAT"
  } else if (grepl("DEV", odbc, fixed = TRUE)) {
    "DEV"
  } else {
    "UNKNOWN"
  }

  get_current_environment(env_name)
  load_encrypted_renviron()

  conn <- limsdb_connect(env = env_name)

  # Immediate DB log milestone so LabWare UI knows R has started
  write_db_log(
    message   = "R session setup successful",
    status    = "P",
    conn      = conn,
    call_id   = call_id,
    user_name = user_name
  )

  params <- read_db_arguments(conn, call_id)

  list(
    conn      = conn,
    user_name = user_name,
    call_id   = call_id,
    params    = params,
    env       = env_name
  )
}
