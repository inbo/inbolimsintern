##################################
# ELC - Make QC Chart HTML Report (Parameter-Driven, Base R + JS)
##################################

args <- commandArgs(trailingOnly = TRUE)
fig_height <- 540L

# 1. Fast session setup (no dplyr, no Pandoc lookup)
setup <- try(inbolimsintern::r_session_setup_fast(args), silent = TRUE)
if (inherits(setup, "try-error")) {
  stop("Problem with session setup: ", as.character(setup))
}

conn      <- setup$conn
call_id   <- setup$call_id
user_name <- setup$user_name
params    <- setup$params
on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

log_db <- function(msg, status = "P") {
  inbolimsintern::write_db_log(
    message = msg, status = status,
    call_id = call_id, user_name = user_name, conn = conn
  )
}

# 2. Extract parameters into a named character vector
arg_map   <- stats::setNames(as.character(params$VALUE), as.character(params$ARG_NAME))
htmlfile  <- arg_map[["HTML_FILE"]]
maxpoints <- suppressWarnings(as.integer(arg_map[["MAX_POINTS"]]))
if (is.na(maxpoints) || maxpoints <= 0L) maxpoints <- 30L

if (is.null(htmlfile) || !nzchar(htmlfile)) {
  log_db("Missing HTML_FILE parameter in C_RSCRIPT_ARGS", "E")
  stop("Missing HTML_FILE")
}

# 3. Construct SQL from package template (with legacy SQL_FILE fallback if needed)
t0 <- proc.time()[["elapsed"]]
sql_text <- tryCatch({
  if (!is.null(arg_map[["ANALYSIS"]]) && !is.null(arg_map[["COMPONENTS"]])) {
    comps <- strsplit(arg_map[["COMPONENTS"]], "|||", fixed = TRUE)[[1]]
    rendered_sql <- inbolimsintern::build_qc_sql_from_template(
      conn       = conn,
      analysis   = arg_map[["ANALYSIS"]],
      components = comps,
      earliest   = arg_map[["EARLIEST"]],
      latest     = arg_map[["LATEST"]],
      maxpoints  = maxpoints
    )
    # Save rendered SQL into C_RSCRIPT_ARGS so any CALL_ID can be inspected in SSMS
    try(DBI::dbExecute(
      conn,
      "INSERT INTO C_RSCRIPT_ARGS (CALL_ID, CALL_FUN, ARG_NAME, VALUE) VALUES (?, 'ELC_QC_CHART', 'EXECUTED_SQL', ?);",
      params = list(call_id, rendered_sql)
    ), silent = TRUE)
    rendered_sql
  } else if (!is.null(arg_map[["SQL_FILE"]]) && file.exists(arg_map[["SQL_FILE"]])) {
    paste(readLines(arg_map[["SQL_FILE"]], warn = FALSE), collapse = "\n")
  } else {
    stop("Neither (ANALYSIS + COMPONENTS) nor valid SQL_FILE found in C_RSCRIPT_ARGS.")
  }
}, error = function(err) {
  log_db(paste("SQL construction failed:", err$message), "E")
  stop(err)
})

# 4. Execute SQL query directly against SQL Server
log_db("Importing data ...", "P")
alldata <- tryCatch({
  DBI::dbGetQuery(conn, sql_text)
}, error = function(err) {
  log_db(paste("Data import failed:", err$message), "E")
  stop(err)
})

t_import <- proc.time()[["elapsed"]] - t0
log_db(sprintf("Data imported: %d rijen (%.2fs)", nrow(alldata), t_import), "P")

if (nrow(alldata) == 0L) {
  log_db("Geen QC resultaten gevonden voor deze selectie.", "E")
  stop("Query returned 0 rows")
}

# 5. Evaluate rules and render self-contained HTML (explicitly js_html mode)
t1 <- proc.time()[["elapsed"]]
custom_css <- tryCatch(inbolimsintern::get_labware_css(), error = function(e) "")

tryCatch({
  inbolimsintern::generate_qc_charts(
    alldata     = alldata,
    output_mode = "js_html",
    htmlfile    = htmlfile,
    fig_height  = fig_height,
    custom_css  = custom_css
  )
}, error = function(err) {
  log_db(paste("HTML report generation failed:", err$message), "E")
  stop(err)
})

t_render <- proc.time()[["elapsed"]] - t1
log_db(sprintf("QC charts saved (SQL: %.2fs, R+HTML: %.2fs)", t_import, t_render), "C")
