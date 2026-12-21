##################################
# ELC - Fast QC Chart HTML Report (Base R + Inline JS)
##################################

args <- commandArgs(trailingOnly = TRUE)
fig_height <- 540L

# 1. Session Setup
setup <- try(inbolimsintern::r_session_setup_fast(args), silent = TRUE)
if (inherits(setup, "try-error")) {
  stop("Problem with session setup: ", as.character(setup))
}

conn      <- setup$conn
call_id   <- setup$call_id
user_name <- setup$user_name
params    <- setup$params
on.exit(try(DBI::dbDisconnect(conn), silent = TRUE), add = TRUE)

# Helper to avoid repeating call_id / user_name / conn
log_db <- function(msg, status = "P") {
  inbolimsintern::write_db_log(
    message = msg, status = status,
    call_id = call_id, user_name = user_name, conn = conn
  )
}

# 2. Retrieve Arguments (Base R named lookup)
arg_map   <- stats::setNames(as.character(params$VALUE), as.character(params$ARG_NAME))
sqlfile   <- arg_map[["SQL_FILE"]]
htmlfile  <- arg_map[["HTML_FILE"]]
maxpoints <- suppressWarnings(as.integer(arg_map[["MAX_POINTS"]]))
if (is.na(maxpoints) || maxpoints <= 0L) maxpoints <- 30L

if (is.null(sqlfile) || is.null(htmlfile)) {
  log_db("Missing SQL_FILE or HTML_FILE parameter", "E")
  stop("Missing required parameters")
}

# 3. Import Data
log_db("Importing data ...", "P")
t0 <- proc.time()[["elapsed"]]

alldata <- tryCatch({
  sql_text <- inbolimsintern::read_sql_file_safe(sqlfile)
  DBI::dbGetQuery(conn, sql_text)
}, error = function(err) {
  log_db(paste("Data import failed:", err$message), "E")
  stop(err)
})

t_import <- proc.time()[["elapsed"]] - t0
log_db(sprintf("Data imported: %d rijen (%.2fs)", nrow(alldata), t_import), "P")

if (nrow(alldata) == 0L) {
  log_db("Geen QC data gevonden voor deze selectie", "E")
  stop("Query returned 0 rows")
}

# 4. Normalize both Micro (U+00B5) & Greek Mu (U+03BC) and split once in Base R
t1 <- proc.time()[["elapsed"]]
alldata$ANALYSIS    <- inbolimsintern::normalize_mu(alldata$ANALYSIS)
alldata$SAMPLE_NAME <- as.character(alldata$SAMPLE_NAME)
alldata$NAME        <- inbolimsintern::normalize_mu(alldata$NAME)
alldata$UNITS       <- inbolimsintern::normalize_mu(alldata$UNITS)
alldata$combi       <- paste(alldata$ANALYSIS, alldata$SAMPLE_NAME, alldata$NAME, sep = "---")

# Preserve deterministic (ANALYSIS, Component NAME, QC SAMPLE_NAME) order
first_rows     <- which(!duplicated(alldata$combi))
ord            <- order(alldata$ANALYSIS[first_rows],
                        alldata$NAME[first_rows],
                        alldata$SAMPLE_NAME[first_rows])
ordered_combis <- alldata$combi[first_rows[ord]]
split_list     <- split(alldata, factor(alldata$combi, levels = ordered_combis))

# 5. Prepare all QC datasets & Build HTML
log_db(sprintf("Processing %d QC charts ...", length(split_list)), "P")

combo_results <- tryCatch({
  lapply(split_list, inbolimsintern::elc_prepare_combo)
}, error = function(err) {
  log_db(paste("QC rule calculation failed:", err$message), "E")
  stop(err)
})

custom_css <- tryCatch(inbolimsintern::get_labware_css(), error = function(e) "")

tryCatch({
  inbolimsintern::render_qc_report_html(
    combo_results = combo_results,
    htmlfile      = htmlfile,
    fig_height    = fig_height,
    custom_css    = custom_css
  )
}, error = function(err) {
  log_db(paste("HTML save failed:", err$message), "E")
  stop(err)
})

t_render <- proc.time()[["elapsed"]] - t1
log_db(sprintf("QC charts saved (import: %.2fs, render+save: %.2fs)", t_import, t_render), "C")

if (interactive()) {
  utils::browseURL(htmlfile)
}
