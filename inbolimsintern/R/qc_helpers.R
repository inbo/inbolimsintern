# =====================================================================
# R/qc_helpers.R
# Low-level Base R helpers for mu normalization, CLAMP_LOW parsing,
# HTML escaping, color conversion, and SQL template rendering.
# =====================================================================

#' Normalize Micro Sign (U+00B5), Greek Small Mu (U+03BC), and Windows-1252 0xB5
#'
#' Why this deviates from simple gsub():
#' 1. LabWare LIMS / Citrix often outputs ANSI Windows-1252 raw byte 0xB5.
#'    In R 4.2+ (UTF-8), gsub() crashes on invalid UTF-8 bytes unless repaired via iconv().
#' 2. Lab users may type keyboard micro (U+00B5) or paste Greek mu (U+03BC).
#' 3. Using intToUtf8() keeps this .R file pure 7-bit ASCII across all Windows locales.
#'
#' @param x Character vector to normalize.
#' @param replacement Replacement string (default `"u"`).
#' @return Normalized UTF-8 character vector.
#' @export
normalize_mu <- function(x, replacement = "u") {
  if (is.null(x) || !length(x)) return(x)
  x <- as.character(x)

  # Detect strings containing invalid UTF-8 byte sequences (such as raw 0xB5)
  bad <- !is.na(x) & is.na(iconv(x, from = "UTF-8", to = "UTF-8"))
  if (any(bad)) {
    x[bad] <- iconv(x[bad], from = "Windows-1252", to = "UTF-8", sub = "byte")
  }

  # Promote native latin1/Windows-1252 strings to UTF-8
  x <- enc2utf8(x)

  # Build regex dynamically from code points: U+00B5 (micro), U+03BC (Greek mu),
  # plus literal fallback tokens produced by iconv(sub="byte") or non-UTF-8 print()
  mu_micro <- intToUtf8(0x00B5L)
  mu_greek <- intToUtf8(0x03BCL)
  pattern  <- paste0("(", mu_micro, "|", mu_greek, "|<b5>|<U\\+00[bB]5>|<U\\+03[bB][cC]>)")

  gsub(pattern, replacement, x, perl = TRUE)
}

#' Extract numeric reporting limit from LabWare COMPONENT.CLAMP_LOW
#'
#' Handles strings like "<0.10", "< 0,05", "<=1.5", or plain "0.2".
#'
#' @param x Character or numeric vector of CLAMP_LOW values.
#' @return Numeric vector (NA_real_ where no valid number is present).
#' @export
parse_clamp_low <- function(x) {
  if (is.null(x) || !length(x)) return(NA_real_)
  x <- as.character(x)
  # Convert European decimal comma to dot and strip leading '<' or '<='
  x <- gsub(",", ".", x, fixed = TRUE)
  x <- sub("^\\s*<=?\\s*", "", x)
  x <- trimws(x)

  vals <- rep(NA_real_, length(x))
  num_regex <- "[-+]?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?"
  has_num <- !is.na(x) & nzchar(x) & grepl(num_regex, x)
  if (any(has_num)) {
    matched <- regmatches(x[has_num], regexpr(num_regex, x[has_num]))
    vals[has_num] <- suppressWarnings(as.numeric(matched))
  }
  vals
}

#' Extract clean ISO timestamp (YYYY-MM-DD HH:MM:SS) from LabWare ODBC strings
#'
#' LabWare OdbcDateTimeStamp() formats dates like "{ts '2026-12-21 14:00:00'}".
#' Extracting the digits directly avoids nested single-quote issues in SQL.
#'
#' @param x Character scalar timestamp.
#' @return Clean `"YYYY-MM-DD HH:MM:SS"` (or `"YYYY-MM-DD"`) string.
#' @export
clean_odbc_timestamp <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1])) {
    stop("MissingEARLIEST or LATEST timestamp parameter.")
  }
  txt <- trimws(as.character(x[1]))
  m <- regexpr("[0-9]{4}-[0-9]{2}-[0-9]{2}([ T][0-9]{2}:[0-9]{2}:[0-9]{2})?", txt)
  if (m[1] == -1L) {
    stop("Invalid timestamp format: ", txt)
  }
  sub("T", " ", regmatches(txt, m))
}

#' Vectorized R color name to CSS hex (#RRGGBB) converter
#'
#' Browser SVG/CSS does not recognize R color names like "green4" or "lightblue3".
#' Translating unique colors once and indexing via match() is instant in Base R.
#' @keywords internal
r_col_to_hex <- function(cols) {
  u <- unique(cols)
  rgb_m <- grDevices::col2rgb(u)
  hex_u <- grDevices::rgb(rgb_m[1, ], rgb_m[2, ], rgb_m[3, ], maxColorValue = 255)
  hex_u[match(cols, u)]
}

#' Vectorized HTML entity escaping (replaces htmltools::htmlEscape)
#' @keywords internal
html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&",  "&amp;",  x, fixed = TRUE)
  x <- gsub("<",  "&lt;",   x, fixed = TRUE)
  x <- gsub(">",  "&gt;",   x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

#' Build the QC SQL query from the package SQL template
#'
#' Loads inst/sql/qc_shewhart_query.sql from inbolimsintern (or a custom path
#' during local testing) and safely quotes all parameters for SQL Server.
#'
#' @param conn Active DBI connection (or NULL during offline unit tests).
#' @param analysis Single analysis code (e.g. `"ICP_WATER"`).
#' @param components Character vector of component names.
#' @param earliest Earliest timestamp string.
#' @param latest Latest timestamp string.
#' @param maxpoints Integer maximum number of recent batches per combination.
#' @param template_path Optional path override to `.sql` template file.
#' @return Rendered SQL query string.
#' @export
build_qc_sql_from_template <- function(conn,
                                       analysis,
                                       components,
                                       earliest = NULL,
                                       latest = NULL,
                                       maxpoints = 30L,
                                       use_date_filter = FALSE,
                                       template_path = NULL) {
  if (is.null(analysis) || !nzchar(trimws(analysis[1]))) {
    stop("Parameter 'analysis' cannot be empty.")
  }
  components <- components[!is.na(components) & nzchar(trimws(components))]
  if (!length(components)) {
    stop("Parameter 'components' must contain at least one component.")
  }
  
  if (is.null(template_path) || !nzchar(template_path)) {
    template_path <- system.file("sql", "qc_shewhart_query.sql", package = "inbolimsintern")
  }
  if (!nzchar(template_path) || !file.exists(template_path)) {
    stop("SQL template 'qc_shewhart_query.sql' not found. Check inst/sql/ in inbolimsintern.")
  }
  
  sql_tpl <- paste(readLines(template_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  
  quote_nvarchar <- function(vals) {
    vals <- enc2utf8(as.character(vals))
    if (!is.null(conn) && DBI::dbIsValid(conn)) {
      q <- as.character(DBI::dbQuoteString(conn, vals))
      ifelse(grepl("^N'", q), q, paste0("N", q))
    } else {
      paste0("N'", gsub("'", "''", vals, fixed = TRUE), "'")
    }
  }
  
  q_earliest <- if (!is.null(earliest) && nzchar(trimws(as.character(earliest[1])))) {
    paste0("'", clean_odbc_timestamp(earliest), "'")
  } else {
    "'1900-01-01 00:00:00'"
  }
  
  q_latest <- if (!is.null(latest) && nzchar(trimws(as.character(latest[1])))) {
    paste0("'", clean_odbc_timestamp(latest), "'")
  } else {
    "'2099-12-31 23:59:59'"
  }
  
  # Optional upper date cutoff (+2h buffer for LabWare UTC vs SQL Server CET/CEST)
  date_filter_sql <- if (isTRUE(use_date_filter) && !is.null(latest) && nzchar(trimws(as.character(latest[1])))) {
    sprintf("AND r.ENTERED_ON <= DATEADD(hour, 2, CONVERT(datetime, %s, 120))", q_latest)
  } else {
    ""
  }
  
  max_pts <- as.integer(maxpoints[1])
  if (is.na(max_pts) || max_pts <= 0L) max_pts <- 30L
  
  q_ana   <- quote_nvarchar(analysis[1])
  q_comps <- paste(quote_nvarchar(components), collapse = ", ")
  
  sql_out <- gsub("{{ANALYSIS}}",    q_ana,                 sql_tpl, fixed = TRUE)
  sql_out <- gsub("{{COMPONENTS}}",  q_comps,               sql_out, fixed = TRUE)
  sql_out <- gsub("{{EARLIEST}}",    q_earliest,            sql_out, fixed = TRUE)
  sql_out <- gsub("{{LATEST}}",      q_latest,              sql_out, fixed = TRUE)
  sql_out <- gsub("{{DATE_FILTER}}", date_filter_sql,       sql_out, fixed = TRUE)
  sql_out <- gsub("{{MAX_POINTS}}",  as.character(max_pts), sql_out, fixed = TRUE)
  
  sql_out
}

