# =====================================================================
# tests/testthat/test-sql-lims-live.R
# Live read-only SQL Server integration tests.
# Automatically skipped on CI or when disconnected from the INBO network.
# =====================================================================

lims_test_cache <- new.env(parent = emptyenv())

# Cleanly close the cached connection when R exits or finishes testing
reg.finalizer(lims_test_cache, function(e) {
  if (!is.null(e$conn)) {
    try(DBI::dbDisconnect(e$conn), silent = TRUE)
  }
}, onexit = TRUE)

#' Return a live LIMS DB connection or skip the test if off-network
get_lims_test_conn <- function(env_name = Sys.getenv("INBOLIMS_TEST_ENV", unset = "PRD")) {
  # 1. Immediately skip on GitHub Actions / CI runners
  testthat::skip_on_ci()
  testthat::skip_if(
    identical(Sys.getenv("INBOLIMS_SKIP_DB_TESTS"), "true"),
    "Skipped via INBOLIMS_SKIP_DB_TESTS=true"
  )
  
  # 2. If an earlier test in this run already saw the DB is unreachable, skip in 0 ms
  if (!is.null(lims_test_cache$skip_reason)) {
    testthat::skip(lims_test_cache$skip_reason)
  }
  
  # 3. Reuse existing valid connection across tests
  if (!is.null(lims_test_cache$conn) && DBI::dbIsValid(lims_test_cache$conn)) {
    return(lims_test_cache$conn)
  }
  
  # 4. Load environment credentials
  tryCatch({
    get_current_environment(env_name)
    load_encrypted_renviron()
  }, error = function(err) {
    reason <- paste("LIMS credentials unavailable offline:", conditionMessage(err))
    lims_test_cache$skip_reason <- reason
    testthat::skip(reason)
  })
  
  # 5. Attempt actual ODBC connection; skip ONLY if connection itself fails
  conn <- tryCatch(
    limsdb_connect(env = env_name),
    error = function(err) {
      reason <- sprintf("Could not connect to LIMS %s DB: %s", env_name, conditionMessage(err))
      lims_test_cache$skip_reason <- reason
      NULL
    }
  )
  
  if (is.null(conn)) {
    testthat::skip(lims_test_cache$skip_reason)
  }
  
  lims_test_cache$conn <- conn
  conn
}

# ---------------------------------------------------------------------
# TEST 1: SQL Template Contract & Required Columns on Real SQL Server
# ---------------------------------------------------------------------
test_that("qc_shewhart_query.sql executes on SQL Server and returns required schema", {
  conn <- get_lims_test_conn()
  
  # NOTE: No tryCatch/skip below this line - real SQL errors MUST fail the test!
  sql <- build_qc_sql_from_template(
    conn       = conn,
    analysis   = "EC_MAN_W",
    components = "EC.25",
    maxpoints  = 30L
  )
  
  res <- DBI::dbGetQuery(conn, sql)
  expect_s3_class(res, "data.frame")
  expect_gt(nrow(res), 0L)
  
  required_cols <- c(
    "BATCHNR", "REPLICATE_NUMBER", "SAMPLE_NUMBER", "TEXT_ID",
    "SAMPLE_TYPE", "QC_TYPE", "SAMPLE_NAME", "BATCH", "ORDER_NUMBER",
    "ANALYSIS", "NAME", "CLAMP_LOW", "NUMERIC_ENTRY", "ENTRY",
    "ENTERED_ON", "UNITS", "C_CERTIFIED_VALUE", "C_CERTIFIED_SD",
    "C_CTR_X", "C_CTR_SD", "PRODUCT", "VERSION", "combi"
  )
  expect_true(all(required_cols %in% colnames(res)))
  
  # Verify DENSE_RANK / ROW_NUMBER were cast to standard R integers (not broken integer64)
  expect_type(res$BATCHNR, "integer")
  expect_type(res$REPLICATE_NUMBER, "integer")
})

# ---------------------------------------------------------------------
# TEST 2: Batch Grouping & Blue Replicate Invariant (Regression Test)
# ---------------------------------------------------------------------
test_that("every BATCH within a combi maps to a single BATCHNR and shades extra replicates", {
  conn <- get_lims_test_conn()
  
  sql <- build_qc_sql_from_template(
    conn       = conn,
    analysis   = "EC_MAN_W",
    components = "EC.25",
    maxpoints  = 30L
  )
  res <- DBI::dbGetQuery(conn, sql)
  
  by_combi <- split(res, res$combi)
  for (cmb_df in by_combi) {
    # Invariant A: 1 BATCH name must never be split across multiple BATCHNR values
    batch_to_nr <- unique(cmb_df[, c("BATCH", "BATCHNR")])
    expect_equal(
      anyDuplicated(batch_to_nr$BATCH), 0L,
      info = paste("Duplicate BATCHNR assigned to same BATCH in", cmb_df$combi[1])
    )
    
    # Invariant B: max BATCHNR cannot exceed maxpoints (30)
    expect_lte(max(cmb_df$BATCHNR), 30L)
    
    # Invariant C: If within-batch replicates exist, elc_prepare_combo marks them '.' and shades blue
    prepped <- elc_prepare_combo(cmb_df)
    n_unique_batches <- length(unique(cmb_df$BATCH))
    expect_equal(sum(prepped$plot_data$CHECK_RULES), n_unique_batches)
    
    if (nrow(cmb_df) > n_unique_batches) {
      rep_rows <- prepped$plot_data[!prepped$plot_data$CHECK_RULES, , drop = FALSE]
      expect_true(all(is.na(rep_rows$EVAL)))
      expect_gt(sum(prepped$tabel$EVAL == "."), 0L)
    }
  }
})

# ---------------------------------------------------------------------
# TEST 3: Live QC_TYPE Routing & End-to-End HTML Generation
# ---------------------------------------------------------------------
test_that("live SQL data renders cleanly through generate_qc_charts into JS HTML", {
  conn <- get_lims_test_conn()
  
  sql <- build_qc_sql_from_template(
    conn       = conn,
    analysis   = "EC_MAN_W",
    components = "EC.25",
    maxpoints  = 15L
  )
  res <- DBI::dbGetQuery(conn, sql)
  
  # Verify QC_SAMPLES.QC_TYPE is populated on live QC samples
  expect_true(any(!is.na(res$QC_TYPE) & nzchar(trimws(res$QC_TYPE))))
  
  tmp_html <- tempfile(fileext = ".html")
  on.exit(unlink(tmp_html), add = TRUE)
  
  out <- generate_qc_charts(res, output_mode = "js_html", htmlfile = tmp_html)
  expect_true(file.exists(out))
  expect_gt(file.info(out)$size, 5000)
})