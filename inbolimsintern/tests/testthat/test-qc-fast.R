test_that("normalize_mu handles keyboard micro, Greek mu, and raw Windows-1252 0xB5", {
  mu_micro <- intToUtf8(0x00B5L)
  mu_greek <- intToUtf8(0x03BCL)
  raw_1252 <- rawToChar(as.raw(c(0x43, 0x75, 0x20, 0xB5, 0x67))) # "Cu <0xB5>g"
  Encoding(raw_1252) <- "UTF-8" # Simulate mislabelled ANSI string

  inp <- c(paste0("Cu (", mu_micro, "g/L)"), paste0("EC (", mu_greek, "S/cm)"), raw_1252, "<U+03BC>g")
  expect_equal(normalize_mu(inp), c("Cu (ug/L)", "EC (uS/cm)", "Cu ug", "ug"))
})

test_that("parse_clamp_low extracts numeric values after '<' with dot or comma decimals", {
  inp <- c("<0.10", "< 0,05", "<= 1.25", "0.5", "", NA, "geen")
  expect_equal(parse_clamp_low(inp), c(0.10, 0.05, 1.25, 0.5, NA_real_, NA_real_, NA_real_))
})

test_that("build_qc_sql_from_template substitutes and quotes parameters safely", {
  tpl <- tempfile(fileext = ".sql")
  on.exit(unlink(tpl), add = TRUE)
  writeLines("SELECT * FROM t WHERE A={{ANALYSIS}} AND C IN ({{COMPONENTS}}) AND D>{{EARLIEST}} AND D<={{LATEST}} AND R<={{MAX_POINTS}}", tpl)

  sql <- build_qc_sql_from_template(
    conn          = NULL,
    analysis      = "ICP_WATER",
    components    = c("Cu (ug/L)", "O'Brien"),
    earliest      = "{ts 2022-12-21 10:00:00}",
    latest        = "2026-12-21 10:00:00",
    maxpoints     = 30L,
    template_path = tpl
  )

  expect_match(sql, "N'ICP_WATER'", fixed = TRUE)
  expect_match(sql, "N'Cu (ug/L)', N'O''Brien'", fixed = TRUE)
  expect_match(sql, "'2022-12-21 10:00:00'", fixed = TRUE)
  expect_match(sql, "R<=30", fixed = TRUE)
})

test_that("CTR PBL (PRBLANCO) draws blue=0, red=0.5*CLAMP_LOW and disables R2", {
  df <- generate_dummy_qc_data(n_batches = 12L)
  pbl <- df[df$SAMPLE_TYPE == "PRBLANCO" & df$REPLICATE_NUMBER == 1L, ]
  pbl$CLAMP_LOW <- "< 0,20" # RG = 0.20 -> red line at 0.10
  pbl$ENTRY <- rep(0.08, nrow(pbl)) # High consecutive values below 0.10 (would trigger 2s R2 if active)
  pbl$ENTRY[4] <- 0.12 # Above 0.5 * RG -> must trigger R1

  res <- elc_prepare_combo(pbl)
  expect_equal(res$chart$chartMode, "CTR_PBL")
  expect_equal(res$borders$val, c(0, 0.10))
  expect_false(any(grepl("R2", res$plot_data$EVAL, fixed = TRUE)))
  expect_match(res$plot_data$EVAL[4], "^R1")
})

test_that("CTR RF (CONTROL) draws blue=CV, red=0.9*CV & 1.1*CV and disables R2", {
  df <- generate_dummy_qc_data(n_batches = 12L)
  rf <- df[df$SAMPLE_TYPE == "CONTROL" & grepl("^Cu", df$NAME) & df$REPLICATE_NUMBER == 1L, ]
  rf$C_CERTIFIED_VALUE <- 100
  rf$C_CTR_X  <- 100
  rf$C_CTR_SD <- 2 # 2s = 104, whereas 10% CV = 110
  rf$ENTRY    <- rep(100, nrow(rf))
  rf$ENTRY[2:3] <- c(106, 107) # Between +2s and +10% CV -> must NOT trigger R2 or R1
  rf$ENTRY[6]   <- 111         # > 1.1 * CV -> must trigger R1
  rf$ENTRY[8]   <- 89          # < 0.9 * CV -> must trigger R1

  res <- elc_prepare_combo(rf)
  expect_equal(res$chart$chartMode, "CTR_RF")
  expect_equal(res$borders$val, c(90, 100, 110))
  expect_equal(res$plot_data$EVAL[2:3], c("--------", "--------"))
  expect_match(res$plot_data$EVAL[6], "^R1")
  expect_match(res$plot_data$EVAL[8], "^R1")
})

test_that("Matrixreferentie (PRCONTROL) keeps 7 Shewhart lines and active R2a", {
  df <- generate_dummy_qc_data(n_batches = 12L)
  mrf <- df[df$SAMPLE_TYPE == "PRCONTROL" & df$REPLICATE_NUMBER == 1L, ]
  mrf$C_CTR_X  <- 20
  mrf$C_CTR_SD <- 1
  mrf$ENTRY    <- rep(20, nrow(mrf))
  mrf$ENTRY[4:5] <- c(22.3, 22.4) # 2 consecutive > +2s -> must trigger R2

  res <- elc_prepare_combo(mrf)
  expect_equal(res$chart$chartMode, "SHEWHART")
  expect_equal(nrow(res$borders), 7L)
  expect_match(res$plot_data$EVAL[5], "^--R2")
})

test_that("generate_qc_charts switches explicitly between js_html and ggplot", {
  df <- generate_dummy_qc_data(n_batches = 15L)

  tmp_html <- tempfile(fileext = ".html")
  on.exit(unlink(tmp_html), add = TRUE)
  out_path <- generate_qc_charts(df, output_mode = "js_html", htmlfile = tmp_html)
  expect_true(file.exists(out_path))
  expect_gt(file.info(out_path)$size, 5000)

  skip_if_not_installed("ggplot2")
  plots <- generate_qc_charts(df, output_mode = "ggplot")
  expect_length(plots, 5L)
  expect_s3_class(plots[[1]], "ggplot")
})

