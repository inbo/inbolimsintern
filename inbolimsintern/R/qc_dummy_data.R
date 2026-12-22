# =====================================================================
# R/qc_dummy_data.R
# Realistic offline dummy QC dataset generator for local testing.
# =====================================================================

#' Generate realistic synthetic LabWare QC data covering all 4 QC sample types
#'
#' Includes keyboard micro (U+00B5), Greek mu (U+03BC), European CLAMP_LOW strings
#' ("< 0,10"), within-batch replicates, and R1/R2a/R3/R4 rule violations.
#'
#' @param n_batches Number of chronological batches per combination (default `30L`).
#' @param seed Random seed for reproducibility.
#' @return Data frame matching the columns returned by `qc_shewhart_query.sql`.
#' @export
generate_dummy_qc_data <- function(n_batches = 30L, seed = 42L) {
  set.seed(seed)
  mu_micro <- intToUtf8(0x00B5L)
  mu_greek <- intToUtf8(0x03BCL)

  specs <- list(
    list(ana = "ICP_WATER",  qc = "CTR_RF_CU",  stype = "CONTROL",
         comp = paste0("Cu (", mu_micro, "g/L)"), units = paste0(mu_micro, "g/L"),
         cv = 50.0, x = 49.2, sd = 2.0, clamp = "<1.0", prod = "WATER_QC"),
    list(ana = "ICP_WATER",  qc = "MRF_RIVER",  stype = "PRCONTROL",
         comp = paste0("Cu (", mu_micro, "g/L)"), units = paste0(mu_micro, "g/L"),
         cv = 23.0, x = 22.5, sd = 1.2, clamp = "<1.0", prod = "WATER_QC"),
    list(ana = "ICP_WATER",  qc = "CTR_PBL_01", stype = "PRBLANCO",
         comp = paste0("Cu (", mu_micro, "g/L)"), units = paste0(mu_micro, "g/L"),
         cv = 0.0,  x = 0.01, sd = 0.02, clamp = "< 0,10", prod = "WATER_QC"),
    list(ana = "EC_WATER",   qc = "CTR_EC_STD", stype = "CONTROL",
         comp = paste0("EC25 (", mu_greek, "S/cm)"), units = paste0(mu_greek, "S/cm"),
         cv = 1413, x = 1410, sd = 15.0, clamp = "<5", prod = "WATER_QC"),
    list(ana = "NUTR_WATER", qc = "BLANK_NO3",  stype = "BLANK",
         comp = "NO3-N (mg/L)", units = "mg/L",
         cv = 0.0,  x = 0.0,  sd = 0.02, clamp = "<0.05", prod = "WATER_QC")
  )

  rows_list <- list()
  sample_id <- 100000L

  for (sp in specs) {
    base_dates <- seq.Date(Sys.Date() - n_batches * 3L, by = "3 days", length.out = n_batches)

    if (sp$stype == "PRBLANCO") {
      vals <- stats::rnorm(n_batches, mean = 0.005, sd = 0.012)
      if (n_batches >= 15L) {
        vals[8]  <- 0.068  # R1 (> 0.05 = 0.5 * 0.10)
        vals[14] <- 0.420  # Extreme contamination spike (tests zoom toggle)
      }
    } else if (sp$stype == "CONTROL" && grepl("^Cu", sp$comp)) {
      vals <- stats::rnorm(n_batches, mean = sp$cv, sd = 1.6)
      if (n_batches >= 24L) {
        vals[5]     <- 56.4 # R1 (> 1.1 * 50)
        vals[9]     <- 43.8 # R1 (< 0.9 * 50)
        vals[16:24] <- sp$cv + abs(stats::rnorm(9, 1.2, 0.3)) # R3 (9x above CV)
      }
    } else if (sp$stype == "PRCONTROL") {
      vals <- stats::rnorm(n_batches, mean = sp$x, sd = sp$sd * 0.7)
      if (n_batches >= 20L) {
        vals[7:8] <- sp$x - c(2.3, 2.5) * sp$sd # R2a (2 consecutive < -2s)
        vals[20]  <- sp$x + 3.4 * sp$sd         # R1 (> 3s)
      }
    } else if (grepl("^EC25", sp$comp)) {
      vals <- stats::rnorm(n_batches, mean = sp$cv, sd = 20)
      if (n_batches >= 20L) {
        vals[15:20] <- seq(1340, 1490, length.out = 6) # R4 (6x rising trend)
      }
    } else {
      # BLANK: CLAMP_LOW = "<0.05" -> red lines at -0.025 and +0.025
      vals <- stats::rnorm(n_batches, mean = 0.0, sd = 0.008)
      if (n_batches >= 15L) {
        vals[11] <-  0.032  # Above +0.5 * RG -> R1
        vals[15] <- -0.031  # Below -0.5 * RG -> R1
      }
    }

    for (b in seq_len(n_batches)) {
      batch_code <- sprintf("%s-%s-%02d", substr(sp$ana, 1, 4), format(base_dates[b], "%y%m%d"), b)
      n_rep <- if (b %% 6L == 0L) 3L else 1L

      for (r in seq_len(n_rep)) {
        sample_id <- sample_id + 1L
        entry_val <- if (r == 1L) vals[b] else vals[b] + stats::rnorm(1L, 0, sp$sd * 0.25)

        rows_list[[length(rows_list) + 1L]] <- data.frame(
          BATCHNR           = b,
          REPLICATE_NUMBER  = r,
          SAMPLE_NUMBER     = sample_id,
          TEXT_ID           = sprintf("QC-%d-%d", b, r),
          SAMPLE_TYPE       = sp$stype,
          QC_TYPE           = sp$stype,
          SAMPLE_NAME       = sp$qc,
          BATCH             = batch_code,
          ORDER_NUMBER      = r * 10L,
          ANALYSIS          = sp$ana,
          NAME              = sp$comp,
          CLAMP_LOW         = sp$clamp,
          NUMERIC_ENTRY     = entry_val,
          ENTRY             = entry_val,
          ENTERED_ON        = as.character(as.POSIXct(base_dates[b]) + r * 600),
          UNITS             = sp$units,
          C_CERTIFIED_VALUE = sp$cv,
          C_CERTIFIED_SD    = sp$sd,
          C_CTR_X           = sp$x,
          C_CTR_SD          = sp$sd,
          PRODUCT           = sp$prod,
          VERSION           = 2L,
          C_DATE_BATCHRUN   = as.character(base_dates[b]),
          stringsAsFactors  = FALSE
        )
      }
    }
  }

  do.call(rbind, rows_list)
}
