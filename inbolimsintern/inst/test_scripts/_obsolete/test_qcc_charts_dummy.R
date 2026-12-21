# =====================================================================
# STANDALONE LOCAL TESTER & DUMMY DATA GENERATOR (No LIMS needed)
# =====================================================================

source("qc_fast_report.R") # Path to File 1 above

# Fallback SOP_033 rule implementations if testing outside inbolimsintern
if (!exists("qcc_rule01", mode = "function")) {
  # R1: `run` consecutive points outside [lcl, ucl]
  qcc_rule01 <- function(x, lcl, ucl, run = 1L) {
    out <- !is.na(x) & (x < lcl | x > ucl)
    if (run <= 1L) return(out)
    cs <- stats::filter(as.integer(out), rep(1L, run), sides = 1L)
    !is.na(cs) & cs >= run
  }
  # R2a: `run` consecutive points outside 2s on the SAME side
  qcc_rule05b <- function(x, lcl, ucl, run = 2L) {
    hi <- stats::filter(as.integer(!is.na(x) & x > ucl), rep(1L, run), sides = 1L)
    lo <- stats::filter(as.integer(!is.na(x) & x < lcl), rep(1L, run), sides = 1L)
    (!is.na(hi) & hi >= run) | (!is.na(lo) & lo >= run)
  }
  # R3: `run` consecutive points on the SAME side of center line
  qcc_rule02 <- function(x, center, run = 9L) {
    hi <- stats::filter(as.integer(!is.na(x) & x > center), rep(1L, run), sides = 1L)
    lo <- stats::filter(as.integer(!is.na(x) & x < center), rep(1L, run), sides = 1L)
    (!is.na(hi) & hi >= run) | (!is.na(lo) & lo >= run)
  }
  # R4: `run` consecutive points steadily increasing or decreasing (run - 1 monotone steps)
  qcc_rule03 <- function(x, run = 6L) {
    n <- length(x)
    if (n < run) return(rep(FALSE, n))
    dx <- diff(x)
    up <- c(FALSE, as.numeric(stats::filter(as.integer(!is.na(dx) & dx > 0), rep(1L, run - 1L), sides = 1L)) >= (run - 1L))
    dn <- c(FALSE, as.numeric(stats::filter(as.integer(!is.na(dx) & dx < 0), rep(1L, run - 1L), sides = 1L)) >= (run - 1L))
    (!is.na(up) & up) | (!is.na(dn) & dn)
  }
}

#' Generate realistic LabWare QC query rows including replicates, violations, and both mu encodings
generate_dummy_qc_data <- function(n_batches = 30L, seed = 42L) {
  set.seed(seed)

  # Mix of QC_TYPES and both keyboard Micro (\u00B5) + Greek Mu (\u03BC)
  specs <- list(
    list(ana = "ICP_WATER", qc = "CTR_RF_CU",  stype = "CONTROL",   comp = "Cu (\u00B5g/L)", units = "\u00B5g/L", x = 50.0, sd = 2.0, prod = "WATER_QC"),
    list(ana = "ICP_WATER", qc = "MRF_RIVER",  stype = "PRCONTROL", comp = "Cu (\u00B5g/L)", units = "\u00B5g/L", x = 22.5, sd = 1.2, prod = "WATER_QC"),
    list(ana = "ICP_WATER", qc = "CTR_PBL_01", stype = "PRBLANCO",  comp = "Cu (\u00B5g/L)", units = "\u00B5g/L", x = 0.0,  sd = 0.4, prod = "WATER_QC"),
    list(ana = "EC_WATER",  qc = "CTR_EC_STD", stype = "CONTROL",   comp = "EC25 (\u03BCS/cm)", units = "\u03BCS/cm", x = 1413, sd = 15, prod = "WATER_QC"),
    list(ana = "NUTR_WATER",qc = "BLANK_NO3",  stype = "BLANK",     comp = "NO3-N (mg/L)",   units = "mg/L",      x = 0.0,  sd = 0.02, prod = "WATER_QC")
  )

  rows_list <- list()
  sample_id_counter <- 100000L

  for (sp in specs) {
    base_dates <- seq.Date(Sys.Date() - n_batches * 3L, by = "3 days", length.out = n_batches)
    vals <- stats::rnorm(n_batches, mean = sp$x, sd = sp$sd * 0.75)

    # Inject deliberate rule violations to verify visual styling & zoom toggle
    if (sp$stype == "CONTROL" && grepl("^Cu", sp$comp)) {
      vals[6]  <- sp$x + 3.5 * sp$sd                  # R1 (> 3s)
      vals[10] <- sp$x + 8.5 * sp$sd                  # Extreme > 5s outlier (triggers +/-5s zoom button!)
      vals[14:15] <- sp$x - c(2.3, 2.5) * sp$sd       # R2a (2 consecutive < -2s)
    }
    if (sp$stype == "PRCONTROL") {
      vals[5:13] <- sp$x + abs(stats::rnorm(9, 0.6 * sp$sd, 0.2 * sp$sd)) # R3 (9x above mean)
    }
    if (grepl("^EC25", sp$comp)) {
      vals[18:23] <- sp$x + seq(-1.5, 1.8, length.out = 6) * sp$sd        # R4 (6x rising trend)
    }
    if (sp$stype %in% c("PRBLANCO", "BLANK")) {
      vals[12] <- sp$x + 2.3 * sp$sd                  # Blank 2s violation (red R1)
    }

    for (b in seq_len(n_batches)) {
      batch_code <- sprintf("%s-%s-%02d", substr(sp$ana, 1, 4), format(base_dates[b], "%y%m%d"), b)
      # Every 5th batch gets 2-3 within-batch replicates to test blue gradient & out3s table
      n_rep <- if (b %% 5L == 0L) 3L else 1L

      for (r in seq_len(n_rep)) {
        sample_id_counter <- sample_id_counter + 1L
        entry_val <- if (r == 1L) {
          vals[b]
        } else if (b == 15L && r == 3L) {
          sp$x + 3.8 * sp$sd # Replicate outside 3s (populates 'Buiten 3s limieten' table)
        } else {
          stats::rnorm(1L, mean = sp$x, sd = sp$sd * 0.8)
        }

        rows_list[[length(rows_list) + 1L]] <- data.frame(
          BATCHNR           = b,
          REPLICATE_NUMBER  = r,
          SAMPLE_NUMBER     = sample_id_counter,
          TEXT_ID           = sprintf("QC-%d-%d", b, r),
          SAMPLE_TYPE       = sp$stype,
          SAMPLE_NAME       = sp$qc,
          BATCH             = batch_code,
          ORDER_NUMBER      = r * 10L,
          ANALYSIS          = sp$ana,
          NAME              = sp$comp,
          NUMERIC_ENTRY     = entry_val,
          ENTRY             = entry_val,
          ENTERED_ON        = as.character(as.POSIXct(base_dates[b]) + r * 600),
          UNITS             = sp$units,
          C_CERTIFIED_VALUE = sp$x,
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

# --- RUN BENCHMARK & OPEN REPORT ---
t_start <- proc.time()[["elapsed"]]
dummy_data <- generate_dummy_qc_data(n_batches = 30L)
t_gen <- proc.time()[["elapsed"]] - t_start

t_proc_start <- proc.time()[["elapsed"]]
dummy_data$ANALYSIS <- normalize_mu(dummy_data$ANALYSIS)
dummy_data$NAME     <- normalize_mu(dummy_data$NAME)
dummy_data$UNITS    <- normalize_mu(dummy_data$UNITS)
dummy_data$combi    <- paste(dummy_data$ANALYSIS, dummy_data$SAMPLE_NAME, dummy_data$NAME, sep = "---")

first_idx <- which(!duplicated(dummy_data$combi))
ord <- order(dummy_data$ANALYSIS[first_idx], dummy_data$NAME[first_idx], dummy_data$SAMPLE_NAME[first_idx])
split_list <- split(dummy_data, factor(dummy_data$combi, levels = dummy_data$combi[first_idx[ord]]))

combo_results <- lapply(split_list, elc_prepare_combo)
out_html <- file.path(tempdir(), "test_qc_report_fast.html")
render_qc_report_html(combo_results, htmlfile = out_html, fig_height = 520L)
t_total_render <- proc.time()[["elapsed"]] - t_proc_start

cat(sprintf(
  "Dummy rows: %d (%d charts)\nData prep + JSON + HTML write: %.3f seconds\nFile size: %.1f KB\nSaved to: %s\n",
  nrow(dummy_data), length(combo_results), t_total_render, file.info(out_html)$size / 1024, out_html
))

if (interactive()) {
  utils::browseURL(out_html)
}

