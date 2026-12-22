# =====================================================================
# R/elc_prepare_combo.R
# Pure Base R QC rule and border preparation driven by QC_SAMPLES.QC_TYPE.
# =====================================================================

#' Evaluate QC limits, Shewhart rules, and summary tables for one combination
#'
#' Chart selection driven by QC_SAMPLES.QC_TYPE:
#' - BLANK / BLANCO / PRBLANCO -> Blue = 0, Red = -0.5 * RG and +0.5 * RG (R1, R3, R4; R2 off)
#' - CONTROL                   -> Blue = CV, Red = 0.9 * CV and 1.1 * CV (R1, R3, R4; R2 off)
#' - All other QC_TYPEs        -> Standard Shewhart 1s, 2s, 3s around C_CTR_X (R1, R2a, R3, R4)
#'
#' @param plotdata Data frame of rows for a single `(ANALYSIS, SAMPLE_NAME, NAME)` combo.
#' @param colors Vector of 5 R color names: replicate, ok, warning (R3/R4), error (R1/R2), target line.
#' @param base_size Numeric base point size multiplier.
#' @param expected_value Optional manual override for `C_CTR_X`.
#' @param expected_sd Optional manual override for `C_CTR_SD`.
#' @param max_s_plot Zoom threshold multiplier (default `5`).
#' @param digits Rounding precision for tables and tooltips.
#' @param reverse_table_order Logical; if `TRUE`, newest batches appear at top of HTML table.
#' @param pbl_symmetric Logical; default `TRUE` draws both `-0.5 * RG` and `+0.5 * RG` red lines.
#' @return Named list with `plot_data`, `borders`, `chart`, `summary`, `tabel`, and `out3s`.
#' @export
elc_prepare_combo <- function(plotdata,
                              colors = c("lightblue3", "green4", "orange", "red", "blue4"),
                              base_size = 1.5,
                              expected_value = NULL,
                              expected_sd = NULL,
                              max_s_plot = 5,
                              digits = 5L,
                              reverse_table_order = TRUE,
                              pbl_symmetric = TRUE) {
  
  colnames(plotdata) <- toupper(colnames(plotdata))
  
  # Sort chronologically by BATCHNR, then ORDER_NUMBER (with REPLICATE_NUMBER tie-breaker)
  ord_num <- if ("ORDER_NUMBER" %in% names(plotdata)) as.numeric(plotdata$ORDER_NUMBER) else seq_len(nrow(plotdata))
  ord_num[is.na(ord_num)] <- Inf
  rep_num <- if ("REPLICATE_NUMBER" %in% names(plotdata)) as.numeric(plotdata$REPLICATE_NUMBER) else seq_len(nrow(plotdata))
  ord <- order(as.integer(plotdata$BATCHNR), ord_num, rep_num)
  data <- plotdata[ord, , drop = FALSE]
  
  n <- nrow(data)
  batch_key        <- as.character(data$BATCH)
  data$BATCHNR     <- as.integer(data$BATCHNR)
  data$ENTRY       <- as.numeric(data$ENTRY)
  data$CHECK_RULES <- !duplicated(batch_key)
  data$ORDER       <- seq_len(n)
  
  # Within-batch sequence grouped strictly by BATCH name (1 = evaluated, 2..k = blue replicates)
  data$ORDER_WITHIN_BATCH <- ave(seq_len(n), batch_key, FUN = seq_along)
  
  max_ver <- suppressWarnings(max(data$VERSION, na.rm = TRUE))
  is_max_ver <- if (is.finite(max_ver)) (!is.na(data$VERSION) & data$VERSION == max_ver) else rep(TRUE, n)
  
  certified    <- mean(as.numeric(data$C_CERTIFIED_VALUE[is_max_ver]), na.rm = TRUE)
  certified_sd <- mean(as.numeric(data$C_CERTIFIED_SD[is_max_ver]), na.rm = TRUE)
  
  ctr_x <- if (is.null(expected_value)) {
    mean(as.numeric(data$C_CTR_X[is_max_ver]), na.rm = TRUE)
  } else {
    expected_value
  }
  ctr_sd <- if (is.null(expected_sd)) {
    mean(as.numeric(data$C_CTR_SD[is_max_ver]), na.rm = TRUE)
  } else {
    expected_sd
  }
  
  # Parse COMPONENT.CLAMP_LOW (value after "<")
  rg_val <- NA_real_
  if ("CLAMP_LOW" %in% names(data)) {
    parsed_rg <- parse_clamp_low(data$CLAMP_LOW[is_max_ver])
    if (all(is.na(parsed_rg))) parsed_rg <- parse_clamp_low(data$CLAMP_LOW)
    if (any(!is.na(parsed_rg))) rg_val <- mean(parsed_rg, na.rm = TRUE)
  }
  
  product         <- paste(sort(unique(as.character(data$PRODUCT[!is.na(data$PRODUCT)]))), collapse = ",")
  product_version <- paste(sort(unique(data$VERSION[!is.na(data$VERSION)])), collapse = ",")
  
  # Determine QC_TYPE strictly from QC_SAMPLES.QC_TYPE (fallback to SAMPLE_TYPE only if QC_TYPE column absent)
  raw_qctype <- if ("QC_TYPE" %in% names(data) && any(!is.na(data$QC_TYPE) & nzchar(trimws(as.character(data$QC_TYPE))))) {
    data$QC_TYPE
  } else if ("SAMPLE_TYPE" %in% names(data)) {
    data$SAMPLE_TYPE
  } else {
    character(0)
  }
  qc_types <- unique(toupper(trimws(as.character(raw_qctype[!is.na(raw_qctype)]))))
  primary_qctype <- if (length(qc_types) > 0L) qc_types[1] else "UNKNOWN"
  
  # Dispatch chart mode according to QC_SAMPLES.QC_TYPE:
  # 1. BLANK / BLANCO / PRBLANCO -> CTR_PBL (+/- 0.5 * CLAMP_LOW around 0)
  # 2. CONTROL                   -> CTR_RF (0.9 * CV and 1.1 * CV around CV)
  # 3. All other QC_TYPEs        -> SHEWHART (standard 1s, 2s, 3s borders)
  chart_mode <- if (primary_qctype %in% c("BLANK", "BLANCO", "PRBLANCO")) {
    "CTR_PBL"
  } else if (primary_qctype == "CONTROL") {
    "CTR_RF"
  } else {
    "SHEWHART"
  }
  
  hex_palette <- r_col_to_hex(colors)
  idx         <- which(data$CHECK_RULES)
  values      <- data$ENTRY[idx]
  warning_msg <- ""
  zoom_range  <- NULL
  zoom_label  <- "Detailbereik"
  
  # -------------------------------------------------------------------
  # MODE 1: BLANK & PRBLANCO (Blue = 0, Red = -0.5*RG and +0.5*RG)
  # -------------------------------------------------------------------
  if (chart_mode == "CTR_PBL") {
    center_val <- 0
    if (is.finite(rg_val) && rg_val > 0) {
      ucl_red <- 0.5 * rg_val
      lcl_red <- if (pbl_symmetric) -ucl_red else -Inf
      
      s_borders <- if (pbl_symmetric) {
        data.frame(
          lim   = c(-3, 0, 3),
          label = c("-0.5x RG", "0", "+0.5x RG"),
          val   = c(lcl_red, 0, ucl_red),
          color = c(hex_palette[4], hex_palette[5], hex_palette[4]),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          lim   = c(0, 3),
          label = c("0", "+0.5x RG"),
          val   = c(0, ucl_red),
          color = c(hex_palette[5], hex_palette[4]),
          stringsAsFactors = FALSE
        )
      }
      
      out_r1 <- !is.na(values) & (values < lcl_red | values > ucl_red)
      limit_desc <- c(
        "Doel (blauw): 0",
        if (pbl_symmetric) {
          sprintf("Rood (+/-0.5x RG): %g .. %g (RG=%g)", round(lcl_red, digits), round(ucl_red, digits), round(rg_val, digits))
        } else {
          sprintf("Rood (+0.5x RG): %g (RG=%g)", round(ucl_red, digits), round(rg_val, digits))
        }
      )
      
      if (!is.na(max_s_plot) && max_s_plot > 0) {
        half_span <- (max_s_plot / 3) * ucl_red
        smax <- half_span
        smin <- if (pbl_symmetric) -half_span else -0.25 * ucl_red
        if (any(data$ENTRY > smax | data$ENTRY < smin, na.rm = TRUE)) {
          zoom_range <- c(smin, smax)
        }
      }
    } else {
      ucl_red <- Inf
      lcl_red <- -Inf
      s_borders <- data.frame(lim = 0, label = "0", val = 0, color = hex_palette[5], stringsAsFactors = FALSE)
      out_r1 <- rep(FALSE, length(values))
      warning_msg <- "Let op: COMPONENT.CLAMP_LOW ontbreekt of is ongeldig in LIMS; rode grenzen (+/-0.5x RG) konden niet berekend worden."
      limit_desc <- c("Doel (blauw): 0", "Rood: CLAMP_LOW ontbreekt")
    }
    
    out_r2 <- rep(FALSE, length(values)) # R2 disabled
    bias   <- if (length(values) > 0L) qcc_rule02(values, center_val, run = 9) else logical(0)
    drift  <- if (length(values) > 0L) qcc_rule03(values, run = 6) else logical(0)
    
    mode_badge <- if (primary_qctype == "PRBLANCO") {
      "Procedureblanco (PRBLANCO)"
    } else {
      paste0("Blanco (", primary_qctype, ")")
    }
    
    # -------------------------------------------------------------------
    # MODE 2: CONTROL (Blue = CV, Red = 0.9*CV and 1.1*CV)
    # -------------------------------------------------------------------
  } else if (chart_mode == "CTR_RF") {
    center_val <- certified
    if (is.finite(certified) && certified != 0) {
      tol     <- 0.10 * abs(certified)
      lcl_red <- certified - tol
      ucl_red <- certified + tol
      
      s_borders <- data.frame(
        lim   = c(-3, 0, 3),
        label = c("0.9x CV", "CV", "1.1x CV"),
        val   = c(lcl_red, center_val, ucl_red),
        color = c(hex_palette[4], hex_palette[5], hex_palette[4]),
        stringsAsFactors = FALSE
      )
      
      out_r1 <- if (length(values) > 0L) qcc_rule01(values, lcl_red, ucl_red, run = 1) else logical(0)
      limit_desc <- c(
        sprintf("Doel (blauw): %g (CV)", round(center_val, digits)),
        sprintf("Rood (+/-10%% CV): %g .. %g", round(lcl_red, digits), round(ucl_red, digits))
      )
      
      if (!is.na(max_s_plot) && max_s_plot > 0 && tol > 0) {
        half_span <- (max_s_plot / 3) * tol
        smin <- center_val - half_span
        smax <- center_val + half_span
        if (any(data$ENTRY > smax | data$ENTRY < smin, na.rm = TRUE)) {
          zoom_range <- c(smin, smax)
        }
      }
    } else {
      lcl_red <- -Inf
      ucl_red <- Inf
      s_borders <- data.frame(lim = numeric(0), label = character(0), val = numeric(0), color = character(0), stringsAsFactors = FALSE)
      out_r1 <- rep(FALSE, length(values))
      warning_msg <- "Let op: PRODUCT_SPEC.C_CERTIFIED_VALUE ontbreekt of is 0 in LIMS; rode grenzen (+/-10% CV) konden niet berekend worden."
      limit_desc <- c("Doel (blauw): CV ontbreekt", "Rood: +/-10% CV niet beschikbaar")
    }
    
    out_r2     <- rep(FALSE, length(values)) # R2 disabled
    bias       <- if (is.finite(center_val) && length(values) > 0L) qcc_rule02(values, center_val, run = 9) else rep(FALSE, length(values))
    drift      <- if (length(values) > 0L) qcc_rule03(values, run = 6) else logical(0)
    mode_badge <- "Kalibratiecontrole (CONTROL)"
    
    # -------------------------------------------------------------------
    # MODE 3: ALL OTHER QC_TYPEs (PRCONTROL, STANDARD, SPIKE, etc. -> 1s, 2s, 3s)
    # -------------------------------------------------------------------
  } else {
    center_val <- ctr_x
    zoom_label <- paste0(intToUtf8(0x00B1L), "5s")
    s_borders <- data.frame(
      lim   = -3:3,
      label = c("-3s", "-2s", "-1s", "Gem", "+1s", "+2s", "+3s"),
      val   = ctr_x + (-3:3) * ctr_sd,
      color = hex_palette[c(4, 3, 2, 5, 2, 3, 4)],
      stringsAsFactors = FALSE
    )
    s_borders <- s_borders[is.finite(s_borders$val), , drop = FALSE]
    
    lcl_red <- ctr_x - 3 * ctr_sd
    ucl_red <- ctr_x + 3 * ctr_sd
    
    if (is.finite(ctr_x) && is.finite(ctr_sd) && length(values) > 0L) {
      out_r1 <- qcc_rule01(values, lcl_red, ucl_red, run = 1)
      out_r2 <- qcc_rule05b(values, ctr_x - 2 * ctr_sd, ctr_x + 2 * ctr_sd, run = 2)
      bias   <- qcc_rule02(values, ctr_x, run = 9)
      drift  <- qcc_rule03(values, run = 6)
      limit_desc <- c(
        sprintf("Doel (blauw): %g (CTR_X)", round(ctr_x, digits)),
        sprintf("Rood (+/-3s): %g .. %g", round(lcl_red, digits), round(ucl_red, digits))
      )
    } else {
      out_r1 <- out_r2 <- bias <- drift <- rep(FALSE, length(values))
      warning_msg <- "Let op: C_CTR_X of C_CTR_SD ontbreekt in PRODUCT_SPEC."
      limit_desc <- c("Doel: ontbreekt", "Rood: ontbreekt")
    }
    
    if (!is.na(max_s_plot) && max_s_plot > 0 && is.finite(ctr_x) && is.finite(ctr_sd) && ctr_sd > 0) {
      smin <- ctr_x - max_s_plot * ctr_sd
      smax <- ctr_x + max_s_plot * ctr_sd
      if (any(data$ENTRY > smax | data$ENTRY < smin, na.rm = TRUE)) {
        zoom_range <- c(smin, smax)
      }
    }
    
    mode_badge <- if (primary_qctype == "PRCONTROL") {
      "Matrixreferentie (PRCONTROL)"
    } else {
      paste0("Shewhart (", primary_qctype, ")")
    }
  }
  
  eval_str <- paste0(
    ifelse(out_r1, "R1", "--"),
    ifelse(out_r2, "R2", "--"),
    ifelse(bias,   "R3", "--"),
    ifelse(drift,  "R4", "--")
  )
  
  pt_colors <- rep(hex_palette[1], n)
  pt_sizes  <- rep(base_size, n)
  eval_col  <- rep(NA_character_, n)
  
  eval_col[idx]  <- eval_str
  pt_colors[idx] <- ifelse(out_r1 | out_r2, hex_palette[4],
                           ifelse(drift | bias,    hex_palette[3], hex_palette[2]))
  pt_sizes[idx]  <- ifelse(out_r1 | out_r2 | drift | bias, 1.5 * base_size, base_size)
  
  # Dark-to-light blue shading across extra replicates (2nd sample = darkblue -> last = lightblue3)
  max_rep <- max(data$ORDER_WITHIN_BATCH, na.rm = TRUE)
  if (max_rep > 1L) {
    n_extra   <- max_rep - 1L
    blue_ramp <- if (n_extra == 1L) {
      r_col_to_hex("darkblue")
    } else {
      grDevices::colorRampPalette(c("darkblue", colors[1]))(n_extra)
    }
    rep_mask <- data$ORDER_WITHIN_BATCH > 1L
    pt_colors[rep_mask] <- blue_ramp[data$ORDER_WITHIN_BATCH[rep_mask] - 1L]
  }
  
  data$EVAL  <- eval_col
  data$COLOR <- pt_colors
  data$SIZE  <- pt_sizes
  
  values_clean <- values[!is.na(values) & values >= lcl_red & values <= ucl_red]
  
  safe_round <- function(v, d) ifelse(is.finite(v), round(v, d), NA_real_)
  chart_mean       <- if (length(values) > 0L) mean(values, na.rm = TRUE) else NA_real_
  chart_sd         <- if (length(values) > 1L) stats::sd(values, na.rm = TRUE) else NA_real_
  chart_mean_clean <- if (length(values_clean) > 0L) mean(values_clean, na.rm = TRUE) else NA_real_
  chart_sd_clean   <- if (length(values_clean) > 1L) stats::sd(values_clean, na.rm = TRUE) else NA_real_
  
  summary_df <- data.frame(
    product                  = c(product, product_version),
    param                    = c("gem", "sd"),
    actieve_grenzen          = limit_desc,
    certified                = safe_round(c(certified, certified_sd), digits),
    ctr_fix                  = safe_round(c(ctr_x, ctr_sd), digits),
    calculated_incl_outliers = safe_round(c(chart_mean, chart_sd), digits),
    calculated_excl_outliers = safe_round(c(chart_mean_clean, chart_sd_clean), digits),
    stringsAsFactors = FALSE
  )
  
  units_clean <- normalize_mu(as.character(data$UNITS), "u")
  unit_label  <- if (any(nzchar(units_clean))) max(units_clean, na.rm = TRUE) else ""
  
  tabel_df <- data.frame(
    BATCH   = as.character(data$BATCH),
    TEXT_ID = as.character(data$TEXT_ID),
    ENTRY   = safe_round(data$ENTRY, digits),
    UNITS   = units_clean,
    EVAL    = ifelse(is.na(eval_col), ".", eval_col),
    stringsAsFactors = FALSE
  )
  
  out_red_df <- tabel_df[tabel_df$EVAL == "." & !is.na(tabel_df$ENTRY) &
                           (tabel_df$ENTRY > ucl_red | tabel_df$ENTRY < lcl_red), , drop = FALSE]
  
  if (reverse_table_order && nrow(tabel_df) > 1L) {
    tabel_df <- tabel_df[rev(seq_len(nrow(tabel_df))), , drop = FALSE]
  }
  
  entered_dates <- substr(as.character(data$ENTERED_ON), 1L, 10L)
  
  chart_payload <- list(
    ana        = as.character(data$ANALYSIS[1]),
    qc         = as.character(data$SAMPLE_NAME[1]),
    qcType     = primary_qctype,
    sampleType = mode_badge,
    chartMode  = chart_mode,
    warningMsg = warning_msg,
    comp       = as.character(data$NAME[1]),
    units      = unit_label,
    lineColor  = hex_palette[1],
    zoomRange  = zoom_range,
    zoomLabel  = zoom_label,
    borders    = s_borders,
    points     = data.frame(
      batchnr = data$BATCHNR,
      batch   = as.character(data$BATCH),
      text_id = as.character(data$TEXT_ID),
      val     = round(data$ENTRY, digits),
      date    = entered_dates,
      eval    = ifelse(is.na(eval_col), ".", eval_col),
      is_eval = data$CHECK_RULES,
      color   = pt_colors,
      radius  = round(pt_sizes * 2.8, 1),
      stringsAsFactors = FALSE
    )
  )
  
  list(
    plot_data = data,
    borders   = s_borders,
    chart     = chart_payload,
    summary   = summary_df,
    tabel     = tabel_df,
    out3s     = out_red_df
  )
}
