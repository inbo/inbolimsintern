# =====================================================================
# R/elc_prepare_combo.R
# Pure Base R replacement for elc_htmldata() + plot data preparation.
# =====================================================================

#' Evaluate QC limits, Shewhart rules, and summary tables for one combination
#'
#' Key deviations from the legacy elc_htmldata() function:
#' 1. Pure Base R indexing: Replaces dplyr::arrange(), group_by(), filter(),
#'    and left_join() with direct integer index vectors (`idx <- which(...)`).
#'    This avoids loading tidyverse namespaces and prevents duplicate-value
#'    Cartesian join bugs if two batches ever had identical ORDER/ENTRY pairs.
#' 2. Three distinct limit & rule modes based on LabWare SAMPLE_TYPE (QC_TYPES):
#'    - PRBLANCO ("CTR_PBL"): Blue line = 0, Red line = 0.5 * CLAMP_LOW.
#'      Active rules: R1, R3 (around 0), R4. R2 disabled.
#'    - CONTROL ("CTR_RF"): Blue line = C_CERTIFIED_VALUE (CV),
#'      Red lines = 0.9 * CV and 1.1 * CV.
#'      Active rules: R1, R3 (around CV), R4. R2 disabled.
#'    - PRCONTROL (Matrixreferentie) / BLANK / others ("SHEWHART"):
#'      Classic 7 borders (-3s..+3s around C_CTR_X; BLANK triggers R1 from 2s).
#'      Active rules: R1, R2a, R3, R4.
#' 3. Dual-purpose output: Returns both `chart` (compact list for JS JSON) and
#'    `plot_data` + `borders` (data frames ready for elc_ggplot_shewhart()).
#'
#' @param plotdata Data frame of rows for a single `(ANALYSIS, SAMPLE_NAME, NAME)` combo.
#' @param colors Vector of 5 R color names: replicate, ok, warning (R3/R4), error (R1/R2), target line.
#' @param base_size Numeric base point size multiplier.
#' @param expected_value Optional manual override for `C_CTR_X`.
#' @param expected_sd Optional manual override for `C_CTR_SD`.
#' @param max_s_plot Zoom threshold multiplier (default `5` for 5-sigma window).
#' @param digits Rounding precision for tables and tooltips.
#' @param reverse_table_order Logical; if `TRUE`, newest batches appear at top of HTML table.
#' @param pbl_symmetric Logical; if `FALSE` (default), `CTR PBL` draws only the upper `+0.5 * RG` red line.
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
                              pbl_symmetric = FALSE) {

  colnames(plotdata) <- toupper(colnames(plotdata))

  # Base R equivalent of arrange(BATCHNR, ORDER_NUMBER)
  ord <- order(as.numeric(plotdata$BATCHNR), as.numeric(plotdata$ORDER_NUMBER))
  data <- plotdata[ord, , drop = FALSE]

  n <- nrow(data)
  data$BATCHNR     <- as.numeric(data$BATCHNR)
  data$ENTRY       <- as.numeric(data$ENTRY)
  # !duplicated() flags strictly the first entry in each batch for rule checking
  data$CHECK_RULES <- !duplicated(data$BATCHNR)
  data$ORDER       <- seq_len(n)

  # Base R equivalent of group_by(BATCHNR) %>% mutate(ORDER_WITHIN_BATCH = row_number())
  data$ORDER_WITHIN_BATCH <- ave(data$BATCHNR, data$BATCHNR, FUN = seq_along)

  # Extract specs from the highest PRODUCT.VERSION present in the subset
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

  # Parse COMPONENT.CLAMP_LOW (e.g., "< 0,10" -> 0.10) for CTR PBL
  rg_val <- NA_real_
  if ("CLAMP_LOW" %in% names(data)) {
    parsed_rg <- parse_clamp_low(data$CLAMP_LOW[is_max_ver])
    if (all(is.na(parsed_rg))) parsed_rg <- parse_clamp_low(data$CLAMP_LOW)
    if (any(!is.na(parsed_rg))) rg_val <- mean(parsed_rg, na.rm = TRUE)
  }

  product         <- paste(sort(unique(as.character(data$PRODUCT[!is.na(data$PRODUCT)]))), collapse = ",")
  product_version <- paste(sort(unique(data$VERSION[!is.na(data$VERSION)])), collapse = ",")

  # Read QC type from SAMPLE_TYPE (linked to LabWare list QC_TYPES) or QC_TYPE if provided
  raw_types <- if ("QC_TYPE" %in% names(data) && any(!is.na(data$QC_TYPE) & nzchar(as.character(data$QC_TYPE)))) {
    data$QC_TYPE
  } else if ("SAMPLE_TYPE" %in% names(data)) {
    data$SAMPLE_TYPE
  } else {
    character(0)
  }
  sample_types <- unique(toupper(trimws(as.character(raw_types[!is.na(raw_types)]))))

  # Determine chart regime
  chart_mode <- if ("PRBLANCO" %in% sample_types) {
    "CTR_PBL"
  } else if ("CONTROL" %in% sample_types && !("PRCONTROL" %in% sample_types)) {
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
  # BRANCH 1: CTR PBL (Procedureblanco - SAMPLE_TYPE == "PRBLANCO")
  # Blue line = 0, Red line = 0.5 * CLAMP_LOW. Active: R1, R3, R4.
  # -------------------------------------------------------------------
  if (chart_mode == "CTR_PBL") {
    center_val <- 0
    if (is.finite(rg_val) && rg_val > 0) {
      ucl_red <- 0.5 * rg_val
      lcl_red <- if (pbl_symmetric) -ucl_red else -Inf

      s_borders <- if (pbl_symmetric) {
        data.frame(
          lim   = c(-3, 0, 3),
          label = c("-0.5x RG", "0", "0.5x RG"),
          val   = c(lcl_red, 0, ucl_red),
          color = c(hex_palette[4], hex_palette[5], hex_palette[4]),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          lim   = c(0, 3),
          label = c("0", "0.5x RG"),
          val   = c(0, ucl_red),
          color = c(hex_palette[5], hex_palette[4]),
          stringsAsFactors = FALSE
        )
      }

      out_r1 <- !is.na(values) & (values < lcl_red | values > ucl_red)
      limit_desc <- c(
        "Doel (blauw): 0",
        if (pbl_symmetric) {
          sprintf("Rood: +/- %g (0.5x RG=%g)", round(ucl_red, digits), round(rg_val, digits))
        } else {
          sprintf("Rood: %g (0.5x RG=%g)", round(ucl_red, digits), round(rg_val, digits))
        }
      )

      if (!is.na(max_s_plot) && max_s_plot > 0) {
        smax <- (max_s_plot / 3) * ucl_red * 1.5
        non_extreme_min <- suppressWarnings(min(c(0, data$ENTRY[data$ENTRY >= -ucl_red]), na.rm = TRUE))
        smin <- if (pbl_symmetric) -smax else (non_extreme_min - 0.25 * ucl_red)
        if (any(data$ENTRY > smax | data$ENTRY < smin, na.rm = TRUE)) {
          zoom_range <- c(smin, smax)
        }
      }
    } else {
      ucl_red <- Inf
      lcl_red <- -Inf
      s_borders <- data.frame(lim = 0, label = "0", val = 0, color = hex_palette[5], stringsAsFactors = FALSE)
      out_r1 <- rep(FALSE, length(values))
      warning_msg <- "Let op: COMPONENT.CLAMP_LOW ontbreekt of is ongeldig in LIMS; rode grens (0.5x RG) kon niet berekend worden."
      limit_desc <- c("Doel (blauw): 0", "Rood: CLAMP_LOW ontbreekt")
    }

    out_r2     <- rep(FALSE, length(values)) # R2 disabled
    bias       <- if (length(values) > 0L) qcc_rule02(values, center_val, run = 9) else logical(0)
    drift      <- if (length(values) > 0L) qcc_rule03(values, run = 6) else logical(0)
    mode_badge <- "CTR PBL (Procedureblanco)"

    # -------------------------------------------------------------------
    # BRANCH 2: CTR RF (Kalibratiecontrole - SAMPLE_TYPE == "CONTROL")
    # Blue line = CV, Red lines = 0.9 * CV and 1.1 * CV. Active: R1, R3, R4.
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
        sprintf("Rood (+/-10%%): %g .. %g", round(lcl_red, digits), round(ucl_red, digits))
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
    mode_badge <- "CTR RF (Kalibratiecontrole)"

    # -------------------------------------------------------------------
    # BRANCH 3: Classic Shewhart (PRCONTROL Matrixreferentie, BLANK, etc.)
    # 7 lines (-3s..+3s around C_CTR_X). Active: R1 (2s for BLANK), R2a, R3, R4.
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

    is_blank <- any(sample_types %in% c("BLANK", "BLANCO"))
    r1_mult  <- if (is_blank) 2 else 3
    lcl_red  <- ctr_x - r1_mult * ctr_sd
    ucl_red  <- ctr_x + r1_mult * ctr_sd

    if (is.finite(ctr_x) && is.finite(ctr_sd) && length(values) > 0L) {
      out_r1 <- qcc_rule01(values, lcl_red, ucl_red, run = 1)
      out_r2 <- qcc_rule05b(values, ctr_x - 2 * ctr_sd, ctr_x + 2 * ctr_sd, run = 2)
      bias   <- qcc_rule02(values, ctr_x, run = 9)
      drift  <- qcc_rule03(values, run = 6)
      limit_desc <- c(
        sprintf("Doel (blauw): %g (CTR_X)", round(ctr_x, digits)),
        sprintf("Rood (+/-%ds): %g .. %g", r1_mult, round(lcl_red, digits), round(ucl_red, digits))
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

    mode_badge <- if ("PRCONTROL" %in% sample_types) {
      "Matrixreferentie (PRCONTROL)"
    } else if (is_blank) {
      "Blanco (BLANK)"
    } else if (length(sample_types)) {
      sample_types[1]
    } else {
      "Shewhart"
    }
  }

  # Build evaluation codes ("R1--R3--", "--------", etc.)
  eval_str <- paste0(
    ifelse(out_r1, "R1", "--"),
    ifelse(out_r2, "R2", "--"),
    ifelse(bias,   "R3", "--"),
    ifelse(drift,  "R4", "--")
  )

  # Map point colors and sizes back onto the full dataset via integer index `idx`
  pt_colors <- rep(hex_palette[1], n)
  pt_sizes  <- rep(base_size, n)
  eval_col  <- rep(NA_character_, n)

  eval_col[idx]  <- eval_str
  pt_colors[idx] <- ifelse(out_r1 | out_r2, hex_palette[4],
                           ifelse(drift | bias,    hex_palette[3], hex_palette[2]))
  pt_sizes[idx]  <- ifelse(out_r1 | out_r2 | drift | bias, 1.5 * base_size, base_size)

  # Dark-to-light blue shading for within-batch replicates (ORDER_WITHIN_BATCH > 1)
  max_rep <- max(data$ORDER_WITHIN_BATCH, na.rm = TRUE)
  if (max_rep > 1L) {
    blue_ramp <- grDevices::colorRampPalette(c("darkblue", colors[1]))(max_rep)
    rep_mask  <- data$ORDER_WITHIN_BATCH > 1L
    pt_colors[rep_mask] <- blue_ramp[data$ORDER_WITHIN_BATCH[rep_mask]]
  }

  # Store computed columns directly on `data` so elc_ggplot_shewhart() can plot it
  data$EVAL  <- eval_col
  data$COLOR <- pt_colors
  data$SIZE  <- pt_sizes

  # Summary statistics (clean excludes values outside active red limits)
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

  # Replicates (EVAL == ".") outside active red action limits
  out_red_df <- tabel_df[tabel_df$EVAL == "." & !is.na(tabel_df$ENTRY) &
                           (tabel_df$ENTRY > ucl_red | tabel_df$ENTRY < lcl_red), , drop = FALSE]

  if (reverse_table_order && nrow(tabel_df) > 1L) {
    tabel_df <- tabel_df[rev(seq_len(nrow(tabel_df))), , drop = FALSE]
  }

  entered_dates <- substr(as.character(data$ENTERED_ON), 1L, 10L)

  chart_payload <- list(
    ana        = as.character(data$ANALYSIS[1]),
    qc         = as.character(data$SAMPLE_NAME[1]),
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
