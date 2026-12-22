# =====================================================================
# R/elc_plot_combo.R
# Explicit ggplot2 renderer (for RStudio analysis) + top-level dispatcher.
# =====================================================================

#' Build a static ggplot2 control chart from an elc_prepare_combo() result
#'
#' Only loads ggplot2 when explicitly called (kept in Suggests/lazy namespace
#' so LIMS JavaScript runs pay zero ggplot2 startup cost).
#'
#' @param prepped Output list from `elc_prepare_combo()`.
#' @param use_zoom Logical; apply the 5-sigma / detail Y-axis zoom window if extreme outliers exist.
#' @return A `ggplot` object.
#' @export
elc_ggplot_shewhart <- function(prepped, use_zoom = TRUE) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required when output_mode = 'ggplot'.")
  }

  # Avoid R CMD check note on ggplot2's pronoun .data
  .data <- NULL

  df      <- prepped$plot_data
  borders <- prepped$borders
  cfg     <- prepped$chart
  eval_df <- df[df$CHECK_RULES, , drop = FALSE]

  n_points  <- nrow(eval_df)
  text_size <- if (n_points <= 50L) 8 else max(8 * (50 / n_points), 4)

  subtitle_txt <- paste0("Type: ", cfg$sampleType)
  if (nzchar(cfg$warningMsg)) {
    subtitle_txt <- paste0(subtitle_txt, "\n", cfg$warningMsg)
  }

  y_scale <- if (nrow(borders) > 0L) {
    ggplot2::scale_y_continuous(
      sec.axis = ggplot2::sec_axis(
        transform = ~ .,
        breaks    = borders$val,
        labels    = borders$label
      )
    )
  } else {
    ggplot2::scale_y_continuous()
  }

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data[["BATCHNR"]], y = .data[["ENTRY"]]))

  if (nrow(borders) > 0L) {
    p <- p + ggplot2::geom_hline(
      data        = borders,
      mapping     = ggplot2::aes(yintercept = .data[["val"]]),
      colour      = borders$color,
      linewidth   = 0.6
    )
  }

  if (nrow(eval_df) > 1L) {
    p <- p + ggplot2::geom_path(
      data      = eval_df,
      mapping   = ggplot2::aes(x = .data[["BATCHNR"]], y = .data[["ENTRY"]], group = 1L),
      colour    = cfg$lineColor,
      linewidth = 0.6
    )
  }

  rep_df <- df[!df$CHECK_RULES, , drop = FALSE]
  
  if (nrow(rep_df) > 0L) {
    p <- p + ggplot2::geom_point(
      data    = rep_df,
      mapping = ggplot2::aes(x = .data[["BATCHNR"]], y = .data[["ENTRY"]]),
      colour  = rep_df$COLOR,
      size    = rep_df$SIZE
    )
  }
  
  p <- p +
    ggplot2::geom_point(
      data    = eval_df,
      mapping = ggplot2::aes(x = .data[["BATCHNR"]], y = .data[["ENTRY"]]),
      colour  = eval_df$COLOR,
      size    = eval_df$SIZE
    ) +
    ggplot2::scale_x_continuous(
      breaks = eval_df$BATCHNR,
      labels = eval_df$BATCH
    ) +
    y_scale +
    ggplot2::labs(
      title    = paste0(cfg$comp, "  |  QC: ", cfg$qc, "  (", cfg$ana, ")"),
      subtitle = subtitle_txt,
      x        = "Batch",
      y        = paste0("Waarde [", cfg$units, "]")
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      axis.text.x   = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5, size = text_size),
      plot.subtitle = ggplot2::element_text(size = 9, colour = "#334155")
    )

  if (isTRUE(use_zoom) && !is.null(cfg$zoomRange) && length(cfg$zoomRange) == 2L) {
    p <- p + ggplot2::coord_cartesian(ylim = cfg$zoomRange)
  }

  p
}

#' Generate QC charts in explicit JavaScript-HTML, ggplot2, or data-only mode
#'
#' @param alldata Data frame returned by the QC SQL query (or `generate_dummy_qc_data()`).
#' @param output_mode Explicit output selector:
#'   - `"js_html"`: Writes the self-contained Vanilla JS/SVG HTML report to `htmlfile`.
#'   - `"ggplot"`: Returns a named list of `ggplot2` objects (plus `attr(res, "prepared")` data).
#'   - `"data"`: Returns the named list of `elc_prepare_combo()` results without rendering.
#' @param htmlfile Target `.html` file path (required when `output_mode = "js_html"`).
#' @param fig_height Height in pixels of each SVG plot in HTML mode (default `540L`).
#' @param use_zoom Logical; apply detail Y-axis zoom in `"ggplot"` mode (default `TRUE`).
#' @param custom_css Optional CSS string appended to the HTML report stylesheet.
#' @param ... Additional arguments forwarded to `elc_prepare_combo()` (e.g. `pbl_symmetric`).
#' @return File path (invisibly) for `"js_html"`, named list of `ggplot` objects for `"ggplot"`,
#'   or named list of prepared combo lists for `"data"`.
#' @export
generate_qc_charts <- function(alldata,
                               output_mode = c("js_html", "ggplot", "data"),
                               htmlfile = NULL,
                               fig_height = 540L,
                               use_zoom = TRUE,
                               custom_css = "",
                               ...) {
  output_mode <- match.arg(output_mode)

  if (is.null(alldata) || nrow(alldata) == 0L) {
    stop("Cannot generate QC charts: 'alldata' has 0 rows.")
  }

  # Normalize column names to uppercase for consistent downstream lookup
  colnames(alldata) <- toupper(colnames(alldata))

  # Normalize micro / Greek mu once across the entire dataset
  alldata$ANALYSIS    <- normalize_mu(alldata$ANALYSIS)
  alldata$SAMPLE_NAME <- as.character(alldata$SAMPLE_NAME)
  alldata$NAME        <- normalize_mu(alldata$NAME)
  alldata$UNITS       <- normalize_mu(alldata$UNITS)
  alldata$COMBI       <- paste(alldata$ANALYSIS, alldata$SAMPLE_NAME, alldata$NAME, sep = "---")

  # Split once in Base R (preserving deterministic ANALYSIS -> NAME -> SAMPLE_NAME order)
  first_rows     <- which(!duplicated(alldata$COMBI))
  ord            <- order(alldata$ANALYSIS[first_rows],
                          alldata$NAME[first_rows],
                          alldata$SAMPLE_NAME[first_rows])
  ordered_combis <- alldata$COMBI[first_rows[ord]]
  split_list     <- split(alldata, factor(alldata$COMBI, levels = ordered_combis))

  combo_results <- lapply(split_list, elc_prepare_combo, ...)

  if (output_mode == "data") {
    return(combo_results)
  }

  if (output_mode == "ggplot") {
    plots <- lapply(combo_results, elc_ggplot_shewhart, use_zoom = use_zoom)
    attr(plots, "prepared") <- combo_results
    return(plots)
  }

  # output_mode == "js_html"
  if (is.null(htmlfile) || !nzchar(htmlfile)) {
    stop("Argument 'htmlfile' must be provided when output_mode = 'js_html'.")
  }

  render_qc_report_html(
    combo_results = combo_results,
    htmlfile      = htmlfile,
    fig_height    = fig_height,
    custom_css    = custom_css
  )
}


#Werking
# plots <- generate_qc_charts(my_df, output_mode = "ggplot", use_zoom = TRUE)
# names(plots)
# plots[[1]]                        # Displays the ggplot2 chart in RStudio Plots pane
# attr(plots, "prepared")[[1]]$summary # Inspect the summary data frame
