# --- 1. Generate dummy data (all 4 QC_TYPES + both mu encodings) ---
dummy <- inbolimsintern::generate_dummy_qc_data(n_batches = 30L, seed = 42L)

# --- 2. Test JS/HTML report mode (exact path used by LabWare LIMS) ---
out_html <- file.path(tempdir(), "test_qc_dummy.html")
custom_css <- tryCatch(inbolimsintern::get_labware_css(), error = function(e) "")

t0 <- proc.time()[["elapsed"]]
inbolimsintern::generate_qc_charts(
  alldata     = dummy,
  output_mode = "js_html",
  htmlfile    = out_html,
  fig_height  = 540L,
  custom_css  = custom_css
  # , pbl_symmetric = TRUE  # uncomment to test symmetric +/-0.5x RG on CTR PBL
)
elapsed <- proc.time()[["elapsed"]] - t0

cat(sprintf(
  "JS/HTML mode: %d rows -> %.3f s | %.1f KB\nFile: %s\n",
  nrow(dummy), elapsed, file.info(out_html)$size / 1024, out_html
))
utils::browseURL(out_html)

# --- 3. Test explicit ggplot2 mode (for interactive RStudio work) ---
plots <- inbolimsintern::generate_qc_charts(
  alldata     = dummy,
  output_mode = "ggplot",
  use_zoom    = TRUE
)

print(names(plots))                        # List all generated chart keys
print(plots[[grep("CTR_RF_CU", names(plots))]])   # CTR RF (0.9x/1.1x CV)
print(plots[[grep("CTR_PBL", names(plots))]])     # CTR PBL (0 / 0.5x RG)
print(plots[[grep("MRF_RIVER", names(plots))]])   # PRCONTROL (classic Shewhart)

# Inspect underlying summary / borders / replicate outliers for any chart
prep <- attr(plots, "prepared")
View(prep[[1]]$summary)
View(prep[[1]]$tabel)

# --- 4. Optional: preview rendered SQL from inst/sql/qc_shewhart_query.sql ---
sql_preview <- inbolimsintern::build_qc_sql_from_template(
  conn       = NULL,
  analysis   = "ICP_WATER",
  components = c(paste0("Cu (", intToUtf8(0x00B5L), "g/L)"), "NO3-N (mg/L)"),
  earliest   = "{ts '2022-12-21 00:00:00'}",
  latest     = "{ts '2026-12-21 00:00:00'}",
  maxpoints  = 30L
)
cat(sql_preview)
