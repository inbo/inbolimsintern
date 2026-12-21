# =====================================================================
# 1. ENCODING & STRING HELPERS (Base R)
# =====================================================================

#' Safely normalize Micro Sign (U+00B5), Greek Mu (U+03BC), and Windows-1252 0xB5
normalize_mu <- function(x, replacement = "u") {
  if (is.null(x) || !length(x)) return(x)
  x <- as.character(x)

  # Repair strings mislabelled as UTF-8 that actually contain raw Windows-1252 bytes (0xB5)
  bad <- !is.na(x) & is.na(iconv(x, from = "UTF-8", to = "UTF-8"))
  if (any(bad)) {
    x[bad] <- iconv(x[bad], from = "Windows-1252", to = "UTF-8", sub = "byte")
  }

  # Convert native Windows-1252 / latin1 strings to valid UTF-8 before regex matching
  x <- enc2utf8(x)

  # Match U+00B5, U+03BC, <b5>, and Windows R non-UTF-8 locale fallbacks (<U+03BC>)
  pattern <- paste0("(\u00B5|\u03BC|<b5>|<U\\+00[bB]5>|<U\\+03[bB][cC]>)")
  gsub(pattern, replacement, x, perl = TRUE)
}

#' Read a LIMS .SQL file safely in both Windows-1252 and UTF-8 R locales
read_sql_file_safe <- function(path) {
  raw_bytes <- readBin(path, what = "raw", n = file.info(path)$size)
  txt <- rawToChar(raw_bytes)
  Encoding(txt) <- "UTF-8"
  if (is.na(iconv(txt, from = "UTF-8", to = "UTF-8"))) {
    Encoding(txt) <- "latin1"
    txt <- enc2utf8(txt)
  }
  txt
}

#' Vectorized R color name -> #RRGGBB hex converter
r_col_to_hex <- function(cols) {
  u <- unique(cols)
  rgb_m <- grDevices::col2rgb(u)
  hex_u <- grDevices::rgb(rgb_m[1, ], rgb_m[2, ], rgb_m[3, ], maxColorValue = 255)
  hex_u[match(cols, u)]
}

#' Fast vectorized HTML escaping
html_escape <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;",  x, fixed = TRUE)
  x <- gsub(">", "&gt;",  x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

# =====================================================================
# 2. FAST SESSION SETUP (No dplyr, no Pandoc DB lookup needed)
# =====================================================================

r_session_setup_fast <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (length(args) < 3L) {
    stop("At least 3 arguments required: odbc, call_id, user")
  }

  odbc      <- args[1]
  call_id   <- as.numeric(args[2])
  user_name <- args[3]

  env_name <- if (grepl("PRD", odbc, fixed = TRUE)) {
    "PRD"
  } else if (grepl("UAT", odbc, fixed = TRUE)) {
    "UAT"
  } else if (grepl("DEV", odbc, fixed = TRUE)) {
    "DEV"
  } else {
    "UNKNOWN"
  }

  inbolimsintern:::get_current_environment(env_name)
  inbolimsintern:::load_encrypted_renviron()

  conn <- limsdb_connect(env = env_name)

  write_db_log(
    message   = "R session setup successful",
    status    = "P",
    conn      = conn,
    call_id   = call_id,
    user_name = user_name
  )

  params <- read_db_arguments(conn, call_id)
  list(conn = conn, user_name = user_name, call_id = call_id, params = params, env = env_name)
}

# =====================================================================
# 3. BASE-R QC DATA PREPARATION (Replaces elc_htmldata + plot prep)
# =====================================================================

elc_prepare_combo <- function(plotdata,
                              colors = c("lightblue3", "green4", "orange", "red", "blue4"),
                              base_size = 1.5,
                              expected_value = NULL,
                              expected_sd = NULL,
                              max_s_plot = 5,
                              digits = 5L,
                              reverse_table_order = TRUE) {

  # Normalize column names to uppercase once
  colnames(plotdata) <- toupper(colnames(plotdata))

  # Sort chronologically by BATCHNR, then ORDER_NUMBER
  ord <- order(as.numeric(plotdata$BATCHNR), as.numeric(plotdata$ORDER_NUMBER))
  data <- plotdata[ord, , drop = FALSE]

  n <- nrow(data)
  data$BATCHNR     <- as.numeric(data$BATCHNR)
  data$ENTRY       <- as.numeric(data$ENTRY)
  data$CHECK_RULES <- !duplicated(data$BATCHNR)
  data$ORDER       <- seq_len(n)

  # Within-batch replicate index (1 = evaluated point, 2..k = replicate points)
  data$ORDER_WITHIN_BATCH <- ave(data$BATCHNR, data$BATCHNR, FUN = seq_along)

  # Limits from highest PRODUCT VERSION present in subset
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

  product <- paste(sort(unique(as.character(data$PRODUCT[!is.na(data$PRODUCT)]))), collapse = ",")
  product_version <- paste(sort(unique(data$VERSION[!is.na(data$VERSION)])), collapse = ",")

  # Identify QC sample type from LabWare QC_TYPES list:
  # BLANK, PRBLANCO, CONTROL (Referentie), PRCONTROL (Matrixreferentie), etc.
  sample_types <- if ("SAMPLE_TYPE" %in% names(data)) unique(as.character(data$SAMPLE_TYPE)) else character(0)

  # Border definition (dynamic array passed straight to JS renderer)
  hex_palette <- r_col_to_hex(colors)
  s_borders <- data.frame(
    lim   = -3:3,
    label = c("-3s", "-2s", "-1s", "Gem", "+1s", "+2s", "+3s"),
    val   = ctr_x + (-3:3) * ctr_sd,
    color = hex_palette[c(4, 3, 2, 5, 2, 3, 4)],
    stringsAsFactors = FALSE
  )
  s_borders <- s_borders[is.finite(s_borders$val), , drop = FALSE]

  # Evaluate Shewhart rules strictly on first QC sample entry per batch
  idx <- which(data$CHECK_RULES)
  values <- data$ENTRY[idx]

  is_blank <- any(sample_types %in% c("BLANK", "BLANCO", "PRBLANCO"))
  r1_mult  <- if (is_blank) 2 else 3

  if (is.finite(ctr_x) && is.finite(ctr_sd) && length(values) > 0L) {
    out3s <- qcc_rule01(values, ctr_x - r1_mult * ctr_sd, ctr_x + r1_mult * ctr_sd, run = 1)
    out2s <- qcc_rule05b(values, ctr_x - 2 * ctr_sd, ctr_x + 2 * ctr_sd, run = 2)
    bias  <- qcc_rule02(values, ctr_x, run = 9)
    drift <- qcc_rule03(values, run = 6)
  } else {
    out3s <- out2s <- bias <- drift <- rep(FALSE, length(values))
  }

  eval_str <- paste0(
    ifelse(out3s, "R1", "--"),
    ifelse(out2s, "R2", "--"),
    ifelse(bias,  "R3", "--"),
    ifelse(drift, "R4", "--")
  )

  # Assign colors and point radii
  pt_colors <- rep(hex_palette[1], n)
  pt_sizes  <- rep(base_size, n)
  eval_col  <- rep(NA_character_, n)

  eval_col[idx] <- eval_str
  pt_colors[idx] <- ifelse(out3s | out2s, hex_palette[4],
                           ifelse(drift | bias,  hex_palette[3], hex_palette[2]))
  pt_sizes[idx]  <- ifelse(out3s | out2s | drift | bias, 1.5 * base_size, base_size)

  # Dark-to-light blue shading for within-batch replicates (ORDER_WITHIN_BATCH > 1)
  max_rep <- max(data$ORDER_WITHIN_BATCH, na.rm = TRUE)
  if (max_rep > 1L) {
    blue_ramp <- grDevices::colorRampPalette(c("darkblue", colors[1]))(max_rep)
    rep_mask  <- data$ORDER_WITHIN_BATCH > 1L
    pt_colors[rep_mask] <- blue_ramp[data$ORDER_WITHIN_BATCH[rep_mask]]
  }

  # Summary statistics (clean vs. all evaluated points)
  lcl3 <- ctr_x - 3 * ctr_sd
  ucl3 <- ctr_x + 3 * ctr_sd
  values_clean <- if (is.finite(lcl3) && is.finite(ucl3)) {
    values[!is.na(values) & values >= lcl3 & values <= ucl3]
  } else {
    values
  }

  safe_round <- function(v, d) ifelse(is.finite(v), round(v, d), NA_real_)
  chart_mean       <- mean(values, na.rm = TRUE)
  chart_sd         <- if (length(values) > 1L) stats::sd(values, na.rm = TRUE) else NA_real_
  chart_mean_clean <- mean(values_clean, na.rm = TRUE)
  chart_sd_clean   <- if (length(values_clean) > 1L) stats::sd(values_clean, na.rm = TRUE) else NA_real_

  summary_df <- data.frame(
    product                  = c(product, product_version),
    param                    = c("gem", "sd"),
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

  # Replicates (EVAL == ".") falling outside 3s limits
  out3s_df <- if (is.finite(lcl3) && is.finite(ucl3)) {
    tabel_df[tabel_df$EVAL == "." & !is.na(tabel_df$ENTRY) &
               (tabel_df$ENTRY > ucl3 | tabel_df$ENTRY < lcl3), , drop = FALSE]
  } else {
    tabel_df[0, , drop = FALSE]
  }

  if (reverse_table_order && nrow(tabel_df) > 1L) {
    tabel_df <- tabel_df[rev(seq_len(nrow(tabel_df))), , drop = FALSE]
  }

  # Optional 5-sigma Y-axis zoom window
  zoom_range <- NULL
  if (!is.na(max_s_plot) && max_s_plot > 0 && is.finite(ctr_x) && is.finite(ctr_sd) && ctr_sd > 0) {
    smin <- ctr_x - max_s_plot * ctr_sd
    smax <- ctr_x + max_s_plot * ctr_sd
    if (any(data$ENTRY > smax | data$ENTRY < smin, na.rm = TRUE)) {
      zoom_range <- c(smin, smax)
    }
  }

  entered_dates <- substr(as.character(data$ENTERED_ON), 1L, 10L)

  # Compact payload serialized to JSON for the client-side SVG renderer
  chart_payload <- list(
    ana        = as.character(data$ANALYSIS[1]),
    qc         = as.character(data$SAMPLE_NAME[1]),
    sampleType = if (length(sample_types)) sample_types[1] else "",
    comp       = as.character(data$NAME[1]),
    units      = unit_label,
    lineColor  = hex_palette[1],
    zoomRange  = zoom_range,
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
    chart   = chart_payload,
    summary = summary_df,
    tabel   = tabel_df,
    out3s   = out3s_df
  )
}

# =====================================================================
# 4. FAST VECTORIZED HTML TABLE BUILDER (Replaces DT::datatable)
# =====================================================================

build_html_table <- function(df, max_height = NULL, highlight_eval = FALSE) {
  if (is.null(df) || nrow(df) == 0L) return("")

  ths <- paste0("<th>", html_escape(colnames(df)), "</th>", collapse = "")
  thead <- paste0("<thead><tr>", ths, "</tr></thead>")

  # Format each column once as an escaped character vector
  cols_esc <- lapply(names(df), function(col_name) {
    vals <- html_escape(df[[col_name]])
    if (highlight_eval && col_name == "EVAL") {
      cls <- ifelse(vals == "--------" | vals == ".", "eval-ok",
                    ifelse(grepl("R1|R2", vals), "eval-err", "eval-warn"))
      paste0("<td class=\"", cls, "\">", vals, "</td>")
    } else {
      paste0("<td>", vals, "</td>")
    }
  })

  row_strings <- do.call(paste0, cols_esc)
  tbody <- paste0("<tbody>\n<tr>", paste(row_strings, collapse = "</tr>\n<tr>"), "</tr>\n</tbody>")
  tbl_html <- paste0("<table class=\"qc-table\">", thead, tbody, "</table>")

  if (!is.null(max_height) && nrow(df) > 15L) {
    return(sprintf("<div class=\"qc-table-scroll\" style=\"max-height:%dpx;\">%s</div>",
                   as.integer(max_height), tbl_html))
  }
  tbl_html
}

# =====================================================================
# 5. ZERO-DEPENDENCY VANILLA JS INTERACTIVE SVG CHART ENGINE
# =====================================================================

get_qc_chart_js <- function() {
  part1 <- '
(function() {
  function niceTicks(min, max, count) {
    if (!isFinite(min) || !isFinite(max)) return [0, 1];
    if (Math.abs(max - min) < 1e-12) { min -= 1; max += 1; }
    var span = max - min;
    var step0 = span / Math.max((count || 7) - 1, 2);
    var mag = Math.pow(10, Math.floor(Math.log10(step0)));
    var norm = step0 / mag;
    var step = (norm <= 1.5 ? 1 : norm <= 3 ? 2 : norm <= 7 ? 5 : 10) * mag;
    var start = Math.ceil(min / step) * step;
    var ticks = [];
    for (var v = start; v <= max + step * 1e-9; v += step) {
      ticks.push(Number(v.toPrecision(12)));
    }
    return ticks;
  }

  function svgEl(tag, attrs, text) {
    var el = document.createElementNS("http://www.w3.org/2000/svg", tag);
    if (attrs) {
      for (var k in attrs) {
        if (Object.prototype.hasOwnProperty.call(attrs, k)) el.setAttribute(k, attrs[k]);
      }
    }
    if (text !== undefined && text !== null) el.textContent = text;
    return el;
  }

  function ensureTooltip() {
    var tt = document.getElementById("qc-floating-tooltip");
    if (!tt) {
      tt = document.createElement("div");
      tt.id = "qc-floating-tooltip";
      tt.className = "qc-tooltip";
      document.body.appendChild(tt);
    }
    return tt;
  }

  function renderChart(container, cfg, figHeight, useZoom) {
    container.innerHTML = "";
    var pts = cfg.points || [];
    if (!pts.length) return;

    var borders = (cfg.borders || []).filter(function(b) { return b.val !== null && isFinite(b.val); });
    var hasZoom = Array.isArray(cfg.zoomRange) && cfg.zoomRange.length === 2;

    if (hasZoom) {
      var bar = document.createElement("div");
      bar.className = "qc-chart-toolbar";
      var btn = document.createElement("button");
      btn.type = "button";
      btn.className = "qc-zoom-btn";
      btn.textContent = useZoom ? "Zoom: \\u00B15s actief (klik voor alle punten)" : "Bereik: Alle punten (klik voor \\u00B15s zoom)";
      btn.onclick = function() { renderChart(container, cfg, figHeight, !useZoom); };
      bar.appendChild(btn);
      container.appendChild(bar);
    }

    var W = Math.max(container.clientWidth || 920, 620);
    var H = figHeight || 540;
    var pad = { top: 22, right: 48, bottom: 135, left: 74 };
    var plotW = W - pad.left - pad.right;
    var plotH = H - pad.top - pad.bottom;

    var bNums = pts.map(function(p) { return p.batchnr; });
    var xMin = Math.min.apply(null, bNums) - 0.5;
    var xMax = Math.max.apply(null, bNums) + 0.5;

    var yMin, yMax;
    if (hasZoom && useZoom) {
      yMin = cfg.zoomRange[0];
      yMax = cfg.zoomRange[1];
    } else {
      var allY = pts.map(function(p) { return p.val; }).concat(borders.map(function(b) { return b.val; }));
      allY = allY.filter(function(v) { return v !== null && isFinite(v); });
      yMin = Math.min.apply(null, allY);
      yMax = Math.max.apply(null, allY);
    }
    if (!isFinite(yMin) || !isFinite(yMax)) { yMin = 0; yMax = 1; }
    if (Math.abs(yMax - yMin) < 1e-12) { yMin -= 1; yMax += 1; }
    var yPad = (yMax - yMin) * 0.06;
    yMin -= yPad;
    yMax += yPad;

    function xPx(v) { return pad.left + ((v - xMin) / (xMax - xMin)) * plotW; }
    function yPx(v) { return pad.top + plotH - ((v - yMin) / (yMax - yMin)) * plotH; }

    var svg = svgEl("svg", {
      viewBox: "0 0 " + W + " " + H,
      width: "100%",
      height: H,
      style: "background:#ffffff; border:1px solid #e2e8f0; border-radius:4px; display:block;"
    });

    var clipId = "qc-clip-" + Math.random().toString(36).slice(2, 9);
    var defs = svgEl("defs");
    var cp = svgEl("clipPath", { id: clipId });
    cp.appendChild(svgEl("rect", { x: pad.left, y: pad.top, width: plotW, height: plotH }));
    defs.appendChild(cp);
    svg.appendChild(defs);

    svg.appendChild(svgEl("rect", { x: pad.left, y: pad.top, width: plotW, height: plotH, fill: "#fafafa" }));

    var yTicks = niceTicks(yMin, yMax, 7);
    yTicks.forEach(function(tv) {
      var py = yPx(tv);
      if (py < pad.top || py > pad.top + plotH) return;
      svg.appendChild(svgEl("line", {
        x1: pad.left, x2: pad.left + plotW, y1: py, y2: py,
        stroke: "#e5e7eb", "stroke-width": "1"
      }));
      svg.appendChild(svgEl("text", {
        x: pad.left - 8, y: py,
        "text-anchor": "end", "dominant-baseline": "central",
        fill: "#475569", "font-size": "11"
      }, String(tv)));
    });
'

  part2 <- '
    var evalPts = pts.filter(function(p) { return p.is_eval; });
    var nEval = evalPts.length;
    var xFontSize = nEval <= 45 ? 11 : Math.max(Math.round(11 * (45 / nEval)), 7);
    var labelStep = nEval > 90 ? Math.ceil(nEval / 90) : 1;

    evalPts.forEach(function(ep, idx) {
      var px = xPx(ep.batchnr);
      svg.appendChild(svgEl("line", {
        x1: px, x2: px, y1: pad.top + plotH, y2: pad.top + plotH + 4,
        stroke: "#94a3b8", "stroke-width": "1"
      }));
      if (idx % labelStep === 0) {
        svg.appendChild(svgEl("text", {
          transform: "translate(" + px + "," + (pad.top + plotH + 8) + ") rotate(-90)",
          "text-anchor": "end", "dominant-baseline": "central",
          fill: "#334155", "font-size": String(xFontSize)
        }, ep.batch));
      }
    });

    var gPlot = svgEl("g", { "clip-path": "url(#" + clipId + ")" });

    borders.forEach(function(b) {
      var py = yPx(b.val);
      gPlot.appendChild(svgEl("line", {
        x1: pad.left, x2: pad.left + plotW, y1: py, y2: py,
        stroke: b.color || "#ef4444", "stroke-width": "1.5"
      }));
      if (b.label && py >= pad.top + 6 && py <= pad.top + plotH - 6) {
        svg.appendChild(svgEl("text", {
          x: pad.left + plotW + 5, y: py,
          "text-anchor": "start", "dominant-baseline": "central",
          fill: b.color || "#334155", "font-size": "10", "font-weight": "600"
        }, b.label));
      }
    });

    if (evalPts.length > 1) {
      var dPath = evalPts.map(function(ep, idx) {
        return (idx === 0 ? "M" : "L") + xPx(ep.batchnr).toFixed(1) + "," + yPx(ep.val).toFixed(1);
      }).join(" ");
      gPlot.appendChild(svgEl("path", {
        d: dPath, fill: "none",
        stroke: cfg.lineColor || "#9AC0CD", "stroke-width": "1.6"
      }));
    }

    var tooltip = ensureTooltip();
    pts.forEach(function(pt) {
      if (pt.val === null || !isFinite(pt.val)) return;
      var cx = xPx(pt.batchnr);
      var rawY = yPx(pt.val);
      var clipped = rawY < pad.top || rawY > pad.top + plotH;

      if (clipped) {
        var edgeY = rawY < pad.top ? pad.top + 5 : pad.top + plotH - 5;
        var tri = svgEl("polygon", {
          points: rawY < pad.top
            ? (cx + "," + (edgeY - 4) + " " + (cx - 4) + "," + (edgeY + 4) + " " + (cx + 4) + "," + (edgeY + 4))
            : (cx + "," + (edgeY + 4) + " " + (cx - 4) + "," + (edgeY - 4) + " " + (cx + 4) + "," + (edgeY - 4)),
          fill: pt.color, stroke: "#1e293b", "stroke-width": "0.6", style: "cursor:pointer;"
        });
        attachHover(tri, pt, cfg, tooltip);
        gPlot.appendChild(tri);
        return;
      }

      var c = svgEl("circle", {
        cx: cx.toFixed(1), cy: rawY.toFixed(1),
        r: String(pt.radius || 4.5),
        fill: pt.color, stroke: "#ffffff", "stroke-width": "0.8",
        style: "cursor:pointer; transition: r 0.1s;"
      });
      attachHover(c, pt, cfg, tooltip);
      gPlot.appendChild(c);
    });

    svg.appendChild(gPlot);

    svg.appendChild(svgEl("rect", {
      x: pad.left, y: pad.top, width: plotW, height: plotH,
      fill: "none", stroke: "#cbd5e1", "stroke-width": "1"
    }));
    svg.appendChild(svgEl("text", {
      transform: "translate(18," + (pad.top + plotH / 2) + ") rotate(-90)",
      "text-anchor": "middle", fill: "#1e293b", "font-size": "12", "font-weight": "600"
    }, "Waarde [" + (cfg.units || "") + "]"));

    var subTitle = "analyse: " + cfg.ana + "   |   qc sample: " + cfg.qc + "   |   component: " + cfg.comp;
    svg.appendChild(svgEl("text", {
      x: pad.left + plotW / 2, y: H - 10,
      "text-anchor": "middle", fill: "#334155", "font-size": "12"
    }, subTitle));

    container.appendChild(svg);
  }

  function attachHover(node, pt, cfg, tooltip) {
    var baseR = pt.radius || 4.5;
    node.addEventListener("mouseenter", function() {
      if (node.tagName === "circle") node.setAttribute("r", String(baseR + 2.2));
      tooltip.innerHTML =
        "<strong>Batch:</strong> " + pt.batch +
        "<br><strong>Staal:</strong> " + (pt.text_id || "-") +
        "<br><strong>Waarde:</strong> " + pt.val + " " + (cfg.units || "") +
        "<br><strong>Ingelezen:</strong> " + (pt.date || "-") +
        "<br><strong>Eval:</strong> " + pt.eval;
      tooltip.style.display = "block";
    });
    node.addEventListener("mousemove", function(ev) {
      var x = ev.clientX + 14;
      var y = ev.clientY - 12;
      if (x + 230 > window.innerWidth) x = ev.clientX - 235;
      tooltip.style.left = x + "px";
      tooltip.style.top = y + "px";
    });
    node.addEventListener("mouseleave", function() {
      if (node.tagName === "circle") node.setAttribute("r", String(baseR));
      tooltip.style.display = "none";
    });
  }

  function initAllCharts() {
    var dataEl = document.getElementById("qc-report-payload");
    if (!dataEl) return;
    var payload = JSON.parse(dataEl.textContent);
    var figHeight = payload.figHeight || 540;
    var charts = payload.charts || {};
    Object.keys(charts).forEach(function(id) {
      var el = document.getElementById("chart-" + id);
      if (el) renderChart(el, charts[id], figHeight, true);
    });
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", initAllCharts);
  } else {
    initAllCharts();
  }
})();
'
  paste0(part1, part2)
}

# =====================================================================
# 6. FULL SELF-CONTAINED HTML ASSEMBLER & ATOMIC NETWORK WRITER
# =====================================================================

render_qc_report_html <- function(combo_results,
                                  htmlfile,
                                  fig_height = 540L,
                                  custom_css = "") {

  n_comb <- length(combo_results)
  toc_items      <- character(n_comb)
  content_blocks <- character(n_comb)
  js_charts      <- vector("list", n_comb)
  section_ids    <- sprintf("qc_sec_%03d", seq_len(n_comb))
  names(js_charts) <- section_ids

  for (i in seq_len(n_comb)) {
    res  <- combo_results[[i]]
    sid  <- section_ids[i]
    comp <- html_escape(res$chart$comp)
    qc   <- html_escape(res$chart$qc)

    js_charts[[sid]] <- res$chart

    toc_items[i] <- sprintf(
      "<li><a href=\"#%s\">%s - %s</a></li>",
      sid, comp, qc
    )

    smry_html  <- build_html_table(res$summary)
    data_html  <- build_html_table(res$tabel, max_height = 360L, highlight_eval = TRUE)
    out3s_html <- if (nrow(res$out3s) > 0L) {
      paste0("<h4>Buiten 3s limieten (herhalingen)</h4>\n", build_html_table(res$out3s))
    } else {
      ""
    }

    content_blocks[i] <- sprintf(
      "<section id=\"%s\" class=\"qc-section\">
         <h2>Component: %s</h2>
         <h3>QC: %s <span class=\"qc-badge\">%s</span></h3>
         <div id=\"chart-%s\" class=\"plot-container\"></div>
         <h4>Samenvattende gegevens</h4>
         %s
         <h4>Bijhorende tabel</h4>
         %s
         %s
       </section>",
      sid, comp, qc, html_escape(res$chart$sampleType), sid,
      smry_html, data_html, out3s_html
    )
  }

  payload_json <- jsonlite::toJSON(
    list(figHeight = as.integer(fig_height), charts = js_charts),
    auto_unbox = TRUE,
    dataframe  = "rows",
    na         = "null"
  )
  # Prevent accidental </script> termination inside JSON strings
  payload_json <- gsub("</", "<\\/", payload_json, fixed = TRUE)

  base_css <- "
    * { box-sizing: border-box; }
    body { margin: 0; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Arial, sans-serif; color: #1e293b; background: #ffffff; }
    .qc-layout { display: flex; min-height: 100vh; }
    .sidebar-toc { width: 280px; flex-shrink: 0; position: sticky; top: 0; height: 100vh; overflow-y: auto; padding: 18px 14px; background: #f8fafc; border-right: 1px solid #cbd5e1; }
    .sidebar-toc h3 { margin-top: 0; font-size: 16px; }
    .toc-list { list-style: none; padding-left: 0; margin: 0; font-size: 13px; }
    .toc-list li { margin-bottom: 6px; }
    .toc-list a { color: #0f172a; text-decoration: none; display: block; padding: 4px 6px; border-radius: 4px; }
    .toc-list a:hover { background: #e2e8f0; }
    .main-content { flex: 1; min-width: 0; padding: 20px 28px; }
    .qc-section { margin-bottom: 42px; padding-bottom: 24px; border-bottom: 2px solid #e2e8f0; }
    .qc-badge { font-size: 12px; font-weight: 500; background: #e2e8f0; color: #334155; padding: 2px 8px; border-radius: 999px; vertical-align: middle; margin-left: 6px; }
    .plot-container { width: 100%; margin: 12px 0 18px 0; }
    .qc-chart-toolbar { display: flex; justify-content: flex-end; margin-bottom: 6px; }
    .qc-zoom-btn { font-size: 12px; padding: 4px 10px; border: 1px solid #94a3b8; background: #f8fafc; border-radius: 4px; cursor: pointer; }
    .qc-zoom-btn:hover { background: #e2e8f0; }
    .qc-table { width: 100%; border-collapse: collapse; font-size: 13px; margin-bottom: 14px; }
    .qc-table th, .qc-table td { border: 1px solid #cbd5e1; padding: 5px 8px; text-align: left; }
    .qc-table thead th { background: #f1f5f9; position: sticky; top: 0; z-index: 1; }
    .qc-table tbody tr:nth-child(even) { background: #f8fafc; }
    .qc-table-scroll { overflow-y: auto; border: 1px solid #cbd5e1; margin-bottom: 14px; }
    .qc-table-scroll .qc-table { margin-bottom: 0; border: none; }
    .eval-ok { color: #15803d; font-family: monospace; }
    .eval-warn { color: #b45309; font-weight: 600; background: #fef3c7; font-family: monospace; }
    .eval-err { color: #b91c1c; font-weight: 700; background: #fee2e2; font-family: monospace; }
    .qc-tooltip { position: fixed; display: none; pointer-events: none; background: rgba(15, 23, 42, 0.94); color: #f8fafc; padding: 8px 11px; border-radius: 6px; font-size: 12px; line-height: 1.45; z-index: 99999; box-shadow: 0 4px 12px rgba(0,0,0,0.2); }
  "

  html_doc <- paste0(
    "<!DOCTYPE html>\n<html lang=\"nl\">\n<head>\n",
    "<meta charset=\"UTF-8\">\n",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">\n",
    "<title>QC Chart Report</title>\n",
    "<style>\n", base_css, "\n", custom_css, "\n</style>\n",
    "</head>\n<body>\n",
    "<div class=\"qc-layout\">\n",
    "  <nav class=\"vw_nav_panel sidebar-toc\">\n",
    "    <h3>Inhoudsopgave</h3>\n",
    "    <ul class=\"toc-list\">\n", paste(toc_items, collapse = "\n"), "\n</ul>\n",
    "  </nav>\n",
    "  <main class=\"main-content\">\n",
    "    <h1>Controlekaart Rapport</h1>\n",
    "    <h2>Leeswijzer</h2>\n",
    "    <p>De blauwe punten worden niet gebruikt bij de berekeningen. ",
    "Hoe donkerder de blauwe bol, hoe eerder in de batch die voorkomt. ",
    "Overtredingen van regels worden in de figuur en tabel aangeduid.</p>\n",
    "    <ul>\n",
    "      <li>Punt telt niet mee: blauwe bol, eval = .</li>\n",
    "      <li>Correct punt: groene bol, eval = --------</li>\n",
    "      <li>R1: Buiten 3 sigma (of 2 sigma bij blanco): rode bol, eval = R1</li>\n",
    "      <li>R2a: 2 opeenvolgend buiten 2 sigma, zelfde kant: rode bol, eval = R2</li>\n",
    "      <li>R3: 9 opeenvolgende aan zelfde kant gemiddelde: oranje bol, eval = R3</li>\n",
    "      <li>R4: 6 opeenvolgende met stijgende of dalende trend: oranje bol, eval = R4</li>\n",
    "    </ul>\n",
    "    <hr>\n",
    paste(content_blocks, collapse = "\n"),
    "\n  </main>\n</div>\n",
    "<script id=\"qc-report-payload\" type=\"application/json\">", payload_json, "</script>\n",
    "<script>\n", get_qc_chart_js(), "\n</script>\n",
    "</body>\n</html>"
  )

  # Write locally first to avoid slow SMB chatter on network drives, then copy once
  target_dir <- dirname(htmlfile)
  if (!dir.exists(target_dir)) {
    dir.create(target_dir, recursive = TRUE)
  }

  tmp_file <- tempfile(pattern = "qc_report_", fileext = ".html")
  on.exit(if (file.exists(tmp_file)) unlink(tmp_file), add = TRUE)

  writeLines(enc2utf8(html_doc), con = tmp_file, useBytes = TRUE)
  if (!file.copy(tmp_file, htmlfile, overwrite = TRUE)) {
    stop("Could not copy generated HTML report to target path: ", htmlfile)
  }

  invisible(normalizePath(htmlfile, mustWork = FALSE))
}
