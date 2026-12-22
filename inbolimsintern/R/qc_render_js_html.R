# =====================================================================
# R/qc_render_js_html.R
# Fast HTML table builder, commented Vanilla JS SVG engine, and
# atomic local-temp-to-network HTML writer.
# =====================================================================

#' Vectorized HTML table builder (replaces DT::datatable)
#'
#' Why this deviates from DT::datatable():
#' DT serializes every table into a htmlwidget JSON blob and initializes jQuery
#' DataTables in the browser. For 20 combinations x 3 tables = 60 widgets, that
#' added megabytes of JS and seconds of build/open time. Here, each column is
#' escaped as a vector in C via gsub(), and do.call(paste0, ...) glues all rows
#' together in sub-millisecond time.
#' @keywords internal
build_html_table <- function(df, max_height = NULL, highlight_eval = FALSE) {
  if (is.null(df) || nrow(df) == 0L) return("")

  ths   <- paste0("<th>", html_escape(colnames(df)), "</th>", collapse = "")
  thead <- paste0("<thead><tr>", ths, "</tr></thead>")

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

#' Return pure 7-bit ASCII Vanilla JavaScript SVG chart renderer
#'
#' Note: Split into two <6 KB string literals with zero \u escapes so R's
#' parser works identically in UTF-8 and Windows-1252 locales.
#' @keywords internal
get_qc_chart_js <- function() {
  part1 <- '
(function() {
  // 1. Compute human-friendly Y-axis grid steps (1, 2, 5 * 10^k)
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

  // 2. Helper to create SVG elements (SVG requires createElementNS, not createElement)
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

  // 3. Create one shared floating HTML tooltip div attached to document.body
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

  // 4. Main SVG renderer for a single control chart container
  //    `useZoom` toggles between the 5s/detail window and full outlier range.
  function renderChart(container, cfg, figHeight, useZoom) {
    container.innerHTML = "";
    var pts = cfg.points || [];
    if (!pts.length) return;

    var borders = (cfg.borders || []).filter(function(b) { return b.val !== null && isFinite(b.val); });
    var hasZoom = Array.isArray(cfg.zoomRange) && cfg.zoomRange.length === 2;
    var zLbl = cfg.zoomLabel || "Detailbereik";

    // Optional toggle button when extreme outliers exceed the 5s/detail window
    if (hasZoom) {
      var bar = document.createElement("div");
      bar.className = "qc-chart-toolbar";
      var btn = document.createElement("button");
      btn.type = "button";
      btn.className = "qc-zoom-btn";
      btn.textContent = useZoom
        ? ("Zoom (" + zLbl + ") actief - klik voor alle punten")
        : ("Bereik: Alle punten - klik voor zoom (" + zLbl + ")");
      btn.onclick = function() { renderChart(container, cfg, figHeight, !useZoom); };
      bar.appendChild(btn);
      container.appendChild(bar);
    }

    // Layout geometry: bottom=135 reserves space for rotated 90-deg batch names;
    // right=68 reserves space for border labels ("0.5x RG", "1.1x CV", "+3s")
    var W = Math.max(container.clientWidth || 920, 620);
    var H = figHeight || 540;
    var pad = { top: 22, right: 68, bottom: 135, left: 74 };
    var plotW = W - pad.left - pad.right;
    var plotH = H - pad.top - pad.bottom;

    // X domain (chronological BATCHNR integer index)
    var bNums = pts.map(function(p) { return p.batchnr; });
    var xMin = Math.min.apply(null, bNums) - 0.5;
    var xMax = Math.max.apply(null, bNums) + 0.5;

    // Y domain (either zoomRange from R or min/max across all points + border lines)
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
    var yPad = (yMax - yMin) * 0.08;
    yMin -= yPad;
    yMax += yPad;

    // Coordinate mappers: note that SVG Y=0 is at the TOP, so yPx subtracts from pad.top + plotH
    function xPx(v) { return pad.left + ((v - xMin) / (xMax - xMin)) * plotW; }
    function yPx(v) { return pad.top + plotH - ((v - yMin) / (yMax - yMin)) * plotH; }

    var svg = svgEl("svg", {
      viewBox: "0 0 " + W + " " + H,
      width: "100%",
      height: H,
      style: "background:#ffffff; border:1px solid #e2e8f0; border-radius:4px; display:block;"
    });

    // SVG clipPath prevents zoomed lines from bleeding outside the plot rectangle
    var clipId = "qc-clip-" + Math.random().toString(36).slice(2, 9);
    var defs = svgEl("defs");
    var cp = svgEl("clipPath", { id: clipId });
    cp.appendChild(svgEl("rect", { x: pad.left, y: pad.top, width: plotW, height: plotH }));
    defs.appendChild(cp);
    svg.appendChild(defs);

    svg.appendChild(svgEl("rect", { x: pad.left, y: pad.top, width: plotW, height: plotH, fill: "#fafafa" }));

    // Draw horizontal Y gridlines and numeric tick labels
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
    // Filter first-in-batch evaluated points for X-axis batch labels and connecting trend line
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

    // Draw horizontal control borders (works dynamically for CTR PBL, CTR RF, and Shewhart)
    borders.forEach(function(b) {
      var py = yPx(b.val);
      gPlot.appendChild(svgEl("line", {
        x1: pad.left, x2: pad.left + plotW, y1: py, y2: py,
        stroke: b.color || "#ef4444", "stroke-width": "1.6"
      }));
      if (b.label && py >= pad.top + 6 && py <= pad.top + plotH - 6) {
        svg.appendChild(svgEl("text", {
          x: pad.left + plotW + 6, y: py,
          "text-anchor": "start", "dominant-baseline": "central",
          fill: b.color || "#334155", "font-size": "10", "font-weight": "600"
        }, b.label));
      }
    });

    // Draw light-blue path connecting evaluated batch points
    if (evalPts.length > 1) {
      var dPath = evalPts.map(function(ep, idx) {
        return (idx === 0 ? "M" : "L") + xPx(ep.batchnr).toFixed(1) + "," + yPx(ep.val).toFixed(1);
      }).join(" ");
      gPlot.appendChild(svgEl("path", {
        d: dPath, fill: "none",
        stroke: cfg.lineColor || "#9AC0CD", "stroke-width": "1.6"
      }));
    }

    // Draw individual data points (both evaluated points and within-batch replicates)
    var tooltip = ensureTooltip();
    var orderedPts = pts.filter(function(p) { return !p.is_eval; }).concat(evalPts);
    orderedPts.forEach(function(pt) {
      if (pt.val === null || !isFinite(pt.val)) return;
      var cx = xPx(pt.batchnr);
      var rawY = yPx(pt.val);
      var clipped = rawY < pad.top || rawY > pad.top + plotH;

      // When zoomed in, draw off-scale outliers as edge triangles so laborants still see & hover them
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

    // Outer plot frame and axis titles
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

  // 5. Wire hover tooltip events onto each SVG circle/triangle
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

  // 6. Parse embedded JSON payload once and initialize every chart div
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

  // Works both in full browser tabs and when LabWare MsgBoxHtml injects HTML after DOM load
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", initAllCharts);
  } else {
    initAllCharts();
  }
})();
'
  paste0(part1, part2)
}

#' Assemble and write self-contained HTML report with minimal SMB file-server traffic
#'
#' Why this deviates from save_report_widget() / htmlwidgets::saveWidget():
#' htmlwidgets::saveWidget(selfcontained = TRUE) writes dozens of temporary JS/CSS
#' files into a `_files` folder on the network share, launches pandoc.exe over SMB,
#' and deletes the folder—triggering heavy file-server latency. Here, R writes a
#' single ~60 KB UTF-8 HTML file to local `tempdir()` and performs one atomic
#' sequential `file.copy()` to the shared network path.
#'
#' @param combo_results List of prepared combo outputs from `elc_prepare_combo()`.
#' @param htmlfile Destination HTML path.
#' @param fig_height SVG chart height in pixels.
#' @param custom_css Optional extra CSS rules (e.g. from `get_labware_css()`).
#' @return Normalized destination path (invisibly).
#' @export
render_qc_report_html <- function(combo_results,
                                  htmlfile,
                                  fig_height = 540L,
                                  custom_css = "") {

  n_comb         <- length(combo_results)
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

    toc_items[i] <- sprintf("<li><a href=\"#%s\">%s - %s</a></li>", sid, comp, qc)

    warn_html <- if (nzchar(res$chart$warningMsg)) {
      sprintf("<div class=\"qc-warning\">%s</div>", html_escape(res$chart$warningMsg))
    } else {
      ""
    }

    smry_html  <- build_html_table(res$summary)
    data_html  <- build_html_table(res$tabel, max_height = 360L, highlight_eval = TRUE)
    out3s_html <- if (nrow(res$out3s) > 0L) {
      paste0("<h4>Buiten rode actiegrens (herhalingen)</h4>\n", build_html_table(res$out3s))
    } else {
      ""
    }

    content_blocks[i] <- sprintf(
      "<section id=\"%s\" class=\"qc-section\">
         <h2>Component: %s</h2>
         <h3>QC: %s <span class=\"qc-badge\">%s</span></h3>
         %s
         <div id=\"chart-%s\" class=\"plot-container\"></div>
         <h4>Samenvattende gegevens</h4>
         %s
         <h4>Bijhorende tabel</h4>
         %s
         %s
       </section>",
      sid, comp, qc, html_escape(res$chart$sampleType),
      warn_html, sid, smry_html, data_html, out3s_html
    )
  }

  # Serialize all chart payloads into one compact JSON block
  payload_json <- jsonlite::toJSON(
    list(figHeight = as.integer(fig_height), charts = js_charts),
    auto_unbox = TRUE,
    dataframe  = "rows",
    na         = "null"
  )
  # Escape '</' so a sample name containing '</script>' can never break the HTML tag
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
    .qc-warning { background: #fef3c7; border-left: 4px solid #d97706; color: #92400e; padding: 8px 12px; margin: 8px 0; border-radius: 4px; font-size: 13px; }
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
    "      <li><strong>Matrixreferentie (PRCONTROL) / Blanco (BLANK):</strong> Klassieke Shewhart grenzen (CTR_X met 1s/2s/3s; bij BLANK geldt R1 vanaf 2s). Regels R1, R2a, R3, R4 actief.</li>\n",
    "      <li><strong>Kalibratiecontrole (CONTROL - CTR RF):</strong> Blauwe lijn = CV (C_CERTIFIED_VALUE), rode lijnen = 0.9x CV en 1.1x CV. Regels R1, R3, R4 actief (R2 uitgeschakeld).</li>\n",
    "      <li><strong>Blanco &amp; Procedureblanco (QC_TYPE = BLANK / PRBLANCO):</strong> Blauwe lijn = 0, rode lijnen = -0.5x en +0.5x rapportagegrens (COMPONENT.CLAMP_LOW). Regels R1, R3, R4 actief (R2 uitgeschakeld).</li>\n",
    "      <li><strong>Kalibratiecontrole (QC_TYPE = CONTROL):</strong> Blauwe lijn = CV (C_CERTIFIED_VALUE), rode lijnen = 0.9x CV en 1.1x CV. Regels R1, R3, R4 actief (R2 uitgeschakeld).</li>\n",
    "      <li><strong>Overige types (o.a. PRCONTROL Matrixreferentie, STANDARD):</strong> Klassieke Shewhart grenzen (CTR_X met 1s, 2s, 3s). Regels R1, R2a, R3, R4 actief.</li>\n",    "      <li>Punt telt niet mee (herhaling): blauwe bol, eval = .</li>\n",
    "      <li>Correct punt: groene bol, eval = --------</li>\n",
    "      <li>R1 (buiten rode grens) of R2a (2x buiten 2s, enkel Shewhart): rode bol</li>\n",
    "      <li>R3 (9x zelfde kant doelwaarde) of R4 (6x stijgende/dalende trend): oranje bol</li>\n",
    "    </ul>\n",
    "    <hr>\n",
    paste(content_blocks, collapse = "\n"),
    "\n  </main>\n</div>\n",
    "<script id=\"qc-report-payload\" type=\"application/json\">", payload_json, "</script>\n",
    "<script>\n", get_qc_chart_js(), "\n</script>\n",
    "</body>\n</html>"
  )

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
