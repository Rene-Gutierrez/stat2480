library(shiny)

# STAT 2480 | Pearson's chi-square test of independence
# Run with shiny::runApp() from the directory containing this file.

blue <- "#24669A"
orange <- "#B54822"
ink <- "#18324A"
muted <- "#506981"
grid_line <- "#DDE8F0"
limit_count <- 1e12

examples <- list(
  independent = matrix(c(36, 24, 24, 16), nrow = 2, byrow = TRUE),
  associated = matrix(c(42, 18, 18, 22), nrow = 2, byrow = TRUE)
)

# One count matrix drives the margins, fitted model, graphs, and test.
analyse_counts <- function(observed) {
  bad <- !is.finite(observed) | observed < 0 |
    observed > limit_count | observed != floor(observed)
  observed[bad] <- NA_real_
  row_total <- rowSums(observed)
  col_total <- colSums(observed)
  n <- sum(observed)
  d <- list(observed = observed, rows = row_total, cols = col_total, n = n,
            invalid = which(bad, arr.ind = TRUE), have_probs = FALSE, test = FALSE)
  if (any(bad) || n == 0) return(d)
  
  d$have_probs <- TRUE
  d$row_share <- row_total / n
  d$col_share <- col_total / n
  d$observed_share <- observed / n
  d$expected <- outer(row_total, col_total) / n
  d$expected_share <- d$expected / n
  d$empty_rows <- which(row_total == 0)
  d$empty_cols <- which(col_total == 0)
  if (length(d$empty_rows) + length(d$empty_cols) > 0L) return(d)
  
  d$contribution <- (observed - d$expected)^2 / d$expected
  d$X2 <- sum(d$contribution)
  d$df <- (nrow(observed) - 1L) * (ncol(observed) - 1L)
  d$p <- pchisq(d$X2, d$df, lower.tail = FALSE)
  d$small <- sum(d$expected < 5)
  d$test <- TRUE
  d
}

resize_counts <- function(observed, nr, nc) {
  ans <- matrix(0, nr, nc)
  i <- seq_len(min(nr, nrow(observed)))
  j <- seq_len(min(nc, ncol(observed)))
  ans[i, j] <- observed[i, j, drop = FALSE]
  ans
}

joint_limit <- function(d) {
  peak <- 100 * max(d$observed_share, d$expected_share)
  # The 2 x 2 teaching examples both use exactly the same 0–50% view.
  floor_limit <- if (all(dim(d$observed) == 2L)) 50 else 5
  min(100, max(floor_limit, 5 * ceiling(peak / 5 - 1e-12)))
}

# Recheck the teaching examples on startup using this app's calculation.
local({
  a <- analyse_counts(examples$independent)
  b <- analyse_counts(examples$associated)
  stopifnot(a$X2 == 0, a$df == 1, a$p == 1,
            b$X2 == 6.25, b$df == 1, abs(b$p - .0124193306516) < 1e-10,
            identical(a$expected, b$expected),
            joint_limit(a) == 50, joint_limit(b) == 50)
})

count_text <- function(x) {
  if (is.na(x)) "\u2014" else format(x, trim = TRUE, scientific = FALSE, big.mark = ",")
}
number_text <- function(x) trimws(formatC(x, digits = 5, format = "g"))
percent <- function(x, digits = 1L) sprintf("%.*f%%", digits, 100 * x)
p_text <- function(x) {
  if (x == 0) "< 1e-300" else format.pval(x, digits = 4, eps = 0)
}
cell_label <- function(i, j) sprintf("R%d / C%d", i, j)

cell_choices <- function(nr, nc) {
  k <- expand.grid(j = seq_len(nc), i = seq_len(nr))
  setNames(paste(k$i, k$j, sep = ":"), cell_label(k$i, k$j))
}

# Inline SVG: vector graphics, no external plotting or WebGL dependency.
svg_tag <- function(name, ...) htmltools::tag(name, list(...))

svg_label <- function(x, y, label, size = 14, anchor = "middle",
                      color = ink, bold = FALSE, transform = NULL) {
  svg_tag("text", x = x, y = y, "text-anchor" = anchor, fill = color,
          "font-size" = size, "font-weight" = if (bold) 700 else 400,
          transform = transform, label)
}
svg_line <- function(x, y, color = grid_line, width = 1, dash = NULL) {
  svg_tag("line", x1 = x[1L], x2 = x[2L], y1 = y[1L], y2 = y[2L], stroke = color,
          "stroke-width" = width, "stroke-dasharray" = dash)
}
svg_polygon <- function(x, y, fill, stroke = "none", width = 1) {
  svg_tag("polygon", points = paste(sprintf("%.3f,%.3f", x, y), collapse = " "),
          fill = fill, stroke = stroke, "stroke-width" = width,
          "stroke-linejoin" = "round")
}
svg_frame <- function(width, height, description, ...) {
  svg_tag("svg", class = "chart-svg", viewBox = paste(0, 0, width, height),
          role = "img", "aria-label" = description, svg_tag("title", description), ...)
}
tint <- function(color, strength) {
  v <- (1 - strength) + (col2rgb(color)[, 1L] / 255) * strength
  rgb(v[1L], v[2L], v[3L])
}
cell_ink <- function(background) {
  v <- col2rgb(background)[, 1L] / 255
  linear <- ifelse(v <= .04045, v / 12.92, ((v + .055) / 1.055)^2.4)
  luminance <- sum(c(.2126, .7152, .0722) * linear)
  if (luminance > .179) "#000000" else "#FFFFFF"
}

marginal_chart <- function(p, focus, horizontal) {
  W <- 540
  H <- 220
  L <- 56
  R <- 479
  T <- 15
  B <- 183
  step <- if (horizontal) (B - T) / length(p) else (R - L) / length(p)
  ticks <- seq(0, 1, by = .25)
  grid <- lapply(ticks, function(t) {
    if (horizontal) {
      x <- L + (R - L) * t
      tagList(svg_line(c(x, x), c(T, B)),
              svg_label(x, B + 21, percent(t, 0), size = 13, color = muted))
    } else {
      y <- B - (B - T) * t
      tagList(svg_line(c(L, R), c(y, y)),
              svg_label(L - 8, y + 4, percent(t, 0), size = 13,
                        anchor = "end", color = muted))
    }
  })
  bars <- lapply(seq_along(p), function(k) {
    hot <- k == focus
    name <- paste0(if (horizontal) "R" else "C", k)
    edge <- if (hot) ink else "none"
    fill <- tint(blue, if (hot) 1 else .68)
    if (horizontal) {
      y <- T + (k - .5) * step
      end <- L + (R - L) * p[k]
      lab <- tagList(svg_label(L - 9, y + 5, name, anchor = "end", bold = hot),
                     svg_label(end + 7, y + 5, percent(p[k]), size = 13,
                               anchor = "start", bold = hot))
      bar <- svg_tag("rect", x = L, y = y - .29 * step, width = end - L,
                     height = .58 * step, rx = 2, fill = fill, stroke = edge,
                     "stroke-width" = if (hot) 2 else 0)
    } else {
      x <- L + (k - .5) * step
      top <- B - (B - T) * p[k]
      lab <- tagList(svg_label(x, B + 22, name, bold = hot),
                     svg_label(x, max(13, top - 6), percent(p[k]), size = 13, bold = hot))
      bar <- svg_tag("rect", x = x - .29 * step, y = top, width = .58 * step,
                     height = B - top, rx = 2, fill = fill, stroke = edge,
                     "stroke-width" = if (hot) 2 else 0)
    }
    svg_tag("g", class = if (hot) "selected-margin" else NULL, "data-level" = name,
            svg_tag("title", paste(name, percent(p[k], 2))), bar, lab)
  })
  svg_frame(W, H, paste(if (horizontal) "Row" else "Column", "marginal percentages"),
            grid, bars)
}

# Fit the camera to the joint grid and its shared scale, not to individual bars.
perspective <- function(nr, nc, zmax) {
  theta <- 16 * pi / 180
  phi <- 43 * pi / 180
  depth_scale <- 8 * max(nr, nc, 3)
  h <- .65 * max(nr, nc) + .26
  raw <- function(x, y, z) {
    x <- 1.5 * (x - nc / 2)
    y <- y - nr / 2
    z <- h * (z / zmax - .48)
    across <- cos(theta) * x + sin(theta) * y
    forward <- -sin(theta) * x + cos(theta) * y
    deep <- cos(phi) * forward - sin(phi) * z
    up <- cos(phi) * z + sin(phi) * forward
    zoom <- depth_scale / (depth_scale + deep)
    cbind(x = across * zoom, y = -up * zoom, depth = deep)
  }
  bounds <- expand.grid(x = c(0, nc), y = c(0, nr), z = c(0, zmax))
  hull <- raw(bounds$x, bounds$y, bounds$z)
  xx <- range(hull[, "x"])
  yy <- range(hull[, "y"])
  zoom <- min(304 / diff(xx), 160 / diff(yy))
  function(x, y, z) {
    pts <- raw(x, y, z)
    pts[, "x"] <- 216 + zoom * (pts[, "x"] - mean(xx))
    pts[, "y"] <- 94 + zoom * (pts[, "y"] - mean(yy))
    pts
  }
}

perspective_bars <- function(observed, expected, zmax, at) {
  nr <- nrow(observed)
  nc <- ncol(observed)
  project <- perspective(nr, nc, zmax)
  poly <- function(x, y, z, fill, stroke = "none", width = 1) {
    xy <- project(x, y, z)
    svg_polygon(xy[, "x"], xy[, "y"], fill, stroke, width)
  }
  line3 <- function(x, y, z, color = grid_line, width = 1, dash = NULL) {
    xy <- project(x, y, z)
    svg_line(xy[, "x"], xy[, "y"], color, width, dash)
  }
  label3 <- function(x, y, z, txt, dx = 0, dy = 0, anchor = "middle", bold = FALSE) {
    xy <- project(x, y, z)
    svg_label(xy[1L, "x"] + dx, xy[1L, "y"] + dy, txt, size = 14,
              anchor = anchor, bold = bold)
  }
  ticks <- seq(0, zmax, length.out = if (zmax == 50) 6L else 5L)
  bars <- expand.grid(series = c("observed", "expected"), j = seq_len(nc),
                      i = seq_len(nr), stringsAsFactors = FALSE)
  # Both footprints stay inside one cell, with a gap between them.
  center <- bars$j - ifelse(bars$series == "observed", .75, .25)
  depth <- project(center, bars$i - .5, 0)[, "depth"]
  cubes <- lapply(order(depth, decreasing = TRUE), function(k) {
    i <- bars$i[k]
    j <- bars$j[k]
    is_observed <- bars$series[k] == "observed"
    share <- if (is_observed) observed[i, j] else expected[i, j]
    color <- if (is_observed) orange else blue
    top <- 100 * share
    x <- center[k] + c(-.17, .17, .17, -.17)
    y <- i + c(-.76, -.76, -.24, -.24)
    selected <- i == at[1L] && j == at[2L]
    border <- if (selected) ink else tint(color, .92)
    width <- if (selected) 2.2 else .7
    face <- function(k, fill) {
      poly(rep(x, 2)[k], rep(y, 2)[k], rep(c(0, top), each = 4)[k],
           fill, border, width)
    }
    svg_tag("g", class = if (selected) "selected-cell" else NULL,
            "data-cell" = paste(i, j, sep = ":"), "data-series" = bars$series[k],
            svg_tag("title", paste(if (is_observed) "Observed" else "Expected",
                                   cell_label(i, j), "\u2014", percent(share, 2))),
            if (top == 0) poly(x, y, 0, tint(color, .10), border, width) else
              tagList(face(c(2, 3, 7, 6), color),
                      face(c(1, 2, 6, 5), tint(color, .82)),
                      face(5:8, tint(color, .58))))
  })
  i <- at[1L]
  j <- at[2L]
  svg_frame(410, 210,
            "Observed and expected percentages of grand total, paired in each cell",
            poly(c(0, nc, nc, 0), c(0, 0, nr, nr), 0, "#F4F8FC", grid_line),
            poly(c(j - 1, j, j, j - 1), c(i - 1, i - 1, i, i), 0, "#DEEBF7"),
            lapply(0:nc, function(j) line3(j, c(0, nr), 0)),
            lapply(0:nr, function(i) line3(c(0, nc), i, 0)),
            lapply(ticks[-1L], function(z) {
              tagList(line3(c(0, nc), nr, z, dash = "3 3"),
                      line3(0, c(0, nr), z, dash = "3 3"))
            }),
            cubes,
            line3(0, 0, c(0, zmax), muted, 1.2),
            line3(c(0, nc), 0, 0, muted),
            line3(nc, c(0, nr), 0, muted),
            lapply(ticks, function(z) {
              label3(0, 0, z, paste0(number_text(z), "%"), dx = -6, dy = 4, anchor = "end")
            }),
            lapply(seq_len(nc), function(j) {
              label3(j - .5, 0, 0, paste0("C", j), dy = 17, bold = j == at[2L])
            }),
            lapply(seq_len(nr), function(i) {
              label3(nc, i - .5, 0, paste0("R", i), dx = 5, dy = 4, anchor = "start",
                     bold = i == at[1L])
            }),
            svg_label(16, 94, "Percent of grand total", size = 12, color = muted,
                      transform = "rotate(-90 16 94)")
  )
}

flat_heatmap <- function(p, zmax, color, at, label) {
  tags$table(class = "heatmap", "aria-label" = paste(label, "percentages of grand total"),
             tags$thead(tags$tr(tags$th(scope = "col", ""),
                                lapply(seq_len(ncol(p)), function(j) tags$th(scope = "col", paste0("C", j))))),
             tags$tbody(lapply(seq_len(nrow(p)), function(i) {
               tags$tr(tags$th(scope = "row", paste0("R", i)),
                       lapply(seq_len(ncol(p)), function(j) {
                         ratio <- min(1, 100 * p[i, j] / zmax)
                         selected <- i == at[1L] && j == at[2L]
                         background <- tint(color, ratio)
                         tags$td(class = if (selected) "selected-cell" else NULL,
                                 "data-cell" = paste(i, j, sep = ":"),
                                 title = paste(cell_label(i, j), percent(p[i, j], 2)),
                                 style = paste0("background:", background, ";color:", cell_ink(background), ";"),
                                 percent(p[i, j]))
                       }))
             }))
  )
}

tail_chart <- function(stat, df) {
  base <- qchisq(.999, df)
  visible <- stat <= 2.5 * base
  xmax <- if (visible) max(base, 1.14 * stat) else base
  # At df=1 the density is unbounded at zero; clip the top of this plot only.
  x_start <- if (df == 1L) .0001 else 0
  ycap <- 1.12 * dchisq(if (df == 1L) .055 else max(0, df - 2L), df)
  xs <- sort(unique(c(seq(x_start, xmax, length.out = 1100),
                      if (visible && stat > x_start) stat)))
  sx <- function(x) 68 + 514 * x / xmax
  sy <- function(y) 238 - 206 * y / ycap
  tx <- xs[xs >= max(stat, x_start)]
  shape <- svg_polygon(sx(c(tx, rev(tx))), sy(c(dchisq(tx, df), rep(0, length(tx)))),
                       tint(orange, .29))
  xt <- pretty(c(0, xmax), n = 6L)
  xt <- xt[xt >= 0 & xt <= xmax]
  yt <- pretty(c(0, ycap), n = 4L)
  yt <- yt[yt >= 0 & yt <= ycap]
  svg_frame(610, 292, paste("Chi-square density, right-tail area, degrees of freedom:", df),
            svg_tag("defs", svg_tag("clipPath", id = "density-window",
                                    svg_tag("rect", x = 68, y = 32, width = 514, height = 206))),
            lapply(yt, function(z) tagList(
              svg_line(c(68, 582), rep(sy(z), 2)),
              svg_label(61, sy(z) + 4, number_text(z), size = 13, anchor = "end", color = muted)
            )),
            svg_tag("g", "clip-path" = "url(#density-window)",
                    if (length(tx)) shape,
                    svg_tag("polyline", points = paste(sprintf("%.3f,%.3f", sx(xs), sy(dchisq(xs, df))),
                                                       collapse = " "),
                            fill = "none", stroke = blue, "stroke-width" = 2.7)),
            svg_line(c(68, 582), c(238, 238), muted),
            svg_line(c(68, 68), c(32, 238), muted),
            lapply(xt, function(x) svg_label(sx(x), 256, number_text(x), size = 13, color = muted)),
            if (visible) tagList(
              svg_line(rep(sx(stat), 2), c(33, 238), orange, 2, "5 3"),
              svg_label(sx(stat) + if (stat > xmax * .62) -5 else 5, 23,
                        paste0("Observed X\u00b2 = ", number_text(stat)), size = 14,
                        anchor = if (stat > xmax * .62) "end" else "start", color = orange, bold = TRUE)
            ) else svg_label(581, 23, paste0("Observed X\u00b2 = ", number_text(stat), " (off scale \u2192)"),
                             anchor = "end", color = orange, bold = TRUE),
            svg_label(324, 281, "Chi-square statistic", color = muted),
            svg_label(17, 136, "Density", size = 13, color = muted, transform = "rotate(-90 17 136)")
  )
}

ui <- fluidPage(
  title = "Chi-square Test of Independence | STAT 2480",
  tags$head(tags$style(HTML("
    body {background:#edf3f8;color:#18324a;}
    .container-fluid {padding:0;}
    .app {max-width:1550px;margin:auto;height:100vh;height:100dvh;min-height:590px;
      display:flex;flex-direction:column;padding:9px 13px;gap:7px;}
    .app p,.app h1,.app h2,.app h3 {margin:0;}
    .app-header {display:flex;align-items:flex-end;justify-content:space-between;gap:12px;}
    .course {color:#24669a;font-size:11px;font-weight:700;letter-spacing:.13em;}
    .app h1 {font-size:26px;line-height:1.13;font-weight:750;margin:2px 0;}
    .subtitle,.guide {color:#506981;font-size:12px;}
    .app .form-group {margin:0;}
    .app label.control-label {font-size:11px;margin:0 0 2px;}
    .app .form-control {height:28px;padding:3px 5px;border-color:#bdcddd;}
    .app .form-control:focus {border-color:#24669a;box-shadow:0 0 0 2px #c1dbef;}
    .app .btn {font-size:12px;padding:4px 7px;}
    .tab-frame {flex:1;min-height:0;}
    .tab-frame > .tabbable {display:flex;flex-direction:column;height:100%;min-height:0;}
    .tab-frame .nav-tabs a {padding:7px 12px;color:#24557d;font-weight:650;}
    .tab-frame .tab-content {flex:1;min-height:0;}
    .tab-frame .tab-pane.active {height:100%;}
    .overview {display:grid;grid-template-columns:minmax(0,.91fr) minmax(0,1.09fr);
      grid-template-rows:minmax(210px,.96fr) minmax(220px,1.04fr);
      height:100%;gap:8px;padding-top:8px;}
    @media(min-width:881px) {
      .overview:has(.count-table tbody tr:nth-child(5)) {
        grid-template-rows:minmax(210px,1.13fr) minmax(220px,.87fr);}
    }
    .panel-card {background:white;border:1px solid #d4e1ec;border-radius:9px;
      padding:8px 10px;display:flex;flex-direction:column;min-height:0;min-width:0;}
    .card-title {font-size:16px;font-weight:700;line-height:1.2;}
    .card-head,.joint-controls {display:flex;align-items:center;justify-content:space-between;gap:6px;}
    .count-controls {display:flex;align-items:flex-end;gap:5px 8px;flex-wrap:wrap;margin:4px 0;}
    .presets {display:flex;gap:4px;align-items:center;}
    .presets .btn {color:#184e7a;background:#f2f7fc;border-color:#b9cde0;}
    .count-scroll,.details-scroll {overflow:auto;min-height:0;flex:1;}
    .count-table,.heatmap,.contributions {border-collapse:separate;border-spacing:3px 2px;
      table-layout:fixed;width:100%;text-align:center;font-variant-numeric:tabular-nums;}
    .count-table th,.heatmap th,.contributions th {text-align:center;color:#425d75;font-size:12px;}
    .count-table th:first-child {width:36px;}
    .count-table th:last-child {width:57px;}
    .count-table td,.count-table th {padding:0;}
    .count-table input {height:23px !important;text-align:right;font-size:12px;}
    .count-table input[type=number] {-moz-appearance:textfield;appearance:textfield;}
    .count-table input::-webkit-inner-spin-button,.count-table input::-webkit-outer-spin-button
      {-webkit-appearance:none;margin:0;}
    .total-cell {font-weight:700;color:#24557d;background:#edf5fc;border-radius:3px;font-size:12px;}
    .count-table td:has(input:invalid) input {border-color:#b54822;}
    .message {font-size:12px;line-height:1.3;margin-top:3px;}
    .note {color:#506981;}
    .warn {color:#8b4000;background:#fff2de;border-radius:4px;padding:3px 5px;font-weight:600;}
    .plot-area {flex:1;min-height:0;min-width:0;display:flex;flex-direction:column;justify-content:center;}
    .chart-svg {display:block;width:100%;height:100%;min-height:0;max-height:100%;
      font-family:system-ui,sans-serif;}
    .plot-area .shiny-html-output {height:100%;min-height:0;}
    .placeholder {height:100%;display:grid;place-content:center;color:#506981;text-align:center;
      padding:10px;font-size:13px;}
    .joint-wrap {display:flex;flex-direction:column;flex:1;min-height:0;}
    .joint-pair {display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:7px;
      height:100%;min-height:0;}
    .joint-figure {display:flex;flex-direction:column;margin:0;min-height:0;min-width:0;}
    .joint-figure figcaption {text-align:center;font-size:12px;font-weight:750;}
    .joint-grouped {height:100%;}
    .joint-key {display:flex;justify-content:center;align-items:center;column-gap:14px;flex-wrap:wrap;}
    .joint-key-item {display:inline-flex;align-items:center;gap:4px;}
    .joint-swatch {width:10px;height:10px;border-radius:2px;}
    .joint-chart {flex:1;min-height:0;overflow:auto;}
    .heatmap {font-size:11px;margin-top:3px;border-spacing:2px;}
    .heatmap th:first-child {width:23px;}
    .heatmap th,.heatmap td {padding:2px 0;white-space:nowrap;}
    .heatmap td {border-radius:2px;}
    .heatmap .selected-cell {box-shadow:inset 0 0 0 2px #18324a;font-weight:750;}
    .cell-explain {background:#f1f6fc;border-radius:5px;padding:4px 6px;font-size:12px;
      line-height:1.28;margin-top:3px;font-variant-numeric:tabular-nums;}
    .test-view {height:100%;display:flex;flex-direction:column;gap:8px;padding-top:8px;}
    .test-body {flex:1;min-height:0;display:grid;grid-template-columns:minmax(0,1.02fr) minmax(0,1fr);gap:8px;}
    .test-labels {margin-top:4px;font-size:13px;display:flex;flex-wrap:wrap;gap:3px 24px;}
    .metrics {display:flex;gap:7px;margin:7px 0 2px;flex-wrap:wrap;}
    .metric {flex:1;min-width:120px;background:#edf5fc;border-radius:5px;padding:4px 8px;}
    .metric-name {color:#425d75;font-size:12px;display:block;}
    .metric-value {font-size:23px;font-weight:750;display:block;font-variant-numeric:tabular-nums;}
    .contributions {font-size:12px;margin:5px 0;}
    .contributions th:first-child {width:35px;}
    .contributions td {background:#edf5fc;padding:3px 1px;line-height:1.1;border-radius:4px;}
    .contributions td.largest {background:#ffebcd;}
    .contributions td.selected-cell {box-shadow:inset 0 0 0 2px #18324a;}
    .contributions td span {display:block;overflow-wrap:anywhere;}
    .cell-c {font-size:13px;font-weight:750;}
    .tiny {font-size:11px;color:#506981;}
    @media(max-width:880px) {
      .app {height:auto;min-height:100vh;}
      .overview,.test-body {grid-template-columns:minmax(0,1fr);grid-template-rows:auto;height:auto;}
      .plot-area {min-height:190px;}
      .joint-wrap {min-height:205px;}
      .test-body .plot-area {min-height:240px;}
    }
    @media(max-width:485px) {
      .app {padding:7px;}
      .app-header {align-items:flex-start;flex-wrap:wrap;}
      .app h1 {font-size:21px;}
      .count-table,.contributions {min-width:360px;}
      .joint-pair {grid-template-columns:1fr;height:auto;}
      .joint-chart {min-height:185px;}
    }
  "))),
  div(class = "app",
      tags$header(class = "app-header",
                  div(div(class = "course", "STAT 2480  /  CATEGORICAL INFERENCE"),
                      h1("Chi-square test of independence"),
                      tags$p(class = "subtitle", "How different is the observed table from the one predicted by its margins?")),
                  selectInput("focus", "Highlighted cell", cell_choices(2L, 2L), selected = "1:2",
                              selectize = FALSE, width = "120px")
      ),
      div(class = "tab-frame",
          tabsetPanel(id = "tab",
                      tabPanel("Data entry & visualization", value = "data",
                               div(class = "overview",
                                   div(class = "panel-card",
                                       h2(class = "card-title", "Observed counts"),
                                       div(class = "count-controls",
                                           selectInput("nr", "Row levels", 2:6, selected = 2, selectize = FALSE, width = "65px"),
                                           selectInput("nc", "Column levels", 2:6, selected = 2, selectize = FALSE, width = "82px"),
                                           div(class = "presets",
                                               actionButton("independent", "Exact independence", title = "Load the independent 2 by 2 example"),
                                               actionButton("associated", "Association", title = "Load the associated example with the same margins"))
                                       ),
                                       div(class = "count-scroll", uiOutput("entry")),
                                       uiOutput("data_note")
                                   ),
                                   div(class = "panel-card",
                                       h2(class = "card-title", "Row-variable marginal"),
                                       tags$p(class = "guide", "Row total divided by grand total"),
                                       div(class = "plot-area", uiOutput("row_plot"))
                                   ),
                                   div(class = "panel-card",
                                       h2(class = "card-title", "Column-variable marginal"),
                                       tags$p(class = "guide", "Column total divided by grand total"),
                                       div(class = "plot-area", uiOutput("col_plot"))
                                   ),
                                   div(class = "panel-card",
                                       div(class = "joint-controls",
                                           h2(class = "card-title", "Joint distributions"),
                                           selectInput("view", tags$span(class = "sr-only", "Joint chart view"),
                                                       c("Paired 3D bars" = "bars", "Flat heatmap" = "flat"),
                                                       selectize = FALSE, width = "145px")
                                       ),
                                       div(class = "guide", textOutput("scale", inline = TRUE)),
                                       div(class = "joint-wrap plot-area", uiOutput("joint")),
                                       uiOutput("cell_explain")
                                   )
                               )
                      ),
                      tabPanel("Test details", value = "test",
                               div(class = "test-view",
                                   div(class = "panel-card",
                                       h2(class = "card-title", "Pearson's chi-square test"),
                                       div(class = "test-labels",
                                           tags$span(tags$strong(HTML("H<sub>0</sub>: ")), "The row and column variables are independent."),
                                           tags$span(tags$strong(HTML("H<sub>A</sub>: ")), "The variables are associated.")),
                                       uiOutput("test_summary")
                                   ),
                                   div(class = "test-body",
                                       div(class = "panel-card",
                                           h2(class = "card-title", "Cell contributions"),
                                           tags$p(class = "guide", HTML("O = observed &nbsp; E = expected &nbsp; C = (O &minus; E)<sup>2</sup> / E")),
                                           div(class = "details-scroll", uiOutput("contributions")),
                                           uiOutput("worked_cell")
                                       ),
                                       div(class = "panel-card",
                                           h2(class = "card-title", "Chi-square reference distribution"),
                                           div(class = "plot-area", uiOutput("tail")),
                                           tags$p(class = "guide", "The shaded right tail approximates the probability, under independence, of a statistic at least as large as the one observed. It is not the probability that independence is true."),
                                           uiOutput("tail_note")
                                       )
                                   )
                               )
                      )
          )
      )
  )
)

server <- function(input, output, session) {
  grid <- reactiveVal(list(seed = examples$associated, revision = 1L))
  id_for <- function(revision, i, j) paste("count", revision, i, j, sep = "_")
  
  # Unbound fields may use their seed before the new inputs reach the server.
  # Once bound, a blank or invalid input is missing, not zero or its old value.
  counts <- reactive({
    g <- grid()
    m <- g$seed
    known <- names(input)
    for (i in seq_len(nrow(m))) for (j in seq_len(ncol(m))) {
      id <- id_for(g$revision, i, j)
      if (id %in% known) {
        x <- input[[id]]
        m[i, j] <- if (is.numeric(x) && length(x) == 1L) as.double(x) else NA_real_
      }
    }
    m
  })
  model <- reactive(analyse_counts(counts()))
  replace_grid <- function(m) {
    grid(list(seed = m, revision = grid()$revision + 1L))
    choices <- cell_choices(nrow(m), ncol(m))
    current <- input$focus
    selected <- if (length(current) == 1L && current %in% choices) current else "1:2"
    updateSelectInput(session, "focus", choices = choices, selected = selected)
  }
  observeEvent(list(input$nr, input$nc), {
    req(input$nr, input$nc)
    nr <- as.integer(input$nr)
    nc <- as.integer(input$nc)
    req(nr %in% 2:6, nc %in% 2:6)
    m <- model()$observed
    if (!all(dim(m) == c(nr, nc))) replace_grid(resize_counts(m, nr, nc))
  }, priority = 5)
  load_example <- function(m) {
    replace_grid(m)
    updateSelectInput(session, "nr", selected = "2")
    updateSelectInput(session, "nc", selected = "2")
  }
  observeEvent(input$independent, load_example(examples$independent))
  observeEvent(input$associated, load_example(examples$associated))
  
  at <- reactive({
    m <- grid()$seed
    key <- input$focus
    valid <- cell_choices(nrow(m), ncol(m))
    if (length(key) != 1L || !key %in% valid) key <- "1:2"
    as.integer(strsplit(key, ":", fixed = TRUE)[[1L]])
  })
  
  output$entry <- renderUI({
    # Do not depend on counts() here: keep input nodes mounted during edits.
    g <- grid()
    nr <- nrow(g$seed)
    nc <- ncol(g$seed)
    tags$table(class = "count-table", "aria-label" = "Observed counts with row and column totals",
               tags$thead(tags$tr(tags$th(scope = "col", ""),
                                  lapply(seq_len(nc), function(j) tags$th(scope = "col", paste0("C", j))),
                                  tags$th(scope = "col", "Total"))),
               tags$tbody(lapply(seq_len(nr), function(i) {
                 tags$tr(tags$th(scope = "row", paste0("R", i)),
                         lapply(seq_len(nc), function(j) {
                           tags$td(numericInput(id_for(g$revision, i, j),
                                                tags$span(class = "sr-only", paste(cell_label(i, j), "count")),
                                                value = g$seed[i, j], min = 0, max = limit_count,
                                                step = 1, width = "100%"))
                         }),
                         tags$td(class = "total-cell", textOutput(paste0("row_total_", i), inline = TRUE)))
               })),
               tags$tfoot(tags$tr(tags$th(scope = "row", "Total"),
                                  lapply(seq_len(nc), function(j) {
                                    tags$td(class = "total-cell",
                                            textOutput(paste0("col_total_", j), inline = TRUE))
                                  }),
                                  tags$td(class = "total-cell", textOutput("grand_total", inline = TRUE)))))
  })
  for (k in seq_len(6L)) local({
    i <- k
    output[[paste0("row_total_", i)]] <- renderText(count_text(model()$rows[i]))
    output[[paste0("col_total_", i)]] <- renderText(count_text(model()$cols[i]))
  })
  output$grand_total <- renderText(count_text(model()$n))
  
  issue <- reactive({
    d <- model()
    if (nrow(d$invalid)) {
      locations <- cell_label(head(d$invalid[, 1L], 3L), head(d$invalid[, 2L], 3L))
      return(paste0("Enter nonnegative whole counts in ", paste(locations, collapse = ", "),
                    if (nrow(d$invalid) > 3L) ", and other invalid cells" else "",
                    ". Blank cells are not zeros. Maximum per cell: 1 trillion."))
    }
    if (!d$have_probs) return("Add at least one observation. The grand total must be positive.")
    empty <- c(if (length(d$empty_rows)) paste0("R", d$empty_rows),
               if (length(d$empty_cols)) paste0("C", d$empty_cols))
    if (length(empty)) return(paste0("Test paused: zero total in ", paste(empty, collapse = ", "),
                                     ". Populate or remove these levels."))
    NULL
  })
  notice <- function(text, warning = FALSE) {
    div(class = paste("message", if (warning) "warn" else "note"), text)
  }
  placeholder <- function() div(class = "placeholder", "Enter valid counts with a positive total.")
  output$data_note <- renderUI({
    msg <- issue()
    if (!is.null(msg)) return(notice(msg, TRUE))
    notice("The two examples keep both margins fixed.")
  })
  output$row_plot <- renderUI({
    d <- model()
    if (!d$have_probs) return(placeholder())
    marginal_chart(d$row_share, at()[1L], horizontal = TRUE)
  })
  output$col_plot <- renderUI({
    d <- model()
    if (!d$have_probs) return(placeholder())
    marginal_chart(d$col_share, at()[2L], horizontal = FALSE)
  })
  output$scale <- renderText({
    d <- model()
    if (!d$have_probs) return("")
    paste0("Percent of grand total  \u00b7  shared scale: 0\u2013", joint_limit(d), "%")
  })
  output$joint <- renderUI({
    d <- model()
    if (!d$have_probs) return(placeholder())
    zmax <- joint_limit(d)
    selected <- at()
    if (identical(input$view, "flat")) {
      figure <- function(p, color, title) {
        tags$figure(class = "joint-figure",
                    tags$figcaption(style = paste0("color:", color), title),
                    div(class = "joint-chart", flat_heatmap(p, zmax, color, selected, title)))
      }
      return(div(class = "joint-pair", figure(d$observed_share, orange, "Observed"),
                 figure(d$expected_share, blue, "Expected under independence")))
    }
    key <- function(color, label) {
      tags$span(class = "joint-key-item",
                tags$span(class = "joint-swatch", style = paste0("background:", color),
                          "aria-hidden" = "true"), label)
    }
    tags$figure(class = "joint-figure joint-grouped",
                tags$figcaption(class = "joint-key", key(orange, "Observed (left)"),
                                key(blue, "Expected under independence (right)")),
                div(class = "joint-chart",
                    perspective_bars(d$observed_share, d$expected_share, zmax, selected)))
  })
  output$cell_explain <- renderUI({
    d <- model()
    if (!d$have_probs) return(NULL)
    i <- at()[1L]
    j <- at()[2L]
    div(class = "cell-explain",
        tags$strong(cell_label(i, j)), HTML("&nbsp; "),
        paste("Observed", percent(d$observed_share[i, j], 2),
              "\u00b7 Expected", percent(d$expected_share[i, j], 2)), tags$br(),
        paste0(number_text(d$row_share[i]), " \u00d7 ", number_text(d$col_share[j]),
               " = ", number_text(d$expected_share[i, j]),
               ". Independence preserves the margins; it does not make cells equally likely."))
  })
  
  output$test_summary <- renderUI({
    d <- model()
    metric <- function(label, value) {
      div(class = "metric", tags$span(class = "metric-name", label),
          tags$span(class = "metric-value", value))
    }
    dash <- "\u2014"
    tagList(div(class = "metrics",
                metric("Observed X\u00b2", if (d$test) number_text(d$X2) else dash),
                metric("Degrees of freedom", if (d$test) d$df else dash),
                metric("Approximate p-value", if (d$test) p_text(d$p) else dash)),
            if (!is.null(issue())) notice(issue(), TRUE),
            if (d$test && d$small > 0L)
              notice(sprintf("%d expected count%s below 5. The chi-square approximation may be unreliable.",
                             d$small, if (d$small == 1L) " is" else "s are"), TRUE),
            notice("Uncorrected Pearson test. Assumes independent observations, each counted in exactly one cell."))
  })
  output$contributions <- renderUI({
    d <- model()
    if (!d$test) return(div(class = "placeholder", "Cell contributions appear when the test can run."))
    top <- max(d$contribution)
    ties <- abs(d$contribution - top) <= 8 * .Machine$double.eps * max(1, top)
    tags$table(class = "contributions", "aria-label" = "Observed, expected and chi-square contribution of each cell",
               tags$thead(tags$tr(tags$th(scope = "col", ""),
                                  lapply(seq_len(ncol(d$observed)), function(j) {
                                    tags$th(scope = "col", paste0("C", j))
                                  }))),
               tags$tbody(lapply(seq_len(nrow(d$observed)), function(i) {
                 tags$tr(tags$th(scope = "row", paste0("R", i)),
                         lapply(seq_len(ncol(d$observed)), function(j) {
                           tags$td(class = paste(if (ties[i, j]) "largest" else "",
                                                 if (i == at()[1L] && j == at()[2L]) "selected-cell" else ""),
                                   "data-cell" = paste(i, j, sep = ":"),
                                   tags$span(paste("O", count_text(d$observed[i, j]))),
                                   tags$span(paste("E", number_text(d$expected[i, j]))),
                                   tags$span(class = "cell-c", paste("C", number_text(d$contribution[i, j]))))
                         }))
               }))
    )
  })
  output$worked_cell <- renderUI({
    d <- model()
    if (!d$test) return(NULL)
    i <- at()[1L]
    j <- at()[2L]
    O <- d$observed[i, j]
    E <- d$expected[i, j]
    equal <- abs(O - E) <= 8 * .Machine$double.eps * max(1, O, E)
    direction <- if (equal) "exact match" else if (O > E) "above expectation" else "below expectation"
    div(class = "cell-explain",
        tags$strong(paste(cell_label(i, j), "\u00b7", direction)), tags$br(),
        paste0("E = (", count_text(d$rows[i]), " \u00d7 ", count_text(d$cols[j]),
               ") / ", count_text(d$n), " = ", number_text(E), "."),
        tags$br(), paste0("C = (", count_text(O), " \u2212 ", number_text(E),
                          ")\u00b2 / ", number_text(E), " = ", number_text(d$contribution[i, j]), "."),
        tags$br(), tags$span(class = "tiny", "Amber cells have the largest contribution (including ties)."))
  })
  output$tail <- renderUI({
    d <- model()
    if (!d$test) return(div(class = "placeholder", "The reference curve appears when the test can run."))
    tail_chart(d$X2, d$df)
  })
  output$tail_note <- renderUI({
    d <- model()
    if (!d$test) return(NULL)
    extra <- c(if (d$X2 > 2.5 * qchisq(.999, d$df)) "The right tail starts beyond the displayed axis.",
               if (d$df == 1L) "For 1 df, the density rises without bound at 0; the peak is clipped.")
    if (length(extra)) notice(paste(extra, collapse = " "))
  })
}

shinyApp(ui, server)
