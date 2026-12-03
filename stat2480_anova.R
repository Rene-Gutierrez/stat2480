# STAT 2480 | One-way ANOVA
# Install once with install.packages("shiny"), then run this app.R in Shiny.
library(shiny)

max_groups <- 6L
max_population <- 20000L
group_color <- c("#006DA3", "#BC4A16", "#007B62", "#865296", "#916000", "#414A9F")
spread_color <- c("#285DB1", "#08766B", "#596574")
ink <- "#172D40"
muted <- "#4E6578"
grid_ink <- "#DEEBF2"

default_settings <- function(k = 3L) {
  data.frame(family = rep("normal", k), mu = rep(10, k), sigma = rep(2, k),
             N = rep(1000, k), nu = rep(0, k), stringsAsFactors = FALSE)
}

preset_choices <- c(
  "Choose a preset" = "",
  "Equal means and SD" = "equal",
  "Means 8 / 10 / 12; SD 2" = "different",
  "Means 8 / 10 / 12; SD 4" = "spread",
  "Equal means/SD; G3 skewed" = "skew"
)

preset_settings <- function(which) {
  d <- default_settings()
  if (which %in% c("different", "spread")) d$mu <- c(8, 10, 12)
  if (which == "spread") d$sigma[] <- 4
  if (which == "skew") {
    d$family[3L] <- "chisq"
    d$nu[3L] <- 3
  }
  d
}

scalar_number <- function(x) {
  if (length(x) != 1L) return(NA_real_)
  suppressWarnings(as.numeric(x))
}

scalar_text <- function(x) if (length(x) == 1L) as.character(x) else ""

is_whole <- function(x) is.finite(x) && x == floor(x)

settings_error <- function(settings) {
  for (i in seq_len(nrow(settings))) {
    s <- settings[i, ]
    message <- if (!s$family %in% c("normal", "chisq")) {
      "choose a distribution."
    } else if (!is.finite(s$mu)) {
      "enter a finite generating mean."
    } else if (!is.finite(s$sigma) || s$sigma <= 0) {
      "enter a positive, finite generating standard deviation."
    } else if (s$family == "chisq" && (!is.finite(s$nu) || s$nu <= 0)) {
      "enter positive, finite chi-square degrees of freedom."
    } else if (!is_whole(s$N) || s$N < 2 || s$N > max_population) {
      sprintf("population size must be a whole number from 2 to %s.",
              format(max_population, big.mark = ","))
    }
    if (!is.null(message)) return(paste0("Group ", i, ": ", message))
  }
  NULL
}

sizes_error <- function(sizes, settings) {
  for (i in seq_along(sizes)) {
    if (!is_whole(sizes[i]) || sizes[i] < 2 || sizes[i] > settings$N[i]) {
      return(sprintf("Group %d: sample size must be a whole number from 2 to %s.",
                     i, format(settings$N[i], big.mark = ",")))
    }
  }
  NULL
}

padded <- function(r, fraction = .07) {
  span <- diff(r)
  padding <- if (span > 0) fraction * span else max(.5, fraction * abs(r[1L]))
  padding <- max(padding, 32 * .Machine$double.eps * max(abs(r)), .Machine$double.xmin)
  r + c(-padding, padding)
}

generate_populations <- function(settings) {
  groups <- lapply(seq_len(nrow(settings)), function(i) {
    s <- settings[i, ]
    y <- if (s$family == "normal") {
      rnorm(s$N, mean = s$mu, sd = s$sigma)
    } else {
      s$mu + (s$sigma / sqrt(s$nu) / sqrt(2)) * (rchisq(s$N, s$nu) - s$nu)
    }
    # Keep enough headroom for differences, squares, and sums of squares.
    limit <- sqrt(.Machine$double.xmax / (24 * max_groups * max_population))
    if (any(!is.finite(y)) || any(abs(y) > limit)) {
      stop("The generated values are too large for reliable plotting and ANOVA. Use smaller parameters.",
           call. = FALSE)
    }
    list(y = y, x = i + runif(length(y), -.30, .30))
  })
  extent <- range(vapply(groups, function(g) range(g$y), numeric(2L)))
  list(settings = settings, groups = groups, extent = extent, limits = padded(extent))
}

# All results in both tabs are computed from these current sample vectors.
anova_stats <- function(samples) {
  n <- lengths(samples)
  k <- length(n)
  m <- sum(n)
  means <- vapply(samples, mean, numeric(1L))
  grand <- means[1L] + sum((n / m) * (means - means[1L]))
  within <- vapply(seq_len(k), function(i) sum((samples[[i]] - means[i])^2), numeric(1L))
  ss_b <- sum(n * (means - grand)^2)
  ss_w <- sum(within)
  ss_all <- ss_b + ss_w
  df_b <- k - 1L
  df_w <- m - k
  ms_b <- ss_b / df_b
  ms_w <- ss_w / df_w
  f <- if (ms_w > 0) ms_b / ms_w else if (ms_b > 0) Inf else NA_real_
  p <- if (is.na(f)) NA_real_ else pf(f, df_b, df_w, lower.tail = FALSE)
  list(n = n, m = m, means = means, grand = grand, sds = sqrt(within / (n - 1L)),
       ss_b = ss_b, ss_w = ss_w, ss_all = ss_all, df_b = df_b, df_w = df_w,
       ms_b = ms_b, ms_w = ms_w, half = sqrt(c(ms_b, ms_w, ss_all / (m - 1L))),
       f = f, p = p)
}

local({
  equal <- anova_stats(list(1:3, 3:5, 5:7))
  unequal <- anova_stats(list(c(1, 3), 5:7))
  stopifnot(equal$ss_b == 24, equal$ss_w == 6, equal$f == 12,
            equal$df_b == 2, equal$df_w == 6, abs(equal$p - .008) < 1e-12,
            isTRUE(all.equal(equal$half, sqrt(c(12, 1, 3.75)))),
            isTRUE(all.equal(unequal$grand, 4.4)),
            isTRUE(all.equal(unequal$half^2, c(19.2, 4 / 3, 5.8))),
            isTRUE(all.equal(unequal$f, 14.4)))
})

take_samples <- function(pop, sizes) {
  ids <- Map(function(g, n) sample.int(length(g$y), n, replace = FALSE),
             pop$groups, sizes)
  values <- Map(function(g, i) g$y[i], pop$groups, ids)
  list(ids = ids, values = values, sizes = sizes, stats = anova_stats(values))
}

fmt <- function(x, digits = 4L) {
  if (is.na(x)) return("\u2014")
  if (is.infinite(x)) return("\u221e")
  format(signif(x, digits), trim = TRUE,
         scientific = x != 0 && (abs(x) >= 1e5 || abs(x) < .001))
}

fmt_p <- function(d) {
  if (is.na(d$p)) "\u2014" else if (is.infinite(d$f)) "0 (limit)" else
    format.pval(d$p, digits = 4, eps = 1e-12)
}

fmt_size <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)

model_notes <- function(pop, sample = NULL) {
  s <- pop$settings
  c(if (any(s$family == "chisq")) "Some groups are skewed.",
    if (length(unique(s$sigma)) > 1L) "Generating standard deviations differ.",
    if (!is.null(sample) && any(sample$sizes / s$N > .10)) {
      "Some samples contain more than 10% of their fixed population."
    })
}

# Plot scaffolding. The population and sample panels use identical y limits.
chart <- function(k, limits, y_title = "Observation value") {
  par(mar = c(2.8, 4.15, .45, .6), mgp = c(2.6, .55, 0),
      xaxs = "i", yaxs = "i", family = "sans", fg = ink)
  plot.new()
  plot.window(c(.5, k + .5), limits)
  ticks <- pretty(limits, n = 5)
  ticks <- ticks[ticks >= limits[1L] & ticks <= limits[2L]]
  if (length(ticks) < 2L) ticks <- seq(limits[1L], limits[2L], length.out = 5L)
  abline(h = ticks, col = grid_ink)
  abline(h = limits[1L], col = "#A8BBC9")
  axis(2, at = ticks, las = 1, cex.axis = .81, tcl = -.2, col = "#A8BBC9", col.axis = muted)
  mtext(y_title, side = 2, line = 3.05, cex = .82, col = muted)
}

category_labels <- function(labels, detail = NULL) {
  x <- seq_along(labels)
  mtext(labels, side = 1, at = x, line = .42, font = 2, cex = .82, col = ink)
  if (!is.null(detail)) mtext(detail, side = 1, at = x, line = 1.45, cex = .72, col = muted)
}

waiting_plot <- function(k, y, message = "Click Take Samples") {
  text((k + 1) / 2, y, message, col = muted, cex = .91)
}

spread_bars <- function(x, mean, half, col) {
  lo <- mean - half
  hi <- mean + half
  segments(x, lo, x, hi, col = col, lwd = 3.8)
  segments(x - .11, lo, x + .11, lo, col = col, lwd = 2.2)
  segments(x - .11, hi, x + .11, hi, col = col, lwd = 2.2)
  points(x, mean, pch = 21, bg = col, col = "white", lwd = 1.2, cex = 1.55)
}

population_plot <- function(pop, sample, limits) {
  k <- length(pop$groups)
  chart(k, limits)
  for (i in seq_len(k)) {
    g <- pop$groups[[i]]
    points(g$x, g$y, pch = 16, col = "#4B627032", cex = if (length(g$y) > 5000) .39 else .56)
    if (!is.null(sample)) {
      s <- sample$ids[[i]]
      points(g$x[s], g$y[s], pch = 21, bg = group_color[i], col = "white",
             lwd = .5, cex = if (length(s) > 400) .55 else 1.0)
    }
  }
  category_labels(paste0("G", seq_len(k)), paste0("N=", fmt_size(pop$settings$N)))
}

group_spread_plot <- function(k, sample, limits) {
  chart(k, limits)
  category_labels(paste0("G", seq_len(k)),
                  if (!is.null(sample)) paste0("n=", fmt_size(sample$sizes)))
  if (is.null(sample)) {
    waiting_plot(k, mean(limits))
  } else {
    d <- sample$stats
    spread_bars(seq_len(k), d$means, d$sds, group_color[seq_len(k)])
  }
}

anova_spread_plot <- function(sample, limits) {
  if (!is.null(sample)) {
    d <- sample$stats
    half <- max(d$half)
    limits <- padded(d$grand + c(-half, half), .15)
  }
  chart(3L, limits, y_title = "Response (summary scale)")
  category_labels(c("Between", "Within", "All obs."),
                  if (!is.null(sample)) paste0("\u00b1", vapply(d$half, fmt, character(1L))))
  if (is.null(sample)) {
    waiting_plot(3L, mean(limits))
  } else {
    abline(h = d$grand, col = "#8196A6", lty = 2, lwd = 1.3)
    spread_bars(1:3, rep(d$grand, 3L), d$half, spread_color)
  }
}

deviation_plot <- function(pop, sample, mode, limits) {
  k <- length(pop$groups)
  chart(k, limits)
  category_labels(paste0("G", seq_len(k)),
                  if (!is.null(sample)) paste0("n=", fmt_size(sample$sizes)))
  if (is.null(sample)) {
    waiting_plot(k, mean(limits), "Take a sample on the first tab")
    return(invisible(NULL))
  }
  d <- sample$stats
  abline(h = d$grand, col = "#516C81", lty = 2, lwd = 1.4)
  for (i in seq_len(k)) {
    center <- d$means[i]
    col <- group_color[i]
    if (identical(mode, "between")) {
      segments(i, d$grand, i, center, col = col, lwd = 4.4)
    } else {
      x <- pop$groups[[i]]$x[sample$ids[[i]]]
      y <- sample$values[[i]]
      segments(x, y, x, center, col = adjustcolor(col, .36), lwd = 1.15)
      points(x, y, col = col, pch = 16, cex = if (length(x) > 300) .44 else .75)
      segments(i - .32, center, i + .32, center, col = col, lwd = 2.1)
    }
    points(i, center, pch = 21, bg = col, col = "white", lwd = 1.3, cex = 1.45)
  }
}

# For very large F, compress the axis and transform the density with its
# Jacobian, so probability is still area. Usual examples use a linear F axis.
f_reference_plot <- function(d = NULL) {
  par(mar = c(3.15, 4.15, .6, .65), mgp = c(2.6, .58, 0),
      xaxs = "i", yaxs = "i", family = "sans", fg = ink)
  if (is.null(d)) {
    plot.new()
    waiting_plot(1L, .5, "Take a sample to see the F reference")
    return(invisible(NULL))
  }
  base <- qf(.997, d$df_b, d$df_w)
  finite_f <- is.finite(d$f)
  compressed <- finite_f && d$f > 2.8 * base
  x_pos <- if (compressed) log1p else identity
  density <- function(x) {
    if (compressed) {
      exp(df(expm1(x), d$df_b, d$df_w, log = TRUE) + x)
    } else {
      df(x, d$df_b, d$df_w)
    }
  }
  right <- if (compressed) {
    min(log(.Machine$double.xmax) - 1e-12, log1p(d$f) + .20)
  } else {
    max(base, if (finite_f) 1.10 * d$f else 0)
  }
  mark <- if (finite_f) x_pos(d$f) else NA_real_
  # Resolve the main body even if the test statistic is far in the tail.
  body <- min(right, x_pos(base))
  x <- sort(unique(c(seq(0, body, length.out = 501L),
                     seq(body, right, length.out = 300L), mark[is.finite(mark) & mark <= right])))
  values <- density(x)
  # F with numerator df = 1 has an infinite density at zero. Cap only
  # the visible tip; the p-value is always calculated from the full F CDF.
  peak <- if (d$df_b == 1L) {
    max(density(x_pos(.035)), values[x >= x_pos(.035)])
  } else {
    max(values)
  }
  upper <- 1.13 * peak
  y <- pmin(values, upper)
  
  plot.new()
  plot.window(c(0, right), c(0, upper))
  abline(h = pretty(c(0, upper), n = 4), col = grid_ink)
  if (finite_f && mark <= right) {
    tail_idx <- x >= mark
    polygon(c(mark, x[tail_idx], right), c(0, y[tail_idx], 0),
            col = "#F3BF92", border = NA)
  }
  lines(x, y, col = "#204A77", lwd = 2.5)
  if (finite_f && mark <= right) {
    abline(v = mark, col = "#9E3419", lwd = 2, lty = 2)
  }
  ticks <- pretty(c(0, right), n = 5L)
  ticks <- ticks[ticks >= 0 & ticks <= right]
  labs <- if (compressed) vapply(expm1(ticks), fmt, character(1L), digits = 3L) else ticks
  axis(1, at = ticks, labels = labs, cex.axis = .79, tcl = -.22, col = "#A8BBC9", col.axis = muted)
  axis(2, las = 1, cex.axis = .79, tcl = -.22, col = "#A8BBC9", col.axis = muted)
  mtext(if (compressed) "F statistic (log-compressed axis)" else "F statistic",
        side = 1, line = 2.0, cex = .82, col = muted)
  mtext(if (compressed) "Adjusted density" else "Density",
        side = 2, line = 3, cex = .82, col = muted)
}

settings_row <- function(i) {
  num <- function(id, label, value, min = NA, max = NA, step = NA) {
    numericInput(paste0(id, "_", i), paste("Group", i, label), value,
                 min = min, max = max, step = step, width = "100%")
  }
  conditionalPanel(sprintf("Number(input.k) >= %d", i),
                   div(class = "settings-row",
                       div(class = "group-tag", tags$span(class = "swatch",
                                                          style = paste0("background:", group_color[i]), "aria-hidden" = "true"),
                           paste0("G", i)),
                       selectInput(paste0("family_", i), paste("Group", i, "distribution"),
                                   c("Normal" = "normal", "Shifted/scaled chi-square" = "chisq"),
                                   selectize = FALSE, width = "100%"),
                       num("mu", "generating mean", 10),
                       num("sigma", "generating standard deviation", 2, min = 0),
                       num("N", "population size", 1000, min = 2, max = max_population, step = 1),
                       num("n", "sample size", 20, min = 2, max = max_population, step = 1),
                       conditionalPanel(sprintf("input.family_%d === 'chisq'", i),
                                        num("nu", "chi-square degrees of freedom", 3, min = 0))
                   )
  )
}

plot_body <- function(id) div(class = "plot-body", plotOutput(id, height = "100%"))

metric <- function(label, value, class = "") {
  div(class = paste("metric", class), span(class = "metric-label", label),
      strong(class = "metric-value", value))
}

ui <- fluidPage(
  title = "One-way ANOVA | STAT 2480",
  tags$head(tags$style(HTML("
    body {background:#eff5f8;color:#172d40;font-family:system-ui,sans-serif;}
    .container-fluid {padding:0;}
    .app {max-width:1620px;margin:auto;padding:10px 14px;height:100vh;height:100dvh;
          display:flex;flex-direction:column;gap:6px;}
    .app h1,.app h2,.app h3,.app p {margin:0;}
    .app h1 {font-size:26px;font-weight:750;line-height:1.13;margin:1px 0 2px;}
    .app h2 {font-size:16px;font-weight:750;line-height:1.25;}
    .app h3 {font-size:13px;font-weight:720;}
    .course {font-size:11px;font-weight:750;letter-spacing:.10em;color:#006480;}
    .caption,.app-footer {font-size:12px;color:#4e6578;line-height:1.3;}
    .app-footer {margin-top:3px;min-height:16px;}
    .tab-frame {flex:1;min-height:0;}
    .tab-frame > .tabbable {height:100%;display:flex;flex-direction:column;}
    .tab-frame .nav-tabs a {padding:7px 12px;font-size:13px;font-weight:680;color:#28506e;}
    .tab-frame .tab-content {flex:1;min-height:0;}
    .tab-frame .tab-pane.active {height:100%;}
    .tab-layout {height:100%;padding-top:8px;display:grid;grid-template-rows:auto minmax(0,1fr);gap:8px;}
    .card {background:white;border:1px solid #ccdee9;border-radius:9px;padding:8px 10px;
           min-height:0;min-width:0;}
    .stack {display:flex;flex-direction:column;}
    .toolbar {display:flex;align-items:flex-end;gap:7px;flex-wrap:wrap;margin-bottom:6px;}
    .toolbar h2 {align-self:center;margin-right:auto;}
    .app .form-group {margin:0;}
    .app label.control-label {font-size:11px;color:#365268;margin:0 0 2px;}
    .app .form-control {height:30px;padding:4px 6px;font-size:12px;border-color:#adbfcc;}
    .app .form-control:focus {border-color:#2877a1;box-shadow:0 0 0 2px #c3e1f1;}
    .toolbar .btn {font-size:12px;font-weight:700;padding:5px 8px;white-space:nowrap;height:30px;}
    .btn-draw {color:white;background:#006b83;border-color:#006b83;}
    .btn-draw:hover,.btn-draw:focus {color:white;background:#00546a;}
    .config-layout {display:grid;grid-template-columns:minmax(0,1.82fr) minmax(290px,1fr);gap:12px;}
    .config-scroll {min-width:0;}
    .settings-row {display:grid;grid-template-columns:40px minmax(135px,1.7fr)
                   repeat(4,minmax(65px,1fr)) minmax(58px,.8fr);align-items:center;gap:5px;
                   margin-bottom:3px;min-width:530px;}
    .settings-header {font-size:11px;font-weight:700;color:#4e6578;margin-bottom:4px;}
    .settings-row .form-control {height:25px;padding:2px 4px;}
    .settings-row label.control-label {position:absolute;width:1px;height:1px;padding:0;margin:-1px;
                 overflow:hidden;clip:rect(0,0,0,0);white-space:nowrap;border:0;}
    .group-tag {font-size:12px;font-weight:720;display:flex;align-items:center;gap:4px;}
    .swatch {width:8px;height:8px;border-radius:50%;display:inline-block;flex-shrink:0;}
    .result-side {background:#f4f8fb;border:1px solid #d6e6ef;border-radius:6px;padding:6px 8px;
                  min-width:0;display:flex;flex-direction:column;gap:4px;}
    .metrics {display:grid;grid-template-columns:1fr .97fr 1fr;gap:5px;}
    .metric {min-width:0;padding:3px 5px;}
    .metric + .metric {border-left:1px solid #d4e5ef;}
    .metric-label {display:block;font-size:11px;line-height:1.25;color:#435e73;}
    .metric-value {display:block;font-size:clamp(14px,1.75vw,27px);white-space:nowrap;color:#193854;
                   font-variant-numeric:tabular-nums;}
    .small-text,.status {font-size:12px;line-height:1.32;}
    .status {min-height:17px;}
    .notice {color:#713400;background:#fff2df;padding:4px 6px;border-radius:4px;}
    .danger-note {color:#86351b;}
    .plot-grid {display:grid;grid-template-columns:minmax(0, .82fr) minmax(0,1.3fr);gap:8px;
                 min-height:0;}
    .section-head {min-height:37px;}
    .right-plots {display:grid;grid-template-columns:minmax(0,1.17fr) minmax(0,1fr);gap:6px;
                  flex:1;min-height:0;}
    .summary-half {border-left:1px solid #deebf2;padding-left:5px;}
    .plot-unit {display:flex;flex-direction:column;min-height:0;min-width:0;}
    .plot-kicker {height:17px;padding-left:6px;font-size:11px;color:#4e6578;font-weight:650;}
    .plot-body {flex:1;min-height:0;min-width:0;position:relative;}
    .plot-body > .shiny-plot-output {position:absolute;inset:0;}
    .detail-grid {display:grid;grid-template-columns:minmax(0,1fr) minmax(0,1.07fr);gap:8px;
                   min-height:0;}
    .detail-head {display:flex;align-items:center;justify-content:space-between;gap:6px;flex-wrap:wrap;}
    .detail-head .shiny-options-group {margin-top:0;}
    .detail-head .radio-inline {font-size:12px;white-space:nowrap;}
    .hypothesis {display:flex;gap:5px 20px;flex-wrap:wrap;font-size:13px;margin:3px 0;}
    .anova-table {width:100%;border-collapse:collapse;margin:5px 0 7px;font-size:12px;
                  font-variant-numeric:tabular-nums;}
    .anova-table th,.anova-table td {border-bottom:1px solid #deebf2;padding:5px 4px;text-align:right;}
    .anova-table th:first-child {text-align:left;}
    .anova-table thead th {color:#4e6578;font-size:11px;}
    .anova-table .between {color:#285db1;background:#eef4fd;}
    .anova-table .within {color:#08766b;background:#edf7f5;}
    .tail-title {margin-top:1px !important;}
    .tail-value {color:#8f3219;font-size:12px;font-weight:750;}
    @media (max-width:1050px) {
      .config-layout {grid-template-columns:minmax(0,1fr) minmax(255px,.45fr);gap:8px;}
      .settings-row {grid-template-columns:34px minmax(125px,1.6fr) repeat(4,minmax(59px,1fr))
                                         minmax(52px,.82fr);gap:4px;min-width:480px;}
      .metric-value {font-size:17px;}
    }
    @media (max-width:900px), (max-height:610px) {
      .app {height:auto;min-height:100vh;}
      .tab-frame > .tabbable,.tab-frame .tab-pane.active,.tab-layout {height:auto;}
      .plot-grid,.detail-grid {grid-template-rows:minmax(335px,auto);}
      .plot-body {min-height:190px;}
    }
    @media (max-width:900px) {
      .plot-grid,.detail-grid,.config-layout {grid-template-columns:minmax(0,1fr);}
      .plot-grid,.detail-grid {grid-auto-rows:minmax(300px,auto);}
      .config-scroll {overflow-x:auto;}
      .app h1 {font-size:23px;}
    }
    @media (max-width:540px) {
      .app {padding:7px;}
      .right-plots {grid-template-columns:minmax(0,1fr);}
      .summary-half {border-left:0;border-top:1px solid #deebf2;padding:5px 0 0;}
      .plot-body {min-height:215px;}
    }
  "))),
  div(class = "app",
      tags$header(div(class = "course", "STAT 2480  /  COMPARING MEANS"),
                  h1("One-way ANOVA"),
                  p(class = "caption",
                    "Compare the separation between group means with the variation within the groups.")),
      div(class = "tab-frame",
          tabsetPanel(id = "tab",
                      tabPanel("Populations and Samples", value = "samples",
                               div(class = "tab-layout",
                                   div(class = "card",
                                       div(class = "toolbar",
                                           h2("Population settings"),
                                           selectInput("k", "Groups", 2:max_groups, selected = 3,
                                                       selectize = FALSE, width = "64px"),
                                           selectInput("preset", "Classroom preset", preset_choices,
                                                       selectize = FALSE, width = "226px"),
                                           actionButton("generate", "Generate Populations"),
                                           actionButton("draw", "Take Samples", class = "btn-draw")),
                                       div(class = "config-layout",
                                           div(class = "config-scroll",
                                               div(class = "settings-row settings-header",
                                                   span("Group"), span("Distribution"), span("Mean \u03bc"),
                                                   span(title = "Generating standard deviation", "Std. dev. \u03c3"),
                                                   span("Pop. size N"), span("Sample n"), span("\u03c7\u00b2 df")),
                                               lapply(seq_len(max_groups), settings_row),
                                               p(class = "caption", "Means and standard deviations describe the generating distributions.")),
                                           div(class = "result-side",
                                               div(class = "status", "aria-live" = "polite", uiOutput("draw_metrics")),
                                               uiOutput("setup_status"),
                                               p(class = "caption",
                                                 "Presets fill the inputs. Generate applies population changes; Take Samples reuses the fixed populations.")))),
                                   div(class = "plot-grid",
                                       div(class = "card stack",
                                           div(class = "section-head", h2("Fixed populations"),
                                               p(class = "caption", "Gray: all observations. Color: current sample.")),
                                           div(class = "plot-kicker", "Observed values by group"),
                                           plot_body("population"),
                                           div(class = "app-footer", "Horizontal jitter is for display only.")),
                                       div(class = "card stack",
                                           div(class = "section-head", h2("Sample means and spread"),
                                               p(class = "caption", "Dots are means. Bars show spread, not confidence intervals.")),
                                           div(class = "right-plots",
                                               div(class = "plot-unit",
                                                   div(class = "plot-kicker", "Groups: mean \u00b1 sample SD"),
                                                   plot_body("group_spread")),
                                               div(class = "plot-unit summary-half",
                                                   div(class = "plot-kicker", "Summaries: grand mean \u00b1 spread"),
                                                   plot_body("anova_spread"))),
                                           div(class = "app-footer", textOutput("spread_link", inline = TRUE)))))),
                      tabPanel("Where Does F Come From?", value = "details",
                               div(class = "tab-layout",
                                   div(class = "card",
                                       h2("Test for equal population means"),
                                       div(class = "hypothesis",
                                           span(strong(HTML("H<sub>0</sub>: ")),
                                                "\u03bc\u2081 = \u22ef = \u03bc\u2096 (equal population means)."),
                                           span(strong(HTML("H<sub>A</sub>: ")), "Not all population means are equal.")),
                                       p(class = "small-text",
                                         "Classical F assumes independent normal observations with a common variance. For sampling without replacement from fixed populations, treat the reference p-value as model-based and approximate."),
                                       uiOutput("assumptions")),
                                   div(class = "detail-grid",
                                       div(class = "card stack",
                                           div(class = "detail-head",
                                               h2("What varies?"),
                                               radioButtons("deviation", tags$span(class = "sr-only", "Source of variation"),
                                                            c("Within groups" = "within", "Between groups" = "between"),
                                                            inline = TRUE, selected = "within")),
                                           p(class = "caption", textOutput("deviation_caption", inline = TRUE)),
                                           plot_body("deviations"),
                                           div(class = "app-footer", textOutput("grand_caption", inline = TRUE))),
                                       div(class = "card stack",
                                           h2("ANOVA table"),
                                           uiOutput("anova_table"),
                                           p(class = "caption", "Square the Between and Within bar half-widths to get their mean squares."),
                                           h3(class = "tail-title", "Right-tail probability under the null"),
                                           div(class = "tail-value", textOutput("tail_label", inline = TRUE)),
                                           plot_body("f_tail"),
                                           p(class = "app-footer",
                                             "The p-value is the chance of a statistic at least this large under the null model. It is not the probability the null is true and does not identify which groups differ.")
                                       ))))
          ))
  )
)

server <- function(input, output, session) {
  initial <- generate_populations(default_settings())
  fixed <- reactiveVal(initial)
  selected <- reactiveVal(NULL)
  shared_limits <- reactiveVal(initial$limits)
  
  group_count <- reactive({
    k <- scalar_number(input$k)
    if (is_whole(k) && k >= 2L && k <= max_groups) as.integer(k) else 3L
  })
  read_number <- function(name, k) {
    vapply(seq_len(k), function(i) scalar_number(input[[paste0(name, "_", i)]]), numeric(1L))
  }
  configured <- reactive({
    k <- group_count()
    family <- vapply(seq_len(k), function(i) scalar_text(input[[paste0("family_", i)]]), character(1L))
    nu <- read_number("nu", k)
    nu[family != "chisq"] <- 0
    data.frame(family = family, mu = read_number("mu", k),
               sigma = read_number("sigma", k), N = read_number("N", k), nu = nu,
               stringsAsFactors = FALSE)
  })
  sizes <- reactive(read_number("n", group_count()))
  pending <- reactive(!identical(configured(), fixed()$settings))
  current <- reactive({
    d <- selected()
    if (!is.null(d) && !pending() && !identical(d$sizes, sizes())) return(NULL)
    d
  })
  observe({
    d <- selected()
    if (!is.null(d) && !pending() && !identical(d$sizes, sizes())) selected(NULL)
  }, priority = 10)
  
  notify <- function(text, type = "warning") {
    showNotification(text, type = type, id = "setup", duration = 5)
  }
  
  observeEvent(input$preset, {
    choice <- scalar_text(input$preset)
    if (!nzchar(choice) || !choice %in% unname(preset_choices)) return()
    s <- preset_settings(choice)
    updateSelectInput(session, "k", selected = 3)
    for (i in seq_len(nrow(s))) {
      updateSelectInput(session, paste0("family_", i), selected = s$family[i])
      updateNumericInput(session, paste0("mu_", i), value = s$mu[i])
      updateNumericInput(session, paste0("sigma_", i), value = s$sigma[i])
      updateNumericInput(session, paste0("N_", i), value = s$N[i])
      updateNumericInput(session, paste0("n_", i), value = 20)
      updateNumericInput(session, paste0("nu_", i), value = 3)
    }
    updateSelectInput(session, "preset", selected = "")
  }, ignoreInit = TRUE)
  
  observeEvent(input$generate, {
    s <- configured()
    issue <- settings_error(s)
    if (is.null(issue)) issue <- sizes_error(sizes(), s)
    if (!is.null(issue)) return(notify(issue, "error"))
    next_pop <- tryCatch(generate_populations(s), error = function(e) e)
    if (inherits(next_pop, "error")) return(notify(conditionMessage(next_pop), "error"))
    fixed(next_pop)
    shared_limits(next_pop$limits)
    selected(NULL)
    removeNotification("setup")
  })
  
  observeEvent(input$draw, {
    s <- configured()
    issue <- settings_error(s)
    if (is.null(issue)) issue <- sizes_error(sizes(), s)
    if (!is.null(issue)) return(notify(issue, "error"))
    if (pending()) return(notify("Click Generate Populations to apply the pending settings first."))
    d <- take_samples(fixed(), sizes())
    a <- d$stats
    lim <- shared_limits()
    error_bar_range <- range(a$means - a$sds, a$means + a$sds)
    if (error_bar_range[1L] < lim[1L] || error_bar_range[2L] > lim[2L]) {
      shared_limits(range(lim, padded(range(fixed()$extent, error_bar_range))))
    }
    selected(d)
    removeNotification("setup")
  })
  
  output$setup_status <- renderUI({
    if (is.null(input$family_1)) return(NULL)
    s <- configured()
    error <- settings_error(s)
    if (is.null(error)) error <- sizes_error(sizes(), s)
    if (!is.null(error)) return(div(class = "status danger-note", error))
    if (pending()) {
      return(div(class = "status notice", "Changes pending. Click Generate Populations. The plots still use the last generated populations."))
    }
    if (is.null(current())) return(div(class = "status", "Populations are fixed. Click Take Samples to begin."))
    div(class = "status", "Results use the current samples. The displayed p-value uses the classical F reference.")
  })
  
  output$draw_metrics <- renderUI({
    s <- current()
    if (is.null(s)) return(div(class = "status caption", "F, degrees of freedom, and p-value will appear after a draw."))
    d <- s$stats
    div(class = "metrics",
        metric("F statistic", fmt(d$f)),
        metric("Degrees of freedom", paste(d$df_b, d$df_w, sep = ", ")),
        metric("Approximate p-value", fmt_p(d)))
  })
  
  output$population <- renderPlot(population_plot(fixed(), current(), shared_limits()), res = 96)
  output$group_spread <- renderPlot(group_spread_plot(length(fixed()$groups), current(), shared_limits()), res = 96)
  output$anova_spread <- renderPlot(anova_spread_plot(current(), shared_limits()), res = 96)
  output$spread_link <- renderText({
    s <- current()
    if (is.null(s)) return("Between, pooled within, and all observations share the grand mean.")
    d <- s$stats
    if (d$ms_w == 0) {
      if (d$ms_b == 0) return("All sampled values are identical: F is undefined (0 divided by 0).")
      return("No within-group spread and different group means: F is infinite.")
    }
    paste0("Grand mean ", fmt(d$grand), " \u00b7 F = (between \u00f7 within)\u00b2 = ", fmt(d$f),
           " \u00b7 All obs. is the overall SD.")
  })
  
  output$assumptions <- renderUI({
    notes <- model_notes(fixed(), current())
    if (length(notes)) div(class = "status notice",
                           paste(paste(notes, collapse = " "), "The F reference may be unreliable in this setting."))
  })
  output$deviation_caption <- renderText({
    if (identical(input$deviation, "between")) {
      "Each segment joins a group mean to the grand mean. ANOVA weights its squared length by group sample size."
    } else {
      "Each segment joins a sampled observation to its own group mean. ANOVA adds the squared lengths."
    }
  })
  output$grand_caption <- renderText({
    s <- current()
    if (is.null(s)) return("Draw samples on the first tab; changing tabs never takes a new sample.")
    paste0("Dashed line: grand mean = ", fmt(s$stats$grand), " (group means weighted by sample size).")
  })
  output$deviations <- renderPlot(
    deviation_plot(fixed(), current(), input$deviation, shared_limits()), res = 96)
  output$anova_table <- renderUI({
    s <- current()
    if (is.null(s)) return(p(class = "caption", "Draw samples to fill the table."))
    d <- s$stats
    row <- function(label, cls = "", ss, df, ms = NA_real_, f = "", pval = "") {
      tags$tr(class = cls, tags$th(scope = "row", label),
              tags$td(fmt(ss)), tags$td(df), tags$td(if (!is.na(ms)) fmt(ms) else ""),
              tags$td(f), tags$td(pval))
    }
    tags$table(class = "anova-table",
               tags$thead(tags$tr(lapply(c("Source", "Sum of squares", "df", "Mean square", "F", "p-value"),
                                         function(x) tags$th(scope = "col", x)))),
               tags$tbody(
                 row("Between groups", "between", d$ss_b, d$df_b, d$ms_b, fmt(d$f), fmt_p(d)),
                 row("Within groups", "within", d$ss_w, d$df_w, d$ms_w),
                 row("Total", ss = d$ss_all, df = d$m - 1L)))
  })
  output$tail_label <- renderText({
    s <- current()
    if (is.null(s)) return("")
    d <- s$stats
    if (is.na(d$f)) return("F is undefined: both mean squares are zero.")
    if (d$ms_w == 0) return("F = \u221e; there is no within-group variation. Right-tail limit = 0.")
    paste0("Observed F = ", fmt(d$f), " \u00b7 p \u2248 ", fmt_p(d))
  })
  output$f_tail <- renderPlot({
    s <- current()
    f_reference_plot(if (!is.null(s)) s$stats)
  }, res = 96)
}

shinyApp(ui, server)
