library(shiny)

max_population <- 20000L
defaults <- list(list(N = 5000L, p = 0.40), list(N = 5000L, p = 0.30))
miss_color <- "#B42318"

make_population <- function(N, target) {
  N <- as.integer(N)
  K <- as.integer(round(N * target))
  outcome <- integer(N)
  if (K > 0L) outcome[sample.int(N, K)] <- 1L
  list(N = N, K = K, p = K / N, target = target, outcome = outcome,
       x = outcome + runif(N, -.34, .34), y = runif(N, .025, .975))
}

draw_pairs <- function(pops, n, B) {
  # Draw actual members for the highlighted pair. For the earlier pairs in
  # a batch, the hypergeometric count is equivalent to sampling individuals
  # without replacement. The population is reused for each new pair.
  ids <- Map(function(pop, size) sample.int(pop$N, size), pops, n)
  counts <- Map(function(pop, size, chosen) {
    c(rhyper(B - 1L, m = pop$K, n = pop$N - pop$K, k = size),
      sum(pop$outcome[chosen]))
  }, pops, n, ids)
  list(counts = do.call(cbind, counts), ids = ids)
}

proportion_terms <- function(x, n, N, plus_four) {
  # A census reveals the group's proportion exactly.
  if (n == N) return(list(estimate = x / n, variance = rep(0, length(x))))
  
  # Two-sample plus-four: +1 success and +1 failure in each group.
  add <- as.integer(plus_four)
  size <- n + 2L * add
  p <- (x + add) / size
  # Correction uses the actual sample size, not the pseudo-counts.
  fpc <- (N - n) / (N - 1)
  list(estimate = p, variance = fpc * p * (1 - p) / size)
}

difference_ci <- function(counts, n, N, level, truth, plus_four = FALSE) {
  a <- proportion_terms(counts[, 1L], n[1L], N[1L], plus_four)
  b <- proportion_terms(counts[, 2L], n[2L], N[2L], plus_four)
  center <- a$estimate - b$estimate
  half_width <- qnorm((1 + level) / 2) * sqrt(a$variance + b$variance)
  lower <- center - half_width
  upper <- center + half_width
  tol <- 16 * .Machine$double.eps
  data.frame(center, lower, upper,
             covers = lower <= truth + tol & upper >= truth - tol)
}

new_history <- function() {
  list(counts = matrix(integer(0), nrow = 0L, ncol = 2L), n = NULL,
       ids = list(integer(0), integer(0)))
}

sample_color <- function(i) hcl((215 + 137.508 * (i - 1L)) %% 360, c = 65, l = 48)
fmt_count <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)

population_controls <- function(i) {
  div(
    h3(paste("Population", i)),
    div(class = "fields",
        numericInput(paste0("N", i), paste0("Size N", i), defaults[[i]]$N,
                     min = 2, max = max_population, step = 1, width = "100%"),
        numericInput(paste0("p", i), paste0("Target p", i), defaults[[i]]$p,
                     min = 0, max = 1, step = .01, width = "100%"),
        numericInput(paste0("n", i), paste0("Sample n", i), 40,
                     min = 1, max = max_population, step = 1, width = "100%"))
  )
}

ui <- fluidPage(
  title = "Confidence Intervals for Two Proportions",
  tags$head(tags$style(HTML("
    body { color: #183047; background: #f4f7fa; }
    .container-fluid { padding: 0; }
    .ci-app {
      display: flex; flex-direction: column; gap: 8px;
      max-width: 1450px; margin: auto; padding: 10px 16px;
      height: 100vh; height: 100dvh; min-height: 540px;
    }
    .ci-app h2 { margin: 0 0 2px; font-size: 24px; font-weight: 700; }
    .subtitle { margin: 0; color: #415971; }
    .control-card, .status, .plot-card {
      background: #fff; border: 1px solid #d8e2eb; border-radius: 9px;
    }
    .control-card { padding: 8px 11px; }
    .controls { display: grid; grid-template-columns: 1fr 1fr minmax(160px, .62fr); gap: 14px; }
    .controls h3 { font-size: 14px; font-weight: 700; margin: 0 0 4px; }
    .fields { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 6px; }
    .controls .form-group { margin-bottom: 0; }
    .controls .control-label { font-size: 12px; margin-bottom: 2px; }
    .controls .form-control { height: 31px; padding: 4px 6px; }
    .controls .checkbox { margin: 4px 0 0; }
    .actions { display: flex; flex-wrap: wrap; gap: 6px; margin-top: 8px; }
    .actions .btn { font-size: 13px; padding: 5px 9px; font-weight: 600; }
    .status { padding: 6px 11px; font-variant-numeric: tabular-nums; }
    .status p { margin: 0; }
    #coverage { font-size: 15px; font-weight: 700; }
    #method_note { color: #415971; font-size: 12px; }
    #pending { color: #934507; font-weight: 600; }
    .plot-card { display: flex; flex-direction: column; flex: 1; min-height: 255px; padding: 6px 6px 1px; }
    .plot-key { display: flex; gap: 3px 16px; flex-wrap: wrap; justify-content: center; font-size: 12px; }
    .plot-key b { color: #b42318; }
    .plot-space { flex: 1; min-height: 0; }
    @media (max-width: 700px) {
      .ci-app { height: auto; min-height: 100vh; padding: 8px; }
      .ci-app h2 { font-size: 20px; }
      .controls { grid-template-columns: 1fr 1fr; gap: 8px; }
      .method-controls { grid-column: 1 / -1; }
      .plot-space { flex: none; height: 63vh; min-height: 390px; }
    }
  "))),
  div(class = "ci-app",
      tags$header(
        h2("Confidence Intervals for the Difference of Two Proportions"),
        tags$p(class = "subtitle", "Draw independent samples from two fixed populations and check which intervals cover the true difference.")
      ),
      div(class = "control-card",
          div(class = "controls",
              population_controls(1), population_controls(2),
              div(class = "method-controls",
                  selectInput("level", "Confidence level",
                              c("80%" = "0.80", "90%" = "0.90",
                                "95%" = "0.95", "99%" = "0.99"),
                              selected = "0.95", width = "110px", selectize = FALSE),
                  checkboxInput("plus_four", "Use plus-four method", value = FALSE))
          ),
          div(class = "actions",
              actionButton("generate", "Generate populations"),
              actionButton("draw_one", "Draw 1 pair", class = "btn-primary"),
              actionButton("draw_many", "Draw 25 pairs", class = "btn-primary"),
              actionButton("clear", "Clear intervals"))
      ),
      div(class = "status", "aria-live" = "polite",
          textOutput("coverage"), textOutput("latest"), textOutput("method_note"),
          textOutput("pending")),
      div(class = "plot-card",
          div(class = "plot-key",
              span("Gray dots: population members"),
              span("Colored dots: latest sample pair"),
              span("Dashed line: true difference"),
              span(tags$b("×"), " interval misses the true difference")
          ),
          div(class = "plot-space", plotOutput("ci_plot", height = "100%"))
      )
  )
)

valid_number <- function(x, lower, upper, whole = FALSE) {
  is.numeric(x) && length(x) == 1L && is.finite(x) &&
    x >= lower && x <= upper && (!whole || x == floor(x))
}

server <- function(input, output, session) {
  make_populations <- function(spec) lapply(spec, function(z) make_population(z$N, z$p))
  populations <- reactiveVal(make_populations(defaults))
  history <- reactiveVal(new_history())
  requested <- reactive(list(list(N = input$N1, p = input$p1), list(N = input$N2, p = input$p2)))
  pending <- reactive({
    pop <- populations()
    want <- requested()
    !all(vapply(seq_len(2L), function(i) {
      isTRUE(want[[i]]$N == pop[[i]]$N) && isTRUE(want[[i]]$p == pop[[i]]$target)
    }, logical(1)))
  })
  truth <- reactive(populations()[[1L]]$p - populations()[[2L]]$p)
  
  observeEvent(input$generate, {
    spec <- requested()
    valid <- vapply(spec, function(z) {
      valid_number(z$N, 2, max_population, whole = TRUE) && valid_number(z$p, 0, 1)
    }, logical(1))
    if (!all(valid)) {
      showNotification("Use whole population sizes from 2 to 20,000 and proportions from 0 to 1.",
                       type = "error")
      return()
    }
    populations(make_populations(spec))
    history(new_history())
  })
  
  # Different sample sizes require fresh samples. Confidence and method
  # changes use the same counts and need no clearing or new random draws.
  observeEvent(list(input$n1, input$n2), history(new_history()),
               ignoreInit = TRUE, priority = 10)
  observeEvent(input$clear, history(new_history()))
  
  take_samples <- function(B) {
    if (pending()) {
      showNotification("Click Generate populations to apply the edited population settings.",
                       type = "warning")
      return()
    }
    pop <- populations()
    if (!valid_number(input$n1, 1, pop[[1L]]$N, whole = TRUE) ||
        !valid_number(input$n2, 1, pop[[2L]]$N, whole = TRUE)) {
      showNotification("Each sample size must be a whole number from 1 to its population size.",
                       type = "error")
      return()
    }
    
    n <- as.integer(c(input$n1, input$n2))
    h <- history()
    batch <- draw_pairs(pop, n, B)
    history(list(counts = rbind(h$counts, batch$counts), n = n, ids = batch$ids))
  }
  
  observeEvent(input$draw_one, take_samples(1L))
  observeEvent(input$draw_many, take_samples(25L))
  
  intervals <- reactive({
    h <- history()
    if (!nrow(h$counts)) return(NULL)
    N <- vapply(populations(), function(pop) pop$N, integer(1))
    level <- as.numeric(req(input$level))
    list(wald = difference_ci(h$counts, h$n, N, level, truth()),
         plus = difference_ci(h$counts, h$n, N, level, truth(), plus_four = TRUE))
  })
  current_ci <- reactive({
    i <- intervals()
    if (isTRUE(input$plus_four)) i$plus else i$wald
  })
  
  output$pending <- renderText({
    if (pending()) "Edited population settings are pending. Click Generate populations to apply them." else ""
  })
  output$coverage <- renderText({
    ci <- current_ci()
    lead <- sprintf("True p1 − p2 = %.4f", truth())
    if (is.null(ci)) return(paste(lead, "| Draw a sample pair to start."))
    paste(lead, sprintf("| Coverage: %s of %s (%.1f%%)  ·  Nominal: %.0f%%",
                        fmt_count(sum(ci$covers)), fmt_count(nrow(ci)), 100 * mean(ci$covers),
                        100 * as.numeric(input$level)))
  })
  output$latest <- renderText({
    ci <- current_ci()
    if (is.null(ci)) return("")
    h <- history()
    B <- nrow(ci)
    x <- h$counts[B, ]
    sprintf(paste0("Latest pair: %d/%d and %d/%d successes  ·  Raw difference: %.3f  ·  ",
                   "CI [%.3f, %.3f] — %s"),
            x[1L], h$n[1L], x[2L], h$n[2L], x[1L] / h$n[1L] - x[2L] / h$n[2L],
            ci$lower[B], ci$upper[B], if (ci$covers[B]) "covers" else "misses")
  })
  output$method_note <- renderText({
    adjusted <- isTRUE(input$plus_four)
    label <- if (adjusted) {
      "Plus four: add one success and one failure to each sample."
    } else {
      "Normal (Wald): use the two sample proportions and separate variance estimates."
    }
    h <- history()
    caution <- ""
    if (!adjusted && nrow(h$counts)) {
      x <- h$counts[nrow(h$counts), ]
      N <- vapply(populations(), function(pop) pop$N, integer(1))
      if (any(h$n < N & (x < 10 | h$n - x < 10))) {
        caution <- "Small counts in the latest pair: Wald can be inaccurate."
      }
    }
    trimws(paste(label, "Both methods use finite-population corrections.", caution))
  })
  
  draw_population <- function(pop, i, ids, color) {
    par(mar = c(2, .8, 3.05, .65))
    plot(0, 0, type = "n", xlim = c(-.43, 1.43), ylim = c(0, 1),
         xaxs = "i", yaxs = "i", axes = FALSE, xlab = "", ylab = "")
    rect(c(-.40, .60), 0, c(.40, 1.40), 1, col = "#F0F4F8", border = NA)
    alpha <- min(.27, max(.065, 650 / pop$N))
    points(pop$x, pop$y, pch = 16, cex = .53, col = adjustcolor("gray35", alpha.f = alpha))
    if (length(ids)) {
      points(pop$x[ids], pop$y[ids], pch = 16, cex = .83, col = adjustcolor(color, .82))
    }
    axis(1, at = c(0, 1), labels = c("0  Failure", "1  Success"), tick = FALSE, line = -.7)
    title(paste("Population", i), line = 1.4, cex.main = 1.08)
    mtext(sprintf("p%d = %.4f  (%s of %s)", i, pop$p, fmt_count(pop$K), fmt_count(pop$N)),
          side = 3, line = .25, cex = .78, col = "#415971")
  }
  
  output$ci_plot <- renderPlot({
    pop <- populations()
    h <- history()
    ci <- current_ci()
    B <- nrow(h$counts)
    delta <- truth()
    selected_color <- if (B > 0L) sample_color(B) else "#14699A"
    
    # Keep the plot readable on a phone as well as a classroom display.
    if (par("din")[1L] < 6.1) {
      layout(matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE), heights = c(1, 2))
    } else {
      layout(matrix(c(1, 3, 2, 3), nrow = 2, byrow = TRUE), widths = c(.9, 1.65))
    }
    par(cex.axis = .98, fg = "#51677E", col.axis = "#183047", col.lab = "#183047")
    for (i in seq_len(2L)) draw_population(pop[[i]], i, h$ids[[i]], selected_color)
    
    # The latest 50 pairs are plotted; every pair is retained in coverage.
    k <- tail(seq_len(B), 50L)
    xlim <- c(if (B > 50L) min(k) - .5 else .5, max(12, B) + .5)
    limits <- delta + c(-.04, .04)
    if (length(k)) {
      both <- intervals()
      # Same scale for both methods, so flipping the checkbox is a fair comparison.
      for (m in both) limits <- range(c(limits, m$lower[k], m$upper[k]))
    } else {
      limits <- delta + c(-.28, .28)
    }
    limits <- limits + c(-1, 1) * .09 * diff(limits)
    par(mar = c(3.6, 4.3, 3.05, .8))
    plot(0, 0, type = "n", xlim = xlim, ylim = limits, xaxs = "i", yaxs = "i",
         axes = FALSE, xlab = "Sample pair", ylab = expression(p[1] - p[2]))
    title("Repeated confidence intervals", line = 1.5, cex.main = 1.13)
    if (B > 50L) mtext(sprintf("Showing the latest 50 of %s pairs", fmt_count(B)),
                       side = 3, line = .22, cex = .78, col = "#415971")
    yt <- axTicks(2)
    abline(h = yt, col = "#E1EAF2")
    abline(h = c(-1, 1), col = "#8D9EAF", lty = 3)
    abline(h = delta, col = "#183047", lty = 2, lwd = 2)
    xt <- pretty(xlim, n = 7L)
    axis(1, at = xt[xt >= max(1, xlim[1L]) & xt <= xlim[2L]])
    axis(2, las = 1)
    box(bty = "l")
    
    if (!length(k)) {
      text(mean(xlim), delta + .15 * diff(limits), "Draw a sample pair",
           font = 2, col = "#183047")
    } else {
      colors <- sample_color(k)
      lw <- if (length(k) > 30L) 3.5 else 5
      segments(k, ci$lower[k], k, ci$upper[k], col = colors, lwd = lw)
      segments(k - .13, ci$lower[k], k + .13, ci$lower[k], col = colors, lwd = 1.5)
      segments(k - .13, ci$upper[k], k + .13, ci$upper[k], col = colors, lwd = 1.5)
      points(k, ci$center[k], pch = 21, bg = colors, col = "white", cex = 1.25)
      misses <- k[!ci$covers[k]]
      if (length(misses)) {
        near_end <- ifelse(ci$lower[misses] > delta, ci$lower[misses], ci$upper[misses])
        points(misses, near_end, pch = 4, col = miss_color, lwd = 2, cex = 1.12)
      }
    }
  }, res = 100, bg = "white",
  alt = paste("Two fixed populations: gray dots are members and colored dots are from",
              "the latest sample pair. Vertical intervals are compared to the true difference."))
}

shinyApp(ui, server)
