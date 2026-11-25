library(shiny)

max_n <- 500L
exact_color <- "#14699A"
normal_color <- "#BB4118"
reference_color <- "#616C7A"

gcd <- function(a, b) {
  while (b != 0L) {
    remainder <- a %% b
    a <- b
    b <- remainder
  }
  a
}

exact_difference <- function(n1, p1, n2, p2) {
  g <- gcd(n1, n2)
  denominator <- (n1 %/% g) * n2
  k1 <- 0:n1
  k2 <- 0:n2
  mass1 <- dbinom(k1, size = n1, prob = p1)
  mass2 <- dbinom(k2, size = n2, prob = p2)
  keep1 <- mass1 > 0
  keep2 <- mass2 > 0
  
  # Index X1/n1 - X2/n2 by an integer on the common grid (1 / LCM).
  # Sum independent joint probabilities that give the same difference.
  keys <- outer(k1[keep1] * (n2 %/% g), k2[keep2] * (n1 %/% g), "-")
  joint <- outer(mass1[keep1], mass2[keep2])
  grouped <- rowsum(matrix(joint, ncol = 1L), as.vector(keys))
  mass <- grouped[, 1L]
  keep <- mass > 0
  
  list(x = as.numeric(rownames(grouped))[keep] / denominator,
       mass = mass[keep], denominator = denominator)
}

population_inputs <- function(i, p, n) {
  div(class = "population-controls",
      h3(paste("Population", i)),
      div(class = "input-pair",
          numericInput(paste0("p", i), paste0("Success probability p", i),
                       value = p, min = 0, max = 1, step = 0.01,
                       width = "100%"),
          numericInput(paste0("n", i), paste0("Sample size n", i),
                       value = n, min = 1, max = max_n, step = 1,
                       width = "100%")))
}

key_item <- function(color, label, dashed = FALSE) {
  tags$span(
    tags$span(class = "swatch", "aria-hidden" = "true",
              style = paste("border-top:", if (dashed) "2px dashed" else "4px solid",
                            color)),
    label
  )
}

ui <- fluidPage(
  title = "Difference of Two Sample Proportions",
  tags$head(tags$style(HTML("
    body { background: #f4f7fa; color: #1c2d40; }
    .container-fluid { padding: 0; }
    .sampling-app {
      max-width: 1440px; margin: 0 auto; padding: 12px 18px;
      height: 100vh; height: 100dvh; min-height: 510px;
      display: flex; flex-direction: column; gap: 9px;
    }
    .sampling-app h2 { margin: 0 0 3px; font-size: 25px; font-weight: 700; }
    .subtitle { margin: 0; color: #43566d; }
    .controls, .info, .plot-card {
      background: #fff; border: 1px solid #dbe4ed; border-radius: 9px;
    }
    .controls {
      display: grid; grid-template-columns: 1fr 1fr minmax(196px, .85fr);
      gap: 12px; padding: 9px 12px;
    }
    .controls h3 { margin: 0 0 4px; font-size: 14px; font-weight: 700; }
    .input-pair { display: grid; grid-template-columns: 1.3fr 1fr; gap: 8px; }
    .controls .form-group { margin-bottom: 0; }
    .controls .control-label { font-size: 12px; margin-bottom: 2px; }
    .controls .checkbox { margin: 2px 0; }
    .info { padding: 6px 11px; font-variant-numeric: tabular-nums; }
    #summary { font-weight: 600; }
    #scale_note { color: #43566d; font-size: 13px; }
    .plot-card {
      display: flex; flex-direction: column;
      flex: 1; min-height: 0; padding: 8px 6px 3px;
    }
    .plot-key {
      display: flex; justify-content: center; flex-wrap: wrap;
      gap: 4px 16px; padding: 0 6px;
    }
    .swatch { display: inline-block; width: 22px; vertical-align: middle; margin-right: 5px; }
    .plot-area { flex: 1; min-height: 0; }
    @media (max-width: 680px) {
      .sampling-app { height: auto; min-height: 100vh; padding: 10px; }
      .sampling-app h2 { font-size: 21px; }
      .controls { grid-template-columns: 1fr 1fr; gap: 8px; }
      .view-options { grid-column: 1 / -1; }
      .plot-area { flex: none; height: 50vh; min-height: 270px; }
    }
  "))),
  div(class = "sampling-app",
      tags$header(
        h2("Difference of Two Sample Proportions"),
        tags$p(class = "subtitle", "Exact sampling distribution vs. normal approximation")
      ),
      div(class = "controls",
          population_inputs(1, 0.40, 20),
          population_inputs(2, 0.30, 20),
          div(class = "view-options",
              h3("Plot options"),
              checkboxInput("fixed_axis", "Fix y-axis from 0 to 1", value = FALSE),
              checkboxInput("cumulative", "Show cumulative probabilities (CDF)", value = FALSE)
          )
      ),
      div(class = "info", textOutput("summary"), textOutput("scale_note")),
      div(class = "plot-card",
          div(class = "plot-key",
              key_item(exact_color, "Exact distribution"),
              key_item(normal_color, "Normal approximation"),
              key_item(reference_color, "Expected difference", dashed = TRUE)
          ),
          div(class = "plot-area", plotOutput("comparison", height = "100%"))
      )
  )
)

valid_number <- function(x, lower, upper) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x >= lower && x <= upper
}

server <- function(input, output, session) {
  distribution <- reactive({
    p1 <- input$p1
    p2 <- input$p2
    n1 <- input$n1
    n2 <- input$n2
    validate(
      need(valid_number(p1, 0, 1) && valid_number(p2, 0, 1),
           "Enter a probability from 0 to 1 for each population."),
      need(valid_number(n1, 1, max_n) && n1 == floor(n1) &&
             valid_number(n2, 1, max_n) && n2 == floor(n2),
           paste("Enter two whole-number sample sizes from 1 to", max_n, "."))
    )
    
    d <- exact_difference(n1, p1, n2, p2)
    d$center <- p1 - p2
    d$se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
    d$expected <- c(n1 * p1, n1 * (1 - p1), n2 * p2, n2 * (1 - p2))
    d
  })
  
  comparison_view <- reactive({
    d <- distribution()
    cumulative <- isTRUE(input$cumulative)
    fixed <- isTRUE(input$fixed_axis)
    normal <- list(x = numeric(), y = numeric())
    
    if (d$se > 0) {
      x <- sort(unique(c(seq(-1, 1, length.out = 1801),
                         d$center + d$se * seq(-6, 6, length.out = 401))))
      x <- x[x >= -1 & x <= 1]
      z <- (x - d$center) / d$se
      if (cumulative) {
        y <- pnorm(z)
      } else {
        # Compare masses, not density heights. The smooth curve is the
        # normal probability in a window one lattice step wide.
        half_step <- 0.5 / (d$denominator * d$se)
        y <- pnorm(z + half_step) - pnorm(z - half_step)
      }
      normal <- list(x = x, y = y)
    }
    
    list(exact = d, normal = normal, cumulative = cumulative,
         ymax = if (cumulative || fixed) 1 else 1.15 * max(d$mass, normal$y))
  })
  
  output$summary <- renderText({
    d <- distribution()
    sprintf(paste0("Expected difference = %.3f  |  SE = %.4f  |  ",
                   "Expected successes / failures: %.1f / %.1f (pop. 1), ",
                   "%.1f / %.1f (pop. 2)"),
            d$center, d$se, d$expected[1], d$expected[2],
            d$expected[3], d$expected[4])
  })
  
  output$scale_note <- renderText({
    v <- comparison_view()
    d <- v$exact
    scale <- if (v$cumulative || isTRUE(input$fixed_axis)) "Fixed y: 0 to 1." else
      sprintf("Adaptive y: 0 to %.4f.", v$ymax)
    if (d$se == 0) {
      return(paste(scale, "The difference is constant (SE = 0); there is no normal curve."))
    }
    if (v$cumulative) {
      return(paste(scale, "Compare the curves to assess the normal approximation for probabilities up to a cutoff."))
    }
    paste(scale, sprintf("Orange curve: normal probability in a window 1/%d wide.",
                         d$denominator),
          if (any(d$expected < 10)) "Expected counts below 10: use caution.")
  })
  
  output$comparison <- renderPlot({
    v <- comparison_view()
    d <- v$exact
    par(mar = c(4.3, 4.8, 0.65, 0.85), cex.axis = 1.04, cex.lab = 1.12,
        fg = "#506176", col.axis = "#1c2d40", col.lab = "#1c2d40")
    yt <- pretty(c(0, v$ymax), n = 5)
    yt <- yt[yt >= 0 & yt <= v$ymax]
    plot(0, 0, type = "n", xlim = c(-1.025, 1.025), ylim = c(0, v$ymax),
         xaxs = "i", yaxs = "i", axes = FALSE,
         xlab = expression(hat(p)[1] - hat(p)[2]),
         ylab = if (v$cumulative) "Cumulative probability" else "Probability mass")
    abline(h = yt, col = "#E6EDF4", lwd = 1)
    abline(v = d$center, col = reference_color, lty = 2, lwd = 2)
    axis(1, at = seq(-1, 1, by = 0.25))
    axis(2, at = yt, las = 1)
    
    if (v$cumulative) {
      cdf <- pmin(1, cumsum(d$mass))
      cdf[length(cdf)] <- 1
      lines(c(-1.025, d$x, 1.025), c(0, cdf, 1),
            type = "s", col = exact_color, lwd = 3)
    } else {
      # Skip subpixel spikes in the drawing only; all masses enter the CDF.
      show <- d$mass >= 0.0001 * v$ymax
      x <- d$x[show]
      y <- d$mass[show]
      segments(x, 0, x, y, col = exact_color,
               lwd = if (length(x) > 200) 1 else if (length(x) > 60) 1.7 else 3)
      if (length(x) <= 60) points(x, y, pch = 16, col = exact_color, cex = .78)
    }
    if (length(v$normal$x)) lines(v$normal$x, v$normal$y, col = normal_color, lwd = 3.5)
    box(bty = "l")
  }, bg = "white", res = 100,
  alt = paste("Sampling distribution of the difference between two independent",
              "sample proportions, with an exact plot and a normal approximation."))
}

shinyApp(ui, server)
