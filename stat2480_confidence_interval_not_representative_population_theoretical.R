library(shiny)

sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

panel_colors <- c("#0072B2", "#D55E00", "#009E73")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 7px 14px; }
    h2 { margin: 1px 0 6px; font-size: 23px; }
    .controls {
      display: flex; align-items: end; gap: 7px; flex-wrap: wrap;
      padding: 7px 10px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10);
    }
    .controls .form-group { margin-bottom: 0; }
    .controls .form-control { width: 105px; }
    .controls .btn { min-width: 112px; font-weight: 600; }
    .panel-choice { min-width: 245px; }
    .panel-choice .checkbox-inline { margin-right: 9px; }
    .info-row { display: flex; gap: 10px; margin-top: 6px; }
    .info-box {
      flex: 1; min-height: 32px; padding: 5px 9px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 2px; }
    @media (max-width: 1150px) {
      h2 { font-size: 19px; }
      .controls { gap: 4px; }
      .controls .form-control { width: 82px; }
      .controls .btn { min-width: 96px; }
      .panel-choice { min-width: 220px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("Confidence Intervals from Theoretical Subpopulations"),
  
  div(class = "controls",
      numericInput("mu1", "Distribution 1 mean", value = 40, step = 1),
      numericInput("mu2", "Distribution 2 mean", value = 50, step = 1),
      numericInput("mu3", "Distribution 3 mean", value = 60, step = 1),
      numericInput("sigma", "Known within SD", value = 10, min = 0.01, step = 1),
      numericInput("n", "Sample size n", value = 30, min = 1,
                   max = 10000, step = 1),
      selectInput("confidence", "Confidence level",
                  choices = c("80%" = 0.80, "90%" = 0.90,
                              "95%" = 0.95, "99%" = 0.99),
                  selected = 0.95),
      div(class = "panel-choice",
          checkboxGroupInput(
            "sample_panels", "Distributions eligible for sampling",
            choices = c("Distribution 1" = "1",
                        "Distribution 2" = "2",
                        "Distribution 3" = "3"),
            selected = c("1", "2", "3"), inline = TRUE
          )),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Intervals", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Key idea: "),
          "Each component is Normal and the full-population variance is known. Excluding components can introduce selection bias and reduce coverage."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 148px)")
)

server <- function(input, output, session) {
  intervals <- reactiveVal(list())
  active_settings <- reactiveVal(NULL)
  
  clear_intervals <- function() {
    intervals(list())
    active_settings(NULL)
  }
  
  read_settings <- reactive({
    means <- suppressWarnings(as.numeric(c(input$mu1, input$mu2, input$mu3)))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    n <- suppressWarnings(as.integer(input$n))
    level <- suppressWarnings(as.numeric(input$confidence))
    panels <- suppressWarnings(as.integer(input$sample_panels))
    
    overall_mean <- if (all(is.finite(means))) mean(means) else NA_real_
    overall_variance <- if (all(is.finite(means)) && is.finite(sigma))
      sigma^2 + mean((means - overall_mean)^2) else NA_real_
    
    list(
      means = means,
      sigma = sigma,
      n = n,
      level = level,
      panels = panels,
      overall_mean = overall_mean,
      overall_sd = sqrt(overall_variance)
    )
  })
  
  settings_are_valid <- function(settings, require_panels = FALSE) {
    valid <- length(settings$means) == 3 &&
      all(is.finite(settings$means)) &&
      is.finite(settings$sigma) && settings$sigma > 0 &&
      !is.na(settings$n) && settings$n >= 1 && settings$n <= 10000 &&
      is.finite(settings$level) && settings$level > 0 && settings$level < 1
    
    if (require_panels) valid <- valid && length(settings$panels) > 0
    valid
  }
  
  observeEvent(
    list(input$mu1, input$mu2, input$mu3, input$sigma,
         input$n, input$confidence, input$sample_panels),
    {
      if (length(intervals()) > 0) {
        clear_intervals()
        showNotification(
          "Old intervals were cleared because the distributions or sampling design changed.",
          type = "message"
        )
      }
    },
    ignoreInit = TRUE
  )
  
  observeEvent(input$take_sample, {
    settings <- read_settings()
    if (!settings_are_valid(settings, require_panels = TRUE)) {
      showNotification(
        "Use finite means, a positive SD, 1 ≤ n ≤ 10,000, and select at least one distribution.",
        type = "error"
      )
      return()
    }
    
    # Every selected component receives equal sampling probability.
    components <- sample(settings$panels, size = settings$n, replace = TRUE)
    values <- rnorm(
      settings$n,
      mean = settings$means[components],
      sd = settings$sigma
    )
    sample_mean <- mean(values)
    
    standard_error <- settings$overall_sd / sqrt(settings$n)
    critical_value <- qnorm(1 - (1 - settings$level) / 2)
    lower <- sample_mean - critical_value * standard_error
    upper <- sample_mean + critical_value * standard_error
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      components = components,
      values = values,
      jitter = runif(settings$n, -.11, .11),
      panels = settings$panels,
      mean = sample_mean,
      lower = lower,
      upper = upper,
      covers = lower <= settings$overall_mean &&
        settings$overall_mean <= upper,
      color = sample_color(k)
    )
    intervals(history)
    active_settings(settings)
  })
  
  observeEvent(input$clear, clear_intervals())
  
  output$status <- renderUI({
    settings <- read_settings()
    history <- intervals()
    
    if (!settings_are_valid(settings)) {
      return(tags$span("Enter valid distribution and sampling settings."))
    }
    
    eligible_labels <- if (length(settings$panels))
      paste(settings$panels, collapse = ", ") else "none"
    
    if (!length(history)) {
      return(tags$span(
        strong("Equal-weight population mixture: "),
        sprintf(
          "overall mean = %.2f | known overall SD = %.2f | eligible distributions: %s",
          settings$overall_mean, settings$overall_sd, eligible_labels
        )
      ))
    }
    
    covered <- sum(vapply(history, `[[`, logical(1), "covers"))
    total <- length(history)
    tags$span(
      strong("Coverage: "),
      sprintf(
        "%d of %d intervals (%.1f%%) contain the overall mean | target = %.0f%% | distributions: %s",
        covered, total, 100 * covered / total,
        100 * active_settings()$level, eligible_labels
      )
    )
  })
  
  output$main_plot <- renderPlot({
    settings <- read_settings()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:2, nrow = 1), widths = c(52, 48))
    par(mar = c(3.8, 4.7, 3.3, 1.2))
    
    if (!settings_are_valid(settings)) {
      plot.new()
      title("Theoretical Normal Components")
      text(.5, .5, "Enter valid settings", cex = 1.2, font = 2)
      plot.new()
      title("Repeated Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.05)
      return()
    }
    
    means <- settings$means
    sigma <- settings$sigma
    true_mean <- settings$overall_mean
    
    y_values <- unlist(lapply(means, function(mu) mu + c(-4.2, 4.2) * sigma))
    if (length(history)) {
      newest <- history[[length(history)]]
      y_values <- c(
        y_values, newest$values,
        vapply(history, `[[`, numeric(1), "lower"),
        vapply(history, `[[`, numeric(1), "upper")
      )
    }
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .04, sigma * .15)
    y_limits <- y_limits + c(-padding, padding)
    
    # LEFT: three vertical theoretical Normal distributions.
    plot(NA, xlim = c(.50, 3.50), ylim = y_limits,
         xaxt = "n", xlab = "Population component",
         ylab = "Observation value", main = "Theoretical Normal Components")
    
    eligible <- settings$panels
    for (j in seq_len(3)) {
      if (j %in% eligible) {
        rect(j - .48, y_limits[1], j + .48, y_limits[2],
             col = adjustcolor(panel_colors[j], alpha.f = .06), border = NA)
      }
    }
    abline(v = c(1.5, 2.5), col = "gray78", lty = 3)
    
    density_grid <- seq(y_limits[1], y_limits[2], length.out = 1000)
    for (j in seq_len(3)) {
      density_values <- dnorm(density_grid, mean = means[j], sd = sigma)
      half_width <- .34 * density_values / max(density_values)
      polygon(
        c(j - half_width, rev(j + half_width)),
        c(density_grid, rev(density_grid)),
        col = adjustcolor(panel_colors[j], alpha.f = .16), border = NA
      )
      lines(j - half_width, density_grid, col = panel_colors[j], lwd = 3)
      lines(j + half_width, density_grid, col = panel_colors[j], lwd = 3)
      segments(j - .34, means[j], j + .34, means[j],
               col = panel_colors[j], lwd = 4)
      text(j, means[j], sprintf("μ%d = %.1f", j, means[j]),
           pos = 3, col = panel_colors[j], cex = .76, font = 2)
    }
    
    axis(1, at = 1:3, labels = paste("Distribution", 1:3))
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 3, col = "black")
    text(.53, true_mean, sprintf(" overall population mean = %.2f", true_mean),
         pos = 4, cex = .82, font = 2)
    
    if (length(history)) {
      newest <- history[[length(history)]]
      point_cex <- if (settings$n <= 100) .95 else
        if (settings$n <= 1000) .64 else .40
      points(
        newest$components + newest$jitter, newest$values,
        pch = 16, col = adjustcolor(newest$color, alpha.f = .68),
        cex = point_cex
      )
      legend(
        "topright",
        legend = sprintf("Sample %d: distributions %s", length(history),
                         paste(newest$panels, collapse = ", ")),
        col = newest$color, pch = 16, pt.cex = 1.0,
        bg = adjustcolor("white", .90), cex = .75
      )
    }
    
    legend(
      "bottomleft",
      legend = c("Overall population mean", "Eligible for sampling"),
      col = c("black", "gray60"), lty = c(2, NA), lwd = c(3, NA),
      pch = c(NA, 15), pt.cex = 1.5,
      bg = adjustcolor("white", .90), cex = .72
    )
    
    # RIGHT: one known-variance confidence interval per sample.
    total <- length(history)
    x_max <- max(10, total + 1)
    plot(NA, xlim = c(.5, x_max + .5), ylim = y_limits,
         xlab = "Sample number", ylab = "Mean and confidence interval",
         main = "Intervals for the Overall Population Mean", xaxt = "n")
    tick_locations <- pretty(c(1, x_max))
    tick_locations <- tick_locations[tick_locations >= 1 & tick_locations <= x_max]
    axis(1, at = tick_locations, labels = tick_locations)
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 3, col = "black")
    text(.65, true_mean, sprintf(" overall mean = %.2f", true_mean),
         pos = 4, cex = .82, font = 2)
    
    if (!length(history)) {
      text(x_max / 2, true_mean + .08 * diff(y_limits),
           "Click Take Sample", cex = 1.25, font = 2)
      text(x_max / 2, true_mean - .02 * diff(y_limits),
           "Each sample adds one interval", cex = 1.0)
    } else {
      for (k in seq_along(history)) {
        item <- history[[k]]
        segments(k, item$lower, k, item$upper,
                 col = adjustcolor(item$color, alpha.f = .88), lwd = 6)
        segments(k - .12, item$lower, k + .12, item$lower,
                 col = item$color, lwd = 2)
        segments(k - .12, item$upper, k + .12, item$upper,
                 col = item$color, lwd = 2)
        points(k, item$mean, pch = 21, bg = item$color,
               col = "white", lwd = 1.5, cex = 1.65)
        if (!item$covers) {
          points(k, item$upper, pch = 4, col = "#C62828", lwd = 2.4, cex = 1.15)
        }
      }
      
      legend(
        "topright",
        legend = c("Overall population mean", "Interval misses mean"),
        lty = c(2, NA), lwd = c(3, NA), pch = c(NA, 4),
        col = c("black", "#C62828"), pt.lwd = 2.2,
        bg = adjustcolor("white", .90), cex = .78
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
