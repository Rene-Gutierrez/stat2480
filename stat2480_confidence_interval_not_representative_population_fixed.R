library(shiny)

panel_size <- 2000L
population_size <- 3L * panel_size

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
    .controls .btn { min-width: 116px; font-weight: 600; }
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
  
  h2("Confidence Intervals and Incomplete Population Sampling"),
  
  div(class = "controls",
      numericInput("mu1", "Panel 1 mean", value = 40, step = 1),
      numericInput("mu2", "Panel 2 mean", value = 50, step = 1),
      numericInput("mu3", "Panel 3 mean", value = 60, step = 1),
      numericInput("sigma", "Within-panel SD", value = 10, min = 0.01, step = 1),
      numericInput("n", "Sample size n", value = 30, min = 1,
                   max = population_size, step = 1),
      selectInput("confidence", "Confidence level",
                  choices = c("80%" = 0.80, "90%" = 0.90,
                              "95%" = 0.95, "99%" = 0.99),
                  selected = 0.95),
      div(class = "panel-choice",
          checkboxGroupInput(
            "sample_panels", "Panels eligible for sampling",
            choices = c("Panel 1" = "1", "Panel 2" = "2", "Panel 3" = "3"),
            selected = c("1", "2", "3"), inline = TRUE
          )),
      actionButton("generate", "Generate Population", class = "btn-primary"),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Intervals", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Key idea: "),
          "Every interval targets the mean of the entire population. Excluding panels can introduce selection bias and reduce coverage."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 148px)")
)

server <- function(input, output, session) {
  population <- reactiveVal(NULL)
  intervals <- reactiveVal(list())
  active_settings <- reactiveVal(NULL)
  
  clear_intervals <- function() {
    intervals(list())
    active_settings(NULL)
  }
  
  observeEvent(input$generate, {
    means <- suppressWarnings(as.numeric(c(input$mu1, input$mu2, input$mu3)))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    
    if (any(!is.finite(means)) || !is.finite(sigma) || sigma <= 0) {
      showNotification(
        "Enter three finite means and a positive within-panel standard deviation.",
        type = "error"
      )
      return()
    }
    
    pieces <- lapply(seq_len(3), function(j) {
      z <- rnorm(panel_size)
      values <- means[j] + sigma * (z - mean(z)) / sd(z)
      data.frame(
        panel = j,
        value = values,
        x = j + runif(panel_size, -0.34, 0.34)
      )
    })
    pop <- do.call(rbind, pieces)
    pop$id <- seq_len(nrow(pop))
    pop <- pop[, c("id", "panel", "value", "x")]
    
    attr(pop, "panel_means") <- means
    attr(pop, "within_sd") <- sigma
    attr(pop, "population_mean") <- mean(pop$value)
    attr(pop, "population_sd") <- sd(pop$value)
    population(pop)
    clear_intervals()
    
    current_n <- suppressWarnings(as.integer(input$n))
    if (is.na(current_n)) current_n <- 30L
    updateNumericInput(
      session, "n", value = min(max(1L, current_n), population_size),
      max = population_size
    )
  })
  
  observeEvent(input$take_sample, {
    pop <- population()
    if (is.null(pop)) {
      showNotification("Generate a population first.", type = "warning")
      return()
    }
    
    selected_panels <- suppressWarnings(as.integer(input$sample_panels))
    if (!length(selected_panels)) {
      showNotification("Select at least one panel for sampling.", type = "error")
      return()
    }
    
    eligible_ids <- pop$id[pop$panel %in% selected_panels]
    n <- suppressWarnings(as.integer(input$n))
    level <- suppressWarnings(as.numeric(input$confidence))
    
    if (is.na(n) || n < 1 || n > length(eligible_ids)) {
      showNotification(
        paste0("For the selected panels, sample size must be between 1 and ",
               format(length(eligible_ids), big.mark = ","), "."),
        type = "error"
      )
      return()
    }
    
    ids <- sample(eligible_ids, size = n, replace = FALSE)
    ybar <- mean(pop$value[ids])
    known_population_sd <- attr(pop, "population_sd")
    standard_error <- known_population_sd / sqrt(n)
    critical_value <- qnorm(1 - (1 - level) / 2)
    lower <- ybar - critical_value * standard_error
    upper <- ybar + critical_value * standard_error
    true_mean <- attr(pop, "population_mean")
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      ids = ids,
      panels = selected_panels,
      mean = ybar,
      lower = lower,
      upper = upper,
      covers = lower <= true_mean && true_mean <= upper,
      color = sample_color(k)
    )
    intervals(history)
    active_settings(list(n = n, level = level, panels = selected_panels))
  })
  
  observeEvent(input$clear, clear_intervals())
  
  observeEvent(list(input$n, input$confidence, input$sample_panels), {
    if (length(intervals()) > 0) {
      clear_intervals()
      showNotification(
        "Old intervals were cleared because the sampling design changed.",
        type = "message"
      )
    }
  }, ignoreInit = TRUE)
  
  output$status <- renderUI({
    pop <- population()
    history <- intervals()
    
    if (is.null(pop)) {
      return(tags$span("Choose the settings, then click ",
                       strong("Generate Population"), "."))
    }
    
    true_mean <- attr(pop, "population_mean")
    overall_sd <- attr(pop, "population_sd")
    selected_labels <- if (length(input$sample_panels))
      paste(input$sample_panels, collapse = ", ") else "none"
    
    if (!length(history)) {
      return(tags$span(
        strong("Fixed population: "),
        sprintf(
          "N = %s | overall mean = %.2f | known overall SD = %.2f | eligible panels: %s",
          format(nrow(pop), big.mark = ","), true_mean, overall_sd, selected_labels
        )
      ))
    }
    
    covered <- sum(vapply(history, `[[`, logical(1), "covers"))
    total <- length(history)
    tags$span(
      strong("Coverage: "),
      sprintf(
        "%d of %d intervals (%.1f%%) contain the overall population mean | target = %.0f%% | panels: %s",
        covered, total, 100 * covered / total,
        100 * active_settings()$level, selected_labels
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:2, nrow = 1), widths = c(52, 48))
    par(mar = c(3.8, 4.7, 3.3, 1.2))
    
    if (is.null(pop)) {
      plot.new()
      title("Three-Part Fixed Population")
      text(.5, .55, "No population yet", cex = 1.3, font = 2)
      text(.5, .45, "Click Generate Population", cex = 1.0)
      plot.new()
      title("Repeated Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.1)
      return()
    }
    
    true_mean <- attr(pop, "population_mean")
    panel_means <- attr(pop, "panel_means")
    y_values <- pop$value
    if (length(history)) {
      y_values <- c(
        y_values,
        vapply(history, `[[`, numeric(1), "lower"),
        vapply(history, `[[`, numeric(1), "upper")
      )
    }
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .05, .5)
    y_limits <- y_limits + c(-padding, padding)
    
    # LEFT: three equal population panels and the newest sample.
    plot(NA, xlim = c(.50, 3.50), ylim = y_limits,
         xaxt = "n", xlab = "Population panel",
         ylab = "Observation value", main = "Three-Part Fixed Population")
    
    eligible <- suppressWarnings(as.integer(input$sample_panels))
    for (j in seq_len(3)) {
      if (j %in% eligible) {
        rect(j - .48, y_limits[1], j + .48, y_limits[2],
             col = adjustcolor(panel_colors[j], alpha.f = .075), border = NA)
      }
    }
    abline(v = c(1.5, 2.5), col = "gray75", lty = 3)
    points(pop$x, pop$value, pch = 16,
           col = adjustcolor("gray35", alpha.f = .18), cex = .58)
    axis(1, at = 1:3, labels = paste("Panel", 1:3))
    box(col = "gray55")
    
    abline(h = true_mean, lty = 2, lwd = 3, col = "black")
    text(.53, true_mean,
         sprintf(" overall population mean = %.2f", true_mean),
         pos = 4, cex = .82, font = 2)
    
    for (j in seq_len(3)) {
      segments(j - .34, panel_means[j], j + .34, panel_means[j],
               col = panel_colors[j], lwd = 4)
      text(j, panel_means[j],
           sprintf("μ%d = %.1f", j, panel_means[j]),
           pos = 3, col = panel_colors[j], cex = .76, font = 2)
    }
    
    if (length(history)) {
      newest <- history[[length(history)]]
      points(pop$x[newest$ids], pop$value[newest$ids],
             pch = 16, col = adjustcolor(newest$color, alpha.f = .88), cex = .95)
      legend(
        "topright",
        legend = sprintf("Sample %d: panels %s", length(history),
                         paste(newest$panels, collapse = ", ")),
        col = newest$color, pch = 16, pt.cex = 1.05,
        bg = adjustcolor("white", .90), cex = .78
      )
    }
    
    legend(
      "bottomleft",
      legend = c("Overall population mean", "Eligible for sampling"),
      col = c("black", "gray60"), lty = c(2, NA), lwd = c(3, NA),
      pch = c(NA, 15), pt.cex = 1.5,
      bg = adjustcolor("white", .90), cex = .72
    )
    
    # RIGHT: one confidence interval for every sample.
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
