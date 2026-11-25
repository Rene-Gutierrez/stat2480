library(shiny)

population_size <- 5000L

sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 8px 16px; }
    h2 { margin: 2px 0 7px; font-size: 24px; }
    .controls {
      display: flex; align-items: end; gap: 8px; flex-wrap: nowrap;
      padding: 7px 9px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10); overflow-x: auto;
    }
    .controls .form-group { margin-bottom: 0; }
    .controls label { font-size: 12px; white-space: nowrap; }
    .controls .form-control { width: 105px; height: 31px; padding: 4px 7px; }
    .controls .btn {
      min-width: 108px; padding: 6px 8px; font-size: 12px;
      font-weight: 600; white-space: nowrap;
    }
    .info-row { display: flex; gap: 12px; margin-top: 7px; }
    .info-box {
      flex: 1; min-height: 34px; padding: 6px 10px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 3px; }
    @media (max-width: 950px) {
      h2 { font-size: 20px; }
      .controls { gap: 5px; }
      .controls .form-control { width: 88px; }
      .controls .btn { min-width: 94px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("Confidence Intervals with Unknown Population Variance"),
  
  div(class = "controls",
      numericInput("mu", "Population mean", value = 50, step = 1),
      numericInput("sigma", "Population SD", value = 10,
                   min = 0.01, step = 1),
      numericInput("n", "Sample size n", value = 30, min = 2,
                   max = population_size, step = 1),
      selectInput("confidence", "Confidence level",
                  choices = c("80%" = 0.80, "90%" = 0.90,
                              "95%" = 0.95, "99%" = 0.99),
                  selected = 0.95),
      actionButton("generate", "Generate Population", class = "btn-primary"),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Intervals", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Key idea: "),
          "The population variance is unknown. Each interval uses the sample SD and a t critical value."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 151px)")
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
    mu <- suppressWarnings(as.numeric(input$mu))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    
    if (!is.finite(mu) || !is.finite(sigma) || sigma <= 0) {
      showNotification(
        "Enter a finite mean and a positive standard deviation.",
        type = "error"
      )
      return()
    }
    
    # Standardization makes the displayed finite population have exactly
    # the requested mean and standard deviation. The SD is used only to
    # generate the population, not to construct the confidence intervals.
    z <- rnorm(population_size)
    values <- mu + sigma * (z - mean(z)) / sd(z)
    pop <- data.frame(
      id = seq_len(population_size),
      value = values,
      x = 1 + runif(population_size, -0.34, 0.34)
    )
    population(pop)
    clear_intervals()
  })
  
  observeEvent(input$take_sample, {
    pop <- population()
    if (is.null(pop)) {
      showNotification("Generate a population first.", type = "warning")
      return()
    }
    
    n <- suppressWarnings(as.integer(input$n))
    level <- suppressWarnings(as.numeric(input$confidence))
    if (is.na(n) || n < 2 || n > nrow(pop)) {
      showNotification(
        paste0("Sample size must be between 2 and ", nrow(pop), "."),
        type = "error"
      )
      return()
    }
    
    ids <- sample(pop$id, size = n, replace = FALSE)
    y <- pop$value[ids]
    ybar <- mean(y)
    sample_sd <- sd(y)
    standard_error <- sample_sd / sqrt(n)
    critical_value <- qt(1 - (1 - level) / 2, df = n - 1)
    lower <- ybar - critical_value * standard_error
    upper <- ybar + critical_value * standard_error
    true_mean <- mean(pop$value)
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      ids = ids,
      mean = ybar,
      sample_sd = sample_sd,
      standard_error = standard_error,
      critical_value = critical_value,
      lower = lower,
      upper = upper,
      covers = lower <= true_mean && true_mean <= upper,
      color = sample_color(k)
    )
    intervals(history)
    active_settings(list(n = n, level = level))
  })
  
  observeEvent(input$clear, clear_intervals())
  
  observeEvent(list(input$n, input$confidence), {
    if (length(intervals()) > 0) {
      clear_intervals()
      showNotification(
        "Old intervals were cleared because the sample size or confidence level changed.",
        type = "message"
      )
    }
  }, ignoreInit = TRUE)
  
  output$status <- renderUI({
    pop <- population()
    history <- intervals()
    
    if (is.null(pop)) {
      return(tags$span(
        "Choose the settings, then click ", strong("Generate Population"), "."
      ))
    }
    
    if (!length(history)) {
      return(tags$span(
        strong("Fixed population: "),
        sprintf(
          "N = %s | mean = %.2f | population SD is treated as unknown | no intervals yet",
          format(nrow(pop), big.mark = ","), mean(pop$value)
        )
      ))
    }
    
    covered <- sum(vapply(history, `[[`, logical(1), "covers"))
    total <- length(history)
    newest <- history[[total]]
    tags$span(
      strong("Coverage: "),
      sprintf(
        paste0(
          "%d of %d intervals (%.1f%%) contain the population mean | ",
          "target = %.0f%% | newest sample SD = %.2f"
        ),
        covered, total, 100 * covered / total,
        100 * active_settings()$level, newest$sample_sd
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mfrow = c(1, 2), mar = c(3.8, 4.7, 3.3, 1.2))
    
    if (is.null(pop)) {
      plot.new()
      title("Fixed Population")
      text(.5, .55, "No population yet", cex = 1.3, font = 2)
      text(.5, .45, "Click Generate Population", cex = 1.0)
      plot.new()
      title("t Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.1)
      return()
    }
    
    true_mean <- mean(pop$value)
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
    
    # LEFT: fixed population, with only the newest sample highlighted.
    plot(pop$x, pop$value,
         xlim = c(.60, 1.40), ylim = y_limits,
         pch = 16, col = adjustcolor("gray35", alpha.f = .20), cex = .70,
         xaxt = "n", xlab = "Population observations",
         ylab = "Observation value", main = "Fixed Population")
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 2, col = "black")
    text(.62, true_mean, sprintf(" population mean = %.2f", true_mean),
         pos = 4, cex = .85)
    
    if (length(history)) {
      newest <- history[[length(history)]]
      points(pop$x[newest$ids], pop$value[newest$ids],
             pch = 16, col = adjustcolor(newest$color, alpha.f = .85),
             cex = 1.05)
      legend(
        "topright",
        legend = c(
          paste("Sample", length(history)),
          sprintf("sample SD = %.2f", newest$sample_sd)
        ),
        col = c(newest$color, NA), pch = c(16, NA),
        pt.cex = 1.1, bg = adjustcolor("white", .88), cex = .82
      )
    }
    
    # RIGHT: one t confidence interval for every sample.
    total <- length(history)
    x_max <- max(10, total + 1)
    plot(NA, xlim = c(.5, x_max + .5), ylim = y_limits,
         xlab = "Sample number", ylab = "Mean and confidence interval",
         main = "Repeated t Confidence Intervals", xaxt = "n")
    axis(1, at = pretty(c(1, x_max)), labels = pretty(c(1, x_max)))
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 2, col = "black")
    text(.65, true_mean, sprintf(" population mean = %.2f", true_mean),
         pos = 4, cex = .85)
    
    if (!length(history)) {
      text(x_max / 2, true_mean + .08 * diff(y_limits),
           "Click Take Sample", cex = 1.25, font = 2)
      text(x_max / 2, true_mean - .02 * diff(y_limits),
           "Each sample estimates its own standard error", cex = 1.0)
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
          points(k, item$upper, pch = 4, col = "#C62828",
                 lwd = 2.4, cex = 1.15)
        }
      }
      
      legend(
        "topright",
        legend = c("Population mean", "Interval misses mean"),
        lty = c(2, NA), lwd = c(2, NA), pch = c(NA, 4),
        col = c("black", "#C62828"), pt.lwd = 2.2,
        bg = adjustcolor("white", .90), cex = .78
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
