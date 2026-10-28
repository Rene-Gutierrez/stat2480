library(shiny)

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
      display: flex; align-items: end; gap: 11px; flex-wrap: wrap;
      padding: 8px 12px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10);
    }
    .controls .form-group { margin-bottom: 0; }
    .controls .form-control { width: 122px; }
    .controls .btn { min-width: 126px; font-weight: 600; }
    .info-row { display: flex; gap: 12px; margin-top: 7px; }
    .info-box {
      flex: 1; min-height: 34px; padding: 6px 10px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 3px; }
    @media (max-width: 950px) {
      h2 { font-size: 20px; }
      .controls { gap: 6px; }
      .controls .form-control { width: 95px; }
      .controls .btn { min-width: 104px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("App 12: Confidence Intervals from a Theoretical Distribution"),
  
  div(class = "controls",
      numericInput("mu", "Distribution mean", value = 50, step = 1),
      numericInput("sigma", "Known SD", value = 10, min = 0.01, step = 1),
      numericInput("n", "Sample size n", value = 30, min = 2, max = 10000, step = 1),
      selectInput("confidence", "Confidence level",
                  choices = c("80%" = 0.80, "90%" = 0.90,
                              "95%" = 0.95, "99%" = 0.99),
                  selected = 0.95),
      actionButton("set_distribution", "Set Distribution", class = "btn-primary"),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Intervals", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Key idea: "),
          "The distribution and its mean are fixed; every random sample produces a new z-interval."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 155px)")
)

server <- function(input, output, session) {
  distribution <- reactiveVal(list(mu = 50, sigma = 10))
  intervals <- reactiveVal(list())
  active_settings <- reactiveVal(NULL)
  
  clear_intervals <- function() {
    intervals(list())
    active_settings(NULL)
  }
  
  observeEvent(input$set_distribution, {
    mu <- suppressWarnings(as.numeric(input$mu))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    
    if (!is.finite(mu) || !is.finite(sigma) || sigma <= 0) {
      showNotification("Enter a finite mean and a positive standard deviation.",
                       type = "error")
      return()
    }
    
    distribution(list(mu = mu, sigma = sigma))
    clear_intervals()
  })
  
  observeEvent(input$take_sample, {
    parameters <- distribution()
    n <- suppressWarnings(as.integer(input$n))
    level <- suppressWarnings(as.numeric(input$confidence))
    
    if (is.na(n) || n < 2 || n > 10000) {
      showNotification("Sample size must be between 2 and 10,000.", type = "error")
      return()
    }
    
    y <- rnorm(n, mean = parameters$mu, sd = parameters$sigma)
    ybar <- mean(y)
    standard_error <- parameters$sigma / sqrt(n)
    critical_value <- qnorm(1 - (1 - level) / 2)
    lower <- ybar - critical_value * standard_error
    upper <- ybar + critical_value * standard_error
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      values = y,
      display_x = runif(n, .015, .08),
      mean = ybar,
      lower = lower,
      upper = upper,
      covers = lower <= parameters$mu && parameters$mu <= upper,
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
    parameters <- distribution()
    history <- intervals()
    
    if (!length(history)) {
      return(tags$span(
        strong("Active distribution: "),
        sprintf("Normal(mean = %.2f, known SD = %.2f) | no intervals yet",
                parameters$mu, parameters$sigma)
      ))
    }
    
    covered <- sum(vapply(history, `[[`, logical(1), "covers"))
    total <- length(history)
    tags$span(
      strong("Coverage: "),
      sprintf("%d of %d intervals (%.1f%%) contain the distribution mean | target = %.0f%%",
              covered, total, 100 * covered / total,
              100 * active_settings()$level)
    )
  })
  
  output$main_plot <- renderPlot({
    parameters <- distribution()
    history <- intervals()
    mu <- parameters$mu
    sigma <- parameters$sigma
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mfrow = c(1, 2), mar = c(3.8, 4.7, 3.3, 1.2))
    
    y_values <- c(mu - 4 * sigma, mu + 4 * sigma)
    if (length(history)) {
      newest <- history[[length(history)]]
      y_values <- c(y_values, newest$values,
                    vapply(history, `[[`, numeric(1), "lower"),
                    vapply(history, `[[`, numeric(1), "upper"))
    }
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .025, .25)
    y_limits <- y_limits + c(-padding, padding)
    
    # LEFT: sideways density so numerical values align with the interval panel.
    value_grid <- seq(y_limits[1], y_limits[2], length.out = 700)
    density_values <- dnorm(value_grid, mean = mu, sd = sigma)
    max_density <- max(density_values)
    
    plot(NA, xlim = c(0, max_density * 1.08), ylim = y_limits,
         xlab = "Density", ylab = "Observation value",
         main = "Theoretical Normal Distribution")
    polygon(c(0, density_values, 0),
            c(value_grid[1], value_grid, value_grid[length(value_grid)]),
            col = adjustcolor("#56B4E9", alpha.f = .28), border = NA)
    lines(density_values, value_grid, col = "#0072B2", lwd = 4)
    abline(h = mu, lty = 2, lwd = 2, col = "black")
    text(max_density * .03, mu,
         sprintf(" mean = %.2f", mu), pos = 4, cex = .85)
    box(col = "gray55")
    
    if (length(history)) {
      newest <- history[[length(history)]]
      points(newest$display_x * max_density, newest$values,
             pch = 16, col = adjustcolor(newest$color, alpha.f = .82), cex = 1.05)
      legend("topright", legend = paste("Sample", length(history)),
             col = newest$color, pch = 16, pt.cex = 1.1,
             bg = adjustcolor("white", .88), cex = .85)
    } else {
      text(max_density * .55, mu - 1.15 * sigma,
           "Click Take Sample", cex = 1.1, font = 2)
    }
    
    # RIGHT: one vertical confidence interval for every sample.
    total <- length(history)
    x_max <- max(10, total + 1)
    plot(NA, xlim = c(.5, x_max + .5), ylim = y_limits,
         xlab = "Sample number", ylab = "Mean and confidence interval",
         main = "Repeated Confidence Intervals", xaxt = "n")
    ticks <- pretty(c(1, x_max))
    axis(1, at = ticks, labels = ticks)
    box(col = "gray55")
    abline(h = mu, lty = 2, lwd = 2, col = "black")
    text(.65, mu, sprintf(" distribution mean = %.2f", mu),
         pos = 4, cex = .85)
    
    if (!length(history)) {
      text(x_max / 2, mu + .08 * diff(y_limits),
           "Each sample adds one interval", cex = 1.15, font = 2)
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
      
      legend("topright",
             legend = c("Distribution mean", "Interval misses mean"),
             lty = c(2, NA), lwd = c(2, NA), pch = c(NA, 4),
             col = c("black", "#C62828"), pt.lwd = 2.2,
             bg = adjustcolor("white", .90), cex = .78)
    }
  }, res = 110)
}

shinyApp(ui, server)
