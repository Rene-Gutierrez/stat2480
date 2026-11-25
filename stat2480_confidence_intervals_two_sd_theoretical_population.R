library(shiny)

sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      html, body { height: 100%; overflow: hidden; }
      body { background: #f7f9fc; }
      .container-fluid { padding: 7px 14px; }
      h2 { margin: 1px 0 6px; font-size: 23px; }
      .controls {
        display: flex; align-items: end; gap: 4px; flex-wrap: nowrap;
        padding: 5px 7px; background: white; border-radius: 10px;
        box-shadow: 0 1px 5px rgba(0,0,0,.10);
        overflow-x: auto;
      }
      .controls .form-group { margin-bottom: 0; }
      .controls label {
        margin-bottom: 2px; font-size: 11px; line-height: 1;
        white-space: nowrap;
      }
      .controls .form-control {
        width: 80px; height: 28px; padding: 3px 5px; font-size: 12px;
      }
      .controls .btn {
        min-width: 70px; padding: 5px 8px; font-size: 12px;
        line-height: 1.3; font-weight: 600; white-space: nowrap;
      }
      .info-row { display: flex; gap: 10px; margin-top: 6px; }
      .info-box {
        flex: 1; min-height: 32px; padding: 5px 9px; border-radius: 8px;
        background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
      }
      .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
      #main_plot { margin-top: 2px; }
      @media (max-width: 900px) {
        h2 { font-size: 19px; }
        .controls { gap: 3px; padding: 4px 5px; }
        .controls .form-control { width: 72px; }
        .controls .btn { min-width: 62px; padding: 5px 6px; }
        .info-row { font-size: 12px; }
      }
    "))
  ),
  
  h2("Confidence Intervals: Two Theoretical Normal Populations"),
  
  div(
    class = "controls",
    numericInput("mu", "Mean", value = 50, step = 1),
    numericInput("sigma1", "SD 1", value = 5, min = 0.01, step = 1),
    numericInput("sigma2", "SD 2", value = 15, min = 0.01, step = 1),
    numericInput("n", "Sample n", value = 30, min = 1,
                 max = 10000, step = 1),
    selectInput(
      "confidence", "Confidence level",
      choices = c("80%" = 0.80, "90%" = 0.90,
                  "95%" = 0.95, "99%" = 0.99),
      selected = 0.95
    ),
    actionButton("take_sample", "Sample", class = "btn-success"),
    actionButton("clear", "Clear", class = "btn-warning")
  ),
  
  div(
    class = "info-row",
    div(class = "info-box", uiOutput("status")),
    div(
      class = "info-box idea",
      strong("Key idea: "),
      "The populations have the same Normal shape and mean. Increasing the known SD increases both the standard error and the confidence-interval width."
    )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 150px)")
)

server <- function(input, output, session) {
  intervals <- reactiveVal(list())
  active_settings <- reactiveVal(NULL)
  
  clear_intervals <- function() {
    intervals(list())
    active_settings(NULL)
  }
  
  settings <- reactive({
    list(
      mu = suppressWarnings(as.numeric(input$mu)),
      sigma1 = suppressWarnings(as.numeric(input$sigma1)),
      sigma2 = suppressWarnings(as.numeric(input$sigma2)),
      n = suppressWarnings(as.integer(input$n)),
      level = suppressWarnings(as.numeric(input$confidence))
    )
  })
  
  valid_settings <- function(s) {
    is.finite(s$mu) &&
      is.finite(s$sigma1) && s$sigma1 > 0 &&
      is.finite(s$sigma2) && s$sigma2 > 0 &&
      !is.na(s$n) && s$n >= 1 && s$n <= 10000 &&
      is.finite(s$level) && s$level > 0 && s$level < 1
  }
  
  observeEvent(
    list(input$mu, input$sigma1, input$sigma2,
         input$n, input$confidence),
    {
      if (length(intervals()) > 0) {
        clear_intervals()
        showNotification(
          "Old intervals were cleared because the population or interval settings changed.",
          type = "message"
        )
      }
    },
    ignoreInit = TRUE
  )
  
  observeEvent(input$take_sample, {
    s <- settings()
    if (!valid_settings(s)) {
      showNotification(
        "Enter a finite mean, two positive SDs, and a sample size from 1 to 10,000.",
        type = "error"
      )
      return()
    }
    
    # One standard-Normal sample is transformed for both populations.
    # Thus, the two samples differ only through the population SD.
    z <- rnorm(s$n)
    values1 <- s$mu + s$sigma1 * z
    values2 <- s$mu + s$sigma2 * z
    jitter <- runif(s$n)
    critical_value <- qnorm(1 - (1 - s$level) / 2)
    
    make_interval <- function(values, known_sigma) {
      sample_mean <- mean(values)
      standard_error <- known_sigma / sqrt(s$n)
      lower <- sample_mean - critical_value * standard_error
      upper <- sample_mean + critical_value * standard_error
      
      list(
        mean = sample_mean,
        lower = lower,
        upper = upper,
        width = upper - lower,
        covers = lower <= s$mu && s$mu <= upper
      )
    }
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      values1 = values1,
      values2 = values2,
      jitter = jitter,
      first = make_interval(values1, s$sigma1),
      second = make_interval(values2, s$sigma2),
      color = sample_color(k)
    )
    
    intervals(history)
    active_settings(s)
  })
  
  observeEvent(input$clear, clear_intervals())
  
  output$status <- renderUI({
    s <- settings()
    history <- intervals()
    
    if (!valid_settings(s)) {
      return(tags$span("Enter valid population and sampling settings."))
    }
    
    if (!length(history)) {
      return(tags$span(
        strong("Theoretical populations: "),
        sprintf(
          "common mean = %.2f | SD 1 = %.2f | SD 2 = %.2f | no intervals yet",
          s$mu, s$sigma1, s$sigma2
        )
      ))
    }
    
    total <- length(history)
    covered1 <- sum(vapply(history, function(item) item$first$covers, logical(1)))
    covered2 <- sum(vapply(history, function(item) item$second$covers, logical(1)))
    newest <- history[[total]]
    
    tags$span(
      strong("Coverage: "),
      sprintf(
        "Population 1: %d/%d | Population 2: %d/%d | target = %.0f%% | newest widths: %.2f vs %.2f",
        covered1, total, covered2, total,
        100 * active_settings()$level,
        newest$first$width, newest$second$width
      )
    )
  })
  
  output$main_plot <- renderPlot({
    s <- settings()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(
      mfrow = c(2, 2), mar = c(3.2, 4.5, 2.7, 1.0),
      oma = c(.2, .2, .2, .2)
    )
    
    if (!valid_settings(s)) {
      for (panel in 1:4) {
        plot.new()
        text(.5, .5, "Enter valid settings", cex = 1.05, font = 2)
      }
      return()
    }
    
    sample_values <- numeric(0)
    interval_limits <- numeric(0)
    if (length(history)) {
      newest <- history[[length(history)]]
      sample_values <- c(newest$values1, newest$values2)
      interval_limits <- c(
        vapply(history, function(item) item$first$lower, numeric(1)),
        vapply(history, function(item) item$first$upper, numeric(1)),
        vapply(history, function(item) item$second$lower, numeric(1)),
        vapply(history, function(item) item$second$upper, numeric(1))
      )
    }
    
    # The same observation-value limits are used in all four panels.
    largest_sigma <- max(s$sigma1, s$sigma2)
    y_limits <- range(
      c(s$mu + c(-4.25, 4.25) * largest_sigma,
        sample_values, interval_limits),
      finite = TRUE
    )
    padding <- max(diff(y_limits) * .025, .25)
    y_limits <- y_limits + c(-padding, padding)
    
    density_grid <- seq(y_limits[1], y_limits[2], length.out = 1200)
    shared_density_max <- max(
      dnorm(s$mu, mean = s$mu, sd = s$sigma1),
      dnorm(s$mu, mean = s$mu, sd = s$sigma2)
    ) * 1.18
    
    total <- length(history)
    x_max <- max(10, total + 1)
    
    draw_population <- function(sigma, values_name, title_text) {
      density_values <- dnorm(density_grid, mean = s$mu, sd = sigma)
      
      plot(
        density_values, density_grid, type = "l",
        lwd = 4, col = "gray35",
        xlim = c(0, shared_density_max), ylim = y_limits,
        xlab = "Density", ylab = "Observation value",
        main = sprintf("%s: SD = %.2f", title_text, sigma)
      )
      box(col = "gray55")
      abline(h = s$mu, lty = 2, lwd = 2, col = "black")
      
      if (length(history)) {
        newest <- history[[total]]
        values <- newest[[values_name]]
        sample_x <- shared_density_max * (.018 + .075 * newest$jitter)
        point_size <- if (s$n <= 100) .90 else if (s$n <= 1000) .60 else .38
        
        points(
          sample_x, values, pch = 16,
          col = adjustcolor(newest$color, alpha.f = .75),
          cex = point_size
        )
        points(
          shared_density_max * .055, mean(values),
          pch = 21, bg = newest$color, col = "white",
          lwd = 1.3, cex = 1.45
        )
        legend(
          "topright", legend = paste("Sample", total),
          col = newest$color, pch = 16, pt.cex = .95,
          bg = adjustcolor("white", .90), cex = .72
        )
      }
    }
    
    draw_intervals <- function(which_population, sigma, title_text) {
      plot(
        NA, xlim = c(.5, x_max + .5), ylim = y_limits,
        xlab = "Sample number", ylab = "Mean and confidence interval",
        main = sprintf("%s Intervals: SD = %.2f", title_text, sigma),
        xaxt = "n"
      )
      axis(1, at = pretty(c(1, x_max)), labels = pretty(c(1, x_max)))
      box(col = "gray55")
      abline(h = s$mu, lty = 2, lwd = 2, col = "black")
      
      if (!length(history)) {
        text(
          x_max / 2, s$mu + .08 * diff(y_limits),
          "Click Sample", cex = 1.0, font = 2
        )
        return()
      }
      
      for (k in seq_along(history)) {
        item <- history[[k]][[which_population]]
        item_color <- history[[k]]$color
        
        segments(
          k, item$lower, k, item$upper,
          col = adjustcolor(item_color, alpha.f = .88), lwd = 5
        )
        segments(
          k - .11, item$lower, k + .11, item$lower,
          col = item_color, lwd = 1.8
        )
        segments(
          k - .11, item$upper, k + .11, item$upper,
          col = item_color, lwd = 1.8
        )
        points(
          k, item$mean, pch = 21, bg = item_color,
          col = "white", lwd = 1.3, cex = 1.42
        )
        
        if (!item$covers) {
          points(
            k, item$upper, pch = 4, col = "#C62828",
            lwd = 2.2, cex = 1.0
          )
        }
      }
      
      legend(
        "topright",
        legend = c("Common population mean", "Interval misses mean"),
        lty = c(2, NA), lwd = c(2, NA), pch = c(NA, 4),
        col = c("black", "#C62828"), pt.lwd = 2,
        bg = adjustcolor("white", .90), cex = .67
      )
    }
    
    draw_population(s$sigma1, "values1", "Population 1")
    draw_intervals("first", s$sigma1, "Population 1")
    draw_population(s$sigma2, "values2", "Population 2")
    draw_intervals("second", s$sigma2, "Population 2")
  }, res = 105)
}

shinyApp(ui, server)
