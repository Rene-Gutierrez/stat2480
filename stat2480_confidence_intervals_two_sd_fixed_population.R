library(shiny)

population_size <- 5000L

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
      @media (max-width: 1050px) {
        h2 { font-size: 19px; }
        .controls { gap: 3px; padding: 4px 5px; }
        .controls .form-control { width: 72px; }
        .controls .btn { min-width: 62px; padding: 5px 6px; }
        .info-row { font-size: 12px; }
      }
    "))
  ),
  
  h2("Confidence Intervals: Comparing Two Population Standard Deviations"),
  
  div(
    class = "controls",
    numericInput("mu", "Mean", value = 50, step = 1),
    numericInput("sigma1", "SD 1", value = 5,
                 min = 0.01, step = 1),
    numericInput("sigma2", "SD 2", value = 15,
                 min = 0.01, step = 1),
    numericInput("n", "Sample n", value = 30, min = 1,
                 max = population_size, step = 1),
    selectInput(
      "confidence", "Confidence level",
      choices = c("80%" = 0.80, "90%" = 0.90,
                  "95%" = 0.95, "99%" = 0.99),
      selected = 0.95
    ),
    actionButton("generate", "Generate", class = "btn-primary"),
    actionButton("take_sample", "Sample", class = "btn-success"),
    actionButton("clear", "Clear", class = "btn-warning")
  ),
  
  div(
    class = "info-row",
    div(class = "info-box", uiOutput("status")),
    div(
      class = "info-box idea",
      strong("Key idea: "),
      "Both populations have the same mean and shape. A larger known SD produces a larger standard error and wider confidence intervals."
    )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 160px)")
)

server <- function(input, output, session) {
  populations <- reactiveVal(NULL)
  intervals <- reactiveVal(list())
  active_settings <- reactiveVal(NULL)
  
  clear_intervals <- function() {
    intervals(list())
    active_settings(NULL)
  }
  
  observeEvent(input$generate, {
    mu <- suppressWarnings(as.numeric(input$mu))
    sigma1 <- suppressWarnings(as.numeric(input$sigma1))
    sigma2 <- suppressWarnings(as.numeric(input$sigma2))
    
    if (!is.finite(mu) || !is.finite(sigma1) || !is.finite(sigma2) ||
        sigma1 <= 0 || sigma2 <= 0) {
      showNotification(
        "Enter a finite mean and two positive standard deviations.",
        type = "error"
      )
      return()
    }
    
    # Both populations use exactly the same standardized observations.
    # Therefore, their only difference is the requested standard deviation.
    z <- rnorm(population_size)
    z <- (z - mean(z)) / sd(z)
    display_x <- 1 + runif(population_size, -0.34, 0.34)
    
    population1 <- data.frame(
      id = seq_len(population_size),
      value = mu + sigma1 * z,
      x = display_x
    )
    population2 <- data.frame(
      id = seq_len(population_size),
      value = mu + sigma2 * z,
      x = display_x
    )
    
    populations(list(
      first = population1,
      second = population2,
      mean = mu,
      sigma1 = sigma1,
      sigma2 = sigma2
    ))
    clear_intervals()
  })
  
  observeEvent(input$take_sample, {
    pops <- populations()
    if (is.null(pops)) {
      showNotification("Generate the populations first.", type = "warning")
      return()
    }
    
    n <- suppressWarnings(as.integer(input$n))
    level <- suppressWarnings(as.numeric(input$confidence))
    
    if (is.na(n) || n < 1 || n > population_size ||
        !is.finite(level) || level <= 0 || level >= 1) {
      showNotification(
        paste0("Sample size must be between 1 and ", population_size, "."),
        type = "error"
      )
      return()
    }
    
    # The same individuals are sampled from both populations. This isolates
    # the effect of changing the population SD.
    ids <- sample.int(population_size, size = n, replace = FALSE)
    critical_value <- qnorm(1 - (1 - level) / 2)
    
    make_interval <- function(population, known_sigma) {
      ybar <- mean(population$value[ids])
      standard_error <- known_sigma / sqrt(n)
      lower <- ybar - critical_value * standard_error
      upper <- ybar + critical_value * standard_error
      
      list(
        mean = ybar,
        lower = lower,
        upper = upper,
        width = upper - lower,
        covers = lower <= pops$mean && pops$mean <= upper
      )
    }
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      ids = ids,
      first = make_interval(pops$first, pops$sigma1),
      second = make_interval(pops$second, pops$sigma2),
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
    pops <- populations()
    history <- intervals()
    
    if (is.null(pops)) {
      return(tags$span(
        "Choose the settings, then click ",
        strong("Generate"), "."
      ))
    }
    
    if (!length(history)) {
      return(tags$span(
        strong("Fixed populations: "),
        sprintf(
          "N = %s each | common mean = %.2f | SD 1 = %.2f | SD 2 = %.2f | no intervals yet",
          format(population_size, big.mark = ","), pops$mean,
          pops$sigma1, pops$sigma2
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
    pops <- populations()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mfrow = c(2, 2), mar = c(3.2, 4.5, 2.7, 1.0),
        oma = c(0.2, 0.2, 0.2, 0.2))
    
    if (is.null(pops)) {
      titles <- c(
        "Population 1", "Population 1 Intervals",
        "Population 2", "Population 2 Intervals"
      )
      for (panel_title in titles) {
        plot.new()
        title(panel_title)
        text(.5, .55, "No populations yet", cex = 1.05, font = 2)
        text(.5, .43, "Click Generate", cex = .85)
      }
      return()
    }
    
    y_values <- c(pops$first$value, pops$second$value)
    if (length(history)) {
      y_values <- c(
        y_values,
        vapply(history, function(item) item$first$lower, numeric(1)),
        vapply(history, function(item) item$first$upper, numeric(1)),
        vapply(history, function(item) item$second$lower, numeric(1)),
        vapply(history, function(item) item$second$upper, numeric(1))
      )
    }
    
    # Every panel uses these exact same y limits.
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .045, .5)
    y_limits <- y_limits + c(-padding, padding)
    
    total <- length(history)
    x_max <- max(10, total + 1)
    
    draw_population <- function(population, sigma, title_text) {
      plot(
        population$x, population$value,
        xlim = c(.60, 1.40), ylim = y_limits,
        pch = 16,
        col = adjustcolor("gray35", alpha.f = .20),
        cex = .62, xaxt = "n",
        xlab = "Population observations", ylab = "Observation value",
        main = sprintf("%s: SD = %.2f", title_text, sigma)
      )
      box(col = "gray55")
      abline(h = pops$mean, lty = 2, lwd = 2, col = "black")
      
      if (length(history)) {
        newest <- history[[total]]
        points(
          population$x[newest$ids], population$value[newest$ids],
          pch = 16, col = adjustcolor(newest$color, alpha.f = .88),
          cex = .90
        )
        legend(
          "topright", legend = paste("Sample", total),
          col = newest$color, pch = 16, pt.cex = 1.0,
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
      abline(h = pops$mean, lty = 2, lwd = 2, col = "black")
      
      if (!length(history)) {
        text(
          x_max / 2, pops$mean + .08 * diff(y_limits),
          "Click Take Samples", cex = 1.0, font = 2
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
    
    draw_population(pops$first, pops$sigma1, "Population 1")
    draw_intervals("first", pops$sigma1, "Population 1")
    draw_population(pops$second, pops$sigma2, "Population 2")
    draw_intervals("second", pops$sigma2, "Population 2")
  }, res = 105)
}

shinyApp(ui, server)
