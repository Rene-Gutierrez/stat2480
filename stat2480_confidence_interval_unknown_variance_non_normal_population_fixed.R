library(shiny)

population_size <- 5000L

sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

distribution_labels <- c(
  normal = "Normal",
  uniform = "Uniform",
  exponential = "Exponential",
  gamma = "Gamma (shape = 2)",
  lognormal = "Lognormal",
  beta = "Beta (2, 5)",
  bimodal = "Bimodal Normal mixture"
)

generate_base_population <- function(family, size) {
  switch(
    family,
    normal = rnorm(size),
    uniform = runif(size),
    exponential = rexp(size),
    gamma = rgamma(size, shape = 2, scale = 1),
    lognormal = rlnorm(size, meanlog = 0, sdlog = .85),
    beta = rbeta(size, shape1 = 2, shape2 = 5),
    bimodal = {
      component <- rbinom(size, size = 1, prob = .5)
      rnorm(size, mean = ifelse(component == 0, -2.2, 2.2), sd = .75)
    },
    rnorm(size)
  )
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 7px 14px; }
    h2 { margin: 1px 0 6px; font-size: 23px; }
    .controls {
      display: flex; align-items: end; gap: 7px; flex-wrap: nowrap;
      padding: 7px 9px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10); overflow-x: auto;
    }
    .controls .form-group { margin-bottom: 0; }
    .controls label { font-size: 12px; white-space: nowrap; }
    .controls .form-control { width: 105px; height: 31px; padding: 4px 7px; }
    .controls .btn {
      min-width: 105px; padding: 6px 8px; font-size: 12px;
      font-weight: 600; white-space: nowrap;
    }
    .distribution-input .form-control { width: 175px; }
    .info-row { display: flex; gap: 10px; margin-top: 6px; }
    .info-box {
      flex: 1; min-height: 32px; padding: 5px 9px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 2px; }
    @media (max-width: 1050px) {
      h2 { font-size: 19px; }
      .controls { gap: 4px; }
      .controls .form-control { width: 88px; }
      .distribution-input .form-control { width: 142px; }
      .controls .btn { min-width: 94px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("t Confidence Intervals Under Assumed Normality"),
  
  div(class = "controls",
      div(class = "distribution-input",
          selectInput(
            "distribution", "Population distribution",
            choices = setNames(names(distribution_labels), distribution_labels),
            selected = "normal"
          )),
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
          "Every interval uses the sample SD and a t critical value. Compare its coverage across population shapes and sample sizes."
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
    mu <- suppressWarnings(as.numeric(input$mu))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    family <- input$distribution
    
    if (!family %in% names(distribution_labels) ||
        !is.finite(mu) || !is.finite(sigma) || sigma <= 0) {
      showNotification(
        "Choose a distribution, a finite mean, and a positive standard deviation.",
        type = "error"
      )
      return()
    }
    
    # The location-scale transformation preserves the selected shape while
    # giving the fixed population exactly the requested mean and SD. The
    # population SD is not used when constructing the confidence intervals.
    z <- generate_base_population(family, population_size)
    values <- mu + sigma * (z - mean(z)) / sd(z)
    pop <- data.frame(
      id = seq_len(population_size),
      value = values,
      x = 1 + runif(population_size, -0.34, 0.34)
    )
    attr(pop, "population_mean") <- mean(values)
    attr(pop, "population_sd") <- sd(values)
    attr(pop, "distribution") <- family
    attr(pop, "distribution_label") <- unname(distribution_labels[family])
    population(pop)
    clear_intervals()
    
    current_n <- suppressWarnings(as.integer(input$n))
    if (is.na(current_n)) current_n <- 30L
    updateNumericInput(
      session, "n",
      value = min(max(2L, current_n), population_size),
      min = 2, max = population_size
    )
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
        paste0("Sample size must be between 2 and ",
               format(nrow(pop), big.mark = ","), "."),
        type = "error"
      )
      return()
    }
    
    ids <- sample(pop$id, size = n, replace = FALSE)
    y <- pop$value[ids]
    sample_mean <- mean(y)
    sample_sd <- sd(y)
    
    # The same unknown-variance t interval is used for every population
    # family. Its exact small-sample justification assumes Normality.
    standard_error <- sample_sd / sqrt(n)
    critical_value <- qt(1 - (1 - level) / 2, df = n - 1)
    lower <- sample_mean - critical_value * standard_error
    upper <- sample_mean + critical_value * standard_error
    true_mean <- attr(pop, "population_mean")
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      ids = ids,
      mean = sample_mean,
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
    
    distribution_name <- attr(pop, "distribution_label")
    if (!length(history)) {
      return(tags$span(
        strong("Fixed population: "),
        sprintf(
          "%s | N = %s | mean = %.2f | SD = %.2f (not used in intervals) | no intervals yet",
          distribution_name, format(nrow(pop), big.mark = ","),
          attr(pop, "population_mean"), attr(pop, "population_sd")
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
          "%s | %d of %d intervals (%.1f%%) contain the population mean | ",
          "target = %.0f%% | newest sample SD = %.2f"
        ),
        distribution_name, covered, total, 100 * covered / total,
        100 * active_settings()$level, newest$sample_sd
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:2, nrow = 1), widths = c(50, 50))
    par(mar = c(3.8, 4.7, 3.3, 1.2))
    
    if (is.null(pop)) {
      plot.new()
      title("Fixed Population")
      text(.5, .55, "No population yet", cex = 1.3, font = 2)
      text(.5, .45, "Click Generate Population", cex = 1.0)
      plot.new()
      title("Repeated t Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.05)
      return()
    }
    
    true_mean <- attr(pop, "population_mean")
    distribution_name <- attr(pop, "distribution_label")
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
    
    # LEFT: fixed population with the newest sample highlighted.
    plot(pop$x, pop$value,
         xlim = c(.60, 1.40), ylim = y_limits,
         pch = 16, col = adjustcolor("gray35", alpha.f = .20), cex = .70,
         xaxt = "n", xlab = "Population observations",
         ylab = "Observation value",
         main = paste("Fixed Population:", distribution_name))
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 3, col = "black")
    text(.62, true_mean, sprintf(" population mean = %.2f", true_mean),
         pos = 4, cex = .85, font = 2)
    
    if (length(history)) {
      newest <- history[[length(history)]]
      point_cex <- if (length(newest$ids) <= 100) 1.05 else
        if (length(newest$ids) <= 1000) .75 else .50
      points(pop$x[newest$ids], pop$value[newest$ids],
             pch = 16, col = adjustcolor(newest$color, alpha.f = .85),
             cex = point_cex)
      legend(
        "topright",
        legend = c(
          paste("Sample", length(history)),
          sprintf("sample SD = %.2f", newest$sample_sd)
        ),
        col = c(newest$color, NA), pch = c(16, NA), pt.cex = 1.1,
        bg = adjustcolor("white", .88), cex = .82
      )
    }
    
    # RIGHT: unknown-variance t intervals for all population shapes.
    total <- length(history)
    x_max <- max(10, total + 1)
    plot(NA, xlim = c(.5, x_max + .5), ylim = y_limits,
         xlab = "Sample number", ylab = "Mean and confidence interval",
         main = "t Confidence Intervals", xaxt = "n")
    tick_locations <- pretty(c(1, x_max))
    tick_locations <- tick_locations[
      tick_locations >= 1 & tick_locations <= x_max
    ]
    axis(1, at = tick_locations, labels = tick_locations)
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 3, col = "black")
    text(.65, true_mean, sprintf(" population mean = %.2f", true_mean),
         pos = 4, cex = .85, font = 2)
    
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
        lty = c(2, NA), lwd = c(3, NA), pch = c(NA, 4),
        col = c("black", "#C62828"), pt.lwd = 2.2,
        bg = adjustcolor("white", .90), cex = .78
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
