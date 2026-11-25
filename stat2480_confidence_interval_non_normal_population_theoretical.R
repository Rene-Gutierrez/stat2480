library(shiny)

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

base_moments <- function(family) {
  switch(
    family,
    normal = c(mean = 0, sd = 1),
    uniform = c(mean = .5, sd = 1 / sqrt(12)),
    exponential = c(mean = 1, sd = 1),
    gamma = c(mean = 2, sd = sqrt(2)),
    lognormal = {
      s <- .85
      c(
        mean = exp(s^2 / 2),
        sd = sqrt((exp(s^2) - 1) * exp(s^2))
      )
    },
    beta = c(mean = 2 / 7, sd = sqrt(10 / 392)),
    bimodal = c(mean = 0, sd = sqrt(2.2^2 + .75^2)),
    c(mean = 0, sd = 1)
  )
}

draw_base <- function(family, size) {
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

base_density <- function(family, x) {
  switch(
    family,
    normal = dnorm(x),
    uniform = dunif(x),
    exponential = dexp(x),
    gamma = dgamma(x, shape = 2, scale = 1),
    lognormal = dlnorm(x, meanlog = 0, sdlog = .85),
    beta = dbeta(x, shape1 = 2, shape2 = 5),
    bimodal = .5 * dnorm(x, mean = -2.2, sd = .75) +
      .5 * dnorm(x, mean = 2.2, sd = .75),
    dnorm(x)
  )
}

draw_population <- function(family, size, mu, sigma) {
  moments <- base_moments(family)
  z <- draw_base(family, size)
  mu + sigma * (z - moments["mean"]) / moments["sd"]
}

population_density <- function(y, family, mu, sigma) {
  moments <- base_moments(family)
  z <- moments["mean"] + moments["sd"] * (y - mu) / sigma
  as.numeric(moments["sd"] / sigma) * base_density(family, z)
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 7px 14px; }
    h2 { margin: 1px 0 6px; font-size: 23px; }
    .controls {
      display: flex; align-items: end; gap: 8px; flex-wrap: wrap;
      padding: 7px 10px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10);
    }
    .controls .form-group { margin-bottom: 0; }
    .controls .form-control { width: 124px; }
    .controls .btn { min-width: 112px; font-weight: 600; }
    .distribution-input .form-control { width: 180px; }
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
      .controls .form-control { width: 92px; }
      .distribution-input .form-control { width: 145px; }
      .controls .btn { min-width: 98px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("Confidence Intervals from Theoretical Distributions"),
  
  div(class = "controls",
      div(class = "distribution-input",
          selectInput(
            "distribution", "Population distribution",
            choices = setNames(names(distribution_labels), distribution_labels),
            selected = "normal"
          )),
      numericInput("mu", "Population mean", value = 50, step = 1),
      numericInput("sigma", "Known population SD", value = 10,
                   min = 0.01, step = 1),
      numericInput("n", "Sample size n", value = 30, min = 1,
                   max = 10000, step = 1),
      selectInput("confidence", "Confidence level",
                  choices = c("80%" = 0.80, "90%" = 0.90,
                              "95%" = 0.95, "99%" = 0.99),
                  selected = 0.95),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Intervals", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Key idea: "),
          "Samples come directly from the theoretical population, but every interval uses the known-SD Normal formula."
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
    list(
      family = input$distribution,
      mu = suppressWarnings(as.numeric(input$mu)),
      sigma = suppressWarnings(as.numeric(input$sigma)),
      n = suppressWarnings(as.integer(input$n)),
      level = suppressWarnings(as.numeric(input$confidence))
    )
  })
  
  settings_are_valid <- function(settings) {
    length(settings$family) == 1 &&
      settings$family %in% names(distribution_labels) &&
      length(settings$mu) == 1 && is.finite(settings$mu) &&
      length(settings$sigma) == 1 &&
      is.finite(settings$sigma) && settings$sigma > 0 &&
      length(settings$n) == 1 &&
      !is.na(settings$n) && settings$n >= 1 && settings$n <= 10000 &&
      length(settings$level) == 1 &&
      is.finite(settings$level) && settings$level > 0 && settings$level < 1
  }
  
  observeEvent(
    list(input$distribution, input$mu, input$sigma, input$n, input$confidence),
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
    settings <- read_settings()
    if (!settings_are_valid(settings)) {
      showNotification(
        "Choose a distribution, finite parameters, a positive SD, and 1 ≤ n ≤ 10,000.",
        type = "error"
      )
      return()
    }
    
    values <- draw_population(
      settings$family, settings$n, settings$mu, settings$sigma
    )
    sample_mean <- mean(values)
    
    # The Normal-theory interval is deliberately used for every family.
    standard_error <- settings$sigma / sqrt(settings$n)
    critical_value <- qnorm(1 - (1 - settings$level) / 2)
    lower <- sample_mean - critical_value * standard_error
    upper <- sample_mean + critical_value * standard_error
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      values = values,
      jitter = runif(settings$n),
      mean = sample_mean,
      lower = lower,
      upper = upper,
      covers = lower <= settings$mu && settings$mu <= upper,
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
      return(tags$span("Enter valid population and sampling settings."))
    }
    
    distribution_name <- unname(distribution_labels[settings$family])
    if (!length(history)) {
      return(tags$span(
        strong("Theoretical population: "),
        sprintf("%s | mean = %.2f | known SD = %.2f | no intervals yet",
                distribution_name, settings$mu, settings$sigma)
      ))
    }
    
    covered <- sum(vapply(history, `[[`, logical(1), "covers"))
    total <- length(history)
    tags$span(
      strong("Coverage: "),
      sprintf(
        "%s | %d of %d intervals (%.1f%%) contain the population mean | target = %.0f%%",
        distribution_name, covered, total, 100 * covered / total,
        100 * active_settings()$level
      )
    )
  })
  
  output$main_plot <- renderPlot({
    settings <- read_settings()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:2, nrow = 1), widths = c(50, 50))
    par(mar = c(3.8, 4.7, 3.3, 1.2))
    
    if (!settings_are_valid(settings)) {
      plot.new()
      title("Theoretical Population")
      text(.5, .5, "Enter valid settings", cex = 1.2, font = 2)
      plot.new()
      title("Repeated Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.05)
      return()
    }
    
    family <- settings$family
    mu <- settings$mu
    sigma <- settings$sigma
    distribution_name <- unname(distribution_labels[family])
    
    y_values <- mu + c(-4.5, 4.5) * sigma
    if (length(history)) {
      newest <- history[[length(history)]]
      y_values <- c(
        y_values, newest$values,
        vapply(history, `[[`, numeric(1), "lower"),
        vapply(history, `[[`, numeric(1), "upper")
      )
    }
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .035, sigma * .12)
    y_limits <- y_limits + c(-padding, padding)
    
    density_grid <- seq(y_limits[1], y_limits[2], length.out = 1400)
    density_values <- population_density(
      density_grid, family, mu, sigma
    )
    density_values[!is.finite(density_values)] <- 0
    density_max <- max(density_values)
    density_limits <- c(0, density_max * 1.18)
    
    # LEFT: exact theoretical density, displayed vertically.
    plot(density_values, density_grid, type = "l", lwd = 4,
         col = "#0072B2", xlim = density_limits, ylim = y_limits,
         xlab = "Density", ylab = "Observation value",
         main = paste("Theoretical Population:", distribution_name))
    polygon(
      c(0, density_values, 0),
      c(density_grid[1], density_grid, density_grid[length(density_grid)]),
      col = adjustcolor("#0072B2", alpha.f = .14), border = NA
    )
    lines(density_values, density_grid, lwd = 4, col = "#0072B2")
    abline(h = mu, lty = 2, lwd = 3, col = "black")
    text(density_max * .98, mu, sprintf(" mean = %.2f ", mu),
         pos = 2, cex = .85, font = 2)
    box(col = "gray55")
    
    if (length(history)) {
      newest <- history[[length(history)]]
      sample_x <- density_max * (.018 + .075 * newest$jitter)
      point_cex <- if (settings$n <= 100) 1.0 else
        if (settings$n <= 1000) .68 else .42
      points(sample_x, newest$values, pch = 16,
             col = adjustcolor(newest$color, alpha.f = .62), cex = point_cex)
      points(density_max * .055, newest$mean,
             pch = 21, bg = newest$color, col = "black",
             lwd = 1.5, cex = 1.8)
      legend(
        "topright",
        legend = c(paste("Sample", length(history)),
                   sprintf("sample mean = %.3f", newest$mean)),
        col = c(newest$color, "black"), pch = c(16, 21),
        pt.bg = c(newest$color, newest$color),
        bg = adjustcolor("white", .90), cex = .78
      )
    }
    
    # RIGHT: known-SD Normal-theory intervals for all population families.
    total <- length(history)
    x_max <- max(10, total + 1)
    plot(NA, xlim = c(.5, x_max + .5), ylim = y_limits,
         xlab = "Sample number", ylab = "Mean and confidence interval",
         main = "Normal-Theory Confidence Intervals", xaxt = "n")
    tick_locations <- pretty(c(1, x_max))
    tick_locations <- tick_locations[tick_locations >= 1 & tick_locations <= x_max]
    axis(1, at = tick_locations, labels = tick_locations)
    box(col = "gray55")
    abline(h = mu, lty = 2, lwd = 3, col = "black")
    text(.65, mu, sprintf(" population mean = %.2f", mu),
         pos = 4, cex = .85, font = 2)
    
    if (!length(history)) {
      text(x_max / 2, mu + .08 * diff(y_limits),
           "Click Take Sample", cex = 1.25, font = 2)
      text(x_max / 2, mu - .02 * diff(y_limits),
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
