library(shiny)

# Native parameters corresponding to the requested arithmetic mean and SD.
distribution_parameters <- function(family, mu, sigma) {
  if (family == "Normal") {
    return(list(mean = mu, sd = sigma))
  }
  if (family == "Gamma") {
    return(list(shape = (mu / sigma)^2, scale = sigma^2 / mu))
  }
  list(
    meanlog = log(mu^2 / sqrt(mu^2 + sigma^2)),
    sdlog = sqrt(log(1 + sigma^2 / mu^2))
  )
}

random_values <- function(family, size, mu, sigma) {
  p <- distribution_parameters(family, mu, sigma)
  switch(
    family,
    Normal = rnorm(size, p$mean, p$sd),
    Gamma = rgamma(size, p$shape, scale = p$scale),
    Lognormal = rlnorm(size, p$meanlog, p$sdlog)
  )
}

density_values <- function(family, x, mu, sigma) {
  p <- distribution_parameters(family, mu, sigma)
  switch(
    family,
    Normal = dnorm(x, p$mean, p$sd),
    Gamma = dgamma(x, p$shape, scale = p$scale),
    Lognormal = dlnorm(x, p$meanlog, p$sdlog)
  )
}

population_limits <- function(family, mu, sigma) {
  p <- distribution_parameters(family, mu, sigma)
  switch(
    family,
    Normal = qnorm(c(.001, .999), p$mean, p$sd),
    Gamma = qgamma(c(.001, .999), p$shape, scale = p$scale),
    Lognormal = qlnorm(c(.001, .999), p$meanlog, p$sdlog)
  )
}

# Simulate sample means and sample variances. Population SDs generate the
# observations but are not used to studentize the resulting mean differences.
simulate_group_statistics <- function(family, mu, sigma, n, repetitions) {
  means <- numeric(repetitions)
  variances <- numeric(repetitions)
  chunk_size <- max(1L, min(repetitions, floor(350000 / n)))
  
  for (first in seq.int(1L, repetitions, by = chunk_size)) {
    last <- min(repetitions, first + chunk_size - 1L)
    count <- last - first + 1L
    values <- random_values(family, count * n, mu, sigma)
    sample_matrix <- matrix(values, nrow = count, ncol = n)
    sample_means <- rowMeans(sample_matrix)
    sample_variances <- (rowSums(sample_matrix^2) -
                           n * sample_means^2) / (n - 1)
    
    means[first:last] <- sample_means
    variances[first:last] <- pmax(sample_variances, 0)
  }
  
  list(mean = means, variance = variances)
}

welch_df <- function(variance1, n1, variance2, n2) {
  numerator <- (variance1 / n1 + variance2 / n2)^2
  denominator <- (variance1 / n1)^2 / (n1 - 1) +
    (variance2 / n2)^2 / (n2 - 1)
  numerator / denominator
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f6f8fb; }
    .container-fluid { padding: 7px 13px; }
    h2 { margin: 1px 0 6px; font-size: 22px; }
    .controls {
      display: flex; align-items: end; gap: 6px; flex-wrap: nowrap;
      overflow-x: auto; padding: 7px 9px; background: white;
      border-radius: 9px; box-shadow: 0 1px 5px rgba(0,0,0,.10);
    }
    .controls .form-group { margin-bottom: 0; }
    .controls label { font-size: 11px; white-space: nowrap; }
    .controls .form-control {
      width: 91px; height: 30px; padding: 4px 6px;
    }
    .controls .family .form-control { width: 102px; }
    .controls .btn {
      min-width: 96px; padding: 6px 8px; font-size: 12px;
      font-weight: 600; white-space: nowrap;
    }
    .divider {
      width: 1px; height: 47px; background: #d9dee7; flex: 0 0 1px;
    }
    .info-row { display: flex; gap: 9px; margin-top: 6px; }
    .info-box {
      flex: 1; min-height: 32px; padding: 6px 9px; background: white;
      border-radius: 8px; box-shadow: 0 1px 4px rgba(0,0,0,.08);
      font-size: 12px;
    }
    .idea { background: #f3ecfb; border-left: 5px solid #6A1B9A; }
    #main_plot { margin-top: 2px; }
  "))),
  
  h2("Unknown Variances: Welch t Approximation"),
  
  div(class = "controls",
      div(class = "family",
          selectInput("family1", "Population 1",
                      c("Normal", "Gamma", "Lognormal"))),
      numericInput("mu1", "Mean 1", 50, step = 1),
      numericInput("sigma1", "Generating SD 1", 10, min = .01, step = 1),
      numericInput("n1", "Sample n1", 30, min = 2, max = 2000),
      div(class = "divider"),
      div(class = "family",
          selectInput("family2", "Population 2",
                      c("Normal", "Gamma", "Lognormal"))),
      numericInput("mu2", "Mean 2", 45, step = 1),
      numericInput("sigma2", "Generating SD 2", 12, min = .01, step = 1),
      numericInput("n2", "Sample n2", 30, min = 2, max = 2000),
      div(class = "divider"),
      numericInput("repetitions", "Samples/click", 1000,
                   min = 1, max = 5000, step = 100),
      actionButton("simulate", "Take Samples", class = "btn-success"),
      actionButton("clear", "Clear", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Unknown variances: "),
          HTML("Every statistic uses S<sub>1</sub> and S<sub>2</sub>. The population SD inputs generate the data but are not used to studentize the difference.")
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 142px)")
)

server <- function(input, output, session) {
  simulations <- reactiveVal(data.frame(
    difference = numeric(0),
    t_statistic = numeric(0),
    estimated_se = numeric(0),
    df = numeric(0)
  ))
  
  model <- reactive({
    list(
      family1 = input$family1,
      mu1 = as.numeric(input$mu1),
      sigma1 = as.numeric(input$sigma1),
      n1 = as.integer(input$n1),
      family2 = input$family2,
      mu2 = as.numeric(input$mu2),
      sigma2 = as.numeric(input$sigma2),
      n2 = as.integer(input$n2)
    )
  })
  
  model_error <- function(m) {
    values <- c(m$mu1, m$sigma1, m$n1, m$mu2, m$sigma2, m$n2)
    if (any(!is.finite(values))) return("All inputs must be finite.")
    if (m$sigma1 <= 0 || m$sigma2 <= 0) {
      return("Both generating standard deviations must be positive.")
    }
    if (m$n1 < 2 || m$n2 < 2 || m$n1 > 2000 || m$n2 > 2000) {
      return("Each sample size must be between 2 and 2,000.")
    }
    if (m$family1 != "Normal" && m$mu1 <= 0) {
      return("Population 1 needs a positive mean for Gamma or Lognormal.")
    }
    if (m$family2 != "Normal" && m$mu2 <= 0) {
      return("Population 2 needs a positive mean for Gamma or Lognormal.")
    }
    NULL
  }
  
  clear_simulations <- function() {
    simulations(data.frame(
      difference = numeric(0),
      t_statistic = numeric(0),
      estimated_se = numeric(0),
      df = numeric(0)
    ))
  }
  
  observeEvent(input$simulate, {
    m <- model()
    error <- model_error(m)
    B <- suppressWarnings(as.integer(input$repetitions))
    
    if (!is.null(error)) {
      showNotification(error, type = "error")
      return()
    }
    if (is.na(B) || B < 1 || B > 5000) {
      showNotification("Samples per click must be between 1 and 5,000.",
                       type = "error")
      return()
    }
    
    group1 <- simulate_group_statistics(
      m$family1, m$mu1, m$sigma1, m$n1, B
    )
    group2 <- simulate_group_statistics(
      m$family2, m$mu2, m$sigma2, m$n2, B
    )
    
    difference <- group1$mean - group2$mean
    estimated_se <- sqrt(group1$variance / m$n1 +
                           group2$variance / m$n2)
    t_statistic <- (difference - (m$mu1 - m$mu2)) / estimated_se
    degrees_freedom <- welch_df(
      group1$variance, m$n1, group2$variance, m$n2
    )
    
    valid <- is.finite(t_statistic) & is.finite(degrees_freedom) &
      is.finite(estimated_se) & estimated_se > 0
    
    new_results <- data.frame(
      difference = difference[valid],
      t_statistic = t_statistic[valid],
      estimated_se = estimated_se[valid],
      df = degrees_freedom[valid]
    )
    simulations(rbind(simulations(), new_results))
  })
  
  observeEvent(input$clear, clear_simulations())
  
  observeEvent(
    list(input$family1, input$mu1, input$sigma1, input$n1,
         input$family2, input$mu2, input$sigma2, input$n2),
    {
      if (nrow(simulations())) clear_simulations()
    },
    ignoreInit = TRUE
  )
  
  reference_df <- reactive({
    m <- model()
    welch_df(m$sigma1^2, m$n1, m$sigma2^2, m$n2)
  })
  
  output$status <- renderUI({
    m <- model()
    error <- model_error(m)
    if (!is.null(error)) {
      return(tags$span(style = "color:#b71c1c", error))
    }
    
    results <- simulations()
    df_reference <- reference_df()
    
    if (!nrow(results)) {
      return(tags$span(
        strong("Ready: "),
        sprintf("Welch t reference df = %.1f | each sample estimates its own SE and df",
                df_reference)
      ))
    }
    
    tags$span(
      strong(paste0(format(nrow(results), big.mark = ","),
                    " simulated t statistics: ")),
      sprintf("mean(T) = %.3f | SD(T) = %.3f | mean estimated df = %.1f | reference df = %.1f",
              mean(results$t_statistic),
              if (nrow(results) > 1) sd(results$t_statistic) else NA_real_,
              mean(results$df), df_reference)
    )
  })
  
  output$main_plot <- renderPlot({
    m <- model()
    error <- model_error(m)
    validate(need(is.null(error), error))
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(c(1, 3, 2, 3), nrow = 2, byrow = TRUE),
           widths = c(.84, 1.66))
    
    population_panel <- function(family, mu, sigma, color, number) {
      limits <- population_limits(family, mu, sigma)
      x <- seq(limits[1], limits[2], length.out = 700)
      y <- density_values(family, x, mu, sigma)
      
      par(mar = c(3.0, 4.2, 2.7, .8))
      plot(x, y, type = "n",
           xlab = "Population value", ylab = "Density",
           main = paste0("Population ", number, ": ", family))
      polygon(c(x, rev(x)), c(y, rep(0, length(y))),
              col = adjustcolor(color, .14), border = NA)
      lines(x, y, lwd = 4, col = color)
      abline(v = mu, lty = 2, lwd = 2, col = "gray25")
      legend("topright",
             legend = c(sprintf("mean = %.2f", mu),
                        sprintf("generating SD = %.2f", sigma)),
             bty = "n", cex = .80)
      box(col = "gray55")
    }
    
    population_panel(m$family1, m$mu1, m$sigma1, "#0072B2", 1)
    population_panel(m$family2, m$mu2, m$sigma2, "#D55E00", 2)
    
    # RIGHT PANEL: the reference t distribution alone determines both axes.
    # The empirical histogram never changes the plotting scale.
    df_reference <- reference_df()
    horizontal_extent <- min(max(4.5, qt(.995, df_reference)), 15)
    x_limits <- c(-horizontal_extent, horizontal_extent)
    x_curve <- seq(x_limits[1], x_limits[2], length.out = 1000)
    y_curve <- dt(x_curve, df_reference)
    y_limit <- dt(0, df_reference) * 1.22
    y_ticks <- pretty(c(0, y_limit), n = 5)
    y_ticks <- y_ticks[y_ticks >= 0 & y_ticks <= y_limit]
    
    par(mar = c(3.8, 4.7, 3.1, 1.2))
    plot(NA, xlim = x_limits, ylim = c(0, y_limit),
         xlab = "Welch t statistic", ylab = "Density",
         main = "Studentized Difference of Sample Means",
         yaxt = "n", yaxs = "i", xaxs = "i")
    axis(2, at = y_ticks, las = 1)
    
    results <- simulations()
    omitted <- 0L
    clipped <- integer(0)
    
    if (nrow(results)) {
      values <- results$t_statistic
      breaks <- seq(x_limits[1], x_limits[2], length.out = 31)
      inside <- values >= x_limits[1] & values <= x_limits[2]
      visible <- values[inside]
      omitted <- sum(!inside)
      
      if (length(visible)) {
        histogram <- hist(visible, breaks = breaks, plot = FALSE,
                          include.lowest = TRUE, right = TRUE)
        heights <- histogram$counts /
          (length(values) * diff(histogram$breaks))
        clipped <- which(heights > y_limit)
        
        rect(histogram$breaks[-length(histogram$breaks)], 0,
             histogram$breaks[-1], pmin(heights, y_limit),
             col = adjustcolor("#E69F00", .58), border = "white")
        
        if (length(clipped)) {
          segments(histogram$breaks[clipped], y_limit * .992,
                   histogram$breaks[clipped + 1L], y_limit * .992,
                   col = "#A65300", lwd = 3)
        }
      }
    }
    
    lines(x_curve, y_curve, col = "#6A1B9A", lwd = 4)
    abline(v = 0, lty = 2, lwd = 2, col = "#333333")
    
    if (!nrow(results)) {
      text(0, y_limit * .72, "Click Take Samples",
           cex = 1.30, font = 2)
      text(0, y_limit * .61,
           "The t reference scale will remain fixed", cex = .92)
    }
    
    legend("topright",
           legend = c("Simulated Welch t statistics",
                      sprintf("t approximation (df = %.1f)", df_reference),
                      "Expected center = 0"),
           fill = c(adjustcolor("#E69F00", .58), NA, NA),
           border = c("white", NA, NA),
           lty = c(NA, 1, 2), lwd = c(NA, 4, 2),
           col = c(NA, "#6A1B9A", "#333333"),
           bg = adjustcolor("white", .90), cex = .82)
    
    if (omitted > 0L) {
      mtext(sprintf("%d simulated t value%s outside the fixed display range",
                    omitted, if (omitted == 1L) "" else "s"),
            side = 3, line = .15, adj = .02, cex = .72, col = "gray35")
    } else if (length(clipped)) {
      mtext("Very tall bars are capped; the theoretical scale is unchanged",
            side = 3, line = .15, adj = .02, cex = .72, col = "gray35")
    }
    box(col = "gray55")
  }, res = 110)
}

shinyApp(ui, server)
