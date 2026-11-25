library(shiny)

# Convert an arithmetic mean and SD to each distribution's native parameters.
distribution_parameters <- function(family, mu, sigma) {
  if (family == "Normal") {
    return(list(mean = mu, sd = sigma))
  }
  
  if (family == "Gamma") {
    return(list(
      shape = (mu / sigma)^2,
      scale = sigma^2 / mu
    ))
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

# Chunking keeps large simulation requests responsive and memory efficient.
simulate_means <- function(family, mu, sigma, n, repetitions) {
  answer <- numeric(repetitions)
  chunk_size <- max(1L, min(repetitions, floor(400000 / n)))
  
  for (first in seq.int(1L, repetitions, by = chunk_size)) {
    last <- min(repetitions, first + chunk_size - 1L)
    count <- last - first + 1L
    values <- random_values(family, count * n, mu, sigma)
    answer[first:last] <- rowMeans(matrix(values, nrow = count, ncol = n))
  }
  answer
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
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 2px; }
  "))),
  
  h2("Difference Between Two Sample Means — Rebuilt"),
  
  div(class = "controls",
      div(class = "family",
          selectInput("family1", "Population 1",
                      c("Normal", "Gamma", "Lognormal"))),
      numericInput("mu1", "Mean 1", 50, step = 1),
      numericInput("sigma1", "SD 1", 10, min = .01, step = 1),
      numericInput("n1", "Sample n1", 30, min = 1, max = 2000),
      div(class = "divider"),
      div(class = "family",
          selectInput("family2", "Population 2",
                      c("Normal", "Gamma", "Lognormal"))),
      numericInput("mu2", "Mean 2", 45, step = 1),
      numericInput("sigma2", "SD 2", 12, min = .01, step = 1),
      numericInput("n2", "Sample n2", 30, min = 1, max = 2000),
      div(class = "divider"),
      numericInput("repetitions", "Samples/click", 1000,
                   min = 1, max = 5000, step = 100),
      actionButton("simulate", "Take Samples", class = "btn-success"),
      actionButton("clear", "Clear", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Fixed comparison scale: "),
          "The right panel is always scaled from the theoretical normal approximation. Adding samples cannot flatten the curve."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 142px)")
)

server <- function(input, output, session) {
  differences <- reactiveVal(numeric(0))
  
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
      return("Both standard deviations must be positive.")
    }
    if (m$n1 < 1 || m$n2 < 1 || m$n1 > 2000 || m$n2 > 2000) {
      return("Each sample size must be between 1 and 2,000.")
    }
    if (m$family1 != "Normal" && m$mu1 <= 0) {
      return("Population 1 needs a positive mean for Gamma or Lognormal.")
    }
    if (m$family2 != "Normal" && m$mu2 <= 0) {
      return("Population 2 needs a positive mean for Gamma or Lognormal.")
    }
    NULL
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
    
    means1 <- simulate_means(m$family1, m$mu1, m$sigma1, m$n1, B)
    means2 <- simulate_means(m$family2, m$mu2, m$sigma2, m$n2, B)
    differences(c(differences(), means1 - means2))
  })
  
  observeEvent(input$clear, differences(numeric(0)))
  
  observeEvent(
    list(input$family1, input$mu1, input$sigma1, input$n1,
         input$family2, input$mu2, input$sigma2, input$n2),
    {
      if (length(differences())) differences(numeric(0))
    },
    ignoreInit = TRUE
  )
  
  output$status <- renderUI({
    m <- model()
    error <- model_error(m)
    if (!is.null(error)) {
      return(tags$span(style = "color:#b71c1c", error))
    }
    
    expected <- m$mu1 - m$mu2
    known_se <- sqrt(m$sigma1^2 / m$n1 + m$sigma2^2 / m$n2)
    values <- differences()
    
    if (!length(values)) {
      return(tags$span(
        strong("Ready: "),
        sprintf("theoretical difference = %.3f | known SE = %.3f",
                expected, known_se)
      ))
    }
    
    tags$span(
      strong(paste0(format(length(values), big.mark = ","),
                    " simulated differences: ")),
      sprintf("empirical mean = %.3f | empirical SD = %.3f | known SE = %.3f",
              mean(values),
              if (length(values) > 1) sd(values) else NA_real_,
              known_se)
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
      x_limits <- population_limits(family, mu, sigma)
      x <- seq(x_limits[1], x_limits[2], length.out = 700)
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
                        sprintf("SD = %.2f", sigma)),
             bty = "n", cex = .82)
      box(col = "gray55")
    }
    
    population_panel(m$family1, m$mu1, m$sigma1, "#0072B2", 1)
    population_panel(m$family2, m$mu2, m$sigma2, "#D55E00", 2)
    
    # RIGHT PANEL: these limits depend only on the theoretical approximation.
    # They are intentionally independent of the simulated histogram.
    approximation_mean <- m$mu1 - m$mu2
    approximation_se <- sqrt(m$sigma1^2 / m$n1 +
                               m$sigma2^2 / m$n2)
    x_limits <- approximation_mean + c(-4.5, 4.5) * approximation_se
    x_curve <- seq(x_limits[1], x_limits[2], length.out = 1000)
    y_curve <- dnorm(x_curve, approximation_mean, approximation_se)
    normal_peak <- dnorm(approximation_mean,
                         approximation_mean, approximation_se)
    y_limit <- normal_peak * 1.22
    y_ticks <- pretty(c(0, y_limit), n = 5)
    y_ticks <- y_ticks[y_ticks >= 0 & y_ticks <= y_limit]
    
    par(mar = c(3.8, 4.7, 3.1, 1.2))
    plot(NA, xlim = x_limits, ylim = c(0, y_limit),
         xlab = expression(bar(X)[1] - bar(X)[2]), ylab = "Density",
         main = "Sampling Distribution of the Difference",
         yaxt = "n", yaxs = "i", xaxs = "i")
    axis(2, at = y_ticks, las = 1)
    
    values <- differences()
    omitted <- 0L
    clipped <- integer(0)
    
    if (length(values)) {
      breaks <- seq(x_limits[1], x_limits[2], length.out = 31)
      inside <- values >= x_limits[1] & values <= x_limits[2]
      visible <- values[inside]
      omitted <- sum(!inside)
      
      if (length(visible)) {
        histogram <- hist(visible, breaks = breaks, plot = FALSE,
                          include.lowest = TRUE, right = TRUE)
        
        # Divide by the total number of simulations, not only the displayed
        # values. Thus omitted tail values do not renormalize the histogram.
        bin_widths <- diff(histogram$breaks)
        heights <- histogram$counts / (length(values) * bin_widths)
        clipped <- which(heights > y_limit)
        visible_heights <- pmin(heights, y_limit)
        
        rect(histogram$breaks[-length(histogram$breaks)], 0,
             histogram$breaks[-1], visible_heights,
             col = adjustcolor("#E69F00", .58), border = "white")
        
        if (length(clipped)) {
          segments(histogram$breaks[clipped], y_limit * .992,
                   histogram$breaks[clipped + 1L], y_limit * .992,
                   col = "#A65300", lwd = 3)
        }
      }
    }
    
    lines(x_curve, y_curve, col = "#6A1B9A", lwd = 4)
    abline(v = approximation_mean, lty = 2, lwd = 2, col = "#333333")
    
    if (!length(values)) {
      text(approximation_mean, y_limit * .72,
           "Click Take Samples", cex = 1.30, font = 2)
      text(approximation_mean, y_limit * .61,
           "The normal reference scale will remain fixed", cex = .92)
    }
    
    legend("topright",
           legend = c("Simulated differences", "Normal approximation",
                      sprintf("mu1 - mu2 = %.2f", approximation_mean)),
           fill = c(adjustcolor("#E69F00", .58), NA, NA),
           border = c("white", NA, NA),
           lty = c(NA, 1, 2), lwd = c(NA, 4, 2),
           col = c(NA, "#6A1B9A", "#333333"),
           bg = adjustcolor("white", .90), cex = .83)
    
    if (omitted > 0L) {
      mtext(sprintf("%d simulated value%s outside the fixed display range",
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
