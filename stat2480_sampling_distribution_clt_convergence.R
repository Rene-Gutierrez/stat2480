library(shiny)

ORANGE <- "#E69F00"
RED <- "#B2182B"

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    .container-fluid { height: 100vh; padding: 4px 12px 0 12px; }
    h2 { margin: 2px 0 5px 0; }
    .form-group { margin-bottom: 3px; }
    .status-box, .key-box { padding: 6px 10px; border-radius: 7px; font-size: 15px; min-height: 35px; margin-top: 2px; }
    .status-box { background: #F2F2F2; border: 1px solid #BDBDBD; }
    .key-box { background: #FFF4E6; border: 1px solid #E69F00; }
  "))),
  
  h2("App 8: How Quickly Does the Central Limit Theorem Work?"),
  
  fluidRow(
    column(2, selectInput("family", "Distribution", c("Normal", "Uniform", "Gamma", "Exponential", "Lognormal"))),
    column(4, uiOutput("parameter_controls")),
    column(2, numericInput("B", "Repetitions per n", 1000, min = 100, max = 10000, step = 100)),
    column(2, div(style = "padding-top:24px;", actionButton("run", "Run Simulation", class = "btn-primary", style = "width:100%;"))),
    column(2, div(style = "padding-top:24px;", actionButton("clear", "Clear", style = "width:100%;")))
  ),
  
  fluidRow(
    column(3, numericInput("n1", "Sample size n1", 5, min = 1, max = 1000, step = 1)),
    column(3, numericInput("n2", "Sample size n2", 10, min = 1, max = 1000, step = 1)),
    column(3, numericInput("n3", "Sample size n3", 30, min = 1, max = 1000, step = 1)),
    column(3, numericInput("n4", "Sample size n4", 100, min = 1, max = 1000, step = 1))
  ),
  
  fluidRow(
    column(5, div(class = "status-box", uiOutput("status"))),
    column(7, div(class = "key-box", strong("Key idea: "),
                  "The CLT is asymptotic; the sample size needed for a useful approximation is not universal."))
  ),
  
  plotOutput("comparison_plot", height = "calc(100vh - 225px)")
)

server <- function(input, output, session) {
  output$parameter_controls <- renderUI({
    if (input$family == "Normal") {
      fluidRow(column(6, numericInput("mu", "Mean", 100, step = 1)),
               column(6, numericInput("sigma", "SD", 15, min = 0.01, step = 1)))
    } else if (input$family == "Uniform") {
      fluidRow(column(6, numericInput("lower", "Lower", 0, step = 0.5)),
               column(6, numericInput("upper", "Upper", 10, step = 0.5)))
    } else if (input$family == "Gamma") {
      fluidRow(column(6, numericInput("shape", "Shape", 2, min = 0.01, step = 0.25)),
               column(6, numericInput("scale", "Scale", 2, min = 0.01, step = 0.25)))
    } else if (input$family == "Exponential") {
      fluidRow(column(6, numericInput("rate", "Rate", 1, min = 0.01, step = 0.1)))
    } else {
      fluidRow(column(6, numericInput("meanlog", "Meanlog", 0, step = 0.25)),
               column(6, numericInput("sdlog", "SDlog", 1.5, min = 0.01, step = 0.1)))
    }
  })
  
  model <- reactive({
    if (input$family == "Normal") {
      req(input$mu, input$sigma)
      validate(need(is.finite(input$mu), "Enter a finite mean."),
               need(is.finite(input$sigma) && input$sigma > 0, "SD must be positive."))
      mu <- input$mu; sigma <- input$sigma
      list(name = "Normal", description = sprintf("mean = %g, SD = %g", mu, sigma),
           mu = mu, sigma = sigma, draw = function(k) rnorm(k, mu, sigma))
    } else if (input$family == "Uniform") {
      req(input$lower, input$upper)
      validate(need(is.finite(input$lower) && is.finite(input$upper) && input$lower < input$upper,
                    "Uniform lower must be less than upper."))
      lower <- input$lower; upper <- input$upper
      list(name = "Uniform", description = sprintf("lower = %g, upper = %g", lower, upper),
           mu = (lower + upper) / 2, sigma = (upper - lower) / sqrt(12),
           draw = function(k) runif(k, lower, upper))
    } else if (input$family == "Gamma") {
      req(input$shape, input$scale)
      validate(need(is.finite(input$shape) && input$shape > 0, "Shape must be positive."),
               need(is.finite(input$scale) && input$scale > 0, "Scale must be positive."))
      shape <- input$shape; scale <- input$scale
      list(name = "Gamma", description = sprintf("shape = %g, scale = %g", shape, scale),
           mu = shape * scale, sigma = sqrt(shape) * scale,
           draw = function(k) rgamma(k, shape = shape, scale = scale))
    } else if (input$family == "Exponential") {
      req(input$rate)
      validate(need(is.finite(input$rate) && input$rate > 0, "Rate must be positive."))
      rate <- input$rate
      list(name = "Exponential", description = sprintf("rate = %g", rate),
           mu = 1 / rate, sigma = 1 / rate, draw = function(k) rexp(k, rate))
    } else {
      req(input$meanlog, input$sdlog)
      validate(need(is.finite(input$meanlog), "Enter a finite meanlog."),
               need(is.finite(input$sdlog) && input$sdlog > 0, "SDlog must be positive."))
      meanlog <- input$meanlog; sdlog <- input$sdlog
      mu <- exp(meanlog + sdlog^2 / 2)
      sigma <- sqrt((exp(sdlog^2) - 1) * exp(2 * meanlog + sdlog^2))
      list(name = "Lognormal", description = sprintf("meanlog = %g, SDlog = %g", meanlog, sdlog),
           mu = mu, sigma = sigma, draw = function(k) rlnorm(k, meanlog, sdlog))
    }
  })
  
  simulation <- reactiveVal(NULL)
  
  observeEvent(list(input$family, input$mu, input$sigma, input$lower, input$upper,
                    input$shape, input$scale, input$rate, input$meanlog, input$sdlog,
                    input$n1, input$n2, input$n3, input$n4, input$B), {
                      simulation(NULL)
                    }, ignoreInit = TRUE)
  
  observeEvent(input$run, {
    m <- model()
    n_values <- as.integer(c(input$n1, input$n2, input$n3, input$n4))
    validate(
      need(all(is.finite(n_values)) && all(n_values >= 1), "All sample sizes must be positive."),
      need(is.finite(input$B) && input$B >= 100 && input$B <= 10000, "B must be between 100 and 10,000.")
    )
    B <- as.integer(input$B)
    z_sets <- lapply(n_values, function(n) {
      sample_matrix <- matrix(m$draw(B * n), nrow = B, ncol = n, byrow = TRUE)
      (rowMeans(sample_matrix) - m$mu) / (m$sigma / sqrt(n))
    })
    simulation(list(z = z_sets, n = n_values, B = B))
  })
  
  observeEvent(input$clear, simulation(NULL))
  
  output$status <- renderUI({
    m <- model(); result <- simulation()
    state <- if (is.null(result)) "No current simulation" else sprintf("Simulation current: B = %d", result$B)
    sprintf("%s(%s); μ = %.3f, σ = %.3f. %s.", m$name, m$description, m$mu, m$sigma, state)
  })
  
  output$comparison_plot <- renderPlot({
    result <- simulation()
    par(mfrow = c(2, 2), mar = c(4, 4, 2.4, 1), cex.axis = 0.92, cex.lab = 1.05, cex.main = 1.05)
    
    if (is.null(result)) {
      for (i in 1:4) {
        plot.new(); plot.window(xlim = c(-4, 4), ylim = c(0, 0.5)); box(); axis(1); axis(2)
        title(main = paste("Sample size", c(input$n1, input$n2, input$n3, input$n4)[i]),
              xlab = "Standardized sample mean", ylab = "Density")
        text(0, 0.25, "Run Simulation", cex = 1.15)
      }
      return()
    }
    
    pooled <- unlist(result$z)
    robust_quantiles <- quantile(pooled, c(0.01, 0.99), na.rm = TRUE)
    limits <- range(c(-4, 4, max(-8, robust_quantiles[1]), min(8, robust_quantiles[2])))
    breaks <- seq(limits[1], limits[2], length.out = 31)
    bin_width <- diff(breaks)[1]
    
    histograms <- lapply(result$z, function(z) {
      kept <- z[z >= limits[1] & z <= limits[2]]
      h <- hist(kept, breaks = breaks, plot = FALSE, include.lowest = TRUE)
      h$density <- h$counts / (length(z) * bin_width)
      h
    })
    y_max <- max(0.42, unlist(lapply(histograms, `[[`, "density"))) * 1.12
    reference_x <- seq(limits[1], limits[2], length.out = 1600)
    
    for (i in 1:4) {
      z <- result$z[[i]]; h <- histograms[[i]]
      left_overflow <- sum(z < limits[1]); right_overflow <- sum(z > limits[2])
      plot(h, freq = FALSE, xlim = limits, ylim = c(0, y_max),
           col = adjustcolor(ORANGE, 0.62), border = "white",
           main = sprintf("n = %d, B = %d", result$n[i], result$B),
           xlab = "Standardized sample mean", ylab = "Density")
      grid(col = "gray87")
      lines(reference_x, dnorm(reference_x), col = RED, lwd = 3.5)
      abline(v = 0, lty = 2, lwd = 1.8, col = "#333333")
      mtext(sprintf("Outside range: left %d, right %d", left_overflow, right_overflow),
            side = 3, line = 0.15, cex = 0.72)
      if (i == 1) legend("topright", legend = c("Simulated Z", "Standard normal"),
                         fill = c(adjustcolor(ORANGE, 0.62), NA), border = c(ORANGE, NA),
                         col = c(NA, RED), lty = c(NA, 1), lwd = c(NA, 3.5), bg = "white", cex = 0.78)
    }
  }, res = 110)
}

shinyApp(ui, server)
