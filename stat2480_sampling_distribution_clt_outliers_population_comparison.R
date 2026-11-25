library(shiny)

BLUE <- "#0072B2"
ORANGE <- "#E69F00"
RED <- "#B2182B"
PURPLE <- "#7B3294"

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    .container-fluid { height: 100vh; padding: 4px 12px 0 12px; }
    h2 { margin: 2px 0 5px 0; font-size: 23px; }
    .form-group { margin-bottom: 3px; }
    label { font-size: 12px; white-space: nowrap; }
    .form-control { height: 31px; padding: 4px 7px; }
    .status-box, .key-box {
      padding: 6px 10px; border-radius: 7px; font-size: 14px;
      min-height: 35px; margin-top: 2px;
    }
    .status-box { background: #F2F2F2; border: 1px solid #BDBDBD; }
    .key-box { background: #FFF4E6; border: 1px solid #E69F00; }
    .btn { font-weight: 600; }
    @media (max-width: 1050px) {
      h2 { font-size: 19px; }
      label, .status-box, .key-box { font-size: 11px; }
      .container-fluid { padding-left: 7px; padding-right: 7px; }
    }
  "))),
  
  h2("Central Limit Theorem with Outliers"),
  
  fluidRow(
    column(2,
           selectInput(
             "family", "Distribution",
             c("Normal", "Uniform", "Gamma", "Exponential", "Lognormal")
           )),
    column(3, uiOutput("parameter_controls")),
    column(1, numericInput("n", "Sample n", 10, min = 1, max = 1000, step = 1)),
    column(1, numericInput("B", "Repetitions", 1000, min = 1,
                           max = 10000, step = 100)),
    column(1, numericInput("outlier_count", "Outliers/sample", 1,
                           min = 0, max = 1000, step = 1)),
    column(1, numericInput("outlier_distance", "Distance (SDs)", 6,
                           min = 2, max = 50, step = .5)),
    column(3,
           div(style = "padding-top:24px;",
               actionButton(
                 "take_sample", "Take Sample",
                 class = "btn-success", style = "width:100%;"
               )))
  ),
  
  fluidRow(
    column(4,
           actionButton(
             "generate_many", "Generate Multiple Samples",
             class = "btn-primary", style = "width:100%;"
           )),
    column(3,
           actionButton(
             "clear_samples", "Clear Samples", style = "width:100%;"
           )),
    column(5, div(class = "status-box", uiOutput("status")))
  ),
  
  div(
    class = "key-box", strong("Key idea: "),
    "The CLT does not make outliers disappear. A small number of extreme observations can substantially increase the variability of sample means, especially when n is small."
  ),
  
  plotOutput("clt_plot", height = "calc(100vh - 215px)")
)

server <- function(input, output, session) {
  output$parameter_controls <- renderUI({
    if (input$family == "Normal") {
      fluidRow(
        column(6, numericInput("mu", "Mean", 100, step = 1)),
        column(6, numericInput("sigma", "SD", 15, min = .01, step = 1))
      )
    } else if (input$family == "Uniform") {
      fluidRow(
        column(6, numericInput("lower", "Lower", 0, step = .5)),
        column(6, numericInput("upper", "Upper", 10, step = .5))
      )
    } else if (input$family == "Gamma") {
      fluidRow(
        column(6, numericInput("shape", "Shape", 2, min = .01, step = .25)),
        column(6, numericInput("scale", "Scale", 2, min = .01, step = .25))
      )
    } else if (input$family == "Exponential") {
      fluidRow(
        column(6, numericInput("rate", "Rate", 1, min = .01, step = .1))
      )
    } else {
      fluidRow(
        column(6, numericInput("meanlog", "Meanlog", 0, step = .25)),
        column(6, numericInput("sdlog", "SDlog", 1.5, min = .01, step = .1))
      )
    }
  })
  
  model <- reactive({
    if (input$family == "Normal") {
      req(input$mu, input$sigma)
      validate(
        need(is.finite(input$mu), "Enter a finite mean."),
        need(is.finite(input$sigma) && input$sigma > 0, "SD must be positive.")
      )
      mu <- input$mu
      sigma <- input$sigma
      list(
        name = "Normal",
        description = sprintf("mean = %g, SD = %g", mu, sigma),
        mu = mu, sigma = sigma,
        draw = function(k) rnorm(k, mu, sigma),
        density = function(x) dnorm(x, mu, sigma),
        range = qnorm(c(.001, .999), mu, sigma)
      )
    } else if (input$family == "Uniform") {
      req(input$lower, input$upper)
      validate(need(
        is.finite(input$lower) && is.finite(input$upper) &&
          input$lower < input$upper,
        "Uniform lower must be less than upper."
      ))
      lower <- input$lower
      upper <- input$upper
      list(
        name = "Uniform",
        description = sprintf("lower = %g, upper = %g", lower, upper),
        mu = (lower + upper) / 2,
        sigma = (upper - lower) / sqrt(12),
        draw = function(k) runif(k, lower, upper),
        density = function(x) dunif(x, lower, upper),
        range = c(lower, upper)
      )
    } else if (input$family == "Gamma") {
      req(input$shape, input$scale)
      validate(
        need(is.finite(input$shape) && input$shape > 0, "Shape must be positive."),
        need(is.finite(input$scale) && input$scale > 0, "Scale must be positive.")
      )
      shape <- input$shape
      scale <- input$scale
      list(
        name = "Gamma",
        description = sprintf("shape = %g, scale = %g", shape, scale),
        mu = shape * scale,
        sigma = sqrt(shape) * scale,
        draw = function(k) rgamma(k, shape = shape, scale = scale),
        density = function(x) dgamma(x, shape = shape, scale = scale),
        range = qgamma(c(.001, .999), shape = shape, scale = scale)
      )
    } else if (input$family == "Exponential") {
      req(input$rate)
      validate(need(
        is.finite(input$rate) && input$rate > 0,
        "Rate must be positive."
      ))
      rate <- input$rate
      list(
        name = "Exponential",
        description = sprintf("rate = %g", rate),
        mu = 1 / rate, sigma = 1 / rate,
        draw = function(k) rexp(k, rate),
        density = function(x) dexp(x, rate),
        range = qexp(c(.001, .999), rate)
      )
    } else {
      req(input$meanlog, input$sdlog)
      validate(
        need(is.finite(input$meanlog), "Enter a finite meanlog."),
        need(is.finite(input$sdlog) && input$sdlog > 0, "SDlog must be positive.")
      )
      meanlog <- input$meanlog
      sdlog <- input$sdlog
      mu <- exp(meanlog + sdlog^2 / 2)
      sigma <- sqrt((exp(sdlog^2) - 1) * exp(2 * meanlog + sdlog^2))
      list(
        name = "Lognormal",
        description = sprintf("meanlog = %g, SDlog = %g", meanlog, sdlog),
        mu = mu, sigma = sigma,
        draw = function(k) rlnorm(k, meanlog, sdlog),
        density = function(x) dlnorm(x, meanlog, sdlog),
        range = qlnorm(c(.001, .999), meanlog, sdlog)
      )
    }
  })
  
  current_sample <- reactiveVal(NULL)
  recorded_means <- reactiveVal(numeric())
  
  settings <- reactive({
    n <- suppressWarnings(as.integer(input$n))
    B <- suppressWarnings(as.integer(input$B))
    outlier_count <- suppressWarnings(as.integer(input$outlier_count))
    outlier_distance <- suppressWarnings(as.numeric(input$outlier_distance))
    
    validate(
      need(!is.na(n) && n >= 1 && n <= 1000,
           "Sample size must be between 1 and 1,000."),
      need(!is.na(B) && B >= 1 && B <= 10000,
           "B must be between 1 and 10,000."),
      need(!is.na(outlier_count) && outlier_count >= 0 && outlier_count <= n,
           "Outliers per sample must be between 0 and n."),
      need(is.finite(outlier_distance) && outlier_distance >= 2,
           "Outlier distance must be at least 2 SDs.")
    )
    
    list(
      n = n, B = B,
      outlier_count = outlier_count,
      outlier_distance = outlier_distance
    )
  })
  
  contaminated_sample <- function(m, n, outlier_count, outlier_distance) {
    values <- m$draw(n)
    flags <- rep(FALSE, n)
    if (outlier_count > 0) {
      ids <- sample.int(n, outlier_count)
      flags[ids] <- TRUE
      signs <- sample(c(-1, 1), outlier_count, replace = TRUE)
      values[ids] <- m$mu + signs * outlier_distance * m$sigma
    }
    list(values = values, is_outlier = flags)
  }
  
  observeEvent(
    list(
      input$family, input$mu, input$sigma, input$lower, input$upper,
      input$shape, input$scale, input$rate, input$meanlog, input$sdlog,
      input$n, input$outlier_count, input$outlier_distance
    ),
    {
      current_sample(NULL)
      recorded_means(numeric())
    },
    ignoreInit = TRUE
  )
  
  observeEvent(input$take_sample, {
    m <- model()
    s <- settings()
    latest <- contaminated_sample(
      m, s$n, s$outlier_count, s$outlier_distance
    )
    current_sample(latest)
    recorded_means(c(recorded_means(), mean(latest$values)))
  })
  
  observeEvent(input$generate_many, {
    m <- model()
    s <- settings()
    
    sample_matrix <- matrix(
      m$draw(s$B * s$n), nrow = s$B, ncol = s$n, byrow = TRUE
    )
    last_flags <- rep(FALSE, s$n)
    
    if (s$outlier_count > 0) {
      position_values <- replicate(
        s$B, sample.int(s$n, s$outlier_count)
      )
      positions <- t(matrix(
        position_values,
        nrow = s$outlier_count, ncol = s$B
      ))
      row_index <- rep(seq_len(s$B), each = s$outlier_count)
      column_index <- as.vector(t(positions))
      signs <- sample(
        c(-1, 1), s$B * s$outlier_count, replace = TRUE
      )
      sample_matrix[cbind(row_index, column_index)] <-
        m$mu + signs * s$outlier_distance * m$sigma
      last_flags[positions[s$B, ]] <- TRUE
    }
    
    recorded_means(c(recorded_means(), rowMeans(sample_matrix)))
    current_sample(list(
      values = sample_matrix[s$B, ],
      is_outlier = last_flags
    ))
  })
  
  observeEvent(input$clear_samples, {
    current_sample(NULL)
    recorded_means(numeric())
  })
  
  output$status <- renderUI({
    m <- model()
    s <- settings()
    sprintf(
      paste0(
        "%s(%s); μ = %.3f, σ = %.3f; baseline SE = %.3f; ",
        "%d outlier(s)/sample at %.1f SDs; means recorded = %d."
      ),
      m$name, m$description, m$mu, m$sigma,
      m$sigma / sqrt(s$n), s$outlier_count,
      s$outlier_distance, length(recorded_means())
    )
  })
  
  output$clt_plot <- renderPlot({
    m <- model()
    s <- settings()
    n <- s$n
    latest <- current_sample()
    means <- recorded_means()
    baseline_se <- m$sigma / sqrt(n)
    
    layout(matrix(c(1, 2), 1, 2), widths = c(1, 1))
    
    # LEFT: base population density and most recent contaminated sample.
    par(mar = c(5, 5, 3, 2), cex.axis = 1.05,
        cex.lab = 1.2, cex.main = 1.2)
    left_range <- m$range
    if (!is.null(latest)) left_range <- range(left_range, latest$values)
    x_left <- seq(left_range[1], left_range[2], length.out = 2000)
    d_left <- m$density(x_left)
    density_peak <- max(d_left, na.rm = TRUE)
    
    if (is.null(latest)) {
      plot(
        x_left, d_left, type = "l", col = BLUE, lwd = 4,
        xlab = "Observed value", ylab = "Density",
        main = "Most Recent Sample",
        ylim = c(0, density_peak * 1.15)
      )
      text(
        mean(left_range), density_peak * .55,
        "Take a sample to begin", cex = 1.1
      )
    } else if (n < 15) {
      plot(
        x_left, d_left, type = "l", col = BLUE, lwd = 4,
        xlab = "Observed value", ylab = "Density",
        main = sprintf("Most Recent Sample (n = %d)", n),
        ylim = c(0, density_peak * 1.15)
      )
      if (any(!latest$is_outlier)) {
        rug(
          latest$values[!latest$is_outlier],
          col = adjustcolor(BLUE, .75), lwd = 3, ticksize = .06
        )
      }
      if (any(latest$is_outlier)) {
        rug(
          latest$values[latest$is_outlier],
          col = RED, lwd = 4, ticksize = .09
        )
      }
      mtext(
        "Blue = ordinary observations; red = inserted outliers",
        side = 3, line = .1, cex = .80
      )
    } else {
      breaks <- min(40, max(8, nclass.FD(latest$values)))
      h <- hist(latest$values, breaks = breaks, plot = FALSE)
      y_max <- max(h$density, density_peak) * 1.15
      plot(
        h, freq = FALSE, xlim = left_range, ylim = c(0, y_max),
        col = adjustcolor(BLUE, .58), border = "white",
        xlab = "Observed value", ylab = "Density",
        main = sprintf("Most Recent Sample (n = %d)", n)
      )
      lines(x_left, d_left, col = BLUE, lwd = 4)
      if (any(latest$is_outlier)) {
        rug(
          latest$values[latest$is_outlier],
          col = RED, lwd = 4, ticksize = .08
        )
      }
    }
    abline(v = m$mu, lty = 2, lwd = 2.5, col = "#333333")
    legend(
      "topright",
      legend = c("Population density", "Population mean", "Inserted outlier"),
      col = c(BLUE, "#333333", RED),
      lty = c(1, 2, NA), lwd = c(4, 2.5, NA), pch = c(NA, NA, 124),
      bg = "white", cex = .85
    )
    
    # RIGHT: empirical means versus the uncontaminated CLT approximation.
    right_range <- m$mu + c(-4.2, 4.2) * baseline_se
    if (length(means)) right_range <- range(right_range, means)
    x_right <- seq(right_range[1], right_range[2], length.out = 2000)
    baseline_density <- dnorm(x_right, m$mu, baseline_se)
    baseline_peak <- max(baseline_density)
    
    if (length(means) < 20) {
      plot(
        x_right, baseline_density, type = "l", col = RED, lwd = 4,
        xlab = "Sample mean", ylab = "Density",
        main = "Simulated Sample Means",
        ylim = c(0, baseline_peak * 1.18)
      )
      if (length(means)) {
        rug(means, col = ORANGE, lwd = 3, ticksize = .06)
      }
      text(
        m$mu, baseline_peak * .58,
        sprintf(
          "%d mean(s) recorded\nGenerate more for a useful histogram",
          length(means)
        ),
        cex = 1.0
      )
    } else {
      breaks <- min(45, max(10, nclass.FD(means)))
      h <- hist(means, breaks = breaks, plot = FALSE)
      y_max <- max(h$density, baseline_peak) * 1.15
      plot(
        h, freq = FALSE, xlim = right_range, ylim = c(0, y_max),
        col = adjustcolor(ORANGE, .62), border = "white",
        xlab = "Sample mean", ylab = "Density",
        main = sprintf(
          "Sampling Distribution with Outliers (%d means)", length(means)
        )
      )
      lines(x_right, baseline_density, col = RED, lwd = 4)
    }
    abline(v = m$mu, lty = 2, lwd = 2.5, col = "#333333")
    legend(
      "topright",
      legend = c(
        "Simulated means with outliers",
        "Baseline CLT approximation (no outliers)",
        "Theoretical mean"
      ),
      fill = c(adjustcolor(ORANGE, .62), NA, NA),
      border = c(ORANGE, NA, NA),
      col = c(NA, RED, "#333333"),
      lty = c(NA, 1, 2), lwd = c(NA, 4, 2.5),
      bg = "white", cex = .82
    )
  }, res = 110)
}

shinyApp(ui, server)
