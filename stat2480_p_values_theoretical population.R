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
        display: flex; align-items: end; gap: 6px; flex-wrap: wrap;
        padding: 7px 10px; background: white; border-radius: 10px;
        box-shadow: 0 1px 5px rgba(0,0,0,.10);
      }
      .controls .form-group { margin-bottom: 0; }
      .controls .form-control { width: 112px; }
      .controls .btn { min-width: 112px; font-weight: 600; }
      .info-row { display: flex; gap: 10px; margin-top: 6px; }
      .info-box {
        flex: 1; min-height: 32px; padding: 5px 9px; border-radius: 8px;
        background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
      }
      .hypothesis { background: #eaf3fb; border-left: 5px solid #0072B2; }
      #main_plot { margin-top: 2px; }
      @media (max-width: 1100px) {
        h2 { font-size: 19px; }
        .controls { gap: 4px; }
        .controls .form-control { width: 92px; }
        .controls .btn { min-width: 96px; }
        .info-row { font-size: 12px; }
      }
    "))
  ),
  
  h2("App 11: P-values from a Theoretical Normal Population"),
  
  div(class = "controls",
      numericInput("mu", "Population mean μ", value = 100, step = 1),
      numericInput("sigma", "Known SD σ", value = 15, min = 0.01, step = 1),
      numericInput("mu0", "Null mean μ₀", value = 100, step = 1),
      numericInput("n", "Sample n", value = 30, min = 1, max = 10000, step = 1),
      selectInput("alternative", "Alternative",
                  choices = c("Left-tailed" = "left",
                              "Right-tailed" = "right",
                              "Two-tailed" = "two"),
                  selected = "two"),
      selectInput("selected_sample", "Selected sample", choices = character(0)),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Samples", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box hypothesis", uiOutput("hypothesis"))
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 148px)")
)

server <- function(input, output, session) {
  samples <- reactiveVal(list())
  
  clear_samples <- function() {
    samples(list())
    updateSelectInput(session, "selected_sample",
                      choices = character(0), selected = character(0))
  }
  
  read_settings <- reactive({
    list(
      mu = suppressWarnings(as.numeric(input$mu)),
      sigma = suppressWarnings(as.numeric(input$sigma)),
      mu0 = suppressWarnings(as.numeric(input$mu0)),
      n = suppressWarnings(as.integer(input$n))
    )
  })
  
  settings_are_valid <- function(settings) {
    is.finite(settings$mu) &&
      is.finite(settings$sigma) && settings$sigma > 0 &&
      is.finite(settings$mu0) &&
      !is.na(settings$n) && settings$n >= 1 && settings$n <= 10000
  }
  
  observeEvent(list(input$mu, input$sigma, input$n), {
    if (length(samples()) > 0) {
      clear_samples()
      showNotification(
        "Old samples were cleared because the population or sample size changed.",
        type = "message"
      )
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$take_sample, {
    settings <- read_settings()
    if (!settings_are_valid(settings)) {
      showNotification(
        "Use finite means, a positive standard deviation, and 1 ≤ n ≤ 10,000.",
        type = "error"
      )
      return()
    }
    
    history <- samples()
    k <- length(history) + 1L
    values <- rnorm(settings$n, mean = settings$mu, sd = settings$sigma)
    
    history[[k]] <- list(
      values = values,
      sample_mean = mean(values),
      jitter = runif(settings$n),
      color = sample_color(k)
    )
    samples(history)
    
    choices <- setNames(as.character(seq_len(k)), paste("Sample", seq_len(k)))
    updateSelectInput(session, "selected_sample",
                      choices = choices, selected = as.character(k))
  })
  
  observeEvent(input$clear, clear_samples())
  
  output$hypothesis <- renderUI({
    mu0 <- suppressWarnings(as.numeric(input$mu0))
    if (!is.finite(mu0)) return(tags$span("Enter a valid hypothesized mean."))
    
    alternative_symbol <- switch(
      input$alternative,
      left = "&lt;",
      right = "&gt;",
      two = "&ne;"
    )
    tags$span(
      strong("Current test: "),
      HTML(sprintf(
        "H<sub>0</sub>: &mu; = %.2f &nbsp;&nbsp; versus &nbsp;&nbsp; H<sub>1</sub>: &mu; %s %.2f",
        mu0, alternative_symbol, mu0
      ))
    )
  })
  
  output$status <- renderUI({
    settings <- read_settings()
    if (!settings_are_valid(settings)) {
      return(tags$span("Enter valid population and sampling settings."))
    }
    
    tags$span(
      strong("Theoretical population: "),
      HTML(sprintf(
        "Y &sim; N(%.2f, %.2f<sup>2</sup>) &nbsp;|&nbsp; n = %d &nbsp;|&nbsp; samples = %d",
        settings$mu, settings$sigma, settings$n, length(samples())
      ))
    )
  })
  
  output$main_plot <- renderPlot({
    settings <- read_settings()
    history <- samples()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:3, nrow = 1), widths = c(35, 32.5, 32.5))
    par(mar = c(3.8, 4.4, 3.3, 1.0))
    
    if (!settings_are_valid(settings)) {
      for (i in 1:3) {
        plot.new()
        text(.5, .5, "Enter valid settings", cex = 1.15, font = 2)
      }
      return()
    }
    
    mu <- settings$mu
    sigma <- settings$sigma
    mu0 <- settings$mu0
    n <- settings$n
    null_se <- sigma / sqrt(n)
    
    sample_means <- if (length(history))
      vapply(history, `[[`, numeric(1), "sample_mean") else numeric(0)
    
    selected <- suppressWarnings(as.integer(input$selected_sample))
    if (is.na(selected) || selected < 1 || selected > length(history)) {
      selected <- if (length(history)) length(history) else NA_integer_
    }
    selected_values <- if (!is.na(selected)) history[[selected]]$values else numeric(0)
    
    vertical_limits <- range(
      c(mu + c(-4.2, 4.2) * sigma,
        mu0 + c(-4.2, 4.2) * null_se,
        sample_means, selected_values),
      finite = TRUE
    )
    vertical_padding <- max(diff(vertical_limits) * .025, sigma * .08)
    vertical_limits <- vertical_limits + c(-vertical_padding, vertical_padding)
    
    population_grid <- seq(vertical_limits[1], vertical_limits[2], length.out = 1200)
    population_density <- dnorm(population_grid, mean = mu, sd = sigma)
    population_max <- max(population_density)
    population_density_limits <- c(0, population_max * 1.18)
    
    null_dense_limits <- c(max(vertical_limits[1], mu0 - 5 * null_se),
                           min(vertical_limits[2], mu0 + 5 * null_se))
    null_grid <- sort(unique(c(
      seq(vertical_limits[1], vertical_limits[2], length.out = 700),
      seq(null_dense_limits[1], null_dense_limits[2], length.out = 900)
    )))
    null_density <- dnorm(null_grid, mean = mu0, sd = null_se)
    null_max <- max(null_density)
    null_density_limits <- c(0, null_max * 1.18)
    
    # LEFT: theoretical population density and the selected sample.
    plot(population_density, population_grid, type = "l",
         lwd = 4, col = "#0072B2",
         xlim = population_density_limits, ylim = vertical_limits,
         xlab = "Density", ylab = "Observed value",
         main = "Theoretical Normal Population")
    abline(h = mu, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    box(col = "gray55")
    
    legend("bottomright",
           legend = c(sprintf("Population mean μ = %.2f", mu),
                      sprintf("Hypothesized mean μ₀ = %.2f", mu0)),
           col = c("#009E73", "black"), lty = c(3, 2),
           lwd = c(4, 2), bg = adjustcolor("white", .88), cex = .75)
    
    if (!is.na(selected)) {
      item <- history[[selected]]
      sample_x <- population_max * (.018 + .075 * item$jitter)
      point_cex <- if (n <= 100) 1.05 else if (n <= 1000) .72 else .45
      points(sample_x, item$values, pch = 16,
             col = adjustcolor(item$color, alpha.f = .60), cex = point_cex)
      points(population_max * .055, item$sample_mean,
             pch = 21, bg = item$color, col = "black", lwd = 1.5, cex = 1.8)
      legend("topright",
             legend = c(sprintf("Sample %d observations", selected),
                        sprintf("Sample mean = %.3f", item$sample_mean)),
             col = c(item$color, "black"), pch = c(16, 21),
             pt.bg = c(item$color, item$color), pt.cex = c(.9, 1.2),
             bg = adjustcolor("white", .88), cex = .72)
    } else {
      text(population_max * .55, mu - 2.5 * sigma,
           "Take a sample", cex = 1.05, font = 2)
    }
    
    # MIDDLE: null sampling distribution and all observed sample means.
    plot(null_density, null_grid, type = "l", lwd = 4, col = "#0072B2",
         xlim = null_density_limits, ylim = vertical_limits,
         xlab = "Density", ylab = expression("Sample mean " * bar(y)),
         main = "Sampling Distribution Under H₀")
    abline(h = mu, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    box(col = "gray55")
    
    if (length(history)) {
      colors <- vapply(history, `[[`, character(1), "color")
      point_x <- rep(null_max * .035, length(history))
      points(point_x, sample_means, pch = 21, bg = colors,
             col = "white", lwd = 1.2, cex = 1.45)
      if (length(history) <= 30) {
        text(point_x, sample_means, labels = seq_along(history),
             pos = 4, cex = .61, col = colors)
      }
      if (!is.na(selected)) {
        points(point_x[selected], sample_means[selected], pch = 21,
               bg = history[[selected]]$color, col = "black",
               lwd = 2.2, cex = 2.0)
      }
    } else {
      text(null_max * .48, mu0 - 2 * null_se,
           "Click Take Sample", cex = 1.15, font = 2)
    }
    
    # RIGHT: the selected p-value on the same null distribution.
    plot(NA, xlim = null_density_limits, ylim = vertical_limits,
         xlab = "Density", ylab = expression("Sample mean " * bar(y)),
         main = "P-value")
    abline(h = mu, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    
    if (!is.na(selected)) {
      item <- history[[selected]]
      observed <- item$sample_mean
      z_value <- (observed - mu0) / null_se
      
      if (input$alternative == "left") {
        p_value <- pnorm(z_value)
        alternative_label <- "Left-tailed"
        regions <- list(null_grid <= observed)
      } else if (input$alternative == "right") {
        p_value <- pnorm(z_value, lower.tail = FALSE)
        alternative_label <- "Right-tailed"
        regions <- list(null_grid >= observed)
      } else {
        distance <- abs(observed - mu0)
        p_value <- 2 * pnorm(-abs(z_value))
        alternative_label <- "Two-tailed"
        regions <- list(null_grid <= mu0 - distance,
                        null_grid >= mu0 + distance)
      }
      
      for (region in regions) {
        if (any(region)) {
          polygon(c(null_density[region], rep(0, sum(region))),
                  c(null_grid[region], rev(null_grid[region])),
                  col = adjustcolor(item$color, alpha.f = .40), border = NA)
        }
      }
      
      lines(null_density, null_grid, lwd = 4, col = "#0072B2")
      abline(h = observed, lwd = 3, col = item$color)
      points(dnorm(observed, mu0, null_se), observed,
             pch = 21, bg = item$color, col = "white", lwd = 1.3, cex = 1.5)
      
      legend("topright",
             legend = sprintf("p-value = %.4f", p_value),
             text.col = item$color, text.font = 2,
             bty = "o", bg = adjustcolor("white", .92),
             box.col = item$color, lwd = 2, cex = 1.28)
      
      legend("bottomright",
             legend = c(
               sprintf("Sample %d", selected),
               alternative_label,
               sprintf("sample mean = %.3f", observed),
               sprintf("Z = %.3f", z_value)
             ),
             text.col = c(item$color, "black", "black", "black"),
             bty = "o", bg = adjustcolor("white", .90),
             box.col = item$color, cex = .78)
    } else {
      lines(null_density, null_grid, lwd = 4, col = "#0072B2")
      text(null_max * .48, mu0 - 2 * null_se,
           "Take a sample to display its p-value", cex = 1.0)
    }
    box(col = "gray55")
  }, res = 105)
}

shinyApp(ui, server)
