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
      .controls .form-control { width: 105px; }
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
        .controls .form-control { width: 86px; }
        .controls .btn { min-width: 94px; }
        .info-row { font-size: 12px; }
      }
    "))
  ),
  
  h2("App 11: Understanding P-values Through Random Sampling"),
  
  div(class = "controls",
      numericInput("N", "Population N", value = 10000, min = 10, max = 50000, step = 1),
      numericInput("mu", "Population mean", value = 100, step = 1),
      numericInput("sigma", "Known SD", value = 15, min = 0.01, step = 1),
      numericInput("mu0", "Null mean μ₀", value = 100, step = 1),
      numericInput("n", "Sample n", value = 30, min = 1, max = 9999, step = 1),
      selectInput("alternative", "Alternative",
                  choices = c("Left-tailed" = "left",
                              "Right-tailed" = "right",
                              "Two-tailed" = "two"),
                  selected = "two"),
      selectInput("selected_sample", "Selected sample", choices = character(0)),
      actionButton("generate", "Generate Population", class = "btn-primary"),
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
  population <- reactiveVal(NULL)
  samples <- reactiveVal(list())
  
  clear_samples <- function() {
    samples(list())
    updateSelectInput(session, "selected_sample",
                      choices = character(0), selected = character(0))
  }
  
  observeEvent(input$generate, {
    N <- suppressWarnings(as.integer(input$N))
    mu <- suppressWarnings(as.numeric(input$mu))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    
    if (is.na(N) || N < 10 || N > 50000 ||
        !is.finite(mu) || !is.finite(sigma) || sigma <= 0) {
      showNotification(
        "Use 10 ≤ N ≤ 50,000, a finite mean, and a positive standard deviation.",
        type = "error"
      )
      return()
    }
    
    pop <- data.frame(
      id = seq_len(N),
      value = rnorm(N, mean = mu, sd = sigma),
      x = 1 + runif(N, -0.32, 0.32)
    )
    attr(pop, "generating_mu") <- mu
    attr(pop, "known_sigma") <- sigma
    population(pop)
    clear_samples()
    
    current_n <- suppressWarnings(as.integer(input$n))
    if (is.na(current_n)) current_n <- min(30L, N - 1L)
    new_n <- min(max(1L, current_n), N - 1L)
    updateNumericInput(session, "N", value = N)
    updateNumericInput(session, "mu", value = mu)
    updateNumericInput(session, "sigma", value = sigma)
    updateNumericInput(session, "n", value = new_n, max = N - 1L)
  })
  
  observeEvent(input$take_sample, {
    pop <- population()
    if (is.null(pop)) {
      showNotification("Generate a population first.", type = "warning")
      return()
    }
    
    history <- samples()
    
    n <- suppressWarnings(as.integer(input$n))
    if (is.na(n) || n < 1 || n >= nrow(pop)) {
      showNotification(paste0("Sample size must be between 1 and ", nrow(pop) - 1, "."),
                       type = "error")
      return()
    }
    
    k <- length(history) + 1L
    ids <- sample(pop$id, size = n, replace = FALSE)
    history[[k]] <- list(
      ids = ids,
      sample_mean = mean(pop$value[ids]),
      color = sample_color(k)
    )
    samples(history)
    
    choices <- setNames(as.character(seq_len(k)), paste("Sample", seq_len(k)))
    updateSelectInput(session, "selected_sample",
                      choices = choices, selected = as.character(k))
  })
  
  observeEvent(input$clear, clear_samples())
  
  observeEvent(input$n, {
    if (length(samples()) > 0) {
      clear_samples()
      showNotification("Old samples were cleared because the sample size changed.",
                       type = "message")
    }
  }, ignoreInit = TRUE)
  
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
    pop <- population()
    if (is.null(pop)) {
      return(tags$span("Choose the settings, then click ",
                       strong("Generate Population"), "."))
    }
    
    n <- suppressWarnings(as.integer(input$n))
    fpc <- if (!is.na(n) && n >= 1 && n < nrow(pop))
      sqrt((nrow(pop) - n) / (nrow(pop) - 1)) else NA_real_
    
    tags$span(
      strong("Fixed population: "),
      sprintf(
        "N = %s | realized mean = %.2f | known SD = %.2f | n = %s | FPC = %s | samples = %d",
        format(nrow(pop), big.mark = ","), mean(pop$value), attr(pop, "known_sigma"),
        if (is.na(n)) "?" else n,
        if (is.na(fpc)) "?" else sprintf("%.3f", fpc),
        length(samples())
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- samples()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:3, nrow = 1), widths = c(35, 32.5, 32.5))
    par(mar = c(3.8, 4.4, 3.3, 1.0))
    
    if (is.null(pop)) {
      plot.new(); title("Fixed Normal Population")
      text(.5, .5, "Generate a population", cex = 1.15, font = 2)
      plot.new(); title("Null Sampling Distribution")
      text(.5, .5, "The null distribution will appear here", cex = .95)
      plot.new(); title("Selected Sample P-value")
      text(.5, .5, "Select a sample to display its p-value", cex = .95)
      return()
    }
    
    N <- nrow(pop)
    n <- suppressWarnings(as.integer(input$n))
    mu0 <- suppressWarnings(as.numeric(input$mu0))
    if (is.na(n) || n < 1 || n >= N || !is.finite(mu0)) {
      plot.new(); text(.5, .5, "Enter valid n and μ₀ values", cex = 1.15)
      plot.new(); text(.5, .5, "Enter valid n and μ₀ values", cex = 1.15)
      plot.new(); text(.5, .5, "Enter valid n and μ₀ values", cex = 1.15)
      return()
    }
    
    known_sigma <- attr(pop, "known_sigma")
    population_mean <- mean(pop$value)
    fpc <- sqrt((N - n) / (N - 1))
    null_se <- known_sigma / sqrt(n) * fpc
    sample_means <- if (length(history))
      vapply(history, `[[`, numeric(1), "sample_mean") else numeric(0)
    
    selected <- suppressWarnings(as.integer(input$selected_sample))
    if (is.na(selected) || selected < 1 || selected > length(history)) {
      selected <- if (length(history)) length(history) else NA_integer_
    }
    
    null_half_width <- 4.2 * null_se
    if (length(sample_means)) {
      null_half_width <- max(null_half_width, abs(sample_means - mu0) + null_se)
    }
    
    # The observation/sample-mean scale is vertical and identical in all panels.
    vertical_limits <- range(
      c(pop$value, mu0 + c(-null_half_width, null_half_width)),
      finite = TRUE
    )
    vertical_padding <- max(diff(vertical_limits) * .025, known_sigma * .10)
    vertical_limits <- vertical_limits + c(-vertical_padding, vertical_padding)
    
    grid <- seq(vertical_limits[1], vertical_limits[2], length.out = 900)
    density_values <- dnorm(grid, mean = mu0, sd = null_se)
    max_density <- max(density_values)
    density_limits <- c(0, max_density * 1.16)
    
    # LEFT: fixed population; newest sample color has priority.
    point_colors <- rep(adjustcolor("gray35", alpha.f = .20), N)
    if (length(history)) {
      for (item in history) {
        point_colors[item$ids] <- adjustcolor(item$color, alpha.f = .82)
      }
    }
    point_cex <- if (N <= 1000) .88 else if (N <= 10000) .58 else .40
    
    plot(pop$x, pop$value,
         xlim = c(.60, 1.40), ylim = vertical_limits,
         pch = 16, col = point_colors, cex = point_cex,
         xaxt = "n", xlab = "Population observations",
         ylab = "Observed value", main = "Fixed Normal Population")
    box(col = "gray55")
    abline(h = population_mean, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    legend("bottomleft",
           legend = c(sprintf("Population mean = %.2f", population_mean),
                      sprintf("Hypothesized mean μ₀ = %.2f", mu0)),
           col = c("#009E73", "black"), lty = c(3, 2),
           lwd = c(4, 2), bg = adjustcolor("white", .88), cex = .75)
    
    if (length(history)) {
      shown <- tail(seq_along(history), 10)
      legend("topright", legend = paste("Sample", shown),
             col = vapply(history[shown], `[[`, character(1), "color"),
             pch = 16, pt.cex = .78, cex = .60,
             ncol = if (length(shown) > 5) 2 else 1,
             bg = adjustcolor("white", .88), inset = .01)
      
      if (!is.na(selected)) {
        item <- history[[selected]]
        points(pop$x[item$ids], pop$value[item$ids],
               pch = 1, col = item$color, lwd = 1.5, cex = point_cex * 1.7)
      }
    }
    
    # MIDDLE: vertical null density and all observed sample means.
    plot(density_values, grid, type = "l", lwd = 4, col = "#0072B2",
         xlim = density_limits, ylim = vertical_limits,
         xlab = "Density", ylab = expression("Sample mean " * bar(y)),
         main = "Sampling Distribution Under H₀")
    abline(h = population_mean, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    box(col = "gray55")
    
    if (length(history)) {
      colors <- vapply(history, `[[`, character(1), "color")
      point_x <- rep(max_density * .035, length(history))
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
      text(max_density * .48, mu0 - 2 * null_se,
           "Click Take Sample", cex = 1.15, font = 2)
    }
    
    # RIGHT: same vertical null density with the selected p-value region.
    plot(NA, xlim = density_limits, ylim = vertical_limits,
         xlab = "Density", ylab = expression("Sample mean " * bar(y)),
         main = "P-value")
    abline(h = population_mean, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    
    if (!is.na(selected)) {
      item <- history[[selected]]
      observed <- item$sample_mean
      z_value <- (observed - mu0) / null_se
      
      if (input$alternative == "left") {
        shaded <- grid <= observed
        p_value <- pnorm(z_value)
        alternative_label <- "Left-tailed"
        regions <- list(shaded)
      } else if (input$alternative == "right") {
        shaded <- grid >= observed
        p_value <- pnorm(z_value, lower.tail = FALSE)
        alternative_label <- "Right-tailed"
        regions <- list(shaded)
      } else {
        distance <- abs(observed - mu0)
        p_value <- 2 * pnorm(-abs(z_value))
        alternative_label <- "Two-tailed"
        regions <- list(grid <= mu0 - distance, grid >= mu0 + distance)
      }
      
      for (region in regions) {
        if (any(region)) {
          polygon(c(density_values[region], rep(0, sum(region))),
                  c(grid[region], rev(grid[region])),
                  col = adjustcolor(item$color, alpha.f = .40), border = NA)
        }
      }
      
      lines(density_values, grid, lwd = 4, col = "#0072B2")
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
      lines(density_values, grid, lwd = 4, col = "#0072B2")
      text(max_density * .48, mu0 - 2 * null_se,
           "Take a sample to display its p-value",
           cex = 1.0)
    }
    box(col = "gray55")
  }, res = 105)
}

shinyApp(ui, server)
