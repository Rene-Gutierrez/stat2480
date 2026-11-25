library(shiny)

sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

selected_index <- function(value, total) {
  index <- suppressWarnings(as.integer(value))
  if (length(index) != 1 || is.na(index) ||
      index < 1 || index > total) {
    return(if (total > 0) total else NA_integer_)
  }
  index
}

critical_region <- function(mu0, standard_error, alpha, alternative) {
  if (alternative == "left") {
    list(
      lower = -Inf,
      upper = mu0 + qnorm(alpha) * standard_error
    )
  } else if (alternative == "right") {
    list(
      lower = mu0 + qnorm(1 - alpha) * standard_error,
      upper = Inf
    )
  } else {
    list(
      lower = mu0 + qnorm(alpha / 2) * standard_error,
      upper = mu0 + qnorm(1 - alpha / 2) * standard_error
    )
  }
}

is_rejected <- function(sample_mean, region, alternative) {
  if (alternative == "left") {
    sample_mean <= region$upper
  } else if (alternative == "right") {
    sample_mean >= region$lower
  } else {
    sample_mean <= region$lower || sample_mean >= region$upper
  }
}

test_power <- function(true_mean, standard_error, region, alternative) {
  if (alternative == "left") {
    pnorm(region$upper, mean = true_mean, sd = standard_error)
  } else if (alternative == "right") {
    pnorm(region$lower, mean = true_mean, sd = standard_error,
          lower.tail = FALSE)
  } else {
    pnorm(region$lower, mean = true_mean, sd = standard_error) +
      pnorm(region$upper, mean = true_mean, sd = standard_error,
            lower.tail = FALSE)
  }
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
      .controls .wide-control .form-control { width: 112px; }
      .controls .btn {
        min-width: 66px; padding: 5px 7px; font-size: 12px;
        line-height: 1.3; font-weight: 600; white-space: nowrap;
      }
      .info-row { display: flex; gap: 10px; margin-top: 6px; }
      .info-box {
        flex: 1; min-height: 32px; padding: 5px 9px; border-radius: 8px;
        background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
      }
      .hypothesis { background: #eaf3fb; border-left: 5px solid #0072B2; }
      #main_plot { margin-top: 2px; }
      @media (max-width: 1150px) {
        h2 { font-size: 19px; }
        .controls { gap: 3px; padding: 4px 5px; }
        .controls .form-control { width: 70px; }
        .controls .wide-control .form-control { width: 96px; }
        .controls .btn { min-width: 58px; padding: 5px; }
        .info-row { font-size: 12px; }
      }
    "))
  ),
  
  h2("Power Through Random Sampling"),
  
  div(
    class = "controls",
    numericInput("N", "Population N", value = 10000,
                 min = 10, max = 50000, step = 1),
    numericInput("mu", "True mean", value = 105, step = 1),
    numericInput("sigma", "Known SD", value = 15,
                 min = 0.01, step = 1),
    numericInput("mu0", "Null mean μ₀", value = 100, step = 1),
    numericInput("n", "Sample n", value = 30,
                 min = 1, max = 9999, step = 1),
    div(
      class = "wide-control",
      selectInput(
        "alternative", "Alternative",
        choices = c(
          "Left-tailed" = "left",
          "Right-tailed" = "right",
          "Two-tailed" = "two"
        ),
        selected = "right"
      )
    ),
    selectInput(
      "alpha", "Significance α",
      choices = c("1%" = 0.01, "5%" = 0.05, "10%" = 0.10),
      selected = 0.05
    ),
    div(
      class = "wide-control",
      selectInput("selected_sample", "Selected sample", character(0))
    ),
    actionButton("generate", "Generate", class = "btn-primary"),
    actionButton("take_sample", "Sample", class = "btn-success"),
    actionButton("clear", "Clear", class = "btn-warning")
  ),
  
  div(
    class = "info-row",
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
    updateSelectInput(
      session, "selected_sample",
      choices = character(0), selected = character(0)
    )
  }
  
  observeEvent(input$generate, {
    N <- suppressWarnings(as.integer(input$N))
    mu <- suppressWarnings(as.numeric(input$mu))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    
    if (is.na(N) || N < 10 || N > 50000 ||
        !is.finite(mu) || !is.finite(sigma) || sigma <= 0) {
      showNotification(
        "Use 10 ≤ N ≤ 50,000, a finite true mean, and a positive SD.",
        type = "error"
      )
      return()
    }
    
    pop <- data.frame(
      id = seq_len(N),
      value = rnorm(N, mean = mu, sd = sigma),
      x = 1 + runif(N, -.32, .32)
    )
    attr(pop, "generating_mu") <- mu
    attr(pop, "known_sigma") <- sigma
    population(pop)
    clear_samples()
    
    current_n <- suppressWarnings(as.integer(input$n))
    if (is.na(current_n)) current_n <- min(30L, N - 1L)
    new_n <- min(max(1L, current_n), N - 1L)
    updateNumericInput(session, "n", value = new_n, max = N - 1L)
  })
  
  observeEvent(input$take_sample, {
    pop <- population()
    if (is.null(pop)) {
      showNotification("Generate a population first.", type = "warning")
      return()
    }
    
    n <- suppressWarnings(as.integer(input$n))
    if (is.na(n) || n < 1 || n >= nrow(pop)) {
      showNotification(
        paste0("Sample size must be between 1 and ", nrow(pop) - 1, "."),
        type = "error"
      )
      return()
    }
    
    history <- samples()
    k <- length(history) + 1L
    ids <- sample(pop$id, size = n, replace = FALSE)
    history[[k]] <- list(
      ids = ids,
      sample_mean = mean(pop$value[ids]),
      color = sample_color(k)
    )
    samples(history)
    
    choices <- setNames(as.character(seq_len(k)), paste("Sample", seq_len(k)))
    updateSelectInput(
      session, "selected_sample",
      choices = choices, selected = as.character(k)
    )
  })
  
  observeEvent(input$clear, clear_samples())
  
  observeEvent(input$n, {
    if (length(samples()) > 0) {
      clear_samples()
      showNotification(
        "Old samples were cleared because the sample size changed.",
        type = "message"
      )
    }
  }, ignoreInit = TRUE)
  
  test_quantities <- reactive({
    pop <- population()
    if (is.null(pop)) return(NULL)
    
    N <- nrow(pop)
    n <- suppressWarnings(as.integer(input$n))
    mu0 <- suppressWarnings(as.numeric(input$mu0))
    alpha <- suppressWarnings(as.numeric(input$alpha))
    
    if (is.na(n) || n < 1 || n >= N ||
        !is.finite(mu0) || !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
      return(NULL)
    }
    
    known_sigma <- attr(pop, "known_sigma")
    fpc <- sqrt((N - n) / (N - 1))
    standard_error <- known_sigma / sqrt(n) * fpc
    truth <- mean(pop$value)
    region <- critical_region(
      mu0, standard_error, alpha, input$alternative
    )
    
    list(
      N = N,
      n = n,
      mu0 = mu0,
      alpha = alpha,
      sigma = known_sigma,
      fpc = fpc,
      standard_error = standard_error,
      truth = truth,
      region = region,
      power = test_power(
        truth, standard_error, region, input$alternative
      )
    )
  })
  
  output$hypothesis <- renderUI({
    quantities <- test_quantities()
    mu0 <- suppressWarnings(as.numeric(input$mu0))
    if (!is.finite(mu0)) {
      return(tags$span("Enter a valid hypothesized mean."))
    }
    
    alternative_symbol <- switch(
      input$alternative,
      left = "&lt;",
      right = "&gt;",
      two = "&ne;"
    )
    
    if (is.null(quantities)) {
      return(HTML(sprintf(
        "<b>Test:</b> H<sub>0</sub>: &mu; = %.2f versus H<sub>1</sub>: &mu; %s %.2f",
        mu0, alternative_symbol, mu0
      )))
    }
    
    region_text <- if (input$alternative == "left") {
      sprintf("Reject when ȳ ≤ %.3f", quantities$region$upper)
    } else if (input$alternative == "right") {
      sprintf("Reject when ȳ ≥ %.3f", quantities$region$lower)
    } else {
      sprintf(
        "Reject when ȳ ≤ %.3f or ȳ ≥ %.3f",
        quantities$region$lower, quantities$region$upper
      )
    }
    
    tags$span(
      HTML(sprintf(
        "<b>Test:</b> H<sub>0</sub>: &mu; = %.2f versus H<sub>1</sub>: &mu; %s %.2f &nbsp; | &nbsp; <b>&alpha; = %.2f</b> &nbsp; | &nbsp; %s",
        mu0, alternative_symbol, mu0, quantities$alpha, region_text
      ))
    )
  })
  
  output$status <- renderUI({
    pop <- population()
    quantities <- test_quantities()
    history <- samples()
    
    if (is.null(pop)) {
      return(tags$span(
        "Choose the settings, then click ", strong("Generate"), "."
      ))
    }
    
    if (is.null(quantities)) {
      return(tags$span("Enter valid testing and sample-size settings."))
    }
    
    means <- if (length(history)) {
      vapply(history, `[[`, numeric(1), "sample_mean")
    } else {
      numeric(0)
    }
    decisions <- if (length(means)) {
      vapply(
        means,
        is_rejected,
        logical(1),
        region = quantities$region,
        alternative = input$alternative
      )
    } else {
      logical(0)
    }
    
    empirical_text <- if (length(decisions)) {
      sprintf(
        "%d/%d rejected (%.1f%%)",
        sum(decisions), length(decisions), 100 * mean(decisions)
      )
    } else {
      "no samples yet"
    }
    
    tags$span(
      strong("Fixed population: "),
      sprintf(
        "N = %s | realized mean = %.2f | SE = %.3f | theoretical power = %.3f | %s",
        format(quantities$N, big.mark = ","), quantities$truth,
        quantities$standard_error, quantities$power, empirical_text
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- samples()
    quantities <- test_quantities()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:3, nrow = 1), widths = c(35, 32.5, 32.5))
    par(mar = c(3.8, 4.4, 3.3, 1.0))
    
    if (is.null(pop)) {
      plot.new(); title("Fixed Normal Population")
      text(.5, .5, "Generate a population", cex = 1.15, font = 2)
      plot.new(); title("Sampling Distribution Under H₀")
      text(.5, .5, "The rejection region will appear here", cex = .95)
      plot.new(); title("Sampling Distribution Under the Truth")
      text(.5, .5, "Power will appear here", cex = .95)
      return()
    }
    
    if (is.null(quantities)) {
      for (panel in 1:3) {
        plot.new()
        text(.5, .5, "Enter valid settings", cex = 1.15)
      }
      return()
    }
    
    sample_means <- if (length(history)) {
      vapply(history, `[[`, numeric(1), "sample_mean")
    } else {
      numeric(0)
    }
    decisions <- if (length(sample_means)) {
      vapply(
        sample_means,
        is_rejected,
        logical(1),
        region = quantities$region,
        alternative = input$alternative
      )
    } else {
      logical(0)
    }
    
    selected <- selected_index(input$selected_sample, length(history))
    region <- quantities$region
    se <- quantities$standard_error
    mu0 <- quantities$mu0
    truth <- quantities$truth
    
    distribution_values <- c(
      mu0 + c(-4.6, 4.6) * se,
      truth + c(-4.6, 4.6) * se,
      sample_means
    )
    if (is.finite(region$lower)) {
      distribution_values <- c(distribution_values, region$lower)
    }
    if (is.finite(region$upper)) {
      distribution_values <- c(distribution_values, region$upper)
    }
    
    # All panels share the same vertical scale.
    vertical_limits <- range(c(pop$value, distribution_values), finite = TRUE)
    vertical_padding <- max(
      diff(vertical_limits) * .025,
      quantities$sigma * .10
    )
    vertical_limits <- vertical_limits + c(-vertical_padding, vertical_padding)
    
    grid <- seq(vertical_limits[1], vertical_limits[2], length.out = 1400)
    null_density <- dnorm(grid, mean = mu0, sd = se)
    truth_density <- dnorm(grid, mean = truth, sd = se)
    max_density <- max(c(null_density, truth_density))
    density_limits <- c(0, max_density * 1.17)
    
    rejection_regions <- if (input$alternative == "left") {
      list(grid <= region$upper)
    } else if (input$alternative == "right") {
      list(grid >= region$lower)
    } else {
      list(grid <= region$lower, grid >= region$upper)
    }
    
    # LEFT: fixed population with sampled individuals highlighted.
    point_colors <- rep(adjustcolor("gray35", alpha.f = .20), quantities$N)
    if (length(history)) {
      for (item in history) {
        point_colors[item$ids] <- adjustcolor(item$color, alpha.f = .82)
      }
    }
    point_cex <- if (quantities$N <= 1000) {
      .88
    } else if (quantities$N <= 10000) {
      .58
    } else {
      .40
    }
    
    plot(
      pop$x, pop$value,
      xlim = c(.60, 1.40), ylim = vertical_limits,
      pch = 16, col = point_colors, cex = point_cex,
      xaxt = "n", xlab = "Population observations",
      ylab = "Observed value", main = "Fixed Normal Population"
    )
    box(col = "gray55")
    abline(h = truth, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    legend(
      "bottomleft",
      legend = c(
        sprintf("True mean = %.2f", truth),
        sprintf("Null mean μ₀ = %.2f", mu0)
      ),
      col = c("#009E73", "black"), lty = c(3, 2),
      lwd = c(4, 2), bg = adjustcolor("white", .88), cex = .75
    )
    
    if (!is.na(selected)) {
      item <- history[[selected]]
      points(
        pop$x[item$ids], pop$value[item$ids],
        pch = 1, col = item$color, lwd = 1.5,
        cex = point_cex * 1.7
      )
    }
    
    # MIDDLE: null distribution and the alpha-level rejection region.
    plot(
      NA, xlim = density_limits, ylim = vertical_limits,
      xlab = "Density", ylab = expression("Sample mean " * bar(y)),
      main = "Sampling Distribution Under H₀"
    )
    for (region_index in rejection_regions) {
      if (any(region_index)) {
        polygon(
          c(null_density[region_index], rep(0, sum(region_index))),
          c(grid[region_index], rev(grid[region_index])),
          col = adjustcolor("#C62828", alpha.f = .38), border = NA
        )
      }
    }
    lines(null_density, grid, lwd = 4, col = "#0072B2")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    if (is.finite(region$lower)) {
      abline(h = region$lower, lwd = 2.5, col = "#C62828")
    }
    if (is.finite(region$upper)) {
      abline(h = region$upper, lwd = 2.5, col = "#C62828")
    }
    
    if (length(history)) {
      colors <- vapply(history, `[[`, character(1), "color")
      point_x <- rep(max_density * .035, length(history))
      points(
        point_x, sample_means, pch = 21, bg = colors,
        col = "white", lwd = 1.2, cex = 1.42
      )
      if (any(decisions)) {
        points(
          point_x[decisions], sample_means[decisions],
          pch = 4, col = "#C62828", lwd = 2.3, cex = 1.25
        )
      }
      if (!is.na(selected)) {
        points(
          point_x[selected], sample_means[selected], pch = 21,
          bg = history[[selected]]$color, col = "black",
          lwd = 2.2, cex = 2.0
        )
      }
    } else {
      text(
        max_density * .48, mu0 - 2 * se,
        "Click Sample", cex = 1.1, font = 2
      )
    }
    legend(
      "topright",
      legend = c(sprintf("Rejection region: α = %.2f", quantities$alpha),
                 "Rejected sample mean"),
      fill = c(adjustcolor("#C62828", .38), NA),
      border = c(NA, NA), pch = c(NA, 4),
      col = c(NA, "#C62828"), pt.lwd = 2.2,
      bg = adjustcolor("white", .90), cex = .72
    )
    box(col = "gray55")
    
    # RIGHT: the same critical region under the true sampling distribution.
    plot(
      NA, xlim = density_limits, ylim = vertical_limits,
      xlab = "Density", ylab = expression("Sample mean " * bar(y)),
      main = "Sampling Distribution Under the Truth"
    )
    for (region_index in rejection_regions) {
      if (any(region_index)) {
        polygon(
          c(truth_density[region_index], rep(0, sum(region_index))),
          c(grid[region_index], rev(grid[region_index])),
          col = adjustcolor("#D55E00", alpha.f = .42), border = NA
        )
      }
    }
    lines(truth_density, grid, lwd = 4, col = "#009E73")
    abline(h = truth, lty = 3, lwd = 4, col = "#009E73")
    abline(h = mu0, lty = 2, lwd = 2, col = "black")
    if (is.finite(region$lower)) {
      abline(h = region$lower, lwd = 2.5, col = "#C62828")
    }
    if (is.finite(region$upper)) {
      abline(h = region$upper, lwd = 2.5, col = "#C62828")
    }
    
    legend(
      "topright",
      legend = sprintf("Power = %.3f", quantities$power),
      text.col = "#D55E00", text.font = 2,
      bty = "o", bg = adjustcolor("white", .93),
      box.col = "#D55E00", lwd = 2, cex = 1.35
    )
    
    if (!is.na(selected)) {
      observed <- sample_means[selected]
      rejected <- decisions[selected]
      item_color <- history[[selected]]$color
      abline(h = observed, lwd = 3, col = item_color)
      points(
        dnorm(observed, mean = truth, sd = se), observed,
        pch = 21, bg = item_color, col = "white", lwd = 1.3, cex = 1.5
      )
      legend(
        "bottomright",
        legend = c(
          sprintf("Sample %d", selected),
          sprintf("mean = %.3f", observed),
          if (rejected) "Decision: REJECT H₀" else "Decision: do not reject H₀"
        ),
        text.col = c(item_color, "black",
                     if (rejected) "#C62828" else "black"),
        text.font = c(1, 1, 2),
        bty = "o", bg = adjustcolor("white", .90),
        box.col = item_color, cex = .76
      )
    }
    box(col = "gray55")
  }, res = 105)
}

shinyApp(ui, server)
