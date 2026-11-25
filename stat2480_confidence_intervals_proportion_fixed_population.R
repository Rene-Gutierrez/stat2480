library(shiny)

population_size <- 5000L

sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 8px 16px; }
    h2 { margin: 2px 0 7px; font-size: 24px; }
    .controls {
      display: flex; align-items: end; gap: 8px; flex-wrap: nowrap;
      padding: 7px 9px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10); overflow-x: auto;
    }
    .controls .form-group { margin-bottom: 0; }
    .controls label { font-size: 12px; white-space: nowrap; }
    .controls .form-control { width: 110px; height: 31px; padding: 4px 7px; }
    .controls .btn {
      min-width: 112px; padding: 6px 8px; font-size: 12px;
      font-weight: 600; white-space: nowrap;
    }
    .plus-four-control {
      min-width: 125px; padding: 0 4px 4px 2px; white-space: nowrap;
    }
    .plus-four-control .checkbox { margin: 0; }
    .info-row { display: flex; gap: 12px; margin-top: 7px; }
    .info-box {
      flex: 1; min-height: 34px; padding: 6px 10px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 3px; }
    @media (max-width: 950px) {
      h2 { font-size: 20px; }
      .controls { gap: 5px; }
      .controls .form-control { width: 92px; }
      .controls .btn { min-width: 98px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("Confidence Intervals for a Population Proportion"),
  
  div(class = "controls",
      numericInput("p", "Population proportion", value = 0.30,
                   min = 0, max = 1, step = 0.01),
      numericInput("n", "Sample size n", value = 30, min = 1,
                   max = population_size, step = 1),
      selectInput("confidence", "Confidence level",
                  choices = c("80%" = 0.80, "90%" = 0.90,
                              "95%" = 0.95, "99%" = 0.99),
                  selected = 0.95),
      div(class = "plus-four-control",
          checkboxInput("plus_four", "Use plus-four", value = FALSE)),
      actionButton("generate", "Generate Population", class = "btn-primary"),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Intervals", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Key idea: "),
          "The ordinary interval uses p-hat. The plus-four interval adds two successes and two failures before estimating the proportion."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 151px)")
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
    requested_p <- suppressWarnings(as.numeric(input$p))
    
    if (!is.finite(requested_p) || requested_p < 0 || requested_p > 1) {
      showNotification("Enter a population proportion between 0 and 1.",
                       type = "error")
      return()
    }
    
    # Use the nearest feasible number of successes so the finite population
    # proportion is as close as possible to the requested value.
    successes <- round(population_size * requested_p)
    values <- integer(population_size)
    if (successes > 0L) {
      success_ids <- sample.int(population_size, size = successes)
      values[success_ids] <- 1L
    }
    
    pop <- data.frame(
      id = seq_len(population_size),
      value = values,
      x = 1 + runif(population_size, -0.34, 0.34)
    )
    attr(pop, "requested_p") <- requested_p
    population(pop)
    clear_intervals()
  })
  
  observeEvent(input$take_sample, {
    pop <- population()
    
    if (is.null(pop)) {
      showNotification("Generate a population first.", type = "warning")
      return()
    }
    
    n <- suppressWarnings(as.integer(input$n))
    level <- suppressWarnings(as.numeric(input$confidence))
    use_plus_four <- isTRUE(input$plus_four)
    
    if (is.na(n) || n < 1 || n > nrow(pop)) {
      showNotification(
        paste0("Sample size must be between 1 and ", nrow(pop), "."),
        type = "error"
      )
      return()
    }
    
    ids <- sample(pop$id, size = n, replace = FALSE)
    successes <- sum(pop$value[ids])
    phat <- successes / n
    
    if (use_plus_four) {
      effective_successes <- successes + 2
      effective_n <- n + 4
      estimate <- effective_successes / effective_n
      method <- "Plus-four"
    } else {
      effective_n <- n
      estimate <- phat
      method <- "Ordinary Wald"
    }
    
    standard_error <- sqrt(estimate * (1 - estimate) / effective_n)
    critical_value <- qnorm(1 - (1 - level) / 2)
    lower <- estimate - critical_value * standard_error
    upper <- estimate + critical_value * standard_error
    true_p <- mean(pop$value)
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      ids = ids,
      successes = successes,
      phat = phat,
      estimate = estimate,
      standard_error = standard_error,
      lower = lower,
      upper = upper,
      covers = lower <= true_p && true_p <= upper,
      color = sample_color(k)
    )
    
    intervals(history)
    active_settings(list(
      n = n,
      level = level,
      plus_four = use_plus_four,
      method = method
    ))
  })
  
  observeEvent(input$clear, clear_intervals())
  
  observeEvent(list(input$n, input$confidence, input$plus_four), {
    if (length(intervals()) > 0L) {
      clear_intervals()
      showNotification(
        "Old intervals were cleared because the sample size, confidence level, or interval method changed.",
        type = "message"
      )
    }
  }, ignoreInit = TRUE)
  
  output$status <- renderUI({
    pop <- population()
    history <- intervals()
    selected_method <- if (isTRUE(input$plus_four)) {
      "Plus-four"
    } else {
      "Ordinary Wald"
    }
    
    if (is.null(pop)) {
      return(tags$span(
        "Choose the settings, then click ",
        strong("Generate Population"), "."
      ))
    }
    
    true_p <- mean(pop$value)
    
    if (!length(history)) {
      return(tags$span(
        strong("Fixed binary population: "),
        sprintf(
          "N = %s | successes = %s | population proportion = %.3f | selected method = %s",
          format(nrow(pop), big.mark = ","),
          format(sum(pop$value), big.mark = ","),
          true_p, selected_method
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
          "%d of %d intervals (%.1f%%) contain the population proportion | ",
          "target = %.0f%% | %s | newest sample: %d/%d successes, p-hat = %.3f"
        ),
        covered, total, 100 * covered / total,
        100 * active_settings()$level,
        active_settings()$method,
        newest$successes, active_settings()$n, newest$phat
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mfrow = c(1, 2), mar = c(3.8, 4.8, 3.3, 1.2))
    
    if (is.null(pop)) {
      plot.new()
      title("Fixed Binary Population")
      text(.5, .55, "No population yet", cex = 1.3, font = 2)
      text(.5, .45, "Click Generate Population", cex = 1.0)
      
      plot.new()
      title("Repeated Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.1)
      return()
    }
    
    true_p <- mean(pop$value)
    
    y_values <- c(0, 1)
    if (length(history)) {
      y_values <- c(
        y_values,
        vapply(history, `[[`, numeric(1), "lower"),
        vapply(history, `[[`, numeric(1), "upper")
      )
    }
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .06, .04)
    y_limits <- y_limits + c(-padding, padding)
    
    # LEFT: fixed population, with only the newest sample highlighted.
    point_cex <- if (nrow(pop) <= 1000) .85 else .58
    plot(
      pop$x, pop$value,
      xlim = c(.60, 1.40), ylim = y_limits,
      pch = 16, col = adjustcolor("gray35", alpha.f = .20),
      cex = point_cex, xaxt = "n",
      xlab = "Population observations",
      ylab = "Binary outcome",
      main = "Fixed Binary Population"
    )
    box(col = "gray55")
    abline(h = true_p, lty = 2, lwd = 2, col = "black")
    text(
      .62, true_p,
      sprintf(" population proportion = %.3f", true_p),
      pos = 4, cex = .84
    )
    
    if (length(history)) {
      newest <- history[[length(history)]]
      points(
        pop$x[newest$ids], pop$value[newest$ids],
        pch = 16, col = adjustcolor(newest$color, alpha.f = .88),
        cex = 1.05
      )
      legend(
        "topright",
        legend = c(
          paste("Sample", length(history)),
          sprintf("%d successes out of %d",
                  newest$successes, active_settings()$n)
        ),
        col = c(newest$color, NA),
        pch = c(16, NA),
        pt.cex = 1.1,
        bg = adjustcolor("white", .90),
        cex = .82
      )
    }
    
    # RIGHT: one vertical confidence interval for every sample.
    total <- length(history)
    x_max <- max(10, total + 1)
    method_title <- if (isTRUE(input$plus_four)) {
      "Repeated Plus-Four Intervals"
    } else {
      "Repeated Ordinary Wald Intervals"
    }
    
    plot(
      NA,
      xlim = c(.5, x_max + .5), ylim = y_limits,
      xlab = "Sample number",
      ylab = "Estimated proportion and confidence interval",
      main = method_title,
      xaxt = "n"
    )
    axis(1, at = pretty(c(1, x_max)), labels = pretty(c(1, x_max)))
    box(col = "gray55")
    abline(h = true_p, lty = 2, lwd = 2, col = "black")
    abline(h = c(0, 1), lty = 3, lwd = 1.2, col = "gray65")
    text(
      .65, true_p,
      sprintf(" population proportion = %.3f", true_p),
      pos = 4, cex = .84
    )
    
    if (!length(history)) {
      text(
        x_max / 2,
        true_p + .10 * diff(y_limits),
        "Click Take Sample",
        cex = 1.25, font = 2
      )
      text(
        x_max / 2,
        true_p,
        "Each sample adds one confidence interval",
        cex = 1.0
      )
    } else {
      for (k in seq_along(history)) {
        item <- history[[k]]
        
        segments(
          k, item$lower, k, item$upper,
          col = adjustcolor(item$color, alpha.f = .88),
          lwd = 6
        )
        segments(
          k - .12, item$lower, k + .12, item$lower,
          col = item$color, lwd = 2
        )
        segments(
          k - .12, item$upper, k + .12, item$upper,
          col = item$color, lwd = 2
        )
        points(
          k, item$estimate,
          pch = 21, bg = item$color,
          col = "white", lwd = 1.5, cex = 1.65
        )
        
        if (!item$covers) {
          miss_location <- if (true_p < item$lower) item$lower else item$upper
          points(
            k, miss_location,
            pch = 4, col = "#C62828",
            lwd = 2.4, cex = 1.15
          )
        }
      }
      
      legend(
        "topright",
        legend = c("Population proportion", "Interval misses proportion"),
        lty = c(2, NA), lwd = c(2, NA),
        pch = c(NA, 4),
        col = c("black", "#C62828"),
        pt.lwd = 2.2,
        bg = adjustcolor("white", .90),
        cex = .78
      )
      
      mtext(
        sprintf(
          "%s | n = %d | confidence level = %.0f%%",
          active_settings()$method,
          active_settings()$n,
          100 * active_settings()$level
        ),
        side = 3, line = .15, cex = .82
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
