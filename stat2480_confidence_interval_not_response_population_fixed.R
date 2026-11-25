library(shiny)

population_size <- 6000L

sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

group_colors <- c("Response" = "#009E73", "No Response" = "#D55E00")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 7px 14px; }
    h2 { margin: 1px 0 6px; font-size: 23px; }
    .controls {
      display: flex; align-items: end; gap: 7px; flex-wrap: wrap;
      padding: 7px 10px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10);
    }
    .controls .form-group { margin-bottom: 0; }
    .controls .form-control { width: 112px; }
    .controls .btn { min-width: 116px; font-weight: 600; }
    .info-row { display: flex; gap: 10px; margin-top: 6px; }
    .info-box {
      flex: 1; min-height: 32px; padding: 5px 9px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 2px; }
    @media (max-width: 1100px) {
      h2 { font-size: 19px; }
      .controls { gap: 4px; }
      .controls .form-control { width: 88px; }
      .controls .btn { min-width: 98px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("Confidence Intervals and Nonresponse Bias"),
  
  div(class = "controls",
      numericInput("response_mean", "Response mean", value = 50, step = 1),
      numericInput("nonresponse_mean", "No-response mean", value = 65, step = 1),
      numericInput("response_rate", "Response rate (%)", value = 60,
                   min = 1, max = 99, step = 1),
      numericInput("sigma", "Known within SD", value = 10,
                   min = 0.01, step = 1),
      numericInput("n", "Initial sample n", value = 30, min = 1,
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
          "The sample comes from the entire population, but the interval uses only respondents. Different respondent and nonrespondent means can create nonresponse bias."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 148px)")
)

server <- function(input, output, session) {
  population <- reactiveVal(NULL)
  samples <- reactiveVal(list())
  active_settings <- reactiveVal(NULL)
  
  clear_samples <- function() {
    samples(list())
    active_settings(NULL)
  }
  
  observeEvent(input$generate, {
    response_mean <- suppressWarnings(as.numeric(input$response_mean))
    nonresponse_mean <- suppressWarnings(as.numeric(input$nonresponse_mean))
    response_rate <- suppressWarnings(as.numeric(input$response_rate)) / 100
    sigma <- suppressWarnings(as.numeric(input$sigma))
    
    if (!is.finite(response_mean) || !is.finite(nonresponse_mean) ||
        !is.finite(response_rate) || response_rate <= 0 || response_rate >= 1 ||
        !is.finite(sigma) || sigma <= 0) {
      showNotification(
        "Enter finite means, a response rate between 1% and 99%, and a positive SD.",
        type = "error"
      )
      return()
    }
    
    n_response_population <- round(population_size * response_rate)
    n_response_population <- min(
      max(1L, n_response_population), population_size - 1L
    )
    group_sizes <- c(n_response_population,
                     population_size - n_response_population)
    group_names <- c("Response", "No Response")
    group_means <- c(response_mean, nonresponse_mean)
    
    pieces <- lapply(seq_len(2), function(j) {
      z <- rnorm(group_sizes[j])
      values <- group_means[j] + sigma * (z - mean(z)) / sd(z)
      data.frame(
        group = group_names[j],
        value = values,
        x = j + runif(group_sizes[j], -0.34, 0.34),
        stringsAsFactors = FALSE
      )
    })
    pop <- do.call(rbind, pieces)
    pop$id <- seq_len(nrow(pop))
    pop <- pop[, c("id", "group", "value", "x")]
    
    attr(pop, "group_means") <- setNames(group_means, group_names)
    attr(pop, "within_sd") <- sigma
    attr(pop, "population_mean") <- mean(pop$value)
    attr(pop, "population_sd") <- sd(pop$value)
    attr(pop, "response_rate") <- n_response_population / population_size
    population(pop)
    clear_samples()
    
    current_n <- suppressWarnings(as.integer(input$n))
    if (is.na(current_n)) current_n <- 30L
    updateNumericInput(
      session, "n", value = min(max(1L, current_n), population_size),
      max = population_size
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
    if (is.na(n) || n < 1 || n > nrow(pop)) {
      showNotification(
        paste0("Sample size must be between 1 and ",
               format(nrow(pop), big.mark = ","), "."),
        type = "error"
      )
      return()
    }
    
    ids <- sample(pop$id, size = n, replace = FALSE)
    response_ids <- ids[pop$group[ids] == "Response"]
    nonresponse_ids <- ids[pop$group[ids] == "No Response"]
    n_respondents <- length(response_ids)
    true_mean <- attr(pop, "population_mean")
    
    if (n_respondents > 0) {
      response_sample_mean <- mean(pop$value[response_ids])
      known_population_sd <- attr(pop, "population_sd")
      standard_error <- known_population_sd / sqrt(n_respondents)
      critical_value <- qnorm(1 - (1 - level) / 2)
      lower <- response_sample_mean - critical_value * standard_error
      upper <- response_sample_mean + critical_value * standard_error
      covers <- lower <= true_mean && true_mean <= upper
    } else {
      response_sample_mean <- lower <- upper <- NA_real_
      covers <- FALSE
    }
    
    history <- samples()
    k <- length(history) + 1L
    history[[k]] <- list(
      ids = ids,
      response_ids = response_ids,
      nonresponse_ids = nonresponse_ids,
      n_respondents = n_respondents,
      mean = response_sample_mean,
      lower = lower,
      upper = upper,
      covers = covers,
      color = sample_color(k)
    )
    samples(history)
    active_settings(list(n = n, level = level))
    
    if (n_respondents == 0) {
      showNotification(
        "This sample contained no respondents, so no interval could be constructed.",
        type = "warning"
      )
    }
  })
  
  observeEvent(input$clear, clear_samples())
  
  observeEvent(list(input$n, input$confidence), {
    if (length(samples()) > 0) {
      clear_samples()
      showNotification(
        "Old samples were cleared because the sample size or confidence level changed.",
        type = "message"
      )
    }
  }, ignoreInit = TRUE)
  
  output$status <- renderUI({
    pop <- population()
    history <- samples()
    
    if (is.null(pop)) {
      return(tags$span("Choose the settings, then click ",
                       strong("Generate Population"), "."))
    }
    
    if (!length(history)) {
      return(tags$span(
        strong("Fixed population: "),
        sprintf(
          "N = %s | overall mean = %.2f | known overall SD = %.2f | response rate = %.1f%%",
          format(nrow(pop), big.mark = ","),
          attr(pop, "population_mean"), attr(pop, "population_sd"),
          100 * attr(pop, "response_rate")
        )
      ))
    }
    
    constructed <- sum(vapply(history, function(item) is.finite(item$lower), logical(1)))
    covered <- sum(vapply(history, function(item) {
      is.finite(item$lower) && item$covers
    }, logical(1)))
    unusable <- length(history) - constructed
    newest <- history[[length(history)]]
    
    coverage_text <- if (constructed > 0) {
      sprintf("%d of %d constructed intervals (%.1f%%)",
              covered, constructed, 100 * covered / constructed)
    } else {
      "no intervals constructed"
    }
    
    tags$span(
      strong("Coverage: "),
      sprintf(
        "%s contain the overall mean | target = %.0f%% | latest sample: %d of %d responded | unusable samples = %d",
        coverage_text, 100 * active_settings()$level,
        newest$n_respondents, active_settings()$n, unusable
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- samples()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:2, nrow = 1), widths = c(52, 48))
    par(mar = c(3.8, 4.7, 3.3, 1.2))
    
    if (is.null(pop)) {
      plot.new()
      title("Fixed Population by Response Status")
      text(.5, .55, "No population yet", cex = 1.3, font = 2)
      text(.5, .45, "Click Generate Population", cex = 1.0)
      plot.new()
      title("Respondent-Only Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.05)
      return()
    }
    
    true_mean <- attr(pop, "population_mean")
    group_means <- attr(pop, "group_means")
    y_values <- pop$value
    if (length(history)) {
      finite_lower <- vapply(history, `[[`, numeric(1), "lower")
      finite_upper <- vapply(history, `[[`, numeric(1), "upper")
      y_values <- c(y_values, finite_lower[is.finite(finite_lower)],
                    finite_upper[is.finite(finite_upper)])
    }
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .05, .5)
    y_limits <- y_limits + c(-padding, padding)
    
    # LEFT: both response groups; the newest sample is highlighted in both.
    plot(NA, xlim = c(.50, 2.50), ylim = y_limits,
         xaxt = "n", xlab = "Response status",
         ylab = "Observation value",
         main = "Fixed Population and Selected Sample")
    rect(.52, y_limits[1], 1.48, y_limits[2],
         col = adjustcolor(group_colors["Response"], alpha.f = .07), border = NA)
    rect(1.52, y_limits[1], 2.48, y_limits[2],
         col = adjustcolor(group_colors["No Response"], alpha.f = .07), border = NA)
    abline(v = 1.5, col = "gray75", lty = 3)
    points(pop$x, pop$value, pch = 16,
           col = adjustcolor("gray35", alpha.f = .18), cex = .58)
    axis(1, at = 1:2, labels = c("Response", "No Response"))
    box(col = "gray55")
    
    abline(h = true_mean, lty = 2, lwd = 3, col = "black")
    text(.53, true_mean, sprintf(" overall population mean = %.2f", true_mean),
         pos = 4, cex = .82, font = 2)
    
    for (j in seq_len(2)) {
      group_name <- c("Response", "No Response")[j]
      segments(j - .34, group_means[group_name], j + .34,
               group_means[group_name], col = group_colors[group_name], lwd = 4)
      text(j, group_means[group_name],
           sprintf("mean = %.1f", group_means[group_name]),
           pos = 3, col = group_colors[group_name], cex = .76, font = 2)
    }
    
    if (length(history)) {
      newest <- history[[length(history)]]
      if (length(newest$response_ids)) {
        points(pop$x[newest$response_ids], pop$value[newest$response_ids],
               pch = 16, col = adjustcolor(newest$color, alpha.f = .90), cex = .98)
      }
      if (length(newest$nonresponse_ids)) {
        points(pop$x[newest$nonresponse_ids], pop$value[newest$nonresponse_ids],
               pch = 1, col = newest$color, lwd = 1.7, cex = 1.05)
      }
      legend(
        "topright",
        legend = c(
          sprintf("Respondents used: %d", length(newest$response_ids)),
          sprintf("Nonrespondents excluded: %d", length(newest$nonresponse_ids))
        ),
        col = newest$color, pch = c(16, 1), pt.lwd = c(1, 1.7),
        bg = adjustcolor("white", .90), cex = .76
      )
    }
    
    # RIGHT: intervals use only respondent observations.
    total <- length(history)
    x_max <- max(10, total + 1)
    plot(NA, xlim = c(.5, x_max + .5), ylim = y_limits,
         xlab = "Sample number", ylab = "Respondent mean and confidence interval",
         main = "Intervals Using Respondents Only", xaxt = "n")
    tick_locations <- pretty(c(1, x_max))
    tick_locations <- tick_locations[tick_locations >= 1 & tick_locations <= x_max]
    axis(1, at = tick_locations, labels = tick_locations)
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 3, col = "black")
    text(.65, true_mean, sprintf(" overall mean = %.2f", true_mean),
         pos = 4, cex = .82, font = 2)
    
    if (!length(history)) {
      text(x_max / 2, true_mean + .08 * diff(y_limits),
           "Click Take Sample", cex = 1.25, font = 2)
      text(x_max / 2, true_mean - .02 * diff(y_limits),
           "Only respondents contribute to each interval", cex = 1.0)
    } else {
      for (k in seq_along(history)) {
        item <- history[[k]]
        if (is.finite(item$lower)) {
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
          if (length(history) <= 25) {
            text(k, item$lower, labels = paste0("r=", item$n_respondents),
                 pos = 1, cex = .58, col = item$color)
          }
        } else {
          marker_y <- y_limits[2] - .06 * diff(y_limits)
          points(k, marker_y, pch = 4, col = "#C62828", lwd = 2.4, cex = 1.2)
          if (length(history) <= 25) {
            text(k, marker_y, "no respondents", pos = 1,
                 cex = .58, col = "#C62828")
          }
        }
      }
      
      legend(
        "topright",
        legend = c("Overall population mean", "Interval misses mean",
                   "No interval: zero respondents"),
        lty = c(2, NA, NA), lwd = c(3, NA, NA),
        pch = c(NA, 4, 4),
        col = c("black", "#C62828", "#C62828"), pt.lwd = 2.2,
        bg = adjustcolor("white", .90), cex = .72
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
