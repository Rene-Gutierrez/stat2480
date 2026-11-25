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
    h2 { margin: 2px 0 7px; font-size: 23px; }
    .controls {
      display: flex; align-items: end; gap: 7px; flex-wrap: nowrap;
      padding: 7px 9px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10); overflow-x: auto;
    }
    .controls .form-group { margin-bottom: 0; }
    .controls label { font-size: 11px; white-space: nowrap; }
    .controls .form-control { width: 96px; height: 31px; padding: 4px 7px; }
    .controls .btn {
      min-width: 102px; padding: 6px 7px; font-size: 12px;
      font-weight: 600; white-space: nowrap;
    }
    .info-row { display: flex; gap: 12px; margin-top: 7px; }
    .info-box {
      flex: 1; min-height: 34px; padding: 6px 10px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 3px; }
    @media (max-width: 1050px) {
      h2 { font-size: 19px; }
      .controls { gap: 4px; }
      .controls .form-control { width: 82px; }
      .controls .btn { min-width: 90px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("t Confidence Intervals with Population Outliers"),
  
  div(class = "controls",
      numericInput("mu", "Baseline mean", value = 50, step = 1),
      numericInput("sigma", "Baseline SD", value = 10,
                   min = 0.01, step = 1),
      numericInput("outlier_count", "Number of outliers", value = 50,
                   min = 0, max = 1000, step = 1),
      numericInput("outlier_distance", "Distance in SDs", value = 6,
                   min = 2, max = 50, step = 0.5),
      numericInput("n", "Sample size n", value = 30, min = 2,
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
          "Outliers can strongly change both the sample mean and sample SD, altering the center and width of a t interval."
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
    mu <- suppressWarnings(as.numeric(input$mu))
    sigma <- suppressWarnings(as.numeric(input$sigma))
    outlier_count <- suppressWarnings(as.integer(input$outlier_count))
    outlier_distance <- suppressWarnings(as.numeric(input$outlier_distance))
    
    if (!is.finite(mu) || !is.finite(sigma) || sigma <= 0 ||
        is.na(outlier_count) || outlier_count < 0 || outlier_count > 1000 ||
        !is.finite(outlier_distance) || outlier_distance < 2) {
      showNotification(
        paste0(
          "Enter a finite mean, a positive SD, 0–1,000 outliers, ",
          "and an outlier distance of at least 2 SDs."
        ),
        type = "error"
      )
      return()
    }
    
    # First create a Normal baseline population with exactly the requested
    # mean and SD. Then replace selected observations with tail outliers.
    z <- rnorm(population_size)
    values <- mu + sigma * (z - mean(z)) / sd(z)
    is_outlier <- rep(FALSE, population_size)
    
    if (outlier_count > 0) {
      outlier_ids <- sample(seq_len(population_size), outlier_count)
      is_outlier[outlier_ids] <- TRUE
      
      # Split the outliers as evenly as possible between the two tails.
      signs <- rep(c(-1, 1), length.out = outlier_count)
      if (outlier_count %% 2 == 1 && sample(c(FALSE, TRUE), 1)) {
        signs <- -signs
      }
      signs <- sample(signs)
      values[outlier_ids] <- mu + signs * outlier_distance * sigma
    }
    
    pop <- data.frame(
      id = seq_len(population_size),
      value = values,
      x = 1 + runif(population_size, -0.34, 0.34),
      is_outlier = is_outlier
    )
    attr(pop, "baseline_mean") <- mu
    attr(pop, "baseline_sd") <- sigma
    attr(pop, "outlier_count") <- outlier_count
    attr(pop, "outlier_distance") <- outlier_distance
    attr(pop, "population_mean") <- mean(values)
    attr(pop, "population_sd") <- sd(values)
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
    if (is.na(n) || n < 2 || n > nrow(pop)) {
      showNotification(
        paste0("Sample size must be between 2 and ", nrow(pop), "."),
        type = "error"
      )
      return()
    }
    
    ids <- sample(pop$id, size = n, replace = FALSE)
    y <- pop$value[ids]
    ybar <- mean(y)
    sample_sd <- sd(y)
    standard_error <- sample_sd / sqrt(n)
    critical_value <- qt(1 - (1 - level) / 2, df = n - 1)
    lower <- ybar - critical_value * standard_error
    upper <- ybar + critical_value * standard_error
    true_mean <- attr(pop, "population_mean")
    
    history <- intervals()
    k <- length(history) + 1L
    history[[k]] <- list(
      ids = ids,
      mean = ybar,
      sample_sd = sample_sd,
      standard_error = standard_error,
      critical_value = critical_value,
      lower = lower,
      upper = upper,
      outliers_in_sample = sum(pop$is_outlier[ids]),
      covers = lower <= true_mean && true_mean <= upper,
      color = sample_color(k)
    )
    intervals(history)
    active_settings(list(n = n, level = level))
  })
  
  observeEvent(input$clear, clear_intervals())
  
  observeEvent(list(input$n, input$confidence), {
    if (length(intervals()) > 0) {
      clear_intervals()
      showNotification(
        "Old intervals were cleared because the sample size or confidence level changed.",
        type = "message"
      )
    }
  }, ignoreInit = TRUE)
  
  output$status <- renderUI({
    pop <- population()
    history <- intervals()
    
    if (is.null(pop)) {
      return(tags$span(
        "Choose the settings, then click ", strong("Generate Population"), "."
      ))
    }
    
    outlier_count <- attr(pop, "outlier_count")
    outlier_distance <- attr(pop, "outlier_distance")
    if (!length(history)) {
      return(tags$span(
        strong("Fixed population: "),
        sprintf(
          paste0(
            "N = %s | realized mean = %.2f | realized SD = %.2f | ",
            "%d outliers at %.1f SDs | no intervals yet"
          ),
          format(nrow(pop), big.mark = ","),
          attr(pop, "population_mean"), attr(pop, "population_sd"),
          outlier_count, outlier_distance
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
          "%d of %d intervals (%.1f%%) contain the population mean | ",
          "target = %.0f%% | newest sample: SD = %.2f, outliers = %d"
        ),
        covered, total, 100 * covered / total,
        100 * active_settings()$level, newest$sample_sd,
        newest$outliers_in_sample
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- intervals()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mfrow = c(1, 2), mar = c(3.8, 4.7, 3.3, 1.2))
    
    if (is.null(pop)) {
      plot.new()
      title("Fixed Population with Outliers")
      text(.5, .55, "No population yet", cex = 1.3, font = 2)
      text(.5, .45, "Click Generate Population", cex = 1.0)
      plot.new()
      title("Repeated t Confidence Intervals")
      text(.5, .5, "Confidence intervals will appear here", cex = 1.1)
      return()
    }
    
    true_mean <- attr(pop, "population_mean")
    y_values <- pop$value
    if (length(history)) {
      y_values <- c(
        y_values,
        vapply(history, `[[`, numeric(1), "lower"),
        vapply(history, `[[`, numeric(1), "upper")
      )
    }
    y_limits <- range(y_values, finite = TRUE)
    padding <- max(diff(y_limits) * .05, .5)
    y_limits <- y_limits + c(-padding, padding)
    
    # LEFT: ordinary population points are gray; outliers are red.
    ordinary <- !pop$is_outlier
    plot(pop$x[ordinary], pop$value[ordinary],
         xlim = c(.60, 1.40), ylim = y_limits,
         pch = 16, col = adjustcolor("gray35", alpha.f = .20), cex = .70,
         xaxt = "n", xlab = "Population observations",
         ylab = "Observation value", main = "Fixed Population with Outliers")
    if (any(pop$is_outlier)) {
      points(
        pop$x[pop$is_outlier], pop$value[pop$is_outlier],
        pch = 17, col = adjustcolor("#C62828", alpha.f = .72), cex = .95
      )
    }
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 2, col = "black")
    text(.62, true_mean, sprintf(" population mean = %.2f", true_mean),
         pos = 4, cex = .85)
    
    if (length(history)) {
      newest <- history[[length(history)]]
      points(pop$x[newest$ids], pop$value[newest$ids],
             pch = 16, col = adjustcolor(newest$color, alpha.f = .85),
             cex = 1.05)
      
      sampled_outliers <- newest$ids[pop$is_outlier[newest$ids]]
      if (length(sampled_outliers)) {
        points(
          pop$x[sampled_outliers], pop$value[sampled_outliers],
          pch = 1, col = "#C62828", lwd = 2.2, cex = 1.55
        )
      }
      
      legend(
        "topright",
        legend = c(
          "Population outlier",
          paste("Sample", length(history)),
          sprintf("sampled outliers = %d", newest$outliers_in_sample),
          sprintf("sample SD = %.2f", newest$sample_sd)
        ),
        col = c("#C62828", newest$color, NA, NA),
        pch = c(17, 16, NA, NA),
        pt.cex = 1.1, bg = adjustcolor("white", .90), cex = .76
      )
    } else if (any(pop$is_outlier)) {
      legend(
        "topright", legend = "Population outlier",
        col = "#C62828", pch = 17,
        bg = adjustcolor("white", .90), cex = .82
      )
    }
    
    # RIGHT: one t confidence interval for every sample.
    total <- length(history)
    x_max <- max(10, total + 1)
    plot(NA, xlim = c(.5, x_max + .5), ylim = y_limits,
         xlab = "Sample number", ylab = "Mean and confidence interval",
         main = "Repeated t Confidence Intervals", xaxt = "n")
    tick_locations <- pretty(c(1, x_max))
    tick_locations <- tick_locations[
      tick_locations >= 1 & tick_locations <= x_max
    ]
    axis(1, at = tick_locations, labels = tick_locations)
    box(col = "gray55")
    abline(h = true_mean, lty = 2, lwd = 2, col = "black")
    text(.65, true_mean, sprintf(" population mean = %.2f", true_mean),
         pos = 4, cex = .85)
    
    if (!length(history)) {
      text(x_max / 2, true_mean + .08 * diff(y_limits),
           "Click Take Sample", cex = 1.25, font = 2)
      text(x_max / 2, true_mean - .02 * diff(y_limits),
           "Samples may or may not contain outliers", cex = 1.0)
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
        
        if (item$outliers_in_sample > 0) {
          points(k, item$mean, pch = 1, col = "#C62828",
                 lwd = 2.2, cex = 2.05)
        }
        if (!item$covers) {
          points(k, item$upper, pch = 4, col = "#C62828",
                 lwd = 2.4, cex = 1.15)
        }
      }
      
      legend(
        "topright",
        legend = c(
          "Population mean", "Sample contains outlier", "Interval misses mean"
        ),
        lty = c(2, NA, NA), lwd = c(2, NA, NA),
        pch = c(NA, 1, 4),
        col = c("black", "#C62828", "#C62828"),
        pt.lwd = c(NA, 2.2, 2.2),
        bg = adjustcolor("white", .90), cex = .72
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
