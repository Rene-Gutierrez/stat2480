library(shiny)

sample_colors <- c(
  "#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00",
  "#56B4E9", "#8B5CF6", "#A6761D", "#E7298A", "#1B9E77"
)

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    .container-fluid { height: 100vh; padding: 4px 12px 0 12px; }
    h2 { margin: 2px 0 5px 0; }
    .form-group { margin-bottom: 3px; }
    .button-wrap { margin-top: 24px; }
    .status-box, .key-box {
      padding: 6px 10px; border-radius: 7px; font-size: 15px;
      min-height: 34px; margin-top: 2px;
    }
    .status-box { background: #F2F2F2; border: 1px solid #BDBDBD; }
    .key-box { background: #FFF4E6; border: 1px solid #E69F00; }
  "))),
  
  h2("App 2: Random Sampling from a Fixed Gamma Population"),
  
  fluidRow(
    column(2, numericInput("N", "Population size N", 1000, min = 2, max = 50000, step = 100)),
    column(1, numericInput("shape", "Shape", 2, min = 0.01, step = 0.25)),
    column(1, numericInput("scale", "Scale", 2, min = 0.01, step = 0.25)),
    column(2, numericInput("n", "Sample size n", 20, min = 1, step = 1)),
    column(2, div(class = "button-wrap",
                  actionButton("generate_population", "Generate Population", class = "btn-primary", style = "width:100%;"))),
    column(2, div(class = "button-wrap",
                  actionButton("take_sample", "Take Sample", style = "width:100%;"))),
    column(2, div(class = "button-wrap",
                  actionButton("clear_samples", "Clear Samples", style = "width:100%;")))
  ),
  
  fluidRow(
    column(5, div(class = "status-box", uiOutput("status"))),
    column(7, div(class = "key-box",
                  strong("Key idea: "),
                  "Changing the population's shape changes what samples look like, but not how a simple random sample is selected."
    ))
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 175px)")
)

server <- function(input, output, session) {
  population <- reactiveVal(NULL)
  population_settings <- reactiveVal(NULL)
  samples <- reactiveVal(list())
  
  observeEvent(input$generate_population, {
    validate(
      need(is.finite(input$N) && input$N >= 2 && input$N <= 50000, "N must be between 2 and 50,000."),
      need(is.finite(input$shape) && input$shape > 0, "Shape must be positive."),
      need(is.finite(input$scale) && input$scale > 0, "Scale must be positive.")
    )
    N <- as.integer(input$N)
    y <- rgamma(N, shape = input$shape, scale = input$scale)
    population(data.frame(id = seq_len(N), y = y, jitter = runif(N, -0.27, 0.27)))
    population_settings(list(N = N, shape = input$shape, scale = input$scale))
    samples(list())
    updateNumericInput(session, "n", max = N, value = min(as.integer(input$n), N))
  }, ignoreNULL = FALSE)
  
  observeEvent(input$take_sample, {
    pop <- population()
    req(pop)
    validate(need(
      is.finite(input$n) && input$n >= 1 && input$n <= nrow(pop),
      sprintf("Sample size must be between 1 and %d.", nrow(pop))
    ))
    old <- samples()
    sample_number <- length(old) + 1
    ids <- sample(pop$id, as.integer(input$n), replace = FALSE)
    old[[sample_number]] <- list(
      number = sample_number,
      ids = ids,
      values = pop$y[ids],
      color = sample_colors[(sample_number - 1) %% length(sample_colors) + 1]
    )
    samples(old)
  })
  
  observeEvent(input$clear_samples, samples(list()))
  
  output$status <- renderUI({
    pop <- population(); settings <- population_settings()
    req(pop, settings)
    tagList(
      strong("Active fixed population: "),
      sprintf("N = %d, shape = %g, scale = %g; realized mean μN = %.3f; samples shown = %d.",
              settings$N, settings$shape, settings$scale, mean(pop$y), length(samples()))
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population(); req(pop)
    drawn <- samples(); realized_mean <- mean(pop$y)
    y_limits <- range(pop$y)
    padding <- max(diff(y_limits) * 0.05, 0.2)
    y_limits <- c(max(0, y_limits[1] - padding), y_limits[2] + padding)
    
    layout(matrix(c(1, 2), 1, 2), widths = c(1.05, 1.55))
    par(mar = c(4, 5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.25)
    
    point_colors <- rep(adjustcolor("gray55", 0.45), nrow(pop))
    if (length(drawn)) for (s in drawn) point_colors[s$ids] <- adjustcolor(s$color, 0.78)
    point_cex <- if (nrow(pop) > 3000) 0.42 else if (nrow(pop) > 1200) 0.55 else 0.70
    plot(1 + pop$jitter, pop$y,
         xlim = c(0.55, 1.45), ylim = y_limits, xaxt = "n",
         xlab = "Finite population members", ylab = "Observed value",
         main = "Fixed Population", pch = 16, cex = point_cex, col = point_colors)
    axis(1, at = 1, labels = sprintf("N = %d", nrow(pop)))
    abline(h = realized_mean, lty = 2, lwd = 2.5, col = "#333333")
    mtext(sprintf("Realized mean μN = %.3f", realized_mean), side = 3, line = 0.2, adj = 0, cex = 0.9)
    
    if (length(drawn)) {
      key_ids <- tail(seq_along(drawn), 10)
      legend("topright", legend = paste0("Sample ", key_ids),
             col = vapply(drawn[key_ids], `[[`, "", "color"), pch = 16,
             pt.cex = 1.1, cex = 0.72, ncol = 2, bg = "white", title = "Most recent color wins")
    }
    
    par(mar = c(4, 2, 3, 2))
    if (!length(drawn)) {
      plot.new(); plot.window(xlim = c(0, 1), ylim = y_limits)
      box(); axis(2); abline(h = realized_mean, lty = 2, lwd = 2.5, col = "#333333")
      title(main = "Sample Boxplots", xlab = "Take a sample to begin", ylab = "")
    } else {
      values <- lapply(drawn, `[[`, "values")
      colors <- vapply(drawn, `[[`, "", "color")
      k <- length(values)
      boxplot(values, at = seq_len(k), ylim = y_limits, xaxt = "n",
              col = adjustcolor(colors, 0.45), border = colors, lwd = 2,
              outline = TRUE, ylab = "", xlab = "Sample number", main = "Sample Boxplots")
      label_step <- max(1, ceiling(k / 14)); label_at <- seq(1, k, by = label_step)
      axis(1, at = label_at, labels = label_at, cex.axis = 0.85)
      abline(h = realized_mean, lty = 2, lwd = 2.5, col = "#333333")
    }
  }, res = 110)
}

shinyApp(ui, server)
