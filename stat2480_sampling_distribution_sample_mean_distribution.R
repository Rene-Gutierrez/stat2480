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
    .status-box, .key-box { padding: 6px 10px; border-radius: 7px; font-size: 15px; min-height: 34px; margin-top: 2px; }
    .status-box { background: #F2F2F2; border: 1px solid #BDBDBD; }
    .key-box { background: #FFF4E6; border: 1px solid #E69F00; }
  "))),
  
  h2("App 4: The Sample Mean Has a Distribution"),
  
  fluidRow(
    column(2, selectInput("family", "Distribution", c("Normal", "Gamma"))),
    column(2, conditionalPanel("input.family == 'Normal'", numericInput("mu", "Mean", 100, step = 1))),
    column(2, conditionalPanel("input.family == 'Normal'", numericInput("sigma", "SD", 15, min = 0.01, step = 1))),
    column(2, conditionalPanel("input.family == 'Gamma'", numericInput("shape", "Shape", 2, min = 0.01, step = 0.25))),
    column(2, conditionalPanel("input.family == 'Gamma'", numericInput("scale", "Scale", 2, min = 0.01, step = 0.25))),
    column(2, numericInput("n", "Sample size n", 10, min = 1, step = 1))
  ),
  
  fluidRow(
    column(2, actionButton("set_distribution", "Set Distribution", class = "btn-primary", style = "width:100%;")),
    column(2, actionButton("take_sample", "Take Sample", style = "width:100%;")),
    column(2, actionButton("clear_samples", "Clear Samples", style = "width:100%;")),
    column(6, div(class = "status-box", uiOutput("status")))
  ),
  
  div(class = "key-box", strong("Key idea: "),
      "The sample mean is random, and repeated samples reveal its sampling distribution."),
  
  plotOutput("main_plot", height = "calc(100vh - 205px)")
)

server <- function(input, output, session) {
  active_model <- reactiveVal(NULL)
  samples <- reactiveVal(list())
  
  observeEvent(input$set_distribution, {
    if (input$family == "Normal") {
      validate(
        need(is.finite(input$mu), "Enter a finite mean."),
        need(is.finite(input$sigma) && input$sigma > 0, "SD must be positive.")
      )
      mu <- input$mu; sigma <- input$sigma
      active_model(list(family = "Normal", parameters = sprintf("mean = %g, SD = %g", mu, sigma),
                        mean = mu, draw = function(n) rnorm(n, mu, sigma)))
    } else {
      validate(
        need(is.finite(input$shape) && input$shape > 0, "Shape must be positive."),
        need(is.finite(input$scale) && input$scale > 0, "Scale must be positive.")
      )
      shape <- input$shape; scale <- input$scale
      active_model(list(family = "Gamma", parameters = sprintf("shape = %g, scale = %g", shape, scale),
                        mean = shape * scale, draw = function(n) rgamma(n, shape = shape, scale = scale)))
    }
    samples(list())
  }, ignoreNULL = FALSE)
  
  observeEvent(input$n, {
    if (!is.null(active_model())) samples(list())
  }, ignoreInit = TRUE)
  
  observeEvent(input$take_sample, {
    model <- active_model(); req(model)
    validate(need(is.finite(input$n) && input$n >= 1, "Sample size must be positive."))
    old <- samples(); number <- length(old) + 1
    values <- model$draw(as.integer(input$n))
    old[[number]] <- list(
      values = values,
      mean = mean(values),
      color = sample_colors[(number - 1) %% length(sample_colors) + 1],
      point_jitter = runif(length(values), -0.20, 0.20),
      mean_jitter = runif(1, -0.16, 0.16)
    )
    samples(old)
  })
  
  observeEvent(input$clear_samples, samples(list()))
  
  output$status <- renderUI({
    model <- active_model(); req(model)
    tagList(strong("Committed model: "),
            sprintf("%s(%s); theoretical mean = %.3f; n = %d; sample means shown = %d.",
                    model$family, model$parameters, model$mean, as.integer(input$n), length(samples())))
  })
  
  output$main_plot <- renderPlot({
    model <- active_model(); req(model)
    drawn <- samples()
    if (!length(drawn)) {
      par(mar = c(5, 5, 3, 2)); plot.new(); plot.window(xlim = c(0, 1), ylim = model$mean + c(-1, 1))
      box(); abline(h = model$mean, lty = 2, lwd = 2.5, col = "#333333")
      title(main = "Samples and Their Means", xlab = "Take a sample to begin", ylab = "Observed value")
      return()
    }
    
    all_values <- unlist(lapply(drawn, `[[`, "values"))
    all_means <- vapply(drawn, `[[`, 0, "mean")
    y_limits <- range(all_values, all_means, model$mean)
    pad <- max(diff(y_limits) * 0.06, 0.2); y_limits <- y_limits + c(-pad, pad)
    k <- length(drawn)
    total_points <- length(all_values)
    point_cex <- if (total_points > 5000) 0.40 else if (total_points > 1500) 0.60 else 0.85
    
    layout(matrix(c(1, 2), 1, 2), widths = c(3.1, 1))
    par(mar = c(5, 5, 3, 1), cex.axis = 1.1, cex.lab = 1.2, cex.main = 1.25)
    plot(NULL, xlim = c(0.5, k + 0.5), ylim = y_limits, xaxt = "n",
         xlab = "Sample number", ylab = "Observed value", main = "Individual Samples")
    for (i in seq_along(drawn)) {
      s <- drawn[[i]]
      points(i + s$point_jitter, s$values, pch = 16, cex = point_cex, col = adjustcolor(s$color, 0.62))
    }
    label_step <- max(1, ceiling(k / 16)); label_at <- seq(1, k, by = label_step)
    axis(1, at = label_at, labels = label_at, cex.axis = 0.82)
    abline(h = model$mean, lty = 2, lwd = 2.5, col = "#333333")
    
    par(mar = c(5, 2, 3, 2))
    mean_x <- 1 + vapply(drawn, `[[`, 0, "mean_jitter")
    colors <- vapply(drawn, `[[`, "", "color")
    plot(mean_x, all_means, xlim = c(0.65, 1.35), ylim = y_limits, xaxt = "n",
         xlab = "All sample means", ylab = "", main = "Means", pch = 19,
         cex = 1.25, col = adjustcolor(colors, 0.78))
    axis(1, at = 1, labels = sprintf("%d means", k))
    abline(h = model$mean, lty = 2, lwd = 2.5, col = "#333333")
  }, res = 110)
}

shinyApp(ui, server)
