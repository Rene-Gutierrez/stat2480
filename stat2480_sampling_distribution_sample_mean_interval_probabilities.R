library(shiny)

BLUE <- "#0072B2"
ORANGE <- "#E69F00"

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    .container-fluid { height: 100vh; padding: 4px 12px 0 12px; }
    h2 { margin: 2px 0 5px 0; }
    .form-group { margin-bottom: 3px; }
    .prob-box, .key-box { padding: 6px 10px; border-radius: 7px; font-size: 16px; min-height: 36px; margin-top: 2px; }
    .prob-y { background: rgba(0,114,178,.10); border: 2px solid #0072B2; color: #005A8D; font-weight: bold; }
    .prob-mean { background: rgba(230,159,0,.12); border: 2px solid #E69F00; color: #9A6200; font-weight: bold; }
    .key-box { background: #FFF4E6; border: 1px solid #E69F00; }
  "))),
  
  h2("App 6: Interval Probabilities for Observations and Sample Means"),
  
  fluidRow(
    column(2, selectInput("family", "Distribution", c("Normal", "Gamma"))),
    column(2, conditionalPanel("input.family == 'Normal'", numericInput("mu", "Mean", 100, step = 1))),
    column(2, conditionalPanel("input.family == 'Normal'", numericInput("sigma", "SD", 15, min = 0.01, step = 1))),
    column(2, conditionalPanel("input.family == 'Gamma'", numericInput("shape", "Shape", 2, min = 0.01, step = 0.25))),
    column(2, conditionalPanel("input.family == 'Gamma'", numericInput("scale", "Scale", 2, min = 0.01, step = 0.25))),
    column(2, numericInput("n", "Sample size n", 5, min = 1, max = 500, step = 1))
  ),
  
  fluidRow(
    column(2, numericInput("a", "Lower bound a", 92.5, step = 0.5)),
    column(2, numericInput("b", "Upper bound b", 107.5, step = 0.5)),
    column(4, div(class = "prob-box prob-y", textOutput("probability_y", inline = TRUE))),
    column(4, div(class = "prob-box prob-mean", textOutput("probability_mean", inline = TRUE)))
  ),
  
  div(class = "key-box", strong("Key idea: "),
      "As the sampling distribution concentrates around the mean, an interval near the mean is increasingly likely to contain the sample mean."),
  
  plotOutput("density_plot", height = "calc(100vh - 220px)")
)

server <- function(input, output, session) {
  model <- reactive({
    validate(
      need(is.finite(input$n) && input$n >= 1, "Sample size must be positive."),
      need(is.finite(input$a) && is.finite(input$b) && input$a < input$b,
           "The lower bound must be less than the upper bound.")
    )
    n <- as.integer(input$n)
    
    if (input$family == "Normal") {
      validate(
        need(is.finite(input$mu), "Enter a finite mean."),
        need(is.finite(input$sigma) && input$sigma > 0, "SD must be positive.")
      )
      mu <- input$mu; sigma <- input$sigma
      list(
        family = "Normal", mu = mu, sigma = sigma, n = n,
        density_y = function(x) dnorm(x, mu, sigma),
        density_mean = function(x) dnorm(x, mu, sigma / sqrt(n)),
        cdf_y = function(x) pnorm(x, mu, sigma),
        cdf_mean = function(x) pnorm(x, mu, sigma / sqrt(n)),
        base_range = range(qnorm(c(0.001, 0.999), mu, sigma),
                           qnorm(c(0.001, 0.999), mu, sigma / sqrt(n)))
      )
    } else {
      validate(
        need(is.finite(input$shape) && input$shape > 0, "Shape must be positive."),
        need(is.finite(input$scale) && input$scale > 0, "Scale must be positive.")
      )
      shape <- input$shape; scale <- input$scale
      mu <- shape * scale; sigma <- sqrt(shape) * scale
      list(
        family = "Gamma", mu = mu, sigma = sigma, n = n,
        density_y = function(x) dgamma(x, shape = shape, scale = scale),
        density_mean = function(x) dgamma(x, shape = n * shape, scale = scale / n),
        cdf_y = function(x) pgamma(x, shape = shape, scale = scale),
        cdf_mean = function(x) pgamma(x, shape = n * shape, scale = scale / n),
        base_range = c(
          min(qgamma(0.0005, shape = shape, scale = scale),
              qgamma(0.0005, shape = n * shape, scale = scale / n)),
          max(qgamma(0.999, shape = shape, scale = scale),
              qgamma(0.999, shape = n * shape, scale = scale / n))
        )
      )
    }
  })
  
  probabilities <- reactive({
    m <- model()
    list(
      y = m$cdf_y(input$b) - m$cdf_y(input$a),
      mean = m$cdf_mean(input$b) - m$cdf_mean(input$a)
    )
  })
  
  output$probability_y <- renderText({
    sprintf("P(%g ≤ Y ≤ %g) = %.4f", input$a, input$b, probabilities()$y)
  })
  output$probability_mean <- renderText({
    sprintf("P(%g ≤ sample mean ≤ %g) = %.4f", input$a, input$b, probabilities()$mean)
  })
  
  output$density_plot <- renderPlot({
    m <- model()
    base_width <- diff(m$base_range)
    x_min <- min(m$base_range[1], max(input$a, m$base_range[1] - 1.5 * base_width))
    x_max <- max(m$base_range[2], min(input$b, m$base_range[2] + 1.5 * base_width))
    x <- seq(x_min, x_max, length.out = 3200)
    density_y <- m$density_y(x); density_mean <- m$density_mean(x)
    y_max <- max(density_y, density_mean, na.rm = TRUE) * 1.12
    
    par(mar = c(5, 5, 3, 2), cex.axis = 1.2, cex.lab = 1.35, cex.main = 1.35)
    plot(x, density_y, type = "n", ylim = c(0, y_max), xlab = "Value", ylab = "Density",
         main = sprintf("Exact Interval Probabilities (n = %d)", m$n))
    grid(col = "gray86")
    
    shade_left <- max(input$a, x_min); shade_right <- min(input$b, x_max)
    if (shade_left < shade_right) {
      shade_x <- seq(shade_left, shade_right, length.out = 1400)
      polygon(c(shade_x, rev(shade_x)),
              c(m$density_y(shade_x), rep(0, length(shade_x))),
              col = adjustcolor(BLUE, 0.30), border = NA)
      polygon(c(shade_x, rev(shade_x)),
              c(m$density_mean(shade_x), rep(0, length(shade_x))),
              col = adjustcolor(ORANGE, 0.32), border = NA)
    }
    
    lines(x, density_y, col = BLUE, lwd = 5)
    lines(x, density_mean, col = ORANGE, lwd = 4)
    if (input$a >= x_min && input$a <= x_max) abline(v = input$a, lty = 3, lwd = 2, col = "#555555")
    if (input$b >= x_min && input$b <= x_max) abline(v = input$b, lty = 3, lwd = 2, col = "#555555")
    abline(v = m$mu, lty = 2, lwd = 2.5, col = "#222222")
    
    legend("topright",
           legend = c("Individual observation Y", "Sample mean", "Interval limits", "Common mean"),
           col = c(BLUE, ORANGE, "#555555", "#222222"),
           lty = c(1, 1, 3, 2), lwd = c(5, 4, 2, 2.5), bg = "white", cex = 1.02)
  }, res = 110)
}

shinyApp(ui, server)
