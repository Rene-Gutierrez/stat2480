library(shiny)

BLUE <- "#0072B2"
ORANGE <- "#E69F00"

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    .container-fluid { height: 100vh; padding: 4px 12px 0 12px; }
    h2 { margin: 2px 0 5px 0; }
    .form-group { margin-bottom: 3px; }
    .summary-box, .key-box { padding: 7px 11px; border-radius: 7px; font-size: 16px; min-height: 38px; margin-top: 2px; }
    .summary-box { background: #F2F2F2; border: 1px solid #BDBDBD; }
    .key-box { background: #FFF4E6; border: 1px solid #E69F00; }
    .blue-text { color: #0072B2; font-weight: bold; }
    .orange-text { color: #B56E00; font-weight: bold; }
  "))),
  
  h2("App 5: The Distribution of the Sample Mean"),
  
  fluidRow(
    column(2, selectInput("family", "Distribution", c("Normal", "Gamma"))),
    column(2, conditionalPanel("input.family == 'Normal'", numericInput("mu", "Mean", 100, step = 1))),
    column(2, conditionalPanel("input.family == 'Normal'", numericInput("sigma", "SD", 15, min = 0.01, step = 1))),
    column(2, conditionalPanel("input.family == 'Gamma'", numericInput("shape", "Shape", 2, min = 0.01, step = 0.25))),
    column(2, conditionalPanel("input.family == 'Gamma'", numericInput("scale", "Scale", 2, min = 0.01, step = 0.25))),
    column(2, numericInput("n", "Sample size n", 5, min = 1, max = 500, step = 1))
  ),
  
  fluidRow(
    column(5, div(class = "summary-box", uiOutput("spread_summary"))),
    column(7, div(class = "key-box", strong("Key idea: "),
                  "Averaging keeps the center but changes the spread and often the shape of the distribution."))
  ),
  
  plotOutput("density_plot", height = "calc(100vh - 175px)")
)

server <- function(input, output, session) {
  model <- reactive({
    validate(need(is.finite(input$n) && input$n >= 1, "Sample size must be positive."))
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
        range = range(qnorm(c(0.001, 0.999), mu, sigma),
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
        range = c(
          min(qgamma(0.0005, shape = shape, scale = scale),
              qgamma(0.0005, shape = n * shape, scale = scale / n)),
          max(qgamma(0.999, shape = shape, scale = scale),
              qgamma(0.999, shape = n * shape, scale = scale / n))
        )
      )
    }
  })
  
  output$spread_summary <- renderUI({
    m <- model()
    tagList(
      span(class = "blue-text", sprintf("SD(Y) = %.4f", m$sigma)),
      span("  |  "),
      span(class = "orange-text", sprintf("SD(sample mean) = %.4f", m$sigma / sqrt(m$n))),
      span(sprintf("  |  Common expected value = %.4f", m$mu))
    )
  })
  
  output$density_plot <- renderPlot({
    m <- model()
    x <- seq(m$range[1], m$range[2], length.out = 3000)
    density_y <- m$density_y(x)
    density_mean <- m$density_mean(x)
    y_max <- max(density_y, density_mean, na.rm = TRUE) * 1.12
    
    par(mar = c(5, 5, 3, 2), cex.axis = 1.2, cex.lab = 1.35, cex.main = 1.4)
    plot(x, density_y, type = "n", ylim = c(0, y_max),
         xlab = "Value", ylab = "Density",
         main = sprintf("Exact Distributions for Y and the Sample Mean (n = %d)", m$n))
    grid(col = "gray86")
    polygon(c(x, rev(x)), c(density_y, rep(0, length(x))),
            col = adjustcolor(BLUE, 0.20), border = NA)
    polygon(c(x, rev(x)), c(density_mean, rep(0, length(x))),
            col = adjustcolor(ORANGE, 0.24), border = NA)
    lines(x, density_y, col = BLUE, lwd = 5)
    lines(x, density_mean, col = ORANGE, lwd = 4)
    abline(v = m$mu, lty = 2, lwd = 2.5, col = "#333333")
    text(m$mu, y_max * 0.96, "E(Y) = E(sample mean)", pos = 4, cex = 0.95)
    legend("topright",
           legend = c("Individual observation Y", "Sample mean", "Common expected value"),
           col = c(BLUE, ORANGE, "#333333"), lty = c(1, 1, 2), lwd = c(5, 4, 2.5),
           bg = "white", cex = 1.05)
  }, res = 110)
}

shinyApp(ui, server)
