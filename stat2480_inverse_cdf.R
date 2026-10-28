library(shiny)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      html, body {
        height: 100%;
        overflow: hidden;
      }
      .container-fluid {
        height: 100vh;
        padding-top: 4px;
      }
      h2 {
        margin: 2px 0 6px 0;
      }
      .form-group {
        margin-bottom: 3px;
      }
      .result-box {
        margin-top: 24px;
        padding: 8px 12px;
        border: 2px solid #0072B2;
        border-radius: 7px;
        background: rgba(86, 180, 233, 0.18);
        color: #005A8D;
        font-size: 18px;
        font-weight: bold;
      }
    "))
  ),
  
  h2("Normal Distribution: Inverse CDF"),
  
  fluidRow(
    column(2, numericInput("mean", "Mean", value = 0, step = 0.5)),
    column(
      2,
      numericInput(
        "sd", "Standard deviation", value = 1, min = 0.01, step = 0.1
      )
    ),
    column(
      3,
      numericInput(
        "percentile",
        "Percentile (0–100)",
        value = 95,
        min = 0.01,
        max = 99.99,
        step = 0.1
      )
    ),
    column(5, div(class = "result-box", textOutput("result", inline = TRUE)))
  ),
  
  plotOutput("normal_plot", height = "calc(100vh - 145px)")
)

server <- function(input, output, session) {
  
  parameters <- reactive({
    validate(
      need(is.finite(input$mean), "Enter a finite mean."),
      need(
        is.finite(input$sd) && input$sd > 0,
        "The standard deviation must be greater than zero."
      ),
      need(
        is.finite(input$percentile) &&
          input$percentile > 0 && input$percentile < 100,
        "The percentile must be greater than 0 and less than 100."
      )
    )
    
    probability <- input$percentile / 100
    
    list(
      mean = input$mean,
      sd = input$sd,
      percentile = input$percentile,
      probability = probability,
      quantile = qnorm(probability, mean = input$mean, sd = input$sd)
    )
  })
  
  output$result <- renderText({
    p <- parameters()
    sprintf(
      "Percentile %g%%: x = %.5f  |  P(X ≤ %.5f) = %.5f",
      p$percentile, p$quantile, p$quantile, p$probability
    )
  })
  
  output$normal_plot <- renderPlot({
    p <- parameters()
    
    padding <- 0.35 * p$sd
    x_min <- min(p$mean - 4 * p$sd, p$quantile - padding)
    x_max <- max(p$mean + 4 * p$sd, p$quantile + padding)
    
    x <- seq(x_min, x_max, length.out = 3000)
    density <- dnorm(x, mean = p$mean, sd = p$sd)
    shaded_x <- seq(x_min, p$quantile, length.out = 1800)
    shaded_density <- dnorm(shaded_x, mean = p$mean, sd = p$sd)
    
    par(
      mar = c(5, 5, 3, 2),
      cex.axis = 1.25,
      cex.lab = 1.35,
      cex.main = 1.4
    )
    
    plot(
      x,
      density,
      type = "n",
      xlim = c(x_min, x_max),
      ylim = c(0, max(density) * 1.10),
      xaxt = "n",
      xlab = "x",
      ylab = "Density",
      main = sprintf("Normal Distribution: Mean = %g, SD = %g", p$mean, p$sd)
    )
    
    grid(col = "gray85")
    
    polygon(
      c(x_min, shaded_x, p$quantile),
      c(0, shaded_density, 0),
      col = adjustcolor("#56B4E9", alpha.f = 0.50),
      border = NA
    )
    
    lines(x, density, col = "#222222", lwd = 5)
    abline(v = p$mean, col = "#222222", lty = 2, lwd = 2.5)
    abline(v = p$quantile, col = "#0072B2", lty = 3, lwd = 3)
    
    special_ticks <- sort(unique(c(p$mean, p$quantile)))
    axis(1, at = pretty(c(x_min, x_max)), labels = FALSE, col.ticks = "gray60")
    axis(
      1,
      at = special_ticks,
      labels = format(signif(special_ticks, 6), trim = TRUE),
      font = 2,
      cex.axis = 1.2
    )
    
    legend(
      "topright",
      legend = c(
        sprintf("Cumulative area: %g%%", p$percentile),
        "Percentile value",
        "Mean"
      ),
      fill = c(adjustcolor("#56B4E9", alpha.f = 0.50), NA, NA),
      border = c("#0072B2", NA, NA),
      lty = c(NA, 3, 2),
      lwd = c(NA, 3, 2.5),
      col = c(NA, "#0072B2", "#222222"),
      bg = "white",
      cex = 1.1
    )
  }, res = 110)
}

shinyApp(ui, server)
