library(shiny)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        overflow: hidden;
      }
      .container-fluid {
        padding-top: 4px;
      }
      h2 {
        margin-top: 4px;
        margin-bottom: 6px;
      }
      .inputs {
        width: 100%;
      }
      .form-group {
        margin-bottom: 4px;
      }
      .probability-box {
        margin-top: 24px;
        padding: 9px 12px;
        border: 2px solid #0072B2;
        border-radius: 8px;
        background: #EEF7FC;
        font-size: 18px;
        font-weight: bold;
      }
    "))
  ),
  
  titlePanel("Normal Distribution: Area Around the Mean"),
  
  div(
    class = "inputs",
    fluidRow(
      column(
        2,
        numericInput("mean", "Mean", value = 0, step = 0.5)
      ),
      column(
        2,
        numericInput(
          "sd",
          "Standard deviation",
          value = 1,
          min = 0.01,
          step = 0.1
        )
      ),
      column(
        3,
        numericInput(
          "k",
          "Standard deviations from the mean",
          value = 1,
          min = 0,
          step = 0.1
        )
      ),
      column(
        5,
        div(
          class = "probability-box",
          textOutput("probability", inline = TRUE)
        )
      )
    )
  ),
  
  plotOutput("normal_plot", height = "calc(100vh - 150px)")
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
        is.finite(input$k) && input$k >= 0,
        "The number of standard deviations cannot be negative."
      )
    )
    
    lower <- input$mean - input$k * input$sd
    upper <- input$mean + input$k * input$sd
    
    list(
      mean = input$mean,
      sd = input$sd,
      k = input$k,
      lower = lower,
      upper = upper,
      probability = pnorm(input$k) - pnorm(-input$k)
    )
  })
  
  output$probability <- renderText({
    p <- parameters()
    
    sprintf(
      "P(%g ≤ X ≤ %g) = %.5f  (%.2f%%)",
      p$lower,
      p$upper,
      p$probability,
      100 * p$probability
    )
  })
  
  output$normal_plot <- renderPlot({
    p <- parameters()
    
    displayed_sd <- max(4, p$k + 0.5)
    x_min <- p$mean - displayed_sd * p$sd
    x_max <- p$mean + displayed_sd * p$sd
    
    x <- seq(x_min, x_max, length.out = 2500)
    density <- dnorm(x, mean = p$mean, sd = p$sd)
    
    shaded_x <- seq(p$lower, p$upper, length.out = 1200)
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
      ylim = c(0, max(density) * 1.08),
      xaxt = "n",
      xlab = "x",
      ylab = "Density",
      main = sprintf(
        "Normal Distribution: Mean = %g, SD = %g",
        p$mean,
        p$sd
      )
    )
    
    grid(col = "gray85")
    axis(1, cex.axis = 1.25)
    
    axis(
      1,
      at = p$mean,
      labels = format(signif(p$mean, 6), trim = TRUE),
      tick = FALSE,
      line = 1.1,
      col.axis = "#222222",
      font = 2,
      cex.axis = 1.1
    )
    
    if (p$k > 0) {
      axis(
        1,
        at = c(p$lower, p$upper),
        labels = format(signif(c(p$lower, p$upper), 6), trim = TRUE),
        tick = FALSE,
        line = 1.1,
        col.axis = "#D55E00",
        font = 2,
        cex.axis = 1.1
      )
    }
    
    polygon(
      c(p$lower, shaded_x, p$upper),
      c(0, shaded_density, 0),
      col = adjustcolor("#56B4E9", alpha.f = 0.55),
      border = NA
    )
    
    lines(x, density, col = "#0072B2", lwd = 5)
    abline(v = p$mean, col = "#222222", lty = 2, lwd = 2)
    abline(v = c(p$lower, p$upper), col = "#D55E00", lty = 3, lwd = 3)
    
    legend(
      "topright",
      legend = c(
        sprintf("Shaded area: ±%g SD", p$k),
        "Mean",
        "Area boundaries"
      ),
      fill = c(adjustcolor("#56B4E9", alpha.f = 0.55), NA, NA),
      border = c(NA, NA, NA),
      lty = c(NA, 2, 3),
      lwd = c(NA, 2, 3),
      col = c(NA, "#222222", "#D55E00"),
      bg = "white",
      cex = 1.1
    )
  }, res = 110)
}

shinyApp(ui, server)
