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
      .interval-toggle {
        padding-top: 8px;
        font-size: 16px;
        font-weight: bold;
      }
      .form-group {
        margin-bottom: 3px;
      }
      .probability-box {
        padding: 7px 12px;
        border-radius: 7px;
        font-size: 17px;
        font-weight: bold;
      }
      .interval-one {
        color: #005A8D;
        background: rgba(86, 180, 233, 0.18);
        border: 2px solid #56B4E9;
      }
      .interval-two {
        color: #9A3E00;
        background: rgba(230, 159, 0, 0.18);
        border: 2px solid #E69F00;
      }
    "))
  ),
  
  fluidRow(
    column(8, h2("Normal Distribution: One or Two Shaded Intervals")),
    column(
      4,
      div(
        class = "interval-toggle",
        checkboxInput("show_interval2", "Plot Interval 2", value = TRUE)
      )
    )
  ),
  
  fluidRow(
    column(2, numericInput("mean", "Mean", value = 0, step = 0.5)),
    column(
      2,
      numericInput(
        "sd", "Standard deviation", value = 1, min = 0.01, step = 0.1
      )
    ),
    column(2, numericInput("lower1", "Interval 1: lower", value = -1, step = 0.5)),
    column(2, numericInput("upper1", "Interval 1: upper", value = 1, step = 0.5)),
    column(
      2,
      conditionalPanel(
        "input.show_interval2",
        numericInput("lower2", "Interval 2: lower", value = 1, step = 0.5)
      )
    ),
    column(
      2,
      conditionalPanel(
        "input.show_interval2",
        numericInput("upper2", "Interval 2: upper", value = 2, step = 0.5)
      )
    )
  ),
  
  fluidRow(
    column(
      6,
      div(class = "probability-box interval-one", textOutput("probability1"))
    ),
    column(
      6,
      conditionalPanel(
        "input.show_interval2",
        div(class = "probability-box interval-two", textOutput("probability2"))
      )
    )
  ),
  
  plotOutput("normal_plot", height = "calc(100vh - 170px)")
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
        is.finite(input$lower1) && is.finite(input$upper1),
        "Enter finite limits for Interval 1."
      ),
      need(
        input$lower1 < input$upper1,
        "The lower limit of Interval 1 must be less than its upper limit."
      )
    )
    
    show_interval2 <- isTRUE(input$show_interval2)
    
    if (show_interval2) {
      validate(
        need(
          is.finite(input$lower2) && is.finite(input$upper2),
          "Enter finite limits for Interval 2."
        ),
        need(
          input$lower2 < input$upper2,
          "The lower limit of Interval 2 must be less than its upper limit."
        )
      )
    }
    
    probability <- function(lower, upper) {
      pnorm(upper, mean = input$mean, sd = input$sd) -
        pnorm(lower, mean = input$mean, sd = input$sd)
    }
    
    list(
      mean = input$mean,
      sd = input$sd,
      lower1 = input$lower1,
      upper1 = input$upper1,
      lower2 = input$lower2,
      upper2 = input$upper2,
      show_interval2 = show_interval2,
      probability1 = probability(input$lower1, input$upper1),
      probability2 = if (show_interval2) {
        probability(input$lower2, input$upper2)
      } else {
        NA_real_
      }
    )
  })
  
  output$probability1 <- renderText({
    p <- parameters()
    sprintf(
      "Interval 1: P(%g ≤ X ≤ %g) = %.5f  (%.2f%%)",
      p$lower1, p$upper1, p$probability1, 100 * p$probability1
    )
  })
  
  output$probability2 <- renderText({
    p <- parameters()
    req(p$show_interval2)
    sprintf(
      "Interval 2: P(%g ≤ X ≤ %g) = %.5f  (%.2f%%)",
      p$lower2, p$upper2, p$probability2, 100 * p$probability2
    )
  })
  
  output$normal_plot <- renderPlot({
    p <- parameters()
    
    padding <- 0.35 * p$sd
    x_min <- min(p$mean - 4 * p$sd, p$lower1 - padding)
    x_max <- max(p$mean + 4 * p$sd, p$upper1 + padding)
    
    if (p$show_interval2) {
      x_min <- min(x_min, p$lower2 - padding)
      x_max <- max(x_max, p$upper2 + padding)
    }
    x <- seq(x_min, x_max, length.out = 3000)
    density <- dnorm(x, mean = p$mean, sd = p$sd)
    
    shade_interval <- function(lower, upper, color) {
      shaded_x <- seq(lower, upper, length.out = 1200)
      polygon(
        c(lower, shaded_x, upper),
        c(0, dnorm(shaded_x, mean = p$mean, sd = p$sd), 0),
        col = adjustcolor(color, alpha.f = 0.25),
        border = NA
      )
    }
    
    par(
      mar = c(5, 5, 3, 2),
      cex.axis = 1.2,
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
    shade_interval(p$lower1, p$upper1, "#56B4E9")
    if (p$show_interval2) {
      shade_interval(p$lower2, p$upper2, "#E69F00")
    }
    
    lines(x, density, col = "#222222", lwd = 5)
    abline(v = p$mean, col = "#222222", lty = 2, lwd = 2.5)
    abline(v = c(p$lower1, p$upper1), col = "#0072B2", lty = 3, lwd = 3)
    if (p$show_interval2) {
      abline(v = c(p$lower2, p$upper2), col = "#D55E00", lty = 3, lwd = 3)
    }
    
    special_ticks <- c(p$lower1, p$upper1, p$mean)
    if (p$show_interval2) {
      special_ticks <- c(special_ticks, p$lower2, p$upper2)
    }
    special_ticks <- sort(unique(special_ticks))
    axis(1, at = pretty(c(x_min, x_max)), labels = FALSE, col.ticks = "gray60")
    axis(
      1,
      at = special_ticks,
      labels = format(signif(special_ticks, 6), trim = TRUE),
      font = 2,
      cex.axis = 1.15
    )
    
    if (p$show_interval2) {
      legend(
        "topright",
        legend = c("Interval 1", "Interval 2", "Mean"),
        fill = c(
          adjustcolor("#56B4E9", alpha.f = 0.25),
          adjustcolor("#E69F00", alpha.f = 0.25),
          NA
        ),
        border = c("#0072B2", "#D55E00", NA),
        lty = c(3, 3, 2),
        lwd = c(3, 3, 2.5),
        col = c("#0072B2", "#D55E00", "#222222"),
        bg = "white",
        cex = 1.1
      )
    } else {
      legend(
        "topright",
        legend = c("Interval 1", "Mean"),
        fill = c(adjustcolor("#56B4E9", alpha.f = 0.25), NA),
        border = c("#0072B2", NA),
        lty = c(3, 2),
        lwd = c(3, 2.5),
        col = c("#0072B2", "#222222"),
        bg = "white",
        cex = 1.1
      )
    }
  }, res = 110)
}

shinyApp(ui, server)
