library(shiny)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      html, body { height: 100%; overflow: hidden; }
      body { background: #f7f9fc; }
      .container-fluid { padding: 10px 16px; }
      h2 { margin: 2px 0 8px; font-size: 24px; }
      .control-card, .info-card {
        background: white; border-radius: 10px; padding: 12px 14px;
        box-shadow: 0 1px 5px rgba(0,0,0,.10);
      }
      .info-card { margin-top: 10px; font-size: 15px; line-height: 1.55; }
      .key-idea {
        margin-top: 10px; padding: 9px; border-left: 5px solid #0072B2;
        background: #eaf3fb; border-radius: 6px;
      }
      #density_plot { margin-top: 2px; }
      .irs-bar, .irs-bar-edge, .irs-single { background: #0072B2; border-color: #0072B2; }
      @media (max-width: 900px) {
        h2 { font-size: 20px; }
        .control-card, .info-card { padding: 8px 10px; }
      }
    "))
  ),
  
  h2("Student's t Distribution and Its Matching Normal Distribution"),
  
  fluidRow(
    column(
      width = 3,
      div(
        class = "control-card",
        sliderInput(
          "df", "Degrees of freedom",
          min = 3, max = 100, value = 5, step = 1,
          ticks = FALSE, sep = ""
        )
      ),
      div(class = "info-card", uiOutput("distribution_info")),
      div(
        class = "key-idea",
        strong("Key idea: "),
        "As the degrees of freedom increase, the t distribution approaches the normal distribution."
      )
    ),
    column(
      width = 9,
      plotOutput("density_plot", height = "calc(100vh - 82px)")
    )
  )
)

server <- function(input, output, session) {
  matching_parameters <- reactive({
    degrees_freedom <- input$df
    t_variance <- degrees_freedom / (degrees_freedom - 2)
    
    list(
      df = degrees_freedom,
      mean = 0,
      variance = t_variance,
      sd = sqrt(t_variance)
    )
  })
  
  output$distribution_info <- renderUI({
    parameters <- matching_parameters()
    
    tagList(
      tags$div(strong("t distribution")),
      tags$div(sprintf("Mean = %.2f", parameters$mean)),
      tags$div(sprintf("Variance = %.4f", parameters$variance)),
      tags$hr(style = "margin: 8px 0;"),
      tags$div(strong("Matching normal distribution")),
      tags$div(sprintf("Mean = %.2f", parameters$mean)),
      tags$div(sprintf("SD = %.4f", parameters$sd)),
      tags$small("The degrees of freedom must exceed 2 so the t variance is finite.")
    )
  })
  
  output$density_plot <- renderPlot({
    parameters <- matching_parameters()
    
    # Use a range wide enough to show the heavier t tails clearly.
    t_limit <- abs(qt(.001, df = parameters$df))
    normal_limit <- 3.8 * parameters$sd
    x_limit <- max(t_limit, normal_limit)
    x <- seq(-x_limit, x_limit, length.out = 2000)
    
    t_density <- dt(x, df = parameters$df)
    normal_density <- dnorm(
      x, mean = parameters$mean, sd = parameters$sd
    )
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mar = c(4.5, 5, 3.2, 1.2))
    
    plot(
      x, t_density,
      type = "l", lwd = 5, col = "#D55E00",
      xlab = "Value", ylab = "Probability density",
      ylim = c(0, max(t_density, normal_density) * 1.10),
      main = sprintf("Comparison with %d Degrees of Freedom", parameters$df),
      cex.lab = 1.15, cex.axis = 1.05, cex.main = 1.25
    )
    lines(x, normal_density, lwd = 5, col = "#0072B2", lty = 2)
    abline(h = 0, col = "gray55")
    grid(col = adjustcolor("gray75", alpha.f = .50))
    box(col = "gray50")
    
    legend(
      "topright",
      legend = c(
        sprintf("t distribution (df = %d)", parameters$df),
        sprintf("Normal: mean = 0, variance = %.3f", parameters$variance)
      ),
      col = c("#D55E00", "#0072B2"),
      lty = c(1, 2), lwd = 5,
      bg = adjustcolor("white", alpha.f = .92),
      cex = 1.0
    )
  }, res = 110)
}

shinyApp(ui, server)
