library(shiny)

ui <- fluidPage(
  titlePanel("Sampling Distribution of the Sample Proportion"),
  
  wellPanel(
    fluidRow(
      column(
        3,
        numericInput(
          "p",
          "Population proportion p",
          value = 0.30,
          min = 0.01,
          max = 0.99,
          step = 0.01
        )
      ),
      
      column(
        3,
        numericInput(
          "n",
          "Sample size n",
          value = 20,
          min = 1,
          max = 500,
          step = 1
        )
      ),
      
      column(
        4,
        br(),
        checkboxInput(
          "fixed_axis",
          "Use fixed y-axis from 0 to 1",
          value = FALSE
        )
      )
    )
  ),
  
  textOutput("scale_information"),
  
  plotOutput(
    "sampling_plot",
    height = "70vh"
  )
)

server <- function(input, output, session) {
  
  sampling_distribution <- reactive({
    p <- as.numeric(input$p)
    n <- as.integer(input$n)
    
    validate(
      need(
        is.finite(p) && p > 0 && p < 1,
        "The population proportion must be between 0 and 1."
      ),
      need(
        !is.na(n) && n >= 1 && n <= 500,
        "The sample size must be between 1 and 500."
      )
    )
    
    successes <- 0:n
    proportions <- successes / n
    
    probabilities <- dbinom(
      successes,
      size = n,
      prob = p
    )
    
    normal_sd <- sqrt(p * (1 - p) / n)
    
    curve_x <- seq(
      0,
      1,
      length.out = 3000
    )
    
    # The spacing between possible sample proportions is 1/n.
    # Multiplication by 1/n converts density height to the
    # probability scale used by the exact vertical lines.
    normal_curve <- dnorm(
      curve_x,
      mean = p,
      sd = normal_sd
    ) / n
    
    # Adaptive height is determined by the tallest exact bar.
    adaptive_y_max <- 1.15 * max(probabilities)
    
    list(
      p = p,
      n = n,
      proportions = proportions,
      probabilities = probabilities,
      curve_x = curve_x,
      normal_curve = normal_curve,
      adaptive_y_max = adaptive_y_max
    )
  })
  
  current_y_max <- reactive({
    d <- sampling_distribution()
    
    if (isTRUE(input$fixed_axis)) {
      1
    } else {
      d$adaptive_y_max
    }
  })
  
  output$scale_information <- renderText({
    d <- sampling_distribution()
    y_max <- current_y_max()
    
    if (isTRUE(input$fixed_axis)) {
      sprintf(
        "Fixed scale selected: the y-axis runs from 0 to %.2f.",
        y_max
      )
    } else {
      sprintf(
        paste0(
          "Adaptive scale selected: tallest exact probability = %.4f; ",
          "the y-axis runs from 0 to %.4f."
        ),
        max(d$probabilities),
        y_max
      )
    }
  })
  
  output$sampling_plot <- renderPlot({
    d <- sampling_distribution()
    y_max <- current_y_max()
    
    y_ticks <- seq(
      from = 0,
      to = y_max,
      length.out = 6
    )
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    
    par(
      mar = c(4.5, 5.2, 4.0, 1.5),
      cex.axis = 1.05,
      cex.lab = 1.15
    )
    
    plot(
      NA,
      xlim = c(0, 1),
      ylim = c(0, y_max),
      xlab = expression("Possible value of " * hat(p)),
      ylab = "Probability",
      main = "Exact Sampling Distribution and Normal Approximation",
      sub = sprintf("Current y-axis maximum: %.4f", y_max),
      yaxt = "n",
      xaxs = "i",
      yaxs = "i"
    )
    
    axis(
      side = 2,
      at = y_ticks,
      labels = formatC(
        y_ticks,
        format = "f",
        digits = if (y_max < 0.1) 3 else 2
      ),
      las = 1
    )
    
    spike_width <- if (d$n <= 50) {
      4
    } else if (d$n <= 150) {
      2.5
    } else {
      1.3
    }
    
    # Exact sampling distribution.
    segments(
      x0 = d$proportions,
      y0 = 0,
      x1 = d$proportions,
      y1 = d$probabilities,
      col = adjustcolor("#0072B2", alpha.f = 0.82),
      lwd = spike_width
    )
    
    if (d$n <= 150) {
      points(
        d$proportions,
        d$probabilities,
        pch = 16,
        col = "#0072B2",
        cex = if (d$n <= 50) 1 else 0.65
      )
    }
    
    # Continuous normal approximation.
    lines(
      d$curve_x,
      d$normal_curve,
      col = "#D55E00",
      lwd = 4
    )
    
    abline(
      v = d$p,
      col = "gray30",
      lty = 2,
      lwd = 2
    )
    
    legend(
      "topright",
      legend = c(
        "Exact binomial probabilities",
        "Normal approximation",
        sprintf("Population proportion p = %.2f", d$p)
      ),
      col = c(
        "#0072B2",
        "#D55E00",
        "gray30"
      ),
      lwd = c(4, 4, 2),
      lty = c(1, 1, 2),
      bg = "white",
      cex = 0.90
    )
    
    box(col = "gray50")
  }, res = 120)
}

shinyApp(ui, server)