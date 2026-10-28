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
      .controls {
        width: 100%;
      }
      .form-group {
        margin-bottom: 4px;
      }
      .btn {
        min-height: 46px;
        margin-right: 8px;
        font-size: 17px;
      }
      .button-column {
        padding-top: 24px;
        white-space: nowrap;
      }
      .status {
        display: inline-block;
        margin-left: 8px;
        font-size: 16px;
        font-weight: bold;
        vertical-align: middle;
      }
    "))
  ),
  
  titlePanel("Normal Density Comparison"),
  
  div(
    class = "controls",
    fluidRow(
      column(
        3,
        numericInput("mean", "Mean", value = 0, step = 0.5)
      ),
      column(
        3,
        numericInput(
          "sd",
          "Standard deviation",
          value = 1,
          min = 0.01,
          step = 0.1
        )
      ),
      column(
        6,
        div(
          class = "button-column",
          actionButton("add", "Plot distribution", class = "btn-primary"),
          actionButton("clear", "Clear all"),
          div(class = "status", textOutput("status", inline = TRUE))
        )
      )
    )
  ),
  
  plotOutput("density_plot", height = "calc(100vh - 150px)")
)

server <- function(input, output, session) {
  
  distributions <- reactiveVal(list())
  
  colors <- c("#0072B2", "#D55E00", "#009E73", "#CC79A7")
  
  observeEvent(input$add, {
    current <- distributions()
    
    if (length(current) == 4) {
      showNotification(
        "A maximum of four distributions can be displayed.",
        type = "warning"
      )
      return()
    }
    
    if (!is.finite(input$mean) || !is.finite(input$sd) || input$sd <= 0) {
      showNotification(
        "Enter a finite mean and a standard deviation greater than zero.",
        type = "error"
      )
      return()
    }
    
    new_distribution <- list(
      mean = input$mean,
      sd = input$sd,
      color = colors[length(current) + 1]
    )
    
    distributions(c(current, list(new_distribution)))
  })
  
  observeEvent(input$clear, {
    distributions(list())
  })
  
  output$status <- renderText({
    paste0("Distributions displayed: ", length(distributions()), " of 4")
  })
  
  output$density_plot <- renderPlot({
    current <- distributions()
    
    par(
      mar = c(5, 5, 3, 2),
      cex.axis = 1.25,
      cex.lab = 1.35,
      cex.main = 1.4
    )
    
    if (length(current) == 0) {
      plot(
        c(-4, 4),
        c(0, 0.5),
        type = "n",
        xlab = "x",
        ylab = "Density",
        main = "Normal Density Functions"
      )
      grid(col = "gray85")
      text(0, 0.25, "Enter parameters and click 'Plot distribution'", cex = 1.3)
      return()
    }
    
    x_min <- min(vapply(
      current,
      function(d) d$mean - 4 * d$sd,
      numeric(1)
    ))
    x_max <- max(vapply(
      current,
      function(d) d$mean + 4 * d$sd,
      numeric(1)
    ))
    
    padding <- 0.04 * (x_max - x_min)
    x <- seq(x_min - padding, x_max + padding, length.out = 2000)
    densities <- lapply(current, function(d) dnorm(x, d$mean, d$sd))
    y_max <- max(unlist(densities)) * 1.08
    
    plot(
      x,
      densities[[1]],
      type = "n",
      ylim = c(0, y_max),
      xlab = "x",
      ylab = "Density",
      main = "Normal Density Functions"
    )
    
    grid(col = "gray85")
    
    for (i in seq_along(current)) {
      lines(
        x,
        densities[[i]],
        col = current[[i]]$color,
        lwd = 5
      )
    }
    
    legend(
      "topright",
      legend = vapply(
        current,
        function(d) sprintf("Mean = %g, SD = %g", d$mean, d$sd),
        character(1)
      ),
      col = vapply(current, function(d) d$color, character(1)),
      lwd = 5,
      bg = "white",
      cex = 1.1
    )
  }, res = 110)
}

shinyApp(ui, server)
