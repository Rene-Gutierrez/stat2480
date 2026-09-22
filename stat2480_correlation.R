library(shiny)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      .container-fluid { max-width: 950px; }
      #scatter_plot { touch-action: manipulation; }
      .stats { font-size: 20px; margin: 12px 0; }
      .btn { min-height: 44px; margin-right: 8px; }
    "))
  ),
  
  titlePanel("Explore Correlation"),
  
  p(
    "Click or tap inside the graph to add a point. ",
    "Both coordinates are recorded."
  ),
  
  actionButton("undo", "Undo"),
  actionButton("clear", "Clear all"),
  
  div(class = "stats", textOutput("summary", inline = TRUE)),
  
  plotOutput(
    "scatter_plot",
    height = "600px",
    click = clickOpts(id = "plot_click", clip = TRUE)
  )
)

server <- function(input, output, session) {
  
  data <- reactiveVal(data.frame(x = numeric(0), y = numeric(0)))
  
  observeEvent(input$plot_click, {
    old_data <- data()
    
    new_point <- data.frame(
      x = input$plot_click$x,
      y = input$plot_click$y
    )
    
    data(rbind(old_data, new_point))
  })
  
  observeEvent(input$undo, {
    old_data <- data()
    
    if (nrow(old_data) > 0) {
      data(old_data[-nrow(old_data), , drop = FALSE])
    }
  })
  
  observeEvent(input$clear, {
    data(data.frame(x = numeric(0), y = numeric(0)))
  })
  
  output$summary <- renderText({
    current_data <- data()
    n <- nrow(current_data)
    
    if (n < 2) {
      paste0("Points: ", n, " | Correlation: add at least 2 points")
    } else if (
      length(unique(current_data$x)) < 2 ||
      length(unique(current_data$y)) < 2
    ) {
      paste0("Points: ", n, " | Correlation: undefined")
    } else {
      r <- cor(current_data$x, current_data$y)
      sprintf("Points: %d | Pearson correlation: %.3f", n, r)
    }
  })
  
  output$scatter_plot <- renderPlot({
    current_data <- data()
    
    par(mar = c(4.5, 4.5, 1, 1))
    
    plot(
      NA,
      xlim = c(0, 100),
      ylim = c(0, 100),
      xaxs = "i",
      yaxs = "i",
      xlab = "X",
      ylab = "Y",
      las = 1,
      bty = "l"
    )
    
    grid(col = "gray85")
    
    if (nrow(current_data) > 0) {
      points(
        current_data$x,
        current_data$y,
        pch = 19,
        col = "#2563EB",
        cex = 1.4
      )
    }
  }, res = 96)
}

shinyApp(ui, server)
