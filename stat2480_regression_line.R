library(shiny)

ui <- fluidPage(
  tags$head(tags$style("#scatter_plot { touch-action: manipulation; }")),
  
  titlePanel("Interactive Linear Regression"),
  
  p("Click or tap inside the graph to add an (x, y) observation."),
  
  actionButton("undo", "Undo"),
  actionButton("clear", "Clear all"),
  
  h4(textOutput("statistics", inline = TRUE)),
  
  plotOutput(
    "scatter_plot",
    height = "600px",
    click = clickOpts("plot_click", clip = TRUE)
  )
)

server <- function(input, output, session) {
  
  observations <- reactiveVal(data.frame(x = numeric(), y = numeric()))
  
  observeEvent(input$plot_click, {
    new_point <- data.frame(
      x = input$plot_click$x,
      y = input$plot_click$y
    )
    
    observations(rbind(observations(), new_point))
  })
  
  observeEvent(input$undo, {
    d <- observations()
    if (nrow(d) > 0) observations(d[-nrow(d), , drop = FALSE])
  })
  
  observeEvent(input$clear, {
    observations(data.frame(x = numeric(), y = numeric()))
  })
  
  regression <- reactive({
    d <- observations()
    if (nrow(d) < 2 || length(unique(d$x)) < 2) return(NULL)
    lm(y ~ x, data = d)
  })
  
  output$statistics <- renderText({
    d <- observations()
    model <- regression()
    
    if (is.null(model)) {
      return(paste0(
        "n = ", nrow(d),
        " | Add two points with different x-values"
      ))
    }
    
    b <- coef(model)
    r <- if (length(unique(d$y)) < 2) NA_real_ else cor(d$x, d$y)
    r_squared <- if (is.na(r)) NA_real_ else r^2
    show <- function(z) if (is.na(z)) "undefined" else sprintf("%.3f", z)
    
    paste0(
      "n = ", nrow(d),
      " | r = ", show(r),
      " | Intercept = ", show(b[1]),
      " | Slope = ", show(b[2]),
      " | R² = ", show(r_squared)
    )
  })
  
  output$scatter_plot <- renderPlot({
    d <- observations()
    
    plot(
      NA,
      xlim = c(0, 100),
      ylim = c(0, 100),
      xaxs = "i",
      yaxs = "i",
      xlab = "X",
      ylab = "Y"
    )
    
    grid(col = "gray85")
    
    if (nrow(d) > 0) {
      points(d$x, d$y, pch = 19, col = "blue", cex = 1.4)
    }
    
    if (!is.null(regression())) {
      abline(regression(), col = "red", lwd = 3)
    }
  }, res = 96)
}

shinyApp(ui, server)
