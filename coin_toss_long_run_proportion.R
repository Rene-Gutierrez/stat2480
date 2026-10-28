library(shiny)

ui <- fluidPage(
  titlePanel("Running Proportion of Heads"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput(
        "n_tosses",
        "Number of tosses",
        value = 1000,
        min = 2,
        max = 100000,
        step = 100
      ),
      
      sliderInput(
        "p_heads",
        "Probability of heads",
        min = 0,
        max = 1,
        value = 0.5,
        step = 0.01
      ),
      
      actionButton("generate", "Generate sequence", class = "btn-primary"),
      actionButton("clear", "Clear display")
    ),
    
    mainPanel(
      plotOutput("proportion_plot", height = "600px")
    )
  )
)

server <- function(input, output, session) {
  
  sequences <- reactiveVal(list())
  next_id <- reactiveVal(1)
  
  colors <- c(
    "#0072B2", "#D55E00", "#009E73", "#CC79A7",
    "#E69F00", "#56B4E9", "#000000", "#F0E442"
  )
  
  observeEvent(input$generate, {
    n <- as.integer(input$n_tosses)
    p <- input$p_heads
    id <- next_id()
    
    tosses <- rbinom(n, size = 1, prob = p)
    
    new_sequence <- list(
      id = id,
      n = n,
      p = p,
      toss = seq_len(n),
      proportion = cumsum(tosses) / seq_len(n),
      color = colors[(id - 1) %% length(colors) + 1]
    )
    
    sequences(c(sequences(), list(new_sequence)))
    next_id(id + 1)
  })
  
  observeEvent(input$clear, {
    sequences(list())
    next_id(1)
  })
  
  output$proportion_plot <- renderPlot({
    displayed <- sequences()
    
    max_tosses <- if (length(displayed) == 0) {
      input$n_tosses
    } else {
      max(vapply(displayed, function(x) x$n, numeric(1)))
    }
    
    plot(
      c(1, max_tosses),
      c(0, 1),
      type = "n",
      log = "x",
      xaxs = "i",
      yaxs = "i",
      xlab = "Number of tosses (log scale)",
      ylab = "Running proportion of heads",
      main = "Proportion of Heads as Tosses Accumulate"
    )
    
    grid(col = "gray85")
    
    if (length(displayed) == 0) {
      text(
        x = sqrt(max_tosses),
        y = 0.5,
        labels = "Click 'Generate sequence' to begin",
        col = "gray40"
      )
    } else {
      for (sequence in displayed) {
        lines(
          sequence$toss,
          sequence$proportion,
          col = sequence$color,
          lwd = 2
        )
      }
      
      legend(
        "topright",
        legend = vapply(
          displayed,
          function(x) sprintf("Sequence %d: n = %d, p = %.2f", x$id, x$n, x$p),
          character(1)
        ),
        col = vapply(displayed, function(x) x$color, character(1)),
        lwd = 2,
        bg = "white",
        cex = 0.8
      )
    }
  }, res = 96)
}

shinyApp(ui, server)
