library(shiny)

sample_colors <- c(
  "#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00",
  "#56B4E9", "#8B5CF6", "#A6761D", "#E7298A", "#1B9E77"
)

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 8px 16px; }
    h2 { margin: 2px 0 7px; font-size: 24px; }
    .controls {
      display: flex; align-items: end; gap: 12px; flex-wrap: wrap;
      padding: 8px 12px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10);
    }
    .controls .form-group { margin-bottom: 0; }
    .controls .form-control { width: 125px; }
    .controls .btn { min-width: 130px; font-weight: 600; }
    .info-row { display: flex; gap: 12px; margin-top: 7px; }
    .info-box {
      flex: 1; min-height: 34px; padding: 6px 10px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #eaf3fb; border-left: 5px solid #0072B2; }
    #main_plot { margin-top: 3px; }
    @media (max-width: 850px) {
      h2 { font-size: 20px; }
      .controls { gap: 7px; }
      .controls .form-control { width: 100px; }
      .controls .btn { min-width: 105px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("App 9: The Sampling Distribution of the Sample Proportion"),
  
  div(class = "controls",
      numericInput("N", "Population size N", value = 1000, min = 2, max = 50000, step = 1),
      numericInput("p", "Success probability p", value = 0.60, min = 0, max = 1, step = 0.01),
      numericInput("n", "Sample size n", value = 30, min = 1, max = 1000, step = 1),
      actionButton("generate", "Generate Population", class = "btn-primary"),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Samples", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Key idea: "),
          "Each random sample produces one sample proportion; repeated samples reveal its sampling distribution."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 155px)")
)

server <- function(input, output, session) {
  population <- reactiveVal(NULL)
  samples <- reactiveVal(list())
  active_n <- reactiveVal(NULL)
  
  make_population <- function() {
    N <- max(2L, min(50000L, as.integer(input$N)))
    p <- max(0, min(1, input$p))
    
    population(data.frame(
      id = seq_len(N),
      value = rbinom(N, size = 1, prob = p),
      x = 1 + runif(N, -0.28, 0.28)
    ))
    samples(list())
    active_n(NULL)
    updateNumericInput(session, "N", value = N)
    updateNumericInput(session, "p", value = p)
    updateNumericInput(session, "n", value = min(max(1L, as.integer(input$n)), N), max = N)
  }
  
  observeEvent(input$generate, make_population())
  
  observeEvent(input$take_sample, {
    pop <- population()
    if (is.null(pop)) {
      showNotification("Generate a population first.", type = "warning")
      return()
    }
    
    n <- as.integer(input$n)
    if (is.na(n) || n < 1 || n > nrow(pop)) {
      showNotification(paste0("Sample size must be between 1 and ", nrow(pop), "."), type = "error")
      return()
    }
    
    history <- samples()
    k <- length(history) + 1L
    ids <- sample(pop$id, size = n, replace = FALSE)
    history[[k]] <- list(
      ids = ids,
      phat = mean(pop$value[ids]),
      color = sample_colors[(k - 1L) %% length(sample_colors) + 1L],
      x = 1 + runif(1, -0.22, 0.22)
    )
    samples(history)
    active_n(n)
  })
  
  observeEvent(input$clear, {
    samples(list())
    active_n(NULL)
  })
  
  observeEvent(input$n, {
    if (!is.null(population()) && length(samples()) > 0) {
      samples(list())
      active_n(NULL)
      showNotification("Old samples were cleared because the sample size changed.", type = "message")
    }
  }, ignoreInit = TRUE)
  
  output$status <- renderUI({
    pop <- population()
    if (is.null(pop)) return(tags$span("Choose the controls, then click ", strong("Generate Population"), "."))
    
    realized_p <- mean(pop$value)
    tags$span(
      strong("Fixed population: "),
      sprintf("N = %s | successes = %s | failures = %s | realized p = %.3f | samples shown = %s",
              format(nrow(pop), big.mark = ","), sum(pop$value), sum(pop$value == 0),
              realized_p, length(samples()))
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- samples()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    par(mfrow = c(1, 2), mar = c(3.7, 4.7, 3.3, 1.2), oma = c(0, 0, 0, 0))
    
    if (is.null(pop)) {
      plot.new()
      title("Fixed Binary Population")
      text(.5, .55, "No population yet", cex = 1.35, font = 2)
      text(.5, .45, "Click Generate Population", cex = 1.05)
      plot.new()
      title("Sampling Distribution of p-hat")
      text(.5, .5, "Sample proportions will appear here", cex = 1.15)
      return()
    }
    
    realized_p <- mean(pop$value)
    point_colors <- rep(adjustcolor("gray35", alpha.f = 0.24), nrow(pop))
    point_cex <- if (nrow(pop) <= 500) 1.15 else if (nrow(pop) <= 3000) .82 else .55
    
    # Most recent selection determines the color when an individual appears again.
    if (length(history)) {
      for (s in history) point_colors[s$ids] <- adjustcolor(s$color, alpha.f = .82)
    }
    
    plot(pop$x, pop$value,
         xlim = c(.63, 1.37), ylim = c(-.08, 1.08),
         pch = 16, col = point_colors, cex = point_cex,
         xaxt = "n", yaxt = "n", xlab = "Population observations",
         ylab = "Outcome", main = "Fixed Binary Population")
    axis(2, at = c(0, 1), labels = c("Failure (0)", "Success (1)"), las = 1)
    box(col = "gray55")
    abline(h = realized_p, lty = 2, lwd = 2, col = "black")
    text(.65, realized_p, sprintf(" realized p = %.3f", realized_p), pos = 4, cex = .9)
    
    if (length(history)) {
      shown <- tail(seq_along(history), 10)
      legend("topright",
             legend = paste("Sample", shown),
             col = vapply(history[shown], `[[`, character(1), "color"),
             pch = 16, pt.cex = .9, cex = .72, ncol = if (length(shown) > 5) 2 else 1,
             bg = adjustcolor("white", .88), inset = .01)
    }
    
    plot(NA, xlim = c(.62, 1.38), ylim = c(-.08, 1.08),
         xaxt = "n", yaxt = "n", xlab = "Repeated random samples",
         ylab = expression("Sample proportion " * hat(p)),
         main = "Sampling Distribution of the Sample Proportion")
    axis(2, at = seq(0, 1, .1), las = 1)
    box(col = "gray55")
    abline(h = realized_p, lty = 2, lwd = 2, col = "black")
    text(.65, realized_p, sprintf(" realized p = %.3f", realized_p), pos = 4, cex = .9)
    
    if (!length(history)) {
      text(1, .55, "Click Take Sample", cex = 1.25, font = 2)
      text(1, .46, "Each sample adds one p-hat", cex = 1)
    } else {
      phat <- vapply(history, `[[`, numeric(1), "phat")
      xpos <- vapply(history, `[[`, numeric(1), "x")
      cols <- vapply(history, `[[`, character(1), "color")
      point_cex_right <- if (length(history) <= 50) 1.55 else if (length(history) <= 200) 1.1 else .75
      points(xpos, phat, pch = 21, bg = adjustcolor(cols, .80), col = cols,
             lwd = 1.4, cex = point_cex_right)
      
      if (length(history) <= 25) {
        text(xpos, phat, labels = seq_along(history), pos = 4, cex = .65, col = cols)
      }
      mtext(sprintf("n = %d   |   %d sample%s", active_n(), length(history),
                    if (length(history) == 1) "" else "s"), side = 3, line = .15, cex = .9)
    }
  }, res = 110)
}

shinyApp(ui, server)
