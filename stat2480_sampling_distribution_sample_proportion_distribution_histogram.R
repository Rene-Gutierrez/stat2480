library(shiny)

# Stable, distinct colors for successive samples.
sample_color <- function(k) {
  hcl(h = (k * 137.508) %% 360, c = 72, l = 55)
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    html, body { height: 100%; overflow: hidden; }
    body { background: #f7f9fc; }
    .container-fluid { padding: 7px 14px; }
    h2 { margin: 1px 0 6px; font-size: 23px; }
    .controls {
      display: flex; align-items: end; gap: 11px; flex-wrap: wrap;
      padding: 7px 11px; background: white; border-radius: 10px;
      box-shadow: 0 1px 5px rgba(0,0,0,.10);
    }
    .controls .form-group { margin-bottom: 0; }
    .controls .form-control { width: 125px; }
    .controls .btn { min-width: 128px; font-weight: 600; }
    .info-row { display: flex; gap: 11px; margin-top: 6px; }
    .info-box {
      flex: 1; min-height: 32px; padding: 5px 9px; border-radius: 8px;
      background: white; box-shadow: 0 1px 4px rgba(0,0,0,.08);
    }
    .idea { background: #fff3df; border-left: 5px solid #E69F00; }
    #main_plot { margin-top: 2px; }
    @media (max-width: 900px) {
      h2 { font-size: 19px; }
      .controls { gap: 6px; }
      .controls .form-control { width: 95px; }
      .controls .btn { min-width: 100px; }
      .info-row { font-size: 12px; }
    }
  "))),
  
  h2("App 10: The Sampling Distribution of the Sample Proportion — Histogram"),
  
  div(class = "controls",
      numericInput("N", "Population size N", value = 1000, min = 2, max = 50000, step = 1),
      numericInput("p", "Population proportion p", value = 0.30, min = 0, max = 1, step = 0.01),
      numericInput("n", "Sample size n", value = 20, min = 1, max = 1000, step = 1),
      actionButton("generate", "Generate Population", class = "btn-primary"),
      actionButton("take_sample", "Take Sample", class = "btn-success"),
      actionButton("clear", "Clear Samples", class = "btn-warning")
  ),
  
  div(class = "info-row",
      div(class = "info-box", uiOutput("status")),
      div(class = "info-box idea",
          strong("Central message: "),
          "Each sample gives one p-hat; repeated p-hats form a sampling distribution."
      )
  ),
  
  plotOutput("main_plot", height = "calc(100vh - 148px)")
)

server <- function(input, output, session) {
  population <- reactiveVal(NULL)
  samples <- reactiveVal(list())
  active_n <- reactiveVal(NULL)
  
  make_population <- function() {
    N <- max(2L, min(50000L, as.integer(input$N)))
    p <- max(0, min(1, input$p))
    
    pop <- data.frame(
      id = seq_len(N),
      value = rbinom(N, size = 1, prob = p),
      x = 1 + runif(N, -0.28, 0.28)
    )
    attr(pop, "target_p") <- p
    
    population(pop)
    samples(list())
    active_n(NULL)
    updateNumericInput(session, "N", value = N)
    updateNumericInput(session, "p", value = p)
    updateNumericInput(session, "n",
                       value = min(max(1L, as.integer(input$n)), N), max = N)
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
      showNotification(paste0("Sample size must be between 1 and ", nrow(pop), "."),
                       type = "error")
      return()
    }
    
    history <- samples()
    k <- length(history) + 1L
    ids <- sample(pop$id, size = n, replace = FALSE)
    history[[k]] <- list(
      ids = ids,
      phat = mean(pop$value[ids]),
      color = sample_color(k),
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
      showNotification("Old samples were cleared because the sample size changed.",
                       type = "message")
    }
  }, ignoreInit = TRUE)
  
  output$status <- renderUI({
    pop <- population()
    if (is.null(pop)) {
      return(tags$span("Choose the controls, then click ",
                       strong("Generate Population"), "."))
    }
    
    tags$span(
      strong("Fixed population: "),
      sprintf(
        "N = %s | target p = %.3f | realized p = %.3f | successes = %s | samples = %s",
        format(nrow(pop), big.mark = ","), attr(pop, "target_p"), mean(pop$value),
        sum(pop$value), length(samples())
      )
    )
  })
  
  output$main_plot <- renderPlot({
    pop <- population()
    history <- samples()
    
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))
    layout(matrix(1:3, nrow = 1), widths = c(1, 1, 1))
    par(mar = c(3.8, 4.4, 3.2, 1.0))
    
    if (is.null(pop)) {
      plot.new(); title("Sampling Distribution")
      text(.5, .5, "Histogram will appear here", cex = 1.05)
      plot.new(); title("Fixed Binary Population")
      text(.5, .55, "No population yet", cex = 1.25, font = 2)
      text(.5, .45, "Click Generate Population", cex = .95)
      plot.new(); title("Individual Sample Proportions")
      text(.5, .5, "Sample proportions will appear here", cex = 1.0)
      return()
    }
    
    realized_p <- mean(pop$value)
    
    # LEFT: Histogram with bins centered at 0, 1/n, ..., 1.
    if (!length(history)) {
      plot(NA, xlim = c(0, 1), ylim = c(0, 1), xaxt = "n", yaxt = "n",
           xlab = expression("Sample proportion " * hat(p)), ylab = "Frequency",
           main = "Sampling Distribution")
      axis(1, at = seq(0, 1, .2))
      axis(2, at = 0)
      box(col = "gray55")
      abline(v = realized_p, lty = 2, lwd = 2, col = "black")
      text(.5, .54, "No samples yet", cex = 1.15, font = 2)
      text(.5, .45, "Each sample adds one value", cex = .9)
    } else {
      n <- active_n()
      phat <- vapply(history, `[[`, numeric(1), "phat")
      step <- 1 / n
      breaks <- seq(-step / 2, 1 + step / 2, by = step)
      hist(phat, breaks = breaks,
           col = adjustcolor("#E69F00", alpha.f = .68), border = "white",
           xlim = c(-step / 2, 1 + step / 2), xaxt = "n",
           xlab = expression("Sample proportion " * hat(p)), ylab = "Frequency",
           main = "Sampling Distribution")
      axis(1, at = seq(0, 1, .2), labels = format(seq(0, 1, .2), trim = TRUE))
      abline(v = realized_p, lty = 2, lwd = 2, col = "black")
      legend("topright", legend = sprintf("Population p = %.3f", realized_p),
             lty = 2, lwd = 2, bty = "n", cex = .75)
    }
    
    # MIDDLE: Fixed population. The newest sample color has priority.
    point_colors <- rep(adjustcolor("gray35", alpha.f = .24), nrow(pop))
    if (length(history)) {
      for (s in history) {
        point_colors[s$ids] <- adjustcolor(s$color, alpha.f = .82)
      }
    }
    point_cex <- if (nrow(pop) <= 500) 1.05 else if (nrow(pop) <= 3000) .75 else .50
    
    plot(pop$x, pop$value,
         xlim = c(.63, 1.37), ylim = c(-.05, 1.05),
         pch = 16, col = point_colors, cex = point_cex,
         xaxt = "n", yaxt = "n", xlab = "Population observations",
         ylab = "Outcome", main = "Fixed Binary Population")
    axis(2, at = c(0, 1), labels = c("Failure (0)", "Success (1)"), las = 1)
    box(col = "gray55")
    abline(h = realized_p, lty = 2, lwd = 2, col = "black")
    text(.65, realized_p, sprintf(" p = %.3f", realized_p), pos = 4, cex = .78)
    
    if (length(history)) {
      shown <- tail(seq_along(history), 8)
      legend("topright", legend = paste("Sample", shown),
             col = vapply(history[shown], `[[`, character(1), "color"),
             pch = 16, pt.cex = .78, cex = .62,
             ncol = if (length(shown) > 4) 2 else 1,
             bg = adjustcolor("white", .88), inset = .01)
    }
    
    # RIGHT: One colored point for each sample proportion.
    plot(NA, xlim = c(.62, 1.38), ylim = c(-.05, 1.05),
         xaxt = "n", yaxt = "n", xlab = "Repeated random samples",
         ylab = expression("Sample proportion " * hat(p)),
         main = "Individual Sample Proportions")
    axis(2, at = seq(0, 1, .1), las = 1)
    box(col = "gray55")
    abline(h = realized_p, lty = 2, lwd = 2, col = "black")
    text(.65, realized_p, sprintf(" p = %.3f", realized_p), pos = 4, cex = .78)
    
    if (!length(history)) {
      text(1, .55, "Click Take Sample", cex = 1.15, font = 2)
      text(1, .46, "Each sample adds one p-hat", cex = .9)
    } else {
      phat <- vapply(history, `[[`, numeric(1), "phat")
      xpos <- vapply(history, `[[`, numeric(1), "x")
      cols <- vapply(history, `[[`, character(1), "color")
      point_cex <- if (length(history) <= 50) 1.45 else if (length(history) <= 200) 1.05 else .72
      points(xpos, phat, pch = 21, bg = adjustcolor(cols, .80), col = cols,
             lwd = 1.3, cex = point_cex)
      if (length(history) <= 20) {
        text(xpos, phat, labels = seq_along(history), pos = 4, cex = .58, col = cols)
      }
      mtext(sprintf("n = %d  |  %d sample%s", active_n(), length(history),
                    if (length(history) == 1) "" else "s"),
            side = 3, line = .12, cex = .8)
    }
  }, res = 105)
}

shinyApp(ui, server)
