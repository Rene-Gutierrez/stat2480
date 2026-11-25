library(shiny)

prob_ids <- function(group, k) paste0(group, "_", k, "_", seq_len(k))

as_number <- function(x) {
  if (is.numeric(x) && length(x) == 1L) as.numeric(x) else NA_real_
}

prob_row <- function(p, positive = FALSE) {
  total <- if (all(is.finite(p))) sum(p) else NA_real_
  
  problem <- if (!is.finite(total)) {
    "fill in every box with a number."
  } else if (any(p < 0 | p > 1) || (positive && any(p <= 0))) {
    if (positive) "use probabilities greater than 0 and at most 1." else
      "use probabilities from 0 to 1."
  } else if (abs(total - 1) > 1e-8) {
    "probabilities must sum to 1."
  } else ""
  
  list(p = p, total = total, problem = problem, ok = !nzchar(problem))
}

pearson_gof <- function(observed, p0) {
  expected <- sum(observed) * p0
  contribution <- (observed - expected)^2 / expected
  X2 <- sum(contribution)
  df <- length(observed) - 1L
  
  list(observed = observed, expected = expected, contribution = contribution,
       X2 = X2, df = df, p = pchisq(X2, df, lower.tail = FALSE))
}

# Check the supplied example when the app starts.
local({
  check <- pearson_gof(c(35, 15, 25, 25), rep(.25, 4))
  stopifnot(check$X2 == 8, check$df == 3L, abs(check$p - .0460117057) < 1e-9)
})

null_color <- "#21659C"
obs_color <- "#BC481E"
actual_color <- "#087664"
ink <- "#1F3247"

fmt <- function(x) trimws(formatC(x, digits = 4, format = "g"))
p_text <- function(p) if (p == 0) "< 1e-300" else format.pval(p, digits = 4, eps = 0)

ui <- fluidPage(
  title = "Chi-square Goodness of Fit | STAT 2480",
  
  tags$head(tags$style(HTML("
    body { background:#f2f6fa; color:#1f3247; }
    .container-fluid { padding:0; }
    .gof { max-width:1500px; margin:auto; height:100vh; height:100dvh;
      min-height:530px; padding:8px 14px; display:grid; gap:7px;
      grid-template-rows:auto auto auto minmax(245px,1fr); }
    .gof h2 { font-size:24px; margin:0 0 2px; font-weight:700; }
    .gof p { margin:0; }
    .card { background:white; border:1px solid #d5e1ec; border-radius:8px; }
    .setup,.summary { padding:6px 10px; }
    .controls { display:flex; align-items:end; flex-wrap:wrap; gap:5px 12px; }
    .controls .form-group,.prob-grid .form-group { margin:0; min-width:0; }
    .controls .control-label { margin:0 0 2px; font-size:12px; }
    .controls .checkbox { margin:0 0 5px; }
    .controls .form-control,.prob-grid .form-control {
      height:28px; padding:3px 6px; }
    .controls .btn { padding:4px 8px; }
    .prob-wrap { margin-top:6px; overflow-x:auto; }
    .prob-grid { display:grid; gap:3px 7px; align-items:center;
      font-size:13px; font-variant-numeric:tabular-nums; }
    .prob-grid .control-label { margin:0; }
    .totals { font-weight:700; }
    .metrics { font-size:16px; font-weight:700; display:flex; flex-wrap:wrap;
      gap:3px 24px; font-variant-numeric:tabular-nums; }
    .note { font-size:12px; color:#415771; }
    .warning { color:#8c4300; font-weight:600; font-size:12px; }
    .views { min-height:0; padding:0 8px 2px; }
    .views .tabbable { height:100%; display:flex; flex-direction:column; }
    .views .tab-content { position:relative; flex:1; min-height:0; }
    .views .tab-pane { position:absolute; inset:0; overflow:auto; }
    .main-view,.details { height:100%; display:grid; min-height:0; }
    .main-view { grid-template-rows:auto minmax(0,1fr); }
    .legend-row { display:flex; justify-content:center; flex-wrap:wrap;
      gap:2px 16px; font-size:12px; padding:4px 0 1px; }
    .details { grid-template-columns:minmax(0,1fr) minmax(0,1.15fr); gap:9px; }
    .details-table { padding:7px 6px; overflow:auto; }
    .plot-fill { position:relative; min-width:0; min-height:0; }
    .plot-fill .shiny-plot-output { position:absolute; inset:0; }
    .max-contribution { background:#fff0d7; font-weight:700; }
    @media(max-width:820px) {
      .gof { height:auto; grid-template-rows:auto auto auto 650px; padding:7px; }
      .gof h2 { font-size:20px; }
      .details { grid-template-columns:1fr; grid-template-rows:auto minmax(215px,1fr); }
    }
  "))),
  
  div(class = "gof",
      tags$header(
        h2("Chi-square Goodness of Fit"),
        tags$p("STAT 2480 | Compare a sample with a fully specified categorical model.")
      ),
      
      div(class = "card setup",
          div(class = "controls",
              selectInput("k", "Categories", 2:8, selected = 4,
                          selectize = FALSE, width = "95px"),
              numericInput("n", "Sample size", 100, min = 1, step = 1, width = "112px"),
              actionButton("take", "Take Sample", class = "btn-primary"),
              actionButton("copy", "Use model as actual"),
              checkboxInput("show_actual", "Show actual probabilities", FALSE)),
          uiOutput("prob_inputs")),
      
      div(class = "card summary", "aria-live" = "polite", uiOutput("summary")),
      
      div(class = "card views",
          tabsetPanel(
            tabPanel("Distributions",
                     div(class = "main-view",
                         div(class = "legend-row",
                             tags$span(style = paste("color:", null_color),
                                       "Blue bars / marks: null model or expected"),
                             tags$span(style = paste("color:", obs_color),
                                       "Orange bars: observed sample"),
                             conditionalPanel("input.show_actual",
                                              tags$span(style = paste("color:", actual_color),
                                                        "Green diamonds: actual probabilities"))),
                         div(class = "plot-fill", plotOutput("comparison", height = "100%")))),
            tabPanel("Test details",
                     div(class = "details",
                         div(class = "details-table", uiOutput("contributions")),
                         div(class = "plot-fill", plotOutput("reference", height = "100%"))))
          ))
  )
)

server <- function(input, output, session) {
  k <- reactive(as.integer(req(input$k)))
  cats <- reactive(LETTERS[seq_len(k())])
  n <- reactive(as_number(input$n))
  n_ok <- reactive(is.finite(n()) && n() >= 1 && n() <= .Machine$integer.max &&
                     n() == floor(n()))
  
  read_row <- function(group) {
    vapply(prob_ids(group, k()), function(id) as_number(input[[id]]),
           numeric(1), USE.NAMES = FALSE)
  }
  
  null <- reactive(prob_row(read_row("p"), positive = TRUE))
  actual <- reactive(prob_row(read_row("q")))
  expected <- reactive({
    if (null()$ok && n_ok()) n() * null()$p else NULL
  })
  
  output$prob_inputs <- renderUI({
    K <- k()
    
    row_inputs <- function(group, label, total_id) {
      ids <- prob_ids(group, K)
      tagList(
        tags$strong(label),
        lapply(seq_len(K), function(i) {
          numericInput(ids[i], tags$span(class = "sr-only", paste(label, LETTERS[i])),
                       value = 1 / K, min = 0, max = 1, step = "any", width = "100%")
        }),
        div(class = "totals", textOutput(total_id))
      )
    }
    
    div(class = "prob-wrap",
        div(class = "prob-grid",
            style = sprintf("grid-template-columns:138px repeat(%d,minmax(61px,1fr)) 77px;", K),
            tags$strong("Probability"), lapply(cats(), tags$strong), tags$strong("Sum"),
            row_inputs("p", "Null model", "null_sum"),
            row_inputs("q", "Actual generator", "actual_sum")))
  })
  
  sum_label <- function(row) {
    if (is.na(row$total)) "\u2014" else format(round(row$total, 9), trim = TRUE)
  }
  output$null_sum <- renderText(sum_label(null()))
  output$actual_sum <- renderText(sum_label(actual()))
  
  draw <- reactiveVal(NULL)
  sampling_setup <- reactive(list(k = k(), n = n(), q = actual()$p))
  
  # A null-model edit does not invalidate the observed sample.
  observeEvent(sampling_setup(), draw(NULL), ignoreInit = TRUE, priority = 10)
  
  problems <- reactive(c(
    if (!null()$ok) paste("Null model:", null()$problem),
    if (!actual()$ok) paste("Actual generator:", actual()$problem),
    if (!n_ok()) "Enter a positive whole-number sample size (up to 2,147,483,647)."
  ))
  
  observeEvent(input$copy, {
    if (!null()$ok) {
      showNotification(paste("Null model:", null()$problem), type = "error")
      return()
    }
    
    p <- null()$p
    if (!identical(p, actual()$p)) {
      draw(NULL)
      ids <- prob_ids("q", k())
      for (i in seq_along(ids)) updateNumericInput(session, ids[i], value = p[i])
    }
  })
  
  observeEvent(input$take, {
    if (length(problems())) {
      showNotification(problems()[1L], type = "error")
      return()
    }
    
    O <- as.vector(rmultinom(1L, size = as.integer(n()), prob = actual()$p))
    draw(list(observed = O, model_at_draw = null()$p))
  })
  
  result <- reactive({
    s <- draw()
    if (is.null(s) || !null()$ok) return(NULL)
    pearson_gof(s$observed, null()$p)
  })
  
  output$summary <- renderUI({
    d <- result()
    E <- expected()
    s <- draw()
    low <- if (!is.null(E)) cats()[E < 5]
    
    tagList(
      div(class = "metrics",
          tags$span(paste("X\u00b2:", if (is.null(d)) "\u2014" else fmt(d$X2))),
          tags$span(paste("df:", k() - 1L)),
          tags$span(paste("Approx. p-value:", if (is.null(d)) "\u2014" else p_text(d$p)))),
      if (length(problems())) tags$p(class = "warning", paste(problems(), collapse = " ")),
      if (length(low)) tags$p(class = "warning",
                              paste0("Expected counts below 5: ", paste(low, collapse = ", "),
                                     ". The chi-square approximation may be unreliable.")),
      if (is.null(s) && !length(problems()))
        tags$p(class = "note", "Click Take Sample to draw from the actual distribution."),
      if (!is.null(d) && !identical(null()$p, s$model_at_draw))
        tags$p(class = "note", "Exploratory comparison: the null model changed; the observed counts did not.")
    )
  })
  
  output$comparison <- renderPlot({
    s <- draw()
    O <- if (!is.null(s)) s$observed
    phat <- if (length(O)) O / sum(O)
    p0 <- if (null()$ok) null()$p
    q <- if (isTRUE(input$show_actual) && actual()$ok) actual()$p
    E <- expected()
    
    labels <- cats()
    x <- seq_along(labels)
    prob_max <- min(1.06, 1.13 * max(c(.10, p0, q, phat)))
    
    par(mfrow = if (par("din")[1L] < 7.9) c(3, 1) else c(1, 3))
    par(mar = c(2.65, 4.15, 2.8, .8), cex = 1, col.axis = ink, col.lab = ink)
    
    panel <- function(title, ylab, ymax) {
      plot(0, 0, type = "n", xlim = c(.48, length(x) + .52), ylim = c(0, ymax),
           xaxs = "i", yaxs = "i", axes = FALSE, xlab = "", ylab = ylab,
           main = title, cex.main = 1.03)
      abline(h = axTicks(2), col = "#E3ECF4")
      axis(1, at = x, labels = labels, tck = -.014)
      axis(2, las = 1, tck = -.014)
      box(bty = "l")
    }
    
    hint <- function(y, label) {
      text(mean(x), .72 * y, label, cex = .83, col = "#536880")
    }
    
    panel("Theoretical distribution", "Probability", prob_max)
    if (length(p0)) rect(x - .29, 0, x + .29, p0, col = null_color, border = NA)
    if (length(q)) points(x, q, pch = 23, bg = "white", col = actual_color, lwd = 2, cex = 1.35)
    if (!length(p0)) hint(prob_max, "Enter a valid null model")
    
    panel("Sampled proportions", "Proportion", prob_max)
    if (length(phat)) rect(x - .29, 0, x + .29, phat, col = obs_color, border = NA)
    if (length(p0)) segments(x - .34, p0, x + .34, p0, col = null_color, lwd = 3)
    if (!length(phat)) hint(prob_max, "Take a sample to show proportions")
    
    count_max <- 1.13 * max(c(1, E, O))
    panel("Observed vs. expected counts", "Count", count_max)
    if (length(O)) rect(x - .36, 0, x - .025, O, col = obs_color, border = NA)
    if (length(E)) rect(x + .025, 0, x + .36, E, col = null_color, border = NA)
    if (!length(O) && length(E)) hint(count_max, "Expected counts before sampling")
  }, res = 96, execOnResize = TRUE,
  alt = "Theoretical probabilities, observed proportions, and observed versus expected counts by category.")
  
  output$contributions <- renderUI({
    d <- result()
    if (is.null(d)) {
      return(tags$p("Take a sample with a valid null model to see the contributions."))
    }
    maximum <- max(d$contribution)
    
    tagList(
      tags$p("Each contribution is (observed \u2212 expected)\u00b2 / expected."),
      tags$table(class = "table table-condensed",
                 tags$thead(tags$tr(lapply(c("Category", "Observed", "Expected", "Contribution"),
                                           function(x) tags$th(scope = "col", x)))),
                 tags$tbody(lapply(seq_along(d$observed), function(i) {
                   tags$tr(class = if (d$contribution[i] == maximum) "max-contribution" else NULL,
                           tags$th(scope = "row", cats()[i]), tags$td(d$observed[i]),
                           tags$td(fmt(d$expected[i])), tags$td(fmt(d$contribution[i])))
                 }))),
      tags$p(class = "note", "Highlighted: largest contribution (ties included)."),
      tags$p(class = "note",
             "Under the null model, the p-value is the probability of a statistic at least as large as the one observed. The chi-square curve approximates that probability. It is not the probability that the null model is true.")
    )
  })
  
  output$reference <- renderPlot({
    d <- result()
    par(mar = c(4.15, 4.25, 2.95, 1), col.axis = ink, col.lab = ink)
    if (is.null(d)) {
      plot.new()
      text(.5, .54, "The reference curve appears after sampling.", col = ink)
      return(invisible(NULL))
    }
    
    df <- d$df
    base_max <- qchisq(.999, df)
    # An extremely large statistic should not flatten the reference curve.
    on_scale <- is.finite(d$X2) && d$X2 <= 2.5 * base_max
    xmax <- if (on_scale) max(base_max, 1.12 * d$X2) else base_max
    xmin <- if (df == 1L) .0001 else 0
    x <- seq(xmin, xmax, length.out = 900)
    ymax <- 1.12 * dchisq(if (df == 1L) .06 else max(df - 2, 0), df)
    
    plot(x, dchisq(x, df), type = "n", xlim = c(0, xmax), ylim = c(0, ymax),
         xaxs = "i", yaxs = "i", xlab = expression(chi^2), ylab = "Density",
         main = sprintf("Chi-square reference | df = %d", df))
    
    if (on_scale) {
      from <- max(xmin, d$X2)
      tx <- c(from, x[x > from])
      polygon(c(tx[1L], tx, xmax), c(0, dchisq(tx, df), 0),
              col = "#F6BC81", border = NA)
    }
    
    lines(x, dchisq(x, df), col = null_color, lwd = 3)
    if (on_scale) {
      abline(v = d$X2, col = obs_color, lwd = 2, lty = 2)
      legend("topright",
             legend = c(paste("Observed X\u00b2 =", fmt(d$X2)), "Right-tail p-value"),
             col = c(obs_color, "#E59A53"), lwd = c(2, 5), lty = c(2, 1),
             bty = "n", cex = .84)
    } else {
      arrows(.82 * xmax, .73 * ymax, .98 * xmax, .73 * ymax,
             col = obs_color, lwd = 2, length = .10)
      text(.97 * xmax, .82 * ymax, paste("Observed X\u00b2 =", fmt(d$X2)),
           adj = 1, col = obs_color, cex = .85)
      mtext("The right tail starts off the chart.", side = 3, line = .15, cex = .78)
    }
    
    if (df == 1L) mtext("Density rises without bound at 0; top clipped.",
                        side = 1, line = 3.1, cex = .73)
  }, res = 96,
  alt = "Chi-square reference density with the observed statistic and the right-tail p-value.")
}

shinyApp(ui, server)