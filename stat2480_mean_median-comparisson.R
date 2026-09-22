library(shiny)
library(plotly)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background-color: #f7f7f7;
      }
      .main-panel {
        max-width: 1000px;
        margin: 0 auto;
        padding: 12px;
      }
      .instructions {
        font-size: 18px;
        margin-bottom: 8px;
      }
      .stat-box {
        display: inline-block;
        min-width: 150px;
        padding: 10px 14px;
        margin: 4px 8px 8px 0;
        border: 1px solid #cccccc;
        border-radius: 8px;
        background: white;
        font-size: 18px;
      }
      .controls {
        margin-top: 8px;
        margin-bottom: 8px;
      }
      .btn {
        min-height: 44px;
        min-width: 100px;
        font-size: 16px;
        margin-right: 8px;
      }
    ")),
    
    # Capture a mouse click or touchscreen tap anywhere inside the Plotly
    # plotting rectangle and send its x/y coordinates back to Shiny.
    tags$script(HTML("
      (function() {
        let lastSent = {time: 0, x: null, y: null};

        function plotlyGraph() {
          const root = document.getElementById('data_plot');
          if (!root) return null;

          // In a Shiny app, #data_plot may be the Plotly graph itself.
          // Some Plotly versions instead place the graph one level below it.
          if (root._fullLayout) return root;
          return root.querySelector('.js-plotly-plot');
        }

        function clientPoint(event) {
          if (event.changedTouches && event.changedTouches.length > 0) {
            return {
              x: event.changedTouches[0].clientX,
              y: event.changedTouches[0].clientY
            };
          }

          if (Number.isFinite(event.clientX) && Number.isFinite(event.clientY)) {
            return {x: event.clientX, y: event.clientY};
          }

          return null;
        }

        function registerPoint(event) {
          const gd = plotlyGraph();
          const point = clientPoint(event);
          if (!gd || !gd._fullLayout || !point) return;

          const xa = gd._fullLayout.xaxis;
          const ya = gd._fullLayout.yaxis;
          if (!xa || !ya) return;

          const rect = gd.getBoundingClientRect();
          const px = point.x - rect.left;
          const py = point.y - rect.top;

          const insideX = px >= xa._offset && px <= xa._offset + xa._length;
          const insideY = py >= ya._offset && py <= ya._offset + ya._length;
          if (!insideX || !insideY) return;

          const x = xa.p2d(px - xa._offset);
          const y = ya.p2d(py - ya._offset);
          if (!Number.isFinite(x) || !Number.isFinite(y)) return;
          if (x < 0 || x > 100) return;

          // A touchscreen can emit touchend, pointerup, and click for one tap.
          // Ignore only those near-identical follow-up events.
          const now = Date.now();
          const duplicate = now - lastSent.time < 600 &&
            Math.abs(point.x - lastSent.x) < 5 &&
            Math.abs(point.y - lastSent.y) < 5;
          if (duplicate) return;

          lastSent = {time: now, x: point.x, y: point.y};

          Shiny.setInputValue(
            'graph_tap',
            {x: x, y: y, nonce: Math.random()},
            {priority: 'event'}
          );
        }

        // Capture-phase listeners work even when Plotly handles the event first.
        document.addEventListener('pointerup', registerPoint, true);
        document.addEventListener('touchend', registerPoint, {capture: true, passive: true});
        document.addEventListener('click', registerPoint, true);
      })();
    "))
  ),
  
  div(
    class = "main-panel",
    
    h2("Mean vs. Median"),
    
    div(
      class = "instructions",
      "Tap or click anywhere in the graph to add an observation. ",
      "Only the horizontal position matters."
    ),
    
    div(
      class = "controls",
      actionButton("undo", "Undo"),
      actionButton("clear", "Clear all")
    ),
    
    uiOutput("statistics"),
    
    plotlyOutput("data_plot", height = "520px")
  )
)

server <- function(input, output, session) {
  
  values <- reactiveVal(
    data.frame(
      x = numeric(0),
      y = numeric(0)
    )
  )
  
  observeEvent(input$graph_tap, {
    dat <- values()
    
    new_point <- data.frame(
      x = max(0, min(100, input$graph_tap$x)),
      y = max(0, min(1, input$graph_tap$y))
    )
    
    values(rbind(dat, new_point))
  })
  
  observeEvent(input$undo, {
    dat <- values()
    
    if (nrow(dat) > 0) {
      values(dat[-nrow(dat), , drop = FALSE])
    }
  })
  
  observeEvent(input$clear, {
    values(data.frame(x = numeric(0), y = numeric(0)))
  })
  
  output$statistics <- renderUI({
    dat <- values()
    
    if (nrow(dat) == 0) {
      return(
        div(
          div(class = "stat-box", "Mean: —"),
          div(class = "stat-box", "Median: —"),
          div(class = "stat-box", "n = 0")
        )
      )
    }
    
    div(
      div(
        class = "stat-box",
        tags$span(style = "color: blue; font-weight: 700;", "Mean: "),
        sprintf("%.2f", mean(dat$x))
      ),
      div(
        class = "stat-box",
        tags$span(style = "color: red; font-weight: 700;", "Median: "),
        sprintf("%.2f", median(dat$x))
      ),
      div(
        class = "stat-box",
        paste0("n = ", nrow(dat))
      )
    )
  })
  
  output$data_plot <- renderPlotly({
    dat <- values()
    
    p <- plot_ly(source = "touch_data")
    
    if (nrow(dat) > 0) {
      p <- p |>
        add_markers(
          data = dat,
          x = ~x,
          y = ~y,
          marker = list(
            size = 13,
            color = "#555555"
          ),
          hovertemplate = "x = %{x:.2f}<extra></extra>",
          showlegend = FALSE
        )
      
      x_mean <- mean(dat$x)
      x_median <- median(dat$x)
      
      p <- p |>
        add_segments(
          x = x_mean, xend = x_mean,
          y = 0, yend = 1,
          line = list(color = "blue", width = 4),
          hoverinfo = "skip",
          inherit = FALSE,
          showlegend = FALSE
        ) |>
        add_segments(
          x = x_median, xend = x_median,
          y = 0, yend = 1,
          line = list(color = "red", width = 4),
          hoverinfo = "skip",
          inherit = FALSE,
          showlegend = FALSE
        )
    }
    
    p |>
      layout(
        margin = list(l = 45, r = 25, t = 20, b = 60),
        xaxis = list(
          title = "Observation",
          range = c(0, 100),
          fixedrange = TRUE,
          tickmode = "linear",
          dtick = 10,
          zeroline = FALSE
        ),
        yaxis = list(
          title = "",
          range = c(0, 1),
          fixedrange = TRUE,
          showticklabels = FALSE,
          ticks = "",
          zeroline = FALSE
        ),
        plot_bgcolor = "white",
        paper_bgcolor = "rgba(0,0,0,0)",
        hovermode = "closest",
        dragmode = FALSE,
        annotations = if (nrow(dat) == 0) {
          list(list(
            x = 50,
            y = 0.5,
            text = "Tap anywhere to add the first observation",
            showarrow = FALSE,
            font = list(size = 18, color = "#777777")
          ))
        } else {
          list()
        }
      ) |>
      config(
        displayModeBar = FALSE,
        scrollZoom = FALSE,
        doubleClick = FALSE,
        responsive = TRUE
      )
  })
}

shinyApp(ui, server)
