library(shiny)

make_deck <- function() {
  deck <- expand.grid(
    rank = c("A", 2:10, "J", "Q", "K"),
    suit = c("♠", "♥", "♦", "♣"),
    stringsAsFactors = FALSE
  )
  
  deck$is_heart <- deck$suit == "♥"
  deck[sample(nrow(deck)), ]
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      .card-panel {
        text-align: center;
        margin: 15px 0;
      }
      .playing-card {
        width: 150px;
        height: 205px;
        margin: 10px auto;
        padding: 12px;
        border: 3px solid #222;
        border-radius: 12px;
        background: white;
        box-shadow: 0 4px 10px rgba(0, 0, 0, 0.18);
      }
      .card-rank {
        text-align: left;
        font-size: 38px;
        font-weight: bold;
        line-height: 1;
      }
      .card-suit {
        font-size: 82px;
        line-height: 1.35;
      }
      .probability {
        font-size: 22px;
        font-weight: bold;
        margin: 12px 0;
      }
      .btn {
        min-height: 44px;
        margin-right: 8px;
      }
    "))
  ),
  
  titlePanel("Probability the Next Card Is a Heart"),
  
  sidebarLayout(
    sidebarPanel(
      actionButton("next_card", "Select next card", class = "btn-primary"),
      actionButton("clear", "Clear and reshuffle"),
      
      div(class = "card-panel", uiOutput("selected_card")),
      div(class = "probability", textOutput("current_probability")),
      textOutput("draw_status")
    ),
    
    mainPanel(
      plotOutput("probability_plot", height = "600px")
    )
  )
)

server <- function(input, output, session) {
  
  state <- reactiveValues(
    deck = make_deck(),
    cards_drawn = 0,
    last_card = NULL,
    history = data.frame(
      card_number = 0L,
      probability_next_heart = 13 / 52
    )
  )
  
  observeEvent(input$next_card, {
    if (state$cards_drawn == 52) {
      showNotification("All 52 cards have been selected.")
      return()
    }
    
    state$cards_drawn <- state$cards_drawn + 1
    state$last_card <- state$deck[state$cards_drawn, , drop = FALSE]
    
    hearts_drawn <- sum(state$deck$is_heart[seq_len(state$cards_drawn)])
    cards_remaining <- 52 - state$cards_drawn
    hearts_remaining <- 13 - hearts_drawn
    next_probability <- if (cards_remaining > 0) {
      hearts_remaining / cards_remaining
    } else {
      NA_real_
    }
    
    state$history <- rbind(
      state$history,
      data.frame(
        card_number = state$cards_drawn,
        probability_next_heart = next_probability
      )
    )
  })
  
  observeEvent(input$clear, {
    state$deck <- make_deck()
    state$cards_drawn <- 0
    state$last_card <- NULL
    state$history <- data.frame(
      card_number = 0L,
      probability_next_heart = 13 / 52
    )
  })
  
  output$selected_card <- renderUI({
    if (is.null(state$last_card)) {
      return(p("No card selected"))
    }
    
    card <- state$last_card
    card_color <- if (card$suit %in% c("♥", "♦")) "#C62828" else "#111111"
    
    div(
      class = "playing-card",
      style = paste0("color: ", card_color, ";"),
      div(class = "card-rank", card$rank),
      div(class = "card-suit", card$suit)
    )
  })
  
  output$current_probability <- renderText({
    hearts_drawn <- if (state$cards_drawn == 0) {
      0
    } else {
      sum(state$deck$is_heart[seq_len(state$cards_drawn)])
    }
    cards_remaining <- 52 - state$cards_drawn
    hearts_remaining <- 13 - hearts_drawn
    
    if (cards_remaining == 0) {
      return("No cards remain in the deck")
    }
    
    sprintf(
      "Probability next card is a heart: %.3f (%d/%d)",
      hearts_remaining / cards_remaining,
      hearts_remaining,
      cards_remaining
    )
  })
  
  output$draw_status <- renderText({
    paste0("Cards selected: ", state$cards_drawn, " of 52")
  })
  
  output$probability_plot <- renderPlot({
    history <- state$history
    
    plot(
      c(0, 52),
      c(0, 1),
      type = "n",
      xaxs = "i",
      yaxs = "i",
      xlab = "Number of cards selected",
      ylab = "Probability next card is a heart",
      main = "Probability of a Heart on the Next Draw"
    )
    
    grid(col = "gray85")
    abline(h = 0.25, col = "#C62828", lty = 2, lwd = 2)
    
    lines(
      history$card_number,
      history$probability_next_heart,
      col = "#1565C0",
      lwd = 2
    )
    points(
      history$card_number,
      history$probability_next_heart,
      col = "#1565C0",
      pch = 19
    )
    
    if (state$cards_drawn == 0) {
      text(26, 0.5, "Select the first card to begin", col = "gray40")
    }
    
    legend(
      "topleft",
      legend = c("Next-card probability", "Initial probability = 0.25"),
      col = c("#1565C0", "#C62828"),
      lty = c(1, 2),
      lwd = 2,
      bg = "white"
    )
  }, res = 96)
}

shinyApp(ui, server)
