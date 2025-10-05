library(shiny)
library(dplyr)
library(ggplot2)

# Initialize game components
suits <- c("Hearts", "Diamonds", "Clubs", "Spades")
ranks <- c(2:10, "J", "Q", "K", "A")
deck <- expand.grid(rank = ranks, suit = suits) %>%
  mutate(points = case_when(
    rank %in% 2:6 ~ 1,
    rank %in% 7:9 ~ 0,
    TRUE ~ -1  # 10/J/Q/K/A
  ))

shuffle_deck <- function() {
  deck[sample(nrow(deck)), ]
}

deal_hand <- function(deck, n = 5) {
  list(
    hand = head(deck, n),
    remaining = tail(deck, -n)
  )
}

# Card counting system
update_count <- function(hand, current_count) {
  current_count + sum(hand$points)
}

# Kelly Criterion
kelly_bet <- function(p, b = 1, bankroll) {
  f <- (p * (b + 1) - 1) / b
  max(0, min(f, 0.5)) * bankroll  # Conservative cap at 50%
}

ui <- fluidPage(
  titlePanel("Poker Simulator with Card Counting & Kelly Betting"),
  sidebarLayout(
    sidebarPanel(
      actionButton("deal", "Deal New Hand"),
      numericInput("bankroll", "Initial Bankroll:", 1000, min = 100),
      actionButton("bet", "Place Bet"),
      hr(),
      numericInput("sim_rounds", "Simulation Rounds:", 1000, min = 100),
      actionButton("simulate", "Run Simulation")
    ),
    mainPanel(
      h3("Current Hand"),
      tableOutput("hand"),
      textOutput("hand_eval"),
      hr(),
      h3("Game Status"),
      textOutput("count_status"),
      textOutput("bankroll_status"),
      plotOutput("card_dist"),
      hr(),
      h3("Simulation Results"),
      textOutput("sim_results")
    )
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(
    deck = shuffle_deck(),
    count = 0,
    bankroll = 1000
  )
  
  # Initialize bankroll from input
  observe({
    rv$bankroll <- input$bankroll
  })
  
  # Deal new hand
  observeEvent(input$deal, {
    dealt <- deal_hand(rv$deck)
    rv$count <- update_count(dealt$hand, rv$count)
    rv$deck <- dealt$remaining
    
    if(nrow(rv$deck) < 10) {
      rv$deck <- shuffle_deck()
      rv$count <- 0  # Reset count on reshuffle
    }
  })
  
  # Place bet
  observeEvent(input$bet, {
    req(rv$bankroll > 0)
    p <- ifelse(rv$count > 5, 0.52, ifelse(rv$count < -5, 0.48, 0.5))
    bet_size <- kelly_bet(p, bankroll = rv$bankroll)
    outcome <- rbinom(1, 1, p)
    rv$bankroll <- rv$bankroll + bet_size * (2 * outcome - 1)
    
    showNotification(paste('Bet placed! Outcome:', ifelse(outcome, 'Win', 'Lose')), type = 'message')
  })
  
  output$bankroll_status <- renderText({
    paste('Current bankroll: $', round(rv$bankroll, 2))
  })
  
  # Run simulation
  observeEvent(input$simulate, {
    req(input$sim_rounds > 0)
    results <- replicate(input$sim_rounds, {
      temp_deck <- shuffle_deck()
      temp_count <- 0
      temp_bankroll <- input$bankroll
      
      while(temp_bankroll > 0 && nrow(temp_deck) > 10) {
        dealt <- deal_hand(temp_deck)
        temp_count <- update_count(dealt$hand, temp_count)
        temp_deck <- dealt$remaining
        
        p <- ifelse(temp_count > 5, 0.52, ifelse(temp_count < -5, 0.48, 0.5))
        bet_size <- kelly_bet(p, bankroll = temp_bankroll)
        outcome <- rbinom(1, 1, p)
        temp_bankroll <- temp_bankroll + bet_size * (2 * outcome - 1)
        
        if(nrow(temp_deck) < 10) {
          temp_deck <- shuffle_deck()
          temp_count <- 0
        }
      }
      temp_bankroll
      showNotification('Simulation complete!', type = 'message')
    })
    
    output$sim_results <- renderText({
      paste("Simulation Results (", input$sim_rounds, "rounds):\n",
            "Average Final Bankroll:", round(mean(results), 2), "\n",
            "Win Rate:", round(mean(results > input$bankroll) * 100, 1), "%")
    })
  })
  
  # Output displays
  output$hand <- renderTable({
    req(input$deal)
    rv$deck[1:5, c("rank", "suit")]
  })
  
  output$hand_eval <- renderText({
    hand <- rv$deck[1:5, ]
    counts <- table(hand$rank)
    if(any(counts == 4)) return("Four of a Kind")
    if(any(counts == 3) && any(counts == 2)) return("Full House")
    if(length(unique(hand$suit)) == 1) return("Flush")
    if(any(counts == 3)) return("Three of a Kind")
    if(sum(counts == 2) == 2) return("Two Pair")
    if(any(counts == 2)) return("One Pair")
    "High Card"
  })
  
  output$count_status <- renderText({
    paste("Current Count:", rv$count, "\nRemaining Cards:", nrow(rv$deck))
  })
  
  output$bankroll_status <- renderText({
    paste("Current Bankroll: $", round(rv$bankroll, 2))
  })
  
  output$card_dist <- renderPlot({
    ggplot(rv$deck, aes(x = rank)) + 
      geom_bar(fill = "steelblue") +
      labs(title = "Remaining Card Distribution", x = "Rank", y = "Count")
  })
}

shinyApp(ui = ui, server = server)

# next: add MCMC simulator.