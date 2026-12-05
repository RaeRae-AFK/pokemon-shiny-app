# Option 2 user interface: Do legendary Pokémon change which types rank highest?
# This file goes with server.R in the same folder, plus pokemon.csv.
# Written in the same shinyUI() style as the class sample.

library(shiny)

# Stat choices shown to the user (the server uses the same column names)
stat_choices <- c(
  "Total base stats" = "base_total",
  "HP"               = "hp",
  "Attack"           = "attack",
  "Defense"          = "defense",
  "Sp. Attack"       = "sp_attack",
  "Sp. Defense"      = "sp_defense",
  "Speed"            = "speed"
)

# Primary types from the data (must match the server's type choices)
type_choices <- c("bug", "dark", "dragon", "electric", "fairy", "fighting", "fire",
                  "flying", "ghost", "grass", "ground", "ice", "normal", "poison",
                  "psychic", "rock", "steel", "water")

shinyUI(fluidPage(

  # Application title
  titlePanel("Pokémon Stats: Who Is Strong, and Who Is Rare?"),

  sidebarLayout(
    sidebarPanel(
      # Input 1: selectInput for which stat to explore
      selectInput("stat", "Stat to explore:",
                  choices = stat_choices, selected = "base_total"),

      # Input 2: sliderInput for the number of histogram bins
      sliderInput("bins", "Number of histogram bins:",
                  min = 5, max = 60, value = 25, step = 1),

      # Input 3: numericInput for a minimum total base stat filter
      numericInput("minTotal", "Minimum total base stats:",
                   value = 0, min = 0),

      # Input 4: checkboxInput to include or drop legendary Pokémon
      checkboxInput("includeLegend", "Include legendary Pokémon", value = TRUE),

      # Input 5: radioButtons to compare all types or focus on one
      radioButtons("view", "Type view:",
                   choices = c("Compare all types", "Focus on one type")),

      # conditionalPanel: the type picker only appears for "Focus on one type"
      conditionalPanel(
        condition = "input.view == 'Focus on one type'",
        selectInput("typeChoice", "Choose a primary type:",
                    choices = type_choices, selected = "fire")
      ),

      helpText("Legendary Pokémon are rare, so the filters change the story a lot.")
    ),

    # Main panel with one tab per part of the story
    mainPanel(
      tabsetPanel(
        tabPanel("Story",
                 uiOutput("storyText")),
        tabPanel("Stat Distribution",
                 plotOutput("histPlot")),
        tabPanel("Types",
                 plotOutput("typePlot")),
        tabPanel("Legendaries",
                 plotOutput("legendPlot"),
                 tableOutput("legendTable")),
        tabPanel("About",
                 uiOutput("aboutText"))
      )
    )
  )
))
