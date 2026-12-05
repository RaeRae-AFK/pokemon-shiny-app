# Pokémon Stats: Who Is Strong, and Who Is Rare?
# Place pokemon.csv in the same folder as this app.R file.
# Uses only shiny and base R, matching the sample code from class.

library(shiny)

df <- read.csv("pokemon.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")
df$is_legendary <- as.integer(df$is_legendary)

# Stat choices: the names users see on the left, the column names in the data
stat_choices <- c(
  "Total base stats" = "base_total",
  "HP"               = "hp",
  "Attack"           = "attack",
  "Defense"          = "defense",
  "Sp. Attack"       = "sp_attack",
  "Sp. Defense"      = "sp_defense",
  "Speed"            = "speed"
)

type_choices <- sort(unique(df$type1))

# Turn a column name (e.g. "sp_attack") into its display label (e.g. "Sp. Attack")
label_of <- function(col) names(stat_choices)[match(col, stat_choices)]

ui <- fluidPage(
  titlePanel("Pokémon Stats: Who Is Strong and Who Is Rare?"),
  
  sidebarLayout(
    sidebarPanel(
      # Input 1: selectInput
      selectInput("stat", "Stat to explore:",
                  choices = stat_choices, selected = "base_total"),
      
      # Input 2: sliderInput
      sliderInput("bins", "Number of histogram bins:",
                  min = 5, max = 60, value = 25, step = 1),
      
      # Input 3: numericInput
      numericInput("minTotal", "Minimum total base stats:",
                   value = 0, min = 0),
      
      # Input 4: checkboxInput
      checkboxInput("includeLegend", "Include legendary Pokémon", value = TRUE),
      
      # Input 5: radioButtons
      radioButtons("view", "Type view:",
                   choices = c("Compare all types", "Focus on one type")),
      
      # conditionalPanel: only shows the type picker when "Focus on one type" is chosen
      conditionalPanel(
        condition = "input.view == 'Focus on one type'",
        selectInput("typeChoice", "Choose a primary type:",
                    choices = type_choices, selected = "fire")
      ),
      
      helpText("Legendary Pokémon are rare, so the filters change the story a lot.")
    ),
    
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
)

server <- function(input, output, session) {
  
  # Shared filtered data used by several tabs
  filtered <- reactive({
    # If the minimum box is empty or invalid, treat it as 0
    min_total <- if (is.null(input$minTotal) || is.na(input$minTotal)) 0 else input$minTotal
    d <- df[df$base_total >= min_total, ]
    if (!input$includeLegend) d <- d[d$is_legendary == 0, ]
    d
  })
  
  # Story tab: numbers come from the data, so they update if the data changes
  output$storyText <- renderUI({
    n_all   <- nrow(df)
    n_leg   <- sum(df$is_legendary == 1)
    avg_leg <- round(mean(df$base_total[df$is_legendary == 1]), 1)
    avg_reg <- round(mean(df$base_total[df$is_legendary == 0]), 1)
    
    HTML(paste0(
      "<h3>Not every Pokémon is equal</h3>",
      "<p>Most Pokémon are ordinary, but a small group are legendary: rare, powerful, ",
      "and very hard to catch. This app asks how much stronger those rare Pokémon are, ",
      "and whether a Pokémon's primary type changes how strong it tends to be.</p>",
      "<p>The dataset has <b>", n_all, "</b> Pokémon, and <b>", n_leg,
      "</b> of them are legendary. On average, a legendary Pokémon has a total base stat of <b>",
      avg_leg, "</b>, compared with <b>", avg_reg, "</b> for a regular Pokémon.</p>",
      "<h3>How to explore</h3>",
      "<p><b>Stat Distribution</b> shows how a stat is spread across all Pokémon. ",
      "<b>Types</b> compares primary types, or zooms in on one type. ",
      "<b>Legendaries</b> puts rare and common Pokémon side by side.</p>",
      "<p>Try unchecking <i>Include legendary Pokémon</i>. A handful of very strong outliers ",
      "can pull an average far above what most Pokémon look like, so the averages shift.</p>"
    ))
  })
  
  # Tab 2: histogram of the chosen stat
  output$histPlot <- renderPlot({
    d <- filtered()
    req(nrow(d) > 0)
    vals <- d[[input$stat]]
    lab  <- label_of(input$stat)
    
    hist(vals, breaks = input$bins, col = "steelblue", border = "white",
         main = paste("Distribution of", lab, "across Pokémon"),
         xlab = lab, ylab = "Number of Pokémon")
    abline(v = mean(vals), col = "red", lwd = 2, lty = 2)
    legend("topright", legend = paste("Mean:", round(mean(vals), 1)),
           col = "red", lty = 2, lwd = 2, bty = "n")
  })
  
  # Tab 3: compare types, or show each Pokémon of one primary type
  output$typePlot <- renderPlot({
    d <- filtered()
    req(nrow(d) > 0)
    lab <- label_of(input$stat)
    par(mar = c(11, 4, 4, 2))
    
    if (input$view == "Compare all types") {
      avg <- tapply(d[[input$stat]], d$type1, mean)
      avg <- sort(avg, decreasing = TRUE)
      barplot(avg, las = 2, col = "tomato",
              main = paste("Average", lab, "by primary type"),
              xlab = "Primary type",
              ylab = paste("Average", lab))
    } else {
      sub <- d[d$type1 == input$typeChoice, ]
      req(nrow(sub) > 0)
      par(mar = c(11, 4, 4, 2))  # extra room for long Pokémon names
      vals <- sub[[input$stat]]
      names(vals) <- sub$name
      vals <- sort(vals, decreasing = TRUE)
      barplot(vals, las = 2, col = "orange", cex.names = 0.8,
              main = paste(lab, "of", input$typeChoice, "type Pokémon"),
              ylab = lab)
      mtext("Pokémon", side = 1, line = 9)  # axis label below the names
    }
  })
  
  # Tab 4: regular vs legendary boxplot
  output$legendPlot <- renderPlot({
    d <- filtered()
    req(nrow(d) > 0)
    lab <- label_of(input$stat)
    grp <- droplevels(factor(d$is_legendary, levels = c(0, 1),
                             labels = c("Regular", "Legendary")))
    
    boxplot(d[[input$stat]] ~ grp, col = "lightblue",
            main = paste(lab, ": regular vs legendary Pokémon"),
            ylab = lab)
  })
  
  # Tab 4: summary table under the boxplot
  output$legendTable <- renderTable({
    d <- filtered()
    req(nrow(d) > 0)
    grp <- ifelse(d$is_legendary == 1, "Legendary", "Regular")
    agg <- aggregate(d[[input$stat]], by = list(Group = grp),
                     FUN = function(x) round(mean(x), 1))
    names(agg)[2] <- paste("Average", label_of(input$stat))
    agg
  })
  
  # Tab 5: About (edit the placeholders before you submit)
  output$aboutText <- renderUI({
    HTML(paste0(
      "<h2>About this app</h2>",
      "<p>This app explores the Pokémon dataset from the Week 11 Shiny lab. It asks ",
      "whether legendary Pokémon are as much stronger as their rarity suggests, and whether ",
      "a primary type changes a Pokémon's stats.</p>",
      "<p>My name is <b>Rachel Chung</b> and I am a 3rd year Data Science student at Carleton University. ",
      "I am interested in data visualization, statistical analysis, and discovering patterns in data. This app explores Pokémon data through interactive visualizations and analyses, allowing users to uncover interesting trends and compare different Pokémon.</p>",
      "<p>Source data: the Pokémon CSV provided for the course DATA 2500.</p>",
      "<p>Open sourced on <a href='https://github.com/RaeRae-AFK/pokemon-shiny-app' target='_blank'>GitHub</a>.</p>"
    ))
  })
}

shinyApp(ui, server)
