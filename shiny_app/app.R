# ----- Install & Load Libraries -----
# install.packages(c("shiny", "shinydashboard", "tidyverse", "tidymodels", "GGally", "plotly", "corrplot", "reshape2", "skimr", "ranger"))

required_packages <- c(
  "shiny", "shinydashboard", "tidyverse", "tidymodels",
  "GGally", "plotly", "corrplot", "reshape2", "skimr", "ranger"
)

# Install any packages that are not already installed
installed_packages <- rownames(installed.packages())
for(pkg in required_packages){
  if(!pkg %in% installed_packages){
    install.packages(pkg, dependencies = TRUE)
  }
}




library(shiny)
library(shinydashboard)
library(tidyverse)
library(tidymodels)
library(GGally)
library(plotly)
library(corrplot)
library(reshape2)
library(skimr)

# ----- Load Data -----
hdata <- read_csv("../data/processed/happiness_filled.csv")

# ----- Load / Fit Model -----
set.seed(123)
final_rf <- rand_forest(mtry = 3, trees = 500) %>%
  set_engine("ranger") %>%
  set_mode("regression") %>%
  fit(happiness ~ gdp + social + health + freedom + generosity + corruption, data = hdata)

# ----- Precompute Latest Year & Top Country -----
latest_year <- max(hdata$year)
top_country <- hdata %>% 
  filter(year == latest_year) %>%
  arrange(desc(happiness)) %>%
  slice(1) %>%
  pull(country)

# ----- UI -----
ui <- dashboardPage(
  dashboardHeader(title = "Happiness Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Country Analysis", tabName = "trend", icon = icon("line-chart")),
      menuItem("EDA", tabName = "eda", icon = icon("chart-bar")),
      menuItem("Prediction", tabName = "predict", icon = icon("calculator"))
    )
  ),
  dashboardBody(
    tabItems(
      
      # ----- Trend Tab -----
      tabItem(tabName = "trend",
              fluidRow(
                box(width = 6, selectInput("country", "Select Country:", choices = unique(hdata$country))),
                box(width = 6, h4(paste("Happiest Country in", latest_year, ":", top_country)))
              ),
              fluidRow(
                box(width = 12, plotOutput("trendPlot"))
              )
      ),
      
      # ----- EDA Tab -----
      tabItem(tabName = "eda",
              fluidRow(
                box(width = 6, plotOutput("corPlot")),
                box(width = 6, plotlyOutput("interactiveGDP"))
              ),
              fluidRow(
                box(width = 6, plotOutput("healthPlot")),
                box(width = 6, plotOutput("freedomPlot"))
              ),
              fluidRow(
                box(width = 6, plotOutput("socialPlot")),
                box(width = 6, plotOutput("corruptionPlot"))
              ),
              fluidRow(
                box(width = 6, plotOutput("generosityPlot")),
                box(width = 12, plotOutput("ggpairsPlot", height = "800px"))
              )
      ),
      
      # ----- Prediction Tab -----
      tabItem(tabName = "predict",
              fluidRow(
                box(width = 4,
                    numericInput("gdp", "GDP", 1, 0, 2),
                    numericInput("social", "Social Support", 1, 0, 2),
                    numericInput("health", "Health", 1, 0, 2)
                ),
                box(width = 4,
                    numericInput("freedom", "Freedom", 1, 0, 2),
                    numericInput("generosity", "Generosity", 0, -1, 2),
                    numericInput("corruption", "Corruption", 0.2, 0, 1)
                ),
                box(width = 4,
                    actionButton("go", "Predict Happiness"),
                    h3(textOutput("predOut"))
                )
              )
      )
    )
  )
)

# ----- Server -----
server <- function(input, output) {
  
  # ----- Trend Chart -----
  output$trendPlot <- renderPlot({
    hdata %>%
      filter(country == input$country) %>%
      ggplot(aes(year, happiness)) +
      geom_line(size = 1.2, color = "steelblue") +
      geom_point(size = 2) +
      labs(title = paste("Happiness Trend -", input$country),
           x = "Year", y = "Happiness Score") +
      theme_minimal()
  })
  
  # ----- Correlation Heatmap -----
  output$corPlot <- renderPlot({
    cor_matrix <- hdata %>%
      select(happiness, gdp, social, health, freedom, generosity, corruption) %>%
      cor(use = "complete.obs")
    corrplot(cor_matrix, method = "color", type = "full",
             tl.col = "black", tl.cex = 0.8, tl.srt = 45, addCoef.col = "black")
  })
  
  # ----- Interactive GDP vs Happiness -----
 # output$interactiveGDP <- renderPlotly({
  #  p <- ggplot(hdata, aes(gdp, happiness, color = region, text = country)) +
   #   geom_point(size = 2, alpha = 0.7) +
    #  geom_smooth(method = "lm", se = FALSE, color = "black") +
     # labs(title = "GDP vs Happiness") +
      #theme_minimal()
    #ggplotly(p, tooltip = "text")
  #})
  
  # ----- Other Scatter Plots -----
  output$healthPlot <- renderPlot({
    ggplot(hdata, aes(health, happiness, color = region)) +
      geom_point(alpha = 0.6) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      labs(title = "Health vs Happiness", x = "Healthy Life Expectancy", y = "Happiness Score") +
      theme_minimal()
  })
  
  output$freedomPlot <- renderPlot({
    ggplot(hdata, aes(freedom, happiness, color = region)) +
      geom_point(alpha = 0.6) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      labs(title = "Freedom vs Happiness") +
      theme_minimal()
  })
  
  output$socialPlot <- renderPlot({
    ggplot(hdata, aes(social, happiness, color = region)) +
      geom_point(alpha = 0.6) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      labs(title = "Social Support vs Happiness") +
      theme_minimal()
  })
  
  output$corruptionPlot <- renderPlot({
    ggplot(hdata, aes(corruption, happiness, color = region)) +
      geom_point(alpha = 0.6) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      labs(title = "Corruption vs Happiness") +
      theme_minimal()
  })
  
  output$generosityPlot <- renderPlot({
    ggplot(hdata, aes(generosity, happiness, color = region)) +
      geom_point(alpha = 0.6) +
      geom_smooth(method = "lm", se = FALSE, color = "black") +
      labs(title = "Generosity vs Happiness") +
      theme_minimal()
  })
  
  # ----- Pairwise Relationships -----
  output$ggpairsPlot <- renderPlot({
    ggpairs(
      hdata,
      columns = c("happiness", "gdp", "social", "health",
                  "freedom", "generosity", "corruption"),
      aes(color = region, alpha = 0.6),
      upper = list(continuous = wrap("cor", size = 2)),
      diag = list(continuous = "densityDiag"),
      lower = list(continuous = "points")
    )
  })
  
  # ----- Prediction -----
  observeEvent(input$go, {
    new <- tibble(
      gdp = input$gdp,
      social = input$social,
      health = input$health,
      freedom = input$freedom,
      generosity = input$generosity,
      corruption = input$corruption
    )
    
    pred <- predict(final_rf, new) %>% pull(.pred)
    output$predOut <- renderText(round(pred, 3))
  })
}

# ----- Run App -----
shinyApp(ui, server)
