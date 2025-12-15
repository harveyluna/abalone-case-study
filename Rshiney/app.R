# app.R - Abalone Distributions Dashboard

library(shiny)
library(tidyverse)
library(plotly)

# ============================================================================
# LOAD DATA
# ============================================================================

abalone <- read_csv("train2.csv", show_col_types = FALSE) %>%
  mutate(Sex = factor(Sex))

# ============================================================================
# UI
# ============================================================================

ui <- fluidPage(
  
  titlePanel("Abalone Age - Distributions"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      selectInput("hist_var", "Variable:",
                  choices = c("Age", "Weight", "Shell Weight", "Shucked Weight",
                              "Viscera Weight", "Length", "Diameter", "Height"),
                  selected = "Age"),
      
      sliderInput("bins", "Number of Bins:", min = 10, max = 50, value = 30),
      
      checkboxGroupInput("sex_filter", "Filter by Sex:",
                         choices = c("M", "F", "I"),
                         selected = c("M", "F", "I")),
      
      checkboxInput("facet_sex", "Facet by Sex", value = FALSE)
    ),
    
    mainPanel(
      width = 9,
      
      plotlyOutput("histogram", height = "400px"),
      
      hr(),
      
      plotOutput("heatmap", height = "400px")
    )
  )
)

# ============================================================================
# SERVER
# ============================================================================

server <- function(input, output, session) {
  
  # Filtered data
  filtered_data <- reactive({
    abalone %>%
      filter(Sex %in% input$sex_filter)
  })
  
  # Histogram
  output$histogram <- renderPlotly({
    df <- filtered_data()
    
    if (input$facet_sex) {
      p <- ggplot(df, aes(x = .data[[input$hist_var]], fill = Sex)) +
        geom_histogram(bins = input$bins, color = "white", alpha = 0.7) +
        facet_wrap(~Sex) +
        scale_fill_manual(values = c("F" = "pink", "I" = "lightgreen", "M" = "lightblue"))
    } else {
      p <- ggplot(df, aes(x = .data[[input$hist_var]], fill = Sex)) +
        geom_histogram(bins = input$bins, color = "white", alpha = 0.7) +
        scale_fill_manual(values = c("F" = "pink", "I" = "lightgreen", "M" = "lightblue"))
    }
    
    p <- p + 
      labs(title = paste("Distribution of", input$hist_var),
           x = input$hist_var, y = "Count") +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Correlation Heatmap
  output$heatmap <- renderPlot({
    filtered_data() %>%
      select(Age, Length, Diameter, Height, Weight, 
             `Shucked Weight`, `Viscera Weight`, `Shell Weight`) %>%
      cor() %>%
      as.data.frame() %>%
      rownames_to_column("Var1") %>%
      pivot_longer(-Var1, names_to = "Var2", values_to = "Cor") %>%
      ggplot(aes(Var1, Var2, fill = Cor)) +
      geom_tile() +
      geom_text(aes(label = round(Cor, 2)), size = 4) +
      scale_fill_gradient2(low = "blue", mid = "white", high = "red", midpoint = 0) +
      labs(title = "Correlation Heatmap", x = "", y = "") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })
}

# ============================================================================
# RUN
# ============================================================================

shinyApp(ui = ui, server = server)

