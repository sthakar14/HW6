#install.packages("macleish")
library(macleish)
data("whately_2015", package = "macleish")
data("orchard_2015", package = "macleish")

# Shiny app to explore MacLeish 2015 weather data
# Save as app.R and run with: shiny::runApp('.') or runApp('path/to/app')

library(shiny)
library(dplyr)
library(lubridate)
library(ggplot2)
library(plotly)
library(macleish) # install.packages('macleish') if needed

ui <- fluidPage(
  titlePanel("MacLeish Field Station — 2015 Weather Explorer"),
  sidebarLayout(
    sidebarPanel(
      selectInput(
        inputId = "station",
        label = "Weather station:",
        choices = c("Whately (2015)" = "whately_2015",
                    "Orchard (2015)" = "orchard_2015"),
        selected = "whately_2015"
      ),
      uiOutput("date_ui"),
      uiOutput("var_ui"),
      width = 3
    ),
    mainPanel(
      plotlyOutput("ts_plot", height = "600px"),
      br(),
      verbatimTextOutput("summary"),
      width = 9
    )
  )
)

server <- function(input, output, session) {
  # Reactive: selected dataset (data frame from package)
  df_sel <- reactive({
    if (input$station == "whately_2015") {
      whately_2015
    } else {
      orchard_2015
    }
  })
  
  # Update date range UI based on selected station's available dates
  output$date_ui <- renderUI({
    df <- df_sel()
    rng_min <- as.Date(min(df$when, na.rm = TRUE))
    rng_max <- as.Date(max(df$when, na.rm = TRUE))
    dateRangeInput(
      inputId = "date_range",
      label = "Date range:",
      start = rng_min,
      end = rng_max,
      min = rng_min,
      max = rng_max
    )
  })
  
  # Update variable choices based on dataset columns (exclude the 'when' column)
  output$var_ui <- renderUI({
    df <- df_sel()
    vars <- names(df)
    vars <- vars[vars != "when"]
    selectInput(
      inputId = "variable",
      label = "Variable to plot:",
      choices = vars,
      selected = ifelse("temperature" %in% vars, "temperature", vars[1])
    )
  })
  
  # Filtered data according to date range
  df_filtered <- reactive({
    req(input$date_range)
    df <- df_sel()
    df %>%
      filter(as.Date(when) >= input$date_range[1], as.Date(when) <= input$date_range[2])
  })
  
  # Time series plot
  output$ts_plot <- renderPlotly({
    req(input$variable)
    df <- df_filtered()
    p <- ggplot(df, aes(x = when, y = .data[[input$variable]])) +
      geom_line() +
      labs(
        x = "Date/time",
        y = input$variable,
        title = paste0("", gsub("_", " ", input$station), " — ", input$variable)
      ) +
      theme_minimal()
    
    
    
    ggplotly(p, tooltip = c("x", "y")) %>% layout(hovermode = "x unified")
  })
  
  output$summary <- renderPrint({
    df <- df_filtered()
    cat("Rows shown:", nrow(df), "\n")
    if (nrow(df) > 0 && !is.null(input$variable)) {
      vec <- df[[input$variable]]
      summary(vec)
    }
  })
}

shinyApp(ui, server)

