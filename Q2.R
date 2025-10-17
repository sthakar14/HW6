library(shiny)
library(ggplot2)
library(dplyr)
library(palmerpenguins)
library(shinythemes)
library(DT)


# available numeric attributes in penguins
num_vars <- c(
  "bill_length_mm" = "bill_length_mm",
  "bill_depth_mm"  = "bill_depth_mm",
  "flipper_length_mm" = "flipper_length_mm",
  "body_mass_g" = "body_mass_g"
)

ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("Palmer Penguins — Measurements Explorer"),
  sidebarLayout(
    sidebarPanel(
      #helpText("Filter penguins by species or sex (gender). Choose x and y attributes for a scatterplot."),
      radioButtons("filter_by", "Filter by:", choices = c("None", "Species", "Sex"), selected = "None"),
      uiOutput("filter_ui"),
      hr(),
      selectInput("xvar", "X variable:", choices = num_vars, selected = "bill_length_mm"),
      selectInput("yvar", "Y variable:", choices = num_vars, selected = "flipper_length_mm"),
      checkboxInput("jitter", "Jitter points", value = TRUE),
      checkboxInput("show_smooth", "Show trend line (loess)", value = FALSE),
      radioButtons("color_by", "Color points by:", choices = c("None", "Species", "Sex"), selected = "Species"),
      hr(),
      width = 3
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Scatterplot", plotOutput("scatter", height = "600px")),
        tabPanel("Data table", verbatimTextOutput("n_rows"), DT::dataTableOutput("table")),
        tabPanel("Notes", 
                 tags$ul(
                   tags$li("Data from the palmerpenguins package (Olsen et al.)."),
                   tags$li("Missing values are dropped for the chosen x/y variables.")
                 )
        )
      ),
      width = 9
    )
  )
)

server <- function(input, output, session) {
  
  # dynamic filter UI
  output$filter_ui <- renderUI({
    switch(input$filter_by,
           "None" = tags$em("No filter applied"),
           "Species" = selectInput("species", "Species:", choices = c("All", unique(na.omit(as.character(penguins$species)))), selected = "All"),
           "Sex" = selectInput("sex", "Sex:", choices = c("All", unique(na.omit(as.character(penguins$sex)))), selected = "All")
    )
  })
  
  # reactive filtered dataset
  peng_filtered <- reactive({
    req(input$xvar, input$yvar)
    
    df <- penguins %>%
      dplyr::select(species, sex, island, year, all_of(c(input$xvar, input$yvar))) %>%
      dplyr::rename(x = all_of(input$xvar), y = all_of(input$yvar)) %>%
      dplyr::filter(!is.na(x) & !is.na(y))
    
    if (input$filter_by == "Species" && !is.null(input$species) && input$species != "All") {
      df <- df %>% filter(species == input$species)
    }
    if (input$filter_by == "Sex" && !is.null(input$sex) && input$sex != "All") {
      df <- df %>% filter(sex == input$sex)
    }
    df
  })
  
  output$n_rows <- renderText({
    df <- peng_filtered()
    paste0("Rows shown: ", nrow(df))
  })
  
  output$scatter <- renderPlot({
    df <- peng_filtered()
    p <- ggplot(df, aes(x = x, y = y))
    
    # coloring
    if (input$color_by == "Species") {
      p <- p + aes(color = species)
    } else if (input$color_by == "Sex") {
      p <- p + aes(color = sex)
    }
    
    # points
    if (input$jitter) {
      p <- p + geom_jitter(width = 0.1, height = 0.1, size = 2, alpha = 0.8)
    } else {
      p <- p + geom_point(size = 2, alpha = 0.8)
    }
    
    # smoothing
    if (input$show_smooth) {
      p <- p + geom_smooth(method = "loess", se = TRUE)
    }
    
    p <- p + labs(
      x = names(num_vars)[which(num_vars == input$xvar)],
      y = names(num_vars)[which(num_vars == input$yvar)],
      color = ifelse(input$color_by == "None", NULL, input$color_by)
    ) + theme_minimal(base_size = 14)
    
    print(p)
  })
  
  # datatable
  output$table <- DT::renderDataTable({
    df <- peng_filtered()
    DT::datatable(df, options = list(pageLength = 10), rownames = FALSE)
  })
  
 
}

shinyApp(ui, server)
