library(shiny)
library(caret)

ui <- fluidPage(
  titlePanel("App 2 — Iris Classifier Playground"),
  sidebarLayout(
    sidebarPanel(
      #widget 1
      sliderInput("train_frac", "Training fraction:", min = 0.5, max = 0.9, value = 0.7), 
      # widget 2
      selectInput("method", "Model method:", choices = c("rpart","knn","lda"), selected = "rpart"),
      # widget 3
      numericInput("seed", "Random seed:", value = 42, min = 1),
      # widget 4
      checkboxInput("show_conf", "Show confusion matrix", value = TRUE),   
      # widget 5
      actionButton("train", "Train model")                                                
    ),
    mainPanel(
      verbatimTextOutput("out"),
      tableOutput("confmat")
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$train, {
    set.seed(input$seed)
    idx <- createDataPartition(iris$Species, p = input$train_frac, list = FALSE)
    train <- iris[idx,]
    test  <- iris[-idx,]
    ctrl <- trainControl(method = "cv", number = 5)
    mod <- train(Species ~ ., data = train, method = input$method, trControl = ctrl)
    preds <- predict(mod, test)
    cm <- confusionMatrix(preds, test$Species)
    
    output$out <- renderPrint({
      cat("Model method:", input$method, "\n")
      print(mod)
      cat("\nAccuracy on test set:", round(cm$overall['Accuracy'],4), "\n")
    })
    
    output$confmat <- renderTable({
      if (input$show_conf) as.data.frame.matrix(cm$table) else NULL
    }, rownames = TRUE)
  })
}

shinyApp(ui, server)
