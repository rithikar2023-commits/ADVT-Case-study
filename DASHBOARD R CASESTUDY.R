#23MID0205
library(shiny)
library(shinydashboard)
library(tidyverse)
library(ggplot2)
library(corrplot)
library(DT)

data <- read.csv("C:\\Users\\admin\\Downloads\\elem94_95.csv")

data$performance_score <- (data$math4 + data$story4) / 2
data$student_teacher_ratio <- data$enrol / data$staff
data$efficiency <- data$performance_score / data$exppp

# Clustering
set.seed(123)
k <- kmeans(data[, c("exppp","performance_score")], centers = 3)
data$cluster <- as.factor(k$cluster)

model <- lm(performance_score ~ exppp + lunch + student_teacher_ratio, data = data)

#UI
ui <- dashboardPage(
  
  dashboardHeader(title = "🎓 Advanced Education Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Insights", tabName = "insights", icon = icon("chart-bar")),
      menuItem("Prediction", tabName = "prediction", icon = icon("brain")),
      menuItem("Data", tabName = "data", icon = icon("table")),
      
      sliderInput("lunchFilter", "Lunch %:",
                  min = min(data$lunch),
                  max = max(data$lunch),
                  value = c(min(data$lunch), max(data$lunch)))
    )
  ),
  
  dashboardBody(
    tags$style(HTML("
      .content-wrapper {background-color: #f4f6f9;}
      .box {border-radius: 12px;}
      .small-box {border-radius: 12px;}
    ")),
    
    tabItems(
      
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("avgScore"),
                valueBoxOutput("avgExp"),
                valueBoxOutput("ratio")
              ),
              
              fluidRow(
                box(plotOutput("scatter"), width = 6),
                box(plotOutput("hist"), width = 6)
              )
      ),
      
      tabItem(tabName = "insights",
              fluidRow(
                box(plotOutput("clusterPlot"), width = 6),
                box(plotOutput("corrPlot"), width = 6)
              ),
              
              fluidRow(
                box(DTOutput("topSchools"), width = 12)
              )
      ),
      

      #PREDICTION
      tabItem(tabName = "prediction",
              fluidRow(
                box(
                  numericInput("expInput", "Expenditure:", 3000),
                  numericInput("lunchInput", "Lunch %:", 50),
                  numericInput("ratioInput", "Student-Teacher Ratio:", 15),
                  actionButton("predictBtn", "Predict"),
                  br(), br(),
                  textOutput("predOutput"),
                  width = 6
                )
              )
      ),
      
      tabItem(tabName = "data",
              fluidRow(
                box(DTOutput("table"), width = 12)
              )
      )
    )
  )
)

server <- function(input, output) {
  
  filtered <- reactive({
    data %>%
      filter(lunch >= input$lunchFilter[1],
             lunch <= input$lunchFilter[2])
  })
  
  # KPI
  output$avgScore <- renderValueBox({
    valueBox(round(mean(filtered()$performance_score),2),
             "Performance", color = "green")
  })
  
  output$avgExp <- renderValueBox({
    valueBox(round(mean(filtered()$exppp),2),
             "Expenditure", color = "blue")
  })
  
  output$ratio <- renderValueBox({
    valueBox(round(mean(filtered()$student_teacher_ratio),2),
             "Student-Teacher Ratio", color = "yellow")
  })
  
  output$scatter <- renderPlot({
    ggplot(filtered(), aes(exppp, performance_score)) +
      geom_point(color = "#ff7f0e", alpha = 0.6) +
      geom_smooth(method = "lm", color = "black") +
      theme_minimal() +
      labs(title = "Expenditure vs Performance")
  })
  
  output$hist <- renderPlot({
    ggplot(filtered(), aes(performance_score)) +
      geom_histogram(fill = "skyblue", bins = 20) +
      theme_minimal()
  })
  
  output$clusterPlot <- renderPlot({
    ggplot(filtered(), aes(exppp, performance_score, color = cluster)) +
      geom_point(size = 3) +
      theme_minimal() +
      labs(title = "Cluster Analysis")
  })
  
  output$corrPlot <- renderPlot({
    cor_matrix <- cor(filtered()[, sapply(filtered(), is.numeric)])
    corrplot(cor_matrix, method = "color", type = "upper")
  })
  
  output$topSchools <- renderDT({
    filtered() %>%
      arrange(desc(performance_score)) %>%
      head(10)
  })
  
  observeEvent(input$predictBtn, {
    new <- data.frame(
      exppp = input$expInput,
      lunch = input$lunchInput,
      student_teacher_ratio = input$ratioInput
    )
    
    pred <- predict(model, newdata = new)
    
    output$predOutput <- renderText({
      paste("Predicted Performance:", round(pred,2))
    })
  })
  
  output$table <- renderDT({
    datatable(filtered())
  })
}

shinyApp(ui, server)
