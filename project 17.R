library(shiny)
library(shinythemes)
library(shinydashboard)
library(data.table)
library(DT)
library(ggplot2)
library(dplyr)
library(scales)
library(readr)
library(arules)
library(arulesViz)

# UI
ui <- dashboardPage(
  dashboardHeader(title = "Grocery Store Analysis"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Table", tabName = "Table", icon = icon("table")),
      menuItem("Clustering", tabName = "clustering", icon = icon("cogs")),
      menuItem("Association", tabName = "association", icon = icon("diagram")),
      menuItem("Visualization", tabName = "visualisation", icon = icon("chart-bar"))
    )
  ),
  dashboardBody(
    fluidPage(theme = shinytheme("sandstone"),
              navbarPage(title = "Grocery Store",
                         # Clean Table Tab
                         tabPanel("Clean Table", icon = icon("broom"),  
                                  sidebarLayout(
                                    sidebarPanel(
                                      width = 4,
                                      fileInput("file_input", "Upload CSV File", accept = ".csv"),
                                      actionButton("run_cleaning", "Run Cleaning")
                                    ),
                                    mainPanel(
                                      DTOutput("data_table")
                                    )
                                  )
                         ),
                         # Clustering Tab
                         tabPanel("Clustering", icon = icon("cogs"),  
                                  sidebarLayout(
                                    sidebarPanel(
                                      width = 4,
                                      numericInput("num_centroids", "Choose Number of Centroids", 
                                                   min = 2, max = 10, value = 3),
                                      actionButton("start_clustering", "Start K-means Analysis")
                                    ),
                                    mainPanel(
                                      DTOutput("cluster_table"),
                                      plotOutput("cluster_plot")
                                    )
                                  )
                         ),
                         # Visualization Tab
                         tabPanel("Visualization", icon = icon("chart-bar"),
                                  sidebarLayout(
                                    sidebarPanel(
                                      width = 4,
                                      actionButton("run_visualisation", "Run Visualization")
                                    ),
                                    mainPanel(
                                      plotOutput("visualisation_table"),
                                      plotOutput("plot_age_vs_total"),
                                      plotOutput("plot_city_spending"),
                                      plotOutput("plot_total_distribution")
                                    )       
                                  )
                         ),
                         # Association Tab
                         tabPanel("Association", icon = icon("links"),  
                                  sidebarLayout(
                                    sidebarPanel(
                                      width = 4,
                                      numericInput("support", "Support (0.001 to 1)", 
                                                   min = 0.001, max = 1, value = 0.1, step = 0.001),
                                      numericInput("confidence", "Confidence (0.001 to 1)", 
                                                   min = 0.001, max = 1, value = 0.8, step = 0.001),
                                      actionButton("run_association", "Run Association Analysis")
                                    ),
                                    mainPanel(
                                      DTOutput("association_analysis"),
                                      plotOutput("rules_plot"),
                                      br(),
                                      h3("Aggregated Metrics"),
                                      verbatimTextOutput("aggregation_results")
                                    )
                                  )
                         )
              )
    )
  )
)
# Server
server <- function(input, output, session) {
  
  # Reactive to load and clean data after upload
  raw_data <- reactive({
    req(input$file_input)
    read.csv(input$file_input$datapath)
  })
  
  cleaned_data <- reactive({
    req(raw_data()) 
    data <- raw_data() 
    data_cleaned <- data
    data_cleaned <- unique(data_cleaned)
    data_cleaned <- na.omit(data_cleaned)
    
    columns <- c("count", "total", "rnd", "age")
    for (col_name in columns) {
      if (col_name %in% colnames(data_cleaned)) {
        outliers <- boxplot.stats(data_cleaned[[col_name]])$out
        data_cleaned <- data_cleaned[!data_cleaned[[col_name]] %in% outliers, ]
        outliers <- boxplot(data[[col_name]], plot = FALSE)$out
        outlier1 <- boxplot.stats(data_cleaned$count)$out
        outlier2 <- boxplot.stats(data_cleaned$total)$out
        outlier3 <- boxplot.stats(data_cleaned$rnd)$out
        outlier4 <- boxplot.stats(data_cleaned$age)$out
        
      }
    }
    data_cleaned
  })
  
  observeEvent(input$run_cleaning, {
    output$data_table <- renderDT({
      req(cleaned_data())
      cleaned_data()
    })
  })
  #association
  tdata <- reactive({
    req(cleaned_data())
    data <- cleaned_data()
    validate(
      need("items" %in% colnames(data), "Error: 'items' column is missing in the dataset.")
    )
    data$items <- trimws(data$items)
    data <- data[data$items != "", ]
    basket_data <- strsplit(data$items, split = ",")
    temp_file <- tempfile(fileext = ".csv")
    writeLines(sapply(basket_data, paste, collapse = ","), temp_file)
    read.transactions(temp_file, format = "basket", sep = ",")
  })
  
  apriori_rules <- reactive({
    req(tdata())
    apriori(tdata(), 
            parameter = list(supp = input$support, conf = input$confidence, minlen = 2))
  })
  
  association_results <- reactive({
    req(apriori_rules())
    as(apriori_rules(), "data.frame")
  })
  
  observeEvent(input$run_association, {
    output$association_analysis <- renderDT({
      req(association_results())
      datatable(association_results(), 
                options = list(pageLength = 10), 
                caption = "Generated Association Rules")
    })# Aggregation results based on the cleaned data
    aggregation_results <- reactive({
      req(cleaned_data())
      data <- cleaned_data()
      
      # Check necessary columns exist
      validate(
        need(all(c("total", "age", "city", "paymentType") %in% colnames(data)), 
             "The dataset must contain 'total', 'age', 'city', and 'paymentType' columns.")
      )
      
      # Compute aggregated metrics
      results <- list(
        total_spent = sum(data$total, na.rm = TRUE),
        average_spent = mean(data$total, na.rm = TRUE),
        max_spent = max(data$total, na.rm = TRUE),
        min_spent = min(data$total, na.rm = TRUE),
        total_customers = length(unique(data$customer)),
        avg_age = mean(data$age, na.rm = TRUE)
      )
      return(results)
    })
    
    # Render the aggregation results
    observeEvent(input$run_association, {
      output$aggregation_results <- renderPrint({
        req(aggregation_results())
        agg <- aggregation_results()
        cat("Total Spending: ", scales::comma(agg$total_spent), "\n")
        cat("Average Spending per Customer: ", scales::comma(agg$average_spent), "\n")
        cat("Maximum Spending: ", scales::comma(agg$max_spent), "\n")
        cat("Minimum Spending: ", scales::comma(agg$min_spent), "\n")
        cat("Total Unique Customers: ", agg$total_customers, "\n")
        cat("Average Age of Customers: ", round(agg$avg_age, 2), "\n")
      })
    })
    # Visualization of association rules
    output$rules_plot <- renderPlot({
      req(apriori_rules())
      plot(apriori_rules(), method = "graph", control = list(type = "items"))
    })
  })
  
  # K-means clustering
  clustering_data <- reactive({
    req(cleaned_data())
    cleaned_data()
  })
  
  kmeans_result <- reactive({
    req(clustering_data(), input$num_centroids)
    if (input$num_centroids < 2 || input$num_centroids > 4) {
      showNotification("Please choose a number of centroids between 2 and 4.", type = "error")
      return(NULL)
    }
    data <- clustering_data()
    validate(
      need(all(c("total", "age") %in% colnames(data)), 
           "The dataset must contain 'total' and 'age' columns.")
    )
    clustering_data <- data[, c("total", "age")]
    kmeans_model <- kmeans(clustering_data, centers = input$num_centroids)
    data$Cluster <- as.factor(kmeans_model$cluster)
    return(data)
  })
  
  observeEvent(input$start_clustering, {
    output$cluster_table <- renderDT({
      req(kmeans_result())
      kmeans_result() %>%  
        select(customer, age, total, Cluster)
    })
  })
  
  output$cluster_plot <- renderPlot({
    req(kmeans_result())
    data <- kmeans_result()
    ggplot(data, aes(x = age, y = total, color = Cluster)) +
      geom_point(size = 3) +
      labs(title = "K-means Clustering", x = "Age", y = "Total Spending") +
      theme_minimal()
  })
  # Visualizations
  observeEvent(input$run_visualisation, {
    req(cleaned_data())
    grc <- cleaned_data()
    
    output$visualisation_table <- renderPlot({
      grc %>%
        ggplot(aes(x = paymentType, y = total, fill = paymentType)) +
        geom_bar(stat = "identity") +
        labs(x = "Payment Type", y = "Total Spending", title = "Credit vs Cash") +
        scale_fill_manual(values = c("Credit" = "#3633ff", "Cash" = "#ff3333")) +
        scale_y_continuous(labels = scales::comma)
    })
    
    output$plot_age_vs_total <- renderPlot({
      grc %>%
        group_by(age) %>%
        summarize(total = sum(total)) %>%
        ggplot(aes(x = age, y = total)) +
        geom_point(color = "blue", size = 3) +
        labs(title = "Age vs Total Spending")
    })
    
    output$plot_city_spending <- renderPlot({
      grc %>%
        group_by(city) %>%
        summarize(total = sum(total)) %>%
        ggplot(aes(x = reorder(city, -total), y = total)) +
        geom_bar(stat = "identity", fill = "#97B3C6") +
        labs(title = "Total Spending by City", x = "City", y = "Total Spending") +
        scale_y_continuous(labels = scales::comma)
    })
    
    output$plot_total_distribution <- renderPlot({
      grc %>%
        ggplot(aes(x = total)) +
        geom_density(fill = "skyblue", alpha = 0.5) +
        labs(title = "Distribution of Total Spending", x = "Total Spending", y = "Density")
    })
  })
}

shinyApp(ui = ui,server=server)