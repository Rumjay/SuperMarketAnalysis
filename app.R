library(shiny)
library(ggplot2)
library(dplyr)
library(lubridate)
library(DT)

# Back-end: Data Ingestion
sw_data <- read.csv("SuperMarket Analysis.csv", check.names = FALSE)
sw_data$Date <- mdy(sw_data$Date)
sw_data$Hour <- hour(parse_date_time(sw_data$Time, c("HMS", "HM", "IMS p", "IM p")))

# Front-end: User Interface
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background-color: #f4f6f9; font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif; }
      .sidebar-card { border-radius: 8px; padding: 15px; margin-bottom: 15px; border-left: 6px solid #ccc; box-shadow: 0 2px 4px rgba(0,0,0,0.05); }
      .card-geo { background-color: #eef3ff; border-left-color: #4e73df; } 
      .card-tag { background-color: #fffaf0; border-left-color: #f6c23e; } 
      .card-time { background-color: #e8f9fc; border-left-color: #36b9cc; }
      .card-sim  { background-color: #fff0f0; border-left-color: #e74a3b; }
      .control-header { font-weight: 700; color: #5a5c69; margin-bottom: 10px; display: block; font-size: 13px; text-transform: uppercase; }
      .btn-execute { background-color: #1cc88a !important; border: none; color: white !important; font-weight: bold; border-radius: 6px; padding: 12px; }
      .nav-tabs > li > a { font-weight: 600; }
      .ai-guide { background: #ffffff; border: 1px solid #d1d3e2; padding: 20px; border-radius: 8px; margin-top: 20px; }
      .alert-box { padding: 15px; border-radius: 8px; font-weight: bold; margin-bottom: 20px; border-left: 6px solid #333; }
    "))
  ),
  
  titlePanel(div(icon("chart-line", style="color: #4e73df; margin-right: 10px;"), "AI-Driven Operational Decision Support System")),
  br(),
  
  sidebarLayout(
    sidebarPanel(
      h4(icon("sliders-h"), " SYSTEM CONTROL CENTER", style="color: #1e3d59; font-weight: bold; margin-bottom: 20px;"),
      div(class = "sidebar-card card-geo",
          span(class="control-header", icon("map-marker-alt"), " Regional Scope"),
          checkboxGroupInput("selected_branch", NULL, choices = unique(sw_data$Branch), selected = unique(sw_data$Branch), inline = TRUE)
      ),
      div(class = "sidebar-card card-tag",
          span(class="control-header", icon("tags"), " Product Category"),
          selectInput("product_line", NULL, choices = c("All Products", unique(sw_data$`Product line`)), selected = "All Products")
      ),
      div(class = "sidebar-card card-time",
          span(class="control-header", icon("calendar-alt"), " Temporal Range"),
          dateRangeInput("date_range", NULL, start = "2019-01-01", end = "2019-03-31")
      ),
      div(class = "sidebar-card card-sim",
          span(class="control-header", icon("users-cog"), " Staffing Simulator"),
          sliderInput("traffic_surge", NULL, min = 0, max = 100, value = 0, step = 5, post = "%")
      ),
      actionButton("search_btn", "Execute Analysis", class = "btn-block btn-execute", icon = icon("sync-alt"))
    ),
    
    mainPanel(
      uiOutput("executive_alerts"),
      tabsetPanel(
        tabPanel(div(icon("chart-area"), " Trends"), plotOutput("priceTrendPlot")),
        tabPanel(div(icon("hourglass-half"), " Staffing"), plotOutput("peakHourPlot"), tableOutput("staffingTable")),
        tabPanel(div(icon("chart-pie"), " Performance Matrix"), 
                 plotOutput("ratingPlot"),
                 br(),
                 h5("Quadrant Performance Breakdown:"),
                 tableOutput("quadrantSummary"),
                 div(class = "ai-guide",
                     h5(icon("info-circle"), " Matrix Interpretation:"),
                     p("This matrix maps customer satisfaction against revenue. Use this to identify where high-value customers are dissatisfied.")
                 )
        ),
        tabPanel(div(icon("brain"), " AI Clustering"), 
                 br(),
                 h4("K-Means Algorithmic Segmentation"),
                 plotOutput("clusterPlot"), 
                 br(),
                 h5("Mathematical Profile Summary:"),
                 tableOutput("clusterSummaryTable"),
                 div(class = "ai-guide",
                     h5(icon("lightbulb"), "How to interpret this AI analysis:"),
                     tags$ul(
                       tags$li(strong("Profile 1 (Casual Browsers):"), "Lower average spend and mid-range satisfaction."),
                       tags$li(strong("Profile 2 (Loyalists):"), "Steady revenue contributors with high satisfaction."),
                       tags$li(strong("Profile 3 (High-Value Critics):"), "The most profitable, yet lowest ratings.")
                     )
                 )
        ),
        tabPanel(div(icon("database"), " Data Log"), DTOutput("dataTable"))
      )
    )
  )
)

# Server
server <- function(input, output) {
  filtered_data <- eventReactive(input$search_btn, {
    df <- sw_data %>% filter(Branch %in% input$selected_branch, Date >= input$date_range[1], Date <= input$date_range[2])
    if (input$product_line != "All Products") df <- df %>% filter(`Product line` == input$product_line)
    return(df)
  }, ignoreNULL = FALSE)
  
  output$executive_alerts <- renderUI({
    df <- filtered_data()
    if(nrow(df) == 0) return(NULL)
    avg_rating <- mean(df$Rating, na.rm = TRUE)
    total_rev <- sum(df$Sales, na.rm = TRUE)
    status_label <- if(avg_rating < 6.8) "⚠️ OPERATIONAL ALERT" else "✅ SYSTEM STATUS: Normal operations"
    status_class <- if(avg_rating < 6.8) "alert-danger" else "alert-success"
    div(class = paste("alert alert-box", status_class), 
        HTML(paste0(status_label, " | <strong>Avg Rating:</strong> ", round(avg_rating, 2), 
                    " | <strong>Total Revenue:</strong> $", format(round(total_rev, 0), big.mark=","))))
  })
  
  output$priceTrendPlot <- renderPlot({
    df <- filtered_data()
    daily <- df %>% group_by(Date, Branch) %>% summarise(Avg = mean(`Unit price`), .groups = 'drop')
    ggplot(daily, aes(x = Date, y = Avg, color = Branch)) + geom_line(size=1) + theme_minimal() + labs(title = "Daily Price Trends")
  })
  
  output$peakHourPlot <- renderPlot({
    df <- filtered_data()
    ggplot(df, aes(x = Hour, fill = Branch)) + geom_histogram(binwidth = 1, color="white") + theme_light() + labs(title = "Hourly Transaction Densities")
  })
  
  output$staffingTable <- renderTable({
    multiplier <- 1 + (input$traffic_surge / 100)
    filtered_data() %>% group_by(Hour) %>% summarise(Simulated_Vol = round(n() * multiplier), Recommended_Cashiers = ceiling((n() * multiplier) / 15))
  }, align = 'c')
  
  # New Performance Matrix Logic
  output$ratingPlot <- renderPlot({
    df <- filtered_data()
    req(nrow(df) > 0)
    med_rating <- median(df$Rating, na.rm = TRUE)
    med_sales <- median(df$Sales, na.rm = TRUE)
    df <- df %>% mutate(Quadrant = case_when(
      Rating >= med_rating & Sales >= med_sales ~ "Gold Standard",
      Rating < med_rating & Sales >= med_sales ~ "Volume Danger Zone",
      Rating >= med_rating & Sales < med_sales ~ "Efficiency Trap",
      TRUE ~ "Operational Lag"))
    
    ggplot(df, aes(x = Rating, y = Sales, color = Quadrant)) + 
      geom_point(size = 3, alpha = 0.7) + 
      geom_hline(yintercept = med_sales, linetype = "dashed", color = "grey50") +
      geom_vline(xintercept = med_rating, linetype = "dashed", color = "grey50") +
      scale_color_brewer(palette = "Set1") + theme_minimal() + 
      labs(title = "Performance Matrix: Strategic Quadrant Mapping",
           subtitle = paste("Median Split: Rating =", round(med_rating,1), "| Sales =", round(med_sales,1)),
           x = "Customer Rating (1-10)", y = "Gross Sales ($)")
  })
  
  output$quadrantSummary <- renderTable({
    df <- filtered_data()
    req(nrow(df) > 0)
    med_rating <- median(df$Rating, na.rm = TRUE)
    med_sales <- median(df$Sales, na.rm = TRUE)
    df %>% mutate(Quadrant = case_when(
      Rating >= med_rating & Sales >= med_sales ~ "Gold Standard (High Sat/High Sales)",
      Rating < med_rating & Sales >= med_sales ~ "Volume Danger Zone (Low Sat/High Sales)",
      Rating >= med_rating & Sales < med_sales ~ "Efficiency Trap (High Sat/Low Sales)",
      TRUE ~ "Operational Lag (Low Sat/Low Sales)")) %>%
      group_by(Quadrant) %>% summarise(Transaction_Count = n(), Avg_Rating = round(mean(Rating), 1), Avg_Sales = round(mean(Sales), 1))
  }, align = 'c', striped = TRUE)
  
  output$clusterPlot <- renderPlot({
    df <- filtered_data()
    if(nrow(df) < 5) return(NULL)
    cluster_features <- df %>% select(Rating, Sales)
    set.seed(42); km <- kmeans(cluster_features, centers = 3, nstart = 20)
    df$Cluster <- as.factor(km$cluster)
    ggplot(df, aes(x = Rating, y = Sales, color = Cluster)) + geom_point(size=3.5, alpha=0.8) + 
      scale_color_brewer(palette = "Set1", labels = c("Casual Browsers", "Loyalists", "High-Value Critics")) +
      theme_minimal() + labs(title="AI-Generated Customer Personas")
  })
  
  output$clusterSummaryTable <- renderTable({
    df <- filtered_data()
    if(nrow(df) < 5) return(NULL)
    cluster_features <- df %>% select(Rating, Sales)
    set.seed(42); km <- kmeans(cluster_features, centers = 3, nstart = 20)
    data.frame(Profile = c("Profile 1", "Profile 2", "Profile 3"), Meaning = c("Casual Browsers", "Loyalists", "High-Value Critics"),
               Avg_Rating = km$centers[,1], Avg_Sales_USD = km$centers[,2], Group_Size = as.vector(table(km$cluster)))
  }, digits = 2, align = 'c')
  
  output$dataTable <- renderDT({ datatable(filtered_data()) })
}

shinyApp(ui, server)