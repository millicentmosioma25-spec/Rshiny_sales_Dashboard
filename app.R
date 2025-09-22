# =========================================
# Retail Sales Dashboard with Summary Table
# =========================================

library(shiny)       # Load Shiny library for web applications
library(plotly)      # Load Plotly library for interactive charts
library(dplyr)       # Load dplyr for data manipulation
library(readr)       # Load readr for reading CSV files
library(lubridate)   # Load lubridate for date handling
library(forecast)    # Load forecast for ARIMA model
library(prophet)     # Load prophet for time-series prediction

# ------------------------------
# Load Dataset
# ------------------------------
sales_data <- read_csv("data/sales_data.csv")  # Load CSV
sales_data$order_date <- as.Date(sales_data$order_date)             # Convert order_date to Date type
sales_data$product_category <- as.factor(sales_data$product_category)         # Convert category to factor
sales_data$product_sub_category <- as.factor(sales_data$product_sub_category) # Convert subcategory to factor

# ------------------------------
# Shiny UI
# ------------------------------
ui <- fluidPage(                                      # Start UI definition
    titlePanel("Retail Sales Dashboard"),            # Page title
    sidebarLayout(                                   # Layout with sidebar and main panel
        sidebarPanel(                                # Sidebar for inputs
            selectizeInput("category", "Select Category:",
                           choices=unique(sales_data$product_category), multiple=TRUE),  # Multi-select for category
            selectizeInput("sub_category", "Select Subcategory:", choices=NULL, multiple=TRUE),  # Subcategory input
            dateRangeInput("date_range", "Select Date Range:",
                           start=min(sales_data$order_date),
                           end=max(sales_data$order_date)),  # Date range input
            selectInput("agg_level", "Aggregation Level:", choices=c("Month","Year"), selected="Month"),  # Aggregation selection
            numericInput("top_n", "Number of Top Subcategories:", value=5, min=1),  # Top N subcategories
            selectInput("model_type", "Prediction Model:",
                        choices=c("ARIMA","Prophet"), selected="ARIMA"),  # Prediction model selection
            downloadButton("download_filtered", "Download Filtered Data"),  # Download filtered data
            downloadButton("download_summary", "Download Summary Data")    # Download summary
        ),
        mainPanel(                                   # Main panel for outputs
            tabsetPanel(                             # Tabs for different outputs
                tabPanel("Sales Trend", plotlyOutput("sales_trend")),          # Line chart for sales
                tabPanel("Profit Trend", plotlyOutput("profit_trend")),        # Line chart for profit
                tabPanel("Top Subcategories", plotlyOutput("top5_plot")),      # Bar chart top subcategories
                tabPanel("Sales Area Chart", plotlyOutput("sales_area")),      # Area chart sales
                tabPanel("Profit Bar Chart", plotlyOutput("profit_bar")),      # Bar chart profit
                tabPanel("Subcategory Share", plotlyOutput("pie_chart")),     # Pie chart subcategory share
                tabPanel("Sales Prediction", plotlyOutput("sales_pred")),     # Prediction chart
                tabPanel("Summary Table", tableOutput("summary_table"))       # Summary table
            )
        )
    )
)

# ------------------------------
# Shiny Server
# ------------------------------
server <- function(input, output, session) {  # Start server function
    
    # Update subcategory choices based on selected categories
    observe({
        if(length(input$category) > 0){       # Only if at least one category selected
            subs <- sales_data %>%
                filter(product_category %in% input$category) %>%  # Filter by selected category
                pull(product_sub_category) %>% unique()           # Extract unique subcategories
            updateSelectizeInput(session, "sub_category", choices=as.character(subs), server=TRUE)  # Update UI
        }
    })
    
    # Filtered dataset reactive
    filtered_data <- reactive({
        req(input$category)                    # Require category input
        df <- sales_data %>%
            filter(product_category %in% input$category,           # Filter category
                   product_sub_category %in% input$sub_category,  # Filter subcategory
                   order_date >= input$date_range[1],             # Filter start date
                   order_date <= input$date_range[2]) %>%         # Filter end date
            mutate(product_sub_category = as.character(product_sub_category))  # Avoid named vector
        df
    })
    
    # Top N subcategories reactive
    top_n_subcats <- reactive({
        filtered_data() %>%
            group_by(product_sub_category) %>%                 # Group by subcategory
            summarise(total_sales=sum(sales), .groups="drop") %>%  # Sum sales
            top_n(input$top_n, wt=total_sales) %>%           # Select top N
            pull(product_sub_category) %>% as.character()    # Convert to character
    })
    
    # Aggregated data reactive
    agg_data <- reactive({
        df <- filtered_data() %>% filter(product_sub_category %in% top_n_subcats())  # Filter top N
        if(input$agg_level=="Month"){                    # If monthly aggregation
            df <- df %>% mutate(period=floor_date(order_date,"month"))   # Convert to month
        } else {                                         # If yearly aggregation
            df <- df %>% mutate(period=year(order_date))  # Extract year
        }
        df <- df %>%
            group_by(period, product_sub_category) %>%   # Group by period and subcategory
            summarise(sales=sum(sales), profit=sum(profit), .groups="drop") %>%  # Sum sales & profit
            ungroup() %>%
            mutate(period=as.character(period),          # Convert period to character
                   product_sub_category=as.character(product_sub_category))  # Convert subcategory
        df
    })
    
    # ------------------------------
    # Plotly Charts
    # ------------------------------
    
    # Sales Trend
    output$sales_trend <- renderPlotly({
        df <- agg_data()                                 # Get aggregated data
        plot_ly(df, x=~period, y=~sales, color=~product_sub_category, type='scatter', mode='lines+markers') %>%
            layout(title=paste(input$agg_level,"Sales Trend"), xaxis=list(title=input$agg_level), yaxis=list(title="Sales"))  # Layout
    })
    
    # Profit Trend
    output$profit_trend <- renderPlotly({
        df <- agg_data()
        plot_ly(df, x=~period, y=~profit, color=~product_sub_category, type='scatter', mode='lines+markers') %>%
            layout(title=paste(input$agg_level,"Profit Trend"), xaxis=list(title=input$agg_level), yaxis=list(title="Profit"))
    })
    
    # Sales Area Chart
    output$sales_area <- renderPlotly({
        df <- agg_data()
        plot_ly(df, x=~period, y=~sales, color=~product_sub_category, type='scatter', mode='none', stackgroup='one') %>%
            layout(title=paste(input$agg_level,"Sales Area Chart"), xaxis=list(title=input$agg_level), yaxis=list(title="Sales"))
    })
    
    # Profit Bar Chart
    output$profit_bar <- renderPlotly({
        df <- agg_data() %>%
            group_by(period) %>%
            summarise(total_profit=sum(profit), .groups="drop") %>%
            ungroup()
        plot_ly(df, x=~period, y=~total_profit, type='bar', marker=list(color='darkgreen')) %>%
            layout(title=paste(input$agg_level,"Total Profit"), xaxis=list(title=input$agg_level), yaxis=list(title="Profit"))
    })
    
    # Top Subcategories Bar
    output$top5_plot <- renderPlotly({
        df <- filtered_data() %>%
            filter(product_sub_category %in% top_n_subcats()) %>%
            group_by(product_sub_category) %>%
            summarise(total_sales=sum(sales), .groups="drop") %>%
            ungroup() %>%
            mutate(product_sub_category = as.character(product_sub_category))
        plot_ly(df, x=~reorder(product_sub_category,total_sales), y=~total_sales,
                type='bar', marker=list(color='orange'))
    })
    
    # Pie Chart
    output$pie_chart <- renderPlotly({
        df <- filtered_data() %>%
            filter(product_sub_category %in% top_n_subcats()) %>%
            group_by(product_sub_category) %>%
            summarise(total_sales=sum(sales), .groups="drop") %>%
            ungroup() %>%
            mutate(product_sub_category = as.character(product_sub_category))
        plot_ly(df, labels=~product_sub_category, values=~total_sales, type='pie') %>%
            layout(title='Top Subcategory Sales Share')
    })
    
    # ------------------------------
    # Enhanced Summary Table
    # ------------------------------
    output$summary_table <- renderTable({
        df <- filtered_data() %>%
            mutate(year = year(order_date)) %>%
            group_by(year, product_sub_category) %>%
            summarise(total_sales = sum(sales),
                      total_profit = sum(profit),
                      .groups = "drop") %>%
            ungroup() %>%
            mutate(product_sub_category = as.character(product_sub_category))
        
        # Compute totals per year
        yearly_totals <- df %>%
            group_by(year) %>%
            summarise(year_sales_total = sum(total_sales),
                      year_profit_total = sum(total_profit),
                      .groups="drop")
        
        df <- df %>%
            left_join(yearly_totals, by="year") %>%
            mutate(
                sales_share = round(total_sales / year_sales_total * 100, 2),
                profit_share = round(total_profit / year_profit_total * 100, 2)
            ) %>%
            arrange(product_sub_category, year)
        
        # YoY changes
        df <- df %>%
            group_by(product_sub_category) %>%
            arrange(year) %>%
            mutate(
                sales_yoy_abs = total_sales - lag(total_sales),
                sales_yoy_pct = round((total_sales - lag(total_sales))/lag(total_sales)*100,2),
                profit_yoy_abs = total_profit - lag(total_profit),
                profit_yoy_pct = round((total_profit - lag(total_profit))/lag(total_profit)*100,2)
            ) %>%
            ungroup()
        
        df
    })
    
    # ------------------------------
    # Download Handlers
    # ------------------------------
    output$download_filtered <- downloadHandler(
        filename = function() { paste("filtered_sales_data.csv") },        # Name of downloaded filtered data
        content = function(file) { write.csv(filtered_data(), file, row.names=FALSE) }  # Write CSV
    )
    
    output$download_summary <- downloadHandler(
        filename = function() { paste("summary_sales_data.csv") },        # Name of downloaded summary
        content = function(file) { 
            write.csv(output$summary_table(), file, row.names=FALSE)      # Write CSV
        }
    )
    
    # ------------------------------
    # Sales Prediction
    # ------------------------------
    prophet_data <- reactive({
        df <- filtered_data() %>%
            select(ds=order_date, y=sales) %>%
            mutate(ds=floor_date(ds, ifelse(input$agg_level=="Month","month","year"))) %>%
            group_by(ds) %>% summarise(y=sum(y), .groups="drop") %>% ungroup()  # Aggregate for prediction
        df
    })
    
    output$sales_pred <- renderPlotly({
        df <- prophet_data()
        actual <- df$y           # Actual sales
        dates <- df$ds           # Dates
        
        ts_sales <- ts(actual, frequency=ifelse(input$agg_level=="Month",12,1))  # Create time series
        pred_arima <- as.numeric(forecast::forecast(forecast::auto.arima(ts_sales), h=length(actual))$mean)  # ARIMA prediction
        
        pred_prophet <- {
            m <- prophet(df, yearly.seasonality=TRUE, weekly.seasonality=FALSE)   # Prophet model
            forecast <- predict(m, df)
            forecast$yhat
        }
        
        pred <- switch(input$model_type, "ARIMA"=pred_arima, "Prophet"=pred_prophet)   # Select model
        df_plot <- data.frame(date=dates, actual=actual, predicted=pred)             # Combine data
        
        plot_ly(df_plot, x=~date) %>%
            add_lines(y=~actual, name="Actual", line=list(color='blue')) %>%
            add_lines(y=~predicted, name="Predicted", line=list(color='red')) %>%
            layout(title=paste("Sales Prediction -", input$model_type), xaxis=list(title=input$agg_level), yaxis=list(title="Sales"))
    })
    
}

# ------------------------------
# Run App
# ------------------------------
shinyApp(ui=ui, server=server)   # Run the Shiny application
