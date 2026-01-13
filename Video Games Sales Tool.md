library(shiny)
library(dplyr)
library(janitor)
library(forecast)
library(ggplot2)
library(readr)
library(tidyr)
library(plotly)

# Colors
mono_blue <- colorRampPalette(c(
  "#e8edf5", "#c9d4e8", "#aabbdc",
  "#8ba2cf", "#6c89c3", "#4d70b6", "#2e57aa"
))

apple_theme <- theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    panel.border = element_blank(),
    panel.background = element_blank(),
    plot.background = element_blank(),
    axis.line = element_line(color = "#5c7fa3", size = 0.4),
    axis.ticks = element_line(color = "#5c7fa3", size = 0.4),
    axis.text = element_text(color = "#5c7fa3"),
    axis.title = element_text(color = "#5c7fa3"),
    plot.title = element_text(color = "#5c7fa3", face = "bold")
  )

# UI

ui <- fluidPage(
  
  tags$h1("🎮 Video Game Sales Analysis", style = "text-align:center;"),
  

  # Unified Controls 
  
  div(
    style = "margin-bottom:10px;",
    tags$label("View mode:", style = "margin-right:10px; color:#5c7fa3;"),
    radioButtons(
      "analysis_mode", label = NULL,
      choices = c("Per Year" = "year", "Cumulative" = "cumulative"),
      selected = "year",
      inline = TRUE
    )
  ),
  
  conditionalPanel(
    condition = "input.analysis_mode == 'year'",
    selectInput(
      "analysis_year", "Select Year:",
      choices = sort(unique(dfgames$year)),
      selected = max(dfgames$year)
    )
  ),
  
  conditionalPanel(
    condition = "input.analysis_mode == 'cumulative'",
    selectInput(
      "analysis_period", "Select Period:",
      choices = c(
        "Last 3 years" = "3",
        "Last 5 years" = "5",
        "Last 10 years" = "10",
        "Last 20 years" = "20",
        "Last 40 years" = "40",
        "All time" = "all"
      ),
      selected = "5"
    )
  ),
  

  # KPI CARDS

  fluidRow(
    column(3, uiOutput("kpiSales")),
    column(3, uiOutput("kpiGenre")),
    column(3, uiOutput("kpiPlatform")),
    column(3, uiOutput("kpiPublisher"))
  ),
  
  hr(),
  
  tabsetPanel(
    
   
    # Forecast Tab (unchanged)
   
    tabPanel(
      "Sales Forecast",
      
      br(),
      h2("📈 Global Forecast"),
      
      sidebarLayout(
        sidebarPanel(
          sliderInput(
            "horizon", "Forecast horizon (years):",
            min = 1, max = 10, value = 5
          ),
          actionButton("run", "Update Forecast")
        ),
        
        mainPanel(
          h3("Time Series-ARIMA"),
          plotlyOutput("forecastPlot"),
          
          br(),
          h3("Forecast Values"),
          tableOutput("forecastTable"),
          
          br(),
          h3("YoY Growth (Actual + Forecast)"),
          tableOutput("yoyTable")
        )
      )
    ),
    
    
    # Analysis Tab
   
    tabPanel(
      "Sales Dashboard",
      
      br(),
      h2("📊 Sales Analysis"),
      
      fluidRow(
        column(
          6,
          h3("Per Region"),
          plotOutput("regionBar"),
          uiOutput("topRegion")
        ),
        column(
          6,
          h3("Per Genre"),
          plotOutput("genrePlot"),
          uiOutput("topGenre")
        )
      ),
      
      br(),
      
      fluidRow(
        column(
          6,
          h3("Top 5 Games"),
          plotOutput("topGamesBar")
        ),
        column(
          6,
          h3("Per Platform"),
          plotOutput("platformPlot"),
          uiOutput("topPlatform")
        )
      ),
      
      br(),
      
      fluidRow(
        column(
          12,
          h3("Top 10 Publishers"),
          plotOutput("publisherBar"),
          uiOutput("topPublisher")
        )
      )
    )
  )
)


# SERVER

server <- function(input, output, session) {
  

  # Unified Filter 

  filtered_data <- reactive({
    if (input$analysis_mode == "year") {
      dfgames %>% filter(year == input$analysis_year)
    } else {
      max_year <- max(dfgames$year)
      min_year <- min(dfgames$year)
      
      period <- switch(input$analysis_period,
                       "3" = 3,
                       "5" = 5,
                       "10" = 10,
                       "20" = 20,
                       "40" = 40,
                       "all" = max_year - min_year + 1)
      
      dfgames %>% filter(year >= max_year - period + 1)
    }
  })
  

  # KPI Cards
  
  output$kpiSales <- renderUI({
    total <- sum(filtered_data()$global_sales, na.rm = TRUE)
    div(
      style = "background-color:#e8edf5; padding:15px; border-radius:10px;",
      tags$h4("📦 Total Sales"),
      tags$h3(paste0(round(total, 2), " M"))
    )
  })
  
  output$kpiGenre <- renderUI({
    top <- filtered_data() %>%
      group_by(genre) %>%
      summarise(total = sum(global_sales)) %>%
      arrange(desc(total)) %>%
      slice(1) %>%
      pull(genre)
    div(
      style = "background-color:#c9d4e8; padding:15px; border-radius:10px;",
      tags$h4("🎮 Top Genre"),
      tags$h3(top)
    )
  })
  
  output$kpiPlatform <- renderUI({
    top <- filtered_data() %>%
      group_by(platform) %>%
      summarise(total = sum(global_sales)) %>%
      arrange(desc(total)) %>%
      slice(1) %>%
      pull(platform)
    div(
      style = "background-color:#aabbdc; padding:15px; border-radius:10px;",
      tags$h4("🖥️ Top Platform"),
      tags$h3(top)
    )
  })
  
  output$kpiPublisher <- renderUI({
    top <- filtered_data() %>%
      group_by(publisher) %>%
      summarise(total = sum(global_sales)) %>%
      arrange(desc(total)) %>%
      slice(1) %>%
      pull(publisher)
    div(
      style = "background-color:#8ba2cf; padding:15px; border-radius:10px;",
      tags$h4("🏢 Top Publisher"),
      tags$h3(top)
    )
  })
  

  # Forecast 

  sales_year_df <- reactive({
    dfgames %>%
      group_by(year) %>%
      summarise(global_sales = sum(global_sales, na.rm = TRUE)) %>%
      arrange(year)
  })
  
  sales_ts <- reactive({
    df_year <- sales_year_df()
    ts(
      df_year$global_sales,
      start = min(df_year$year),
      frequency = 1
    )
  })
  
  forecast_reactive <- eventReactive(input$run, {
    fit <- auto.arima(sales_ts())
    forecast(fit, h = input$horizon)
  })
  
  output$forecastPlot <- renderPlotly({
    req(forecast_reactive())
    
    df_year <- sales_year_df()
    fc <- forecast_reactive()
    h <- length(fc$mean)
    
    last_year <- max(df_year$year)
    fc_years <- last_year + seq_len(h)
    
    hist_df <- df_year
    
    fc_df <- data.frame(
      year = fc_years,
      mean = as.numeric(fc$mean),
      lower = as.numeric(fc$lower[, "95%"]),
      upper = as.numeric(fc$upper[, "95%"])
    )
    
    plot_ly() %>%
      add_lines(
        data = hist_df,
        x = ~year, y = ~global_sales,
        name = "Actual",
        line = list(color = "#4d70b6")
      ) %>%
      add_ribbons(
        data = fc_df,
        x = ~year, ymin = ~lower, ymax = ~upper,
        name = "95% CI",
        fillcolor = "rgba(76,112,182,0.2)",
        line = list(color = "transparent")
      ) %>%
      add_lines(
        data = fc_df,
        x = ~year, y = ~mean,
        name = "Forecast",
        line = list(color = "#2e57aa")
      ) %>%
      layout(
        xaxis = list(color = "#5c7fa3"),
        yaxis = list(color = "#5c7fa3"),
        paper_bgcolor = "white",
        plot_bgcolor = "white"
      )
  })
  
  output$forecastTable <- renderTable({
    req(forecast_reactive())
    
    fc <- forecast_reactive()
    h <- length(fc$mean)
    
    data.frame(
      Year = max(sales_year_df()$year) + seq_len(h),
      Mean = as.numeric(fc$mean),
      Lower_95 = as.numeric(fc$lower[, "95%"]),
      Upper_95 = as.numeric(fc$upper[, "95%"])
    )
  })
  
  
  output$yoyTable <- renderTable({
    req(forecast_reactive())
    
    df_year <- sales_year_df()
    fc <- forecast_reactive()
    h <- length(fc$mean)
    
    
    last_year <- max(df_year$year)
    fc_years <- last_year + seq_len(input$horizon)
    
    all_years <- c(df_year$year, fc_years)
    all_values <- c(df_year$global_sales, as.numeric(fc$mean))
    
    yoy_df <- data.frame(
      year = all_years,
      value = all_values
    ) %>%
      arrange(year) %>%
      mutate(
        yoy_growth = (value / dplyr::lag(value) - 1) * 100
      )
    
    n <- nrow(yoy_df)
    start_row <- max(1, n - 9)
    
    yoy_df %>%
      slice(start_row:n) %>%
      mutate(
        value = round(value, 2),
        yoy_growth = round(yoy_growth, 2)
      )
  })
  

  # Region Sales

  output$regionBar <- renderPlot({
    filtered_data() %>%
      summarise(
        NA_Sales = sum(na_sales, na.rm = TRUE),
        EU_Sales = sum(eu_sales, na.rm = TRUE),
        JP_Sales = sum(jp_sales, na.rm = TRUE),
        Other_Sales = sum(other_sales, na.rm = TRUE)
      ) %>%
      pivot_longer(everything(), names_to = "region", values_to = "sales") %>%
      ggplot(aes(x = region, y = sales, fill = region)) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = mono_blue(4)) +
      apple_theme +
      labs(x = "Region", y = "Sales")
  })
  
  output$topRegion <- renderUI({
    top <- filtered_data() %>%
      summarise(
        NA_Sales = sum(na_sales, na.rm = TRUE),
        EU_Sales = sum(eu_sales, na.rm = TRUE),
        JP_Sales = sum(jp_sales, na.rm = TRUE),
        Other_Sales = sum(other_sales, na.rm = TRUE)
      ) %>%
      pivot_longer(everything(), names_to = "region", values_to = "sales") %>%
      arrange(desc(sales)) %>%
      slice(1)
    
    div(
      style = "margin-top:6px; font-size:14px; color:#5c7fa3;",
      paste("Top Region:", top$region)
    )
  })
  

  # Genre Sales

  output$genrePlot <- renderPlot({
    data <- filtered_data() %>%
      group_by(genre) %>%
      summarise(total_sales = sum(global_sales, na.rm = TRUE))
    
    n_genre <- n_distinct(data$genre)
    
    data %>%
      ggplot(aes(x = reorder(genre, total_sales), y = total_sales, fill = genre)) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = mono_blue(n_genre)) +
      coord_flip() +
      apple_theme +
      labs(x = "Genre", y = "Global Sales")
  })
  
  output$topGenre <- renderUI({
    top <- filtered_data() %>%
      group_by(genre) %>%
      summarise(total_sales = sum(global_sales, na.rm = TRUE)) %>%
      arrange(desc(total_sales)) %>%
      slice(1)
    
    div(
      style = "margin-top:6px; font-size:14px; color:#5c7fa3;",
      paste("Top Genre:", top$genre)
    )
  })
  

  # Top 5 Games

  output$topGamesBar <- renderPlot({
    data <- filtered_data() %>%
      arrange(desc(global_sales)) %>%
      slice(1:5) %>%
      mutate(name = reorder(name, global_sales))
    
    data %>%
      ggplot(aes(x = name, y = global_sales, fill = name)) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = mono_blue(5)) +
      coord_flip() +
      apple_theme +
      labs(x = "Game", y = "Global Sales")
  })

  # Platform Sales

  output$platformPlot <- renderPlot({
    data <- filtered_data() %>%
      group_by(platform) %>%
      summarise(total_sales = sum(global_sales, na.rm = TRUE))
    
    n_platform <- n_distinct(data$platform)
    
    data %>%
      ggplot(aes(x = reorder(platform, total_sales), y = total_sales, fill = platform)) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = mono_blue(n_platform)) +
      coord_flip() +
      apple_theme +
      labs(x = "Platform", y = "Global Sales")
  })
  
  output$topPlatform <- renderUI({
    top <- filtered_data() %>%
      group_by(platform) %>%
      summarise(total_sales = sum(global_sales, na.rm = TRUE)) %>%
      arrange(desc(total_sales)) %>%
      slice(1)
    
    div(
      style = "margin-top:6px; font-size:14px; color:#5c7fa3;",
      paste("Top Platform:", top$platform)
    )
  })
  

  # Publisher Bar Chart (Top 10)

  output$publisherBar <- renderPlot({
    data <- filtered_data() %>%
      group_by(publisher) %>%
      summarise(total_sales = sum(global_sales, na.rm = TRUE)) %>%
      arrange(desc(total_sales)) %>%
      slice(1:10) %>%
      mutate(publisher = reorder(publisher, total_sales))
    
    data %>%
      ggplot(aes(x = publisher, y = total_sales, fill = publisher)) +
      geom_col(show.legend = FALSE) +
      scale_fill_manual(values = mono_blue(10)) +
      coord_flip() +
      apple_theme +
      labs(x = "Publisher", y = "Global Sales")
  })
  
  output$topPublisher <- renderUI({
    top <- filtered_data() %>%
      group_by(publisher) %>%
      summarise(total_sales = sum(global_sales, na.rm = TRUE)) %>%
      arrange(desc(total_sales)) %>%
      slice(1)
    
    div(
      style = "margin-top:6px; font-size:14px; color:#5c7fa3;",
      paste("Top Publisher:", top$publisher)
    )
  })
}

shinyApp(ui, server)
