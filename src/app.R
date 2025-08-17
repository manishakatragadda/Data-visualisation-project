library(shiny)
library(leaflet)
library(leaflegend)
library(dplyr)
library(plotly)
library(tidyr)
library(sunburstR)
library(stringr)
library(shinyWidgets)

# Load the data
data <- read.csv("geo_code_industrywide.csv")
data$month_year <- as.Date(data$month_year)
data$year <- as.numeric(format(data$month_year, "%Y"))
data$month <- as.numeric(format(data$month_year, "%m"))
hierarchical_data <- read_csv("hierarchical_data.csv")

# Define ranges and corresponding radii
get_radius <- function(turnover) {
  if (turnover < 500) {
    return(500)
  } else if (turnover >= 500 & turnover < 1000) {
    return(1000)
  } else {
    return(1500)
  }
}

# UI
ui <- fluidPage(
  tags$head(tags$script(HTML('
    $(document).on("shiny:connected", function(e) {
      alert("Welcome to the CPI, Retailer Turnover and Wage Analysis Dashboard! This project aims to provide insights into economic indicators across different regions and sectors. Use the filters and tabs to explore various visualizations. Enjoy your analysis!");
    });
  '))),
  titlePanel(
    div(
      style = "color: #0066cc; font-size: 24px; text-align: center; font-weight: bold;",
      "CPI,Retailer Turnover and Wage Analysis"
    )
  ),
  tabsetPanel(
    tabPanel("Tab 1",
             fluidRow(
               column(3,
                      selectInput("sector", "Select Sector:",
                                  choices = c("Clothing", "Food", "Household_Goods"),
                                  selected = "Clothing",
                                  multiple = FALSE)
               ),
               column(9,
                      leafletOutput("choropleth_map"),
                      div(
                        style = "margin-top: 10px; color: #333333; font-size: 16px;",
                        "This choropleth map  is a powerful visualization that helps users understand the geographic distribution of economic activity across different regions. It uses circle markers to represent two key metrics: Consumer Price Index (CPI) percentage change and total turnover percentage change. The size of each circle corresponds to the total turnover percentage change, with larger circles indicating higher turnover. The color intensity of the circles represents the CPI percentage change, with darker shades indicating a higher percentage change. This dual representation allows users to quickly grasp how regions compare in terms of both CPI and turnover changes. By interacting with the map, users can gain insights into regional economic performance and identify areas of significant activity."
                      )
               )
             ),
             fluidRow(
               column(3,
                      sliderInput("month_year1", "Select Month-Year:",
                                  min = as.Date(min(data$month_year)),
                                  max = as.Date(max(data$month_year)),
                                  value = c(as.Date(min(data$month_year)), as.Date(max(data$month_year))),
                                  timeFormat = "%Y-%m",
                                  step = 8,
                                  animate = animationOptions(interval = 1000, loop = FALSE))
               ),
               column(9,
                      plotlyOutput("line_plot"),
                      div(
                        style = "margin-top: 10px; color: #333333; font-size: 16px;",
                        "The line chart provides a temporal view of the CPI and turnover percentage changes over time. This chart is crucial for identifying trends, patterns, and anomalies in economic indicators. Users can see how the CPI and turnover have fluctuated on a monthly basis, which can help in understanding the impact of seasonal variations, policy changes, or external economic factors. By observing the lines for CPI and turnover, users can compare the two metrics and see if they move in tandem or diverge at certain points, providing valuable insights into the relationship between price changes and business activity."
                      )
               )
             )
    ),
    tabPanel("Tab 2",
             fluidRow(
               column(6,
                      selectInput("region2", "Select Region:",
                                  choices = unique(data$region),
                                  selected = unique(data$region)[1],
                                  multiple = FALSE)
               ),
               column(6,
                      selectInput("metric", "Select Metric:", 
                                  choices = c("CPI" = "cpi", "Wage" = "wage"))
               )
             ),
             fluidRow(
               column(6,
                      plotlyOutput("bar_plot"),
                      div(
                        style = "margin-top: 10px; color: #333333; font-size: 16px;",
                        "The bar chart focuses on the average CPI and wages over time for a selected region. This visualization helps users compare these two important economic indicators side by side. Each bar represents a time period, and the height of the bar indicates the magnitude of the CPI or wages. By comparing the bars, users can see how the average CPI and wages have evolved over time in the selected region. This chart is particularly useful for policymakers and business analysts who need to understand the interplay between wages and price levels in different regions."
                      )
               ),
               column(6,
                      sunburstOutput("sunburst_plot"),
                      div(
                        style = "margin-top: 10px; color: #333333; font-size: 16px;",
                        "The sunburst chart provides a hierarchical view of the CPI and wages data. This chart breaks down the data into multiple levels, starting from broader categories and moving into more specific subcategories. The sunburst chart is divided into segments, with each segment representing a category or subcategory. The size of each segment corresponds to the value of the metric (CPI or wages) for that category. This visualization is useful for understanding the composition and distribution of economic data, allowing users to drill down into specific areas of interest and see how different categories contribute to the overall metrics."
                      )
               )
             )
    )
  ),
  tags$style(HTML("
    .shiny-output-error { visibility: hidden; }
    .shiny-output-error:before { visibility: hidden; }
    .navbar { background-color: #3399ff; }
    .tab-content { background-color: #f0f8ff; padding: 20px; border-radius: 5px; }
  "))
)

# Server
server <- function(input, output, session) {
  filtered_data1 <- reactive({
    req(input$sector, input$month_year1)
    sector_col_cpi <- paste0(tolower(input$sector), "_cpi")
    sector_col_turnover <- paste0(tolower(input$sector), "_turnover")
    
    data %>%
      filter(month_year >= input$month_year1[1] & month_year <= input$month_year1[2]) %>%
      group_by(region, lat, long) %>%
      summarise(
        cpi = mean(get(sector_col_cpi), na.rm = TRUE),
        turnover = sum(get(sector_col_turnover), na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      mutate(
        total_cpi = cpi,
        total_turnover = turnover,
        radius = sapply(turnover, get_radius)
      )
  })
  
  filtered_data2 <- reactive({
    req(input$region2)
    data %>%
      filter(region == input$region2) %>%
      mutate(
        cpi = rowMeans(select(., contains("_cpi")), na.rm = TRUE)
      )
  })
  
  filtered_hierarchy <- reactive({
    req(input$metric)
    hierarchical_data %>%
      filter(tolower(metric) == tolower(input$metric))
  })
  
  # Create the initial map
  output$choropleth_map <- renderLeaflet({
    leaflet() %>%
      addTiles()%>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 3)
  })
  
  # Observe the slider input for animation
  observe({
    data_agg <- filtered_data1()
    
    leafletProxy("choropleth_map", data = data_agg) %>%
      clearMarkers() %>%
      addCircleMarkers(
        lat = ~lat,
        lng = ~long,
        radius = ~radius/40,
        color = ~colorNumeric("YlOrRd", total_cpi)(total_cpi),
        fillOpacity = 0.7,
        popup = ~paste("Region:", region, "<br>",
                       "Total CPI (%Change):", round(total_cpi, 2), "<br>",
                       "Total Turnover (%Change):", round(total_turnover, 2))
      ) %>%
      clearControls() %>%
      addLegend(
        "bottomright",
        pal = colorNumeric("YlOrRd", data_agg$total_cpi),
        values = data_agg$total_cpi,
        title = "Total CPI (%Change)"
      ) %>%
      addLegendSize(
        values = c(500, 1000, 1500),
        color = 'black',
        title = 'Total Turnover (%Change)',
        shape = 'circle',
        orientation = 'horizontal',
        fillColor = "gray",
        strokeWidth = 1,
        opacity = .5,
        fillOpacity = .5,
        breaks = 3,
        baseSize = 40,
        position = 'bottomleft'
      )
  })
  
  output$line_plot <- renderPlotly({
    line_data <- data %>%
      filter(month_year >= input$month_year1[1] & month_year <= input$month_year1[2]) %>%
      group_by(month_year) %>%
      summarise(
        cpi_change = mean(get(paste0(tolower(input$sector), "_cpi")), na.rm = TRUE),
        turnover_change = sum(get(paste0(tolower(input$sector), "_turnover")), na.rm = TRUE),
        .groups = 'drop'
      )
    
    plot_ly(data = line_data, x = ~month_year) %>%
      add_lines(y = ~cpi_change, name = 'CPI Percentage Change', line = list(color = 'rgb(55, 83, 109)')) %>%
      add_lines(y = ~turnover_change, name = 'Turnover Percentage Change', line = list(color = 'rgb(26, 118, 255)')) %>%
                  layout(
                    title = "CPI and Turnover Percentage Change Over Time",
                    xaxis = list(title = "Date"),
                    yaxis = list(title = "Percentage Change"),
                    legend = list(x = 0.1, y = 0.9)
                  )
  })
    
    output$bar_plot <- renderPlotly({
      bar_data <- filtered_data2()
      
      plot_ly(bar_data, x = ~month_year) %>%
        add_bars(y = ~wage, name = 'Wages', marker = list(color = 'rgb(55, 83, 109)')) %>%
        add_bars(y = ~cpi, name = 'CPI', marker = list(color = 'rgb(26, 118, 255)')) %>%
        layout(
          title = "Wages and CPI Over Time",
          xaxis = list(title = "Date"),
          yaxis = list(title = "Percentage Change"),
          barmode = 'group',
          legend = list(x = 0.1, y = 0.9)
        )
    })
    
    output$sunburst_plot <- renderSunburst({
      filtered_hierarchy_data <- filtered_hierarchy()
      print(nrow(filtered_hierarchy_data))
      
      if (nrow(filtered_hierarchy_data) == 0) {
        return(NULL) # Handle case where no data is available
      }
      
      sunburst(filtered_hierarchy_data)
    })
}

shinyApp(ui = ui, server = server)
