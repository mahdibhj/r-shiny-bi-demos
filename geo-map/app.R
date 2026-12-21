# Load required libraries
library(shiny)
library(leaflet)
library(DT)
library(dplyr)

# Sample air quality data (replace this with your actual data)
air_quality_data <- data.frame(
  region = c("Île-de-France", "Provence-Alpes-Côte d'Azur", "Auvergne-Rhône-Alpes"),
  aqi = c(50, 70, 90), # Air Quality Index (AQI)
  lat = c(48.8566, 43.9352, 45.7640),
  lon = c(2.3522, 6.0169, 4.8357)
)

# Define UI
ui <- fluidPage(
  titlePanel("Air Quality in France Regions"),
  tabsetPanel(
    tabPanel("Map", leafletOutput("airQualityMap")),
    
    tabPanel("Data Table", 
             downloadButton("downloadData", "Download Data"),
             DTOutput("dataTable"))
  )
)

# Define server logic
server <- function(input, output, session) {
  output$airQualityMap <- renderLeaflet({
    leaflet(air_quality_data) %>%
      addTiles() %>%
      addCircles(
        lng = ~lon, lat = ~lat,
        color = ~ifelse(aqi <= 50, "green", ifelse(aqi <= 100, "orange", "red")),
        radius = ~aqi * 1000,
        popup = ~paste0("<strong>", region, "</strong><br/>AQI: ", aqi)
      )
  })
  
  output$dataTable <- renderDT({
    datatable(air_quality_data)
  })
  
  # Download handler for downloading data
  output$downloadData <- downloadHandler(
    filename = function() {
      paste("air_quality_data", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(air_quality_data, file, row.names = FALSE)
    }
  )
}

# Run the application
shinyApp(ui = ui, server = server)
