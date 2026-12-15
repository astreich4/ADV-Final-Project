#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(leaflet)
library(leaflet.extras)

#define files with functions
source("base_R/load_data_for_map.R")


#load in data
crime_data <- load_crime_data()
street_lights_data <- load_street_lights_data()
parks_data <- load_parks_data()
abandoned_property_parcels_data <- load_abandoned_property_parcels_data()


# Define UI for application that draws a histogram
ui <- fluidPage(
  titlePanel("South Bend Through Data", windowTitle = "South Bend Data Dashboard"),
  navset_tab( 
    nav_panel("A", 
              h2("South Bend Map"),
              leafletOutput("leafMapOne", height = "600px")), 
    nav_panel("B", "Page B content"), 
    nav_panel("C", "Page C content"), 
  ), 
  id = "tab"
  
)



# Define server logic required to draw a histogram
server <- function(input, output) {

    output$distPlot <- renderPlot({
        # generate bins based on input$bins from ui.R
        x    <- faithful[, 2]
        bins <- seq(min(x), max(x), length.out = input$bins + 1)

        # draw the histogram with the specified number of bins
        hist(x, breaks = bins, col = 'darkgray', border = 'white',
             xlab = 'Waiting time to next eruption (in mins)',
             main = 'Histogram of waiting times')
    })
    
    output$leafMapOne <- renderLeaflet({
      leaflet() %>%
        addTiles() %>%
        addHeatmap(
          data = crime_data,
          lng = ~lon,
          lat = ~lat,
          radius = 10,
          blur = 5,
          group = "Crime Data"
        ) %>%
        addCircles(
          data = street_lights_data,
          lng = ~Lon,
          lat = ~Lat,
          radius = 2,
          fillColor = "orange",
          fillOpacity = 1,
          stroke = TRUE,
          color = "black",
          weight = 1,
          opacity = 1,
          group = "Street Lights Data",
          highlightOptions = highlightOptions(
            weight = 4,
            color = "orange",
            fillOpacity = 1,
            bringToFront = TRUE
          )
        ) %>%
        addAwesomeMarkers(
          data = parks_data,
          lng = ~Lon,
          lat = ~Lat,
          icon = awesomeIcons(
            icon = "tree",
            library = "fa",
            markerColor = "green"
          ),
          popup = ~Park_Name,
          group = "Parks Data"
        ) %>%
        addPolygons(
          data = abandoned_property_parcels_data,
          fillColor = "black",
          fillOpacity = 0.85,
          color = "white",
          opacity = 1,
          weight = 2,
          stroke = TRUE,
          popup = ~Structures,
          group = "Abandoned Property Data",
          highlightOptions = highlightOptions(
            weight = 4,
            color = "black",
            fillOpacity = 1,
            bringToFront = TRUE
          )
        ) %>%
        addLayersControl(
          overlayGroups = c("Crime Data", "Street Lights Data","Parks Data","Abandoned Property Data"),
          options = layersControlOptions(collapsed = FALSE)
        )
    })
    
    
    
}

# Run the application 
shinyApp(ui = ui, server = server)
