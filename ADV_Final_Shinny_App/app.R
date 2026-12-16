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
source("base_R/load_data_for_graphs.R")
source("base_R/pre_process_for_graphs.R")


#load in data
crime_data <- load_crime_data()
street_lights_data <- load_street_lights_data()
parks_data <- load_parks_data()
abandoned_property_parcels_data <- load_abandoned_property_parcels_data()
parks_data <- load_parks_data()
census_data <- load_census_data()
combined_df <- combine_parks_and_census(parks_data, census_data)
grouped_percentage <- make_grouped_percentage(combined_df)
share_of_parks <- make_share_parks(combined_df)

#define colors:
group_colors <- c("Doing poorly" = "#AE9142",
                  "Struggling"   = "#8A8D8F",
                  "Doing ok"     = "#0C2340")


# Define UI for application that draws a histogram
ui <- fluidPage(
  titlePanel("South Bend Through Data", windowTitle = "South Bend Data Dashboard"),
  navset_tab( 
    nav_panel("A", 
              h2("South Bend Map"),
              leafletOutput("leafMapOne", height = "600px")), 
    nav_panel("B", "Page B content"), 
    nav_panel("C", h2("Parks & Social Demographics"),
              plotOutput(outputId = "parks_bar"),
              plotOutput("parks_pop_scatter"),
              card(
                card_header("Test"),
                checkboxGroupInput(
                  inputId = "poverty_level",
                  label = "Select poverty level:",
                  choices = names(group_colors),
                  selected = names(group_colors),
                  inline = TRUE
                ),
                
                plotOutput("park_pop_plot"),
                plotOutput("share_parks"),
                card(
                  full_screen = TRUE,
                  card_header("Park features by income group"),
                  selectInput("features", "Features",
                              choices = feature_sets,
                              selected = recreation_col,
                              multiple = TRUE),
                  plotOutput("breakdown_plot")
                )
              )) 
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
    
    output$parks_bar <- renderPlot({ggplot(parks_data, aes(x = Park_Type)) +
      geom_bar(fill = "#0C2340") +
      labs(x = "Park Types", y = "Count") + 
      scale_x_discrete(labels = scales::label_wrap(10))
      })
    
    output$parks_pop_scatter <- renderPlot({ grouped_percentage %>%
      ggplot(aes(x = Park_Type, y = median_share, color = group)) +
        geom_point(size = 4) +
        scale_color_manual(values = c("Doing poorly" = "#AE9142",
                                      "Struggling" = "#8A8D8F",
                                      "Doing ok" = "#0C2340")) +
        scale_y_continuous(labels = scales::percent) +
        labs(x = "Park type", y = "Median share of population", color = NULL) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })
    output$share_parks <- renderPlot({share_of_parks|>
        ggplot(aes(x = group, fill = Park_Type)) +
        geom_bar(position = "fill") +
        scale_y_continuous(labels = scales::percent) +
        labs(x = "Dominant group in the area", y = "Share of parks", fill = "Park type")
    })
    breakdown_data <- reactive({
      req(input$features)
      make_breakdown(combined_df, input$features)
    })
    output$breakdown_plot <- renderPlot({
      ggplot(breakdown_data(), aes(x = group, y = pct_with_feature, fill = group)) +
        geom_col() +
        facet_wrap(~ feature) +
        scale_y_continuous(labels = scales::percent) +
        scale_fill_manual(values = c("Doing poorly" = "#AE9142",
                                     "Struggling"   = "#8A8D8F",
                                     "Doing ok"     = "#0C2340")) +
        labs(x = "Dominant group in the area", y = "Share of parks with this feature") +
        theme(legend.position = "right",
              axis.text.x = element_text(angle = 45, hjust = 1))
    })

    
    output$park_pop_plot <- renderPlot({
      req(input$poverty_level)
      
      plot_park_pop(
        grouped_percentage,
        selected_groups = input$poverty_level,
        group_colors = group_colors
      )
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
