#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

######
# AI Disclosure: AI was used to help debug issues, integrate spacial components, and format code.
######

library(shiny)
library(bslib)
library(leaflet)
library(leaflet.extras)
library(tidyverse)
library(sf)

# Resolve paths when running from the app directory or the repository root.
app_dir <- if (dir.exists("base_R")) "." else "ADV_Final_Shinny_App"
base_r_path <- file.path(app_dir, "base_R")
data_path <- file.path(app_dir, "data")

source(file.path(base_r_path, "load_data_for_map.R"))
source(file.path(base_r_path, "load_data_for_graphs.R"))
source(file.path(base_r_path, "pre_process_for_graphs.R"))
source(file.path(base_r_path, "pre_process_data_for_map.R"))

crime_data <- load_crime_data(file.path(data_path, "crime_SB.csv"))
street_lights_data <- load_street_lights_data(file.path(data_path, "sl_SB.csv"))
parks_data <- load_parks_data(file.path(data_path, "plf_SB.csv"))
abandoned_property_parcels_data <- load_abandoned_property_parcels_data(
  file.path(data_path, "Abandoned_Property_Parcels", "Abandoned_Property_Parcels.shp")
)

#Pre Processing
crime_distances <- calculate_crime_distances(
  crime_data,
  street_lights_data,
  abandoned_property_parcels_data
)

grouped_crime_distances <- group_crime_distances(
  crime_distances
)

crime_data <- filter_crime_data_to_sb(crime_data)

census_data <- load_census_data(file.path(data_path, "2020_CensusData", "2020_CensusData.shp"))
district_data <- load_district_data(file.path(data_path, "City_Council_Districts", "City_Council_Districts.shp"))
combined_df <- combine_parks_and_census(parks_data, census_data)
grouped_percentage <- make_grouped_percentage(combined_df)
share_of_parks <- make_share_parks(combined_df)


#the below could be split into the pre processing file if we had more time
# fix district polygons
districts_map <-
  district_data |>
  st_make_valid() |>
  st_transform(4326)

# create popup text
districts_map$popup <- paste('<b>District:</b> ', districts_map$Dist, ' (', districts_map$Num, ')<br>',
                             '<b>Council Member:</b> ', districts_map$Council_Me, sep = '')

# create spatial df of crimes, add month and district
crime.spatial <-
  crime_data |>
  mutate(crime_month = floor_date(as.Date(date), 'month')) |>
  st_as_sf(coords = c('lon', 'lat')) |>
  st_set_crs(value = 4326) |>
  st_join(districts_map |> select(Num, Council_Me)) |>
  mutate(District = ifelse(is.na(Num), 'Outside districts',
                           paste('District ', Num, ' (', Council_Me, ')', sep = '')))

# create df without geometry for counting
crime_df <-
  crime.spatial |>
  st_drop_geometry()

# store list of months for sliders
months_list <- sort(unique(crime_df$crime_month))

# count crimes per month for line chart
monthly_crime_counts <-
  crime_df |>
  count(crime_month, name = 'incidents')

# count crimes per district per month for monthly table
district_monthly_tbl <-
  crime_df |>
  count(crime_month, District, name = 'Incidents') |>
  group_by(crime_month) |>
  mutate(`% of Month` = round(100 * Incidents / sum(Incidents), 1)) |>
  ungroup() |>
  arrange(desc(Incidents), District)

# calculate stats per district for summary table
district_summary_tbl <-
  crime_df |>
  count(District, crime_month) |>
  complete(District, crime_month, fill = list(n = 0)) |>  # count missing months as 0
  group_by(District) |>
  summarise(
    `Total Incidents` = sum(n),
    `% of Total`      = round(100 * sum(n)/nrow(crime_df), 2),
    `Mean / Mo`       = round(mean(n), 2),
    `Median / Mo`     = round(median(n), 1),
    `Min / Mo`        = min(n),
    `Max / Mo`        = max(n)
  ) |>
  arrange(desc(`Total Incidents`))

# create month slider, starting at first month
month_slider <- function(id) {
  slider <- sliderInput(id, 'Monthly Slider (YYYY-MM):',
                        min = 0, max = length(months_list) - 1, value = 0, step = 1,
                        width = '100%')

  # add YYYY-MM labels (children[[2]] is the slider, children[[1]] is its title)
  slider$children[[2]]$attribs$`data-values` <- paste(format(months_list, '%Y-%m'), collapse = ',')

  # add space so first and last labels are not cut off
  div(style = 'padding: 0 20px;', slider)
}

# add heatmap and points for one month of crimes
add_crime_layers <- function(map, month_data) {
  map |>
    addHeatmap(data = month_data,
               radius = 22, blur = 14, minOpacity = 0.45, max = 0.6, group = 'Crime Heatmap') |>
    addCircleMarkers(data = month_data,
                     color = 'black', weight = 1, fillOpacity = 0.85, radius = 4, group = 'Crime Points')
}

#define colors:
group_colors <- c("Doing poorly" = "#AE9142",
                  "Struggling"   = "#8A8D8F",
                  "Doing ok"     = "#0C2340")



tab_one_content <- card(
  h2("The City at a Glance"),
  
  layout_columns(
    col_widths = c(3, 3, 3, 3),
    
    value_box(
      title = "Recorded Crimes",
      value = format(nrow(crime_data), big.mark = ","),
      theme = "danger"
    ),
    
    value_box(
      title = "Street Lights",
      value = format(nrow(street_lights_data), big.mark = ","),
      theme = "warning"
    ),
    
    value_box(
      title = "Public Parks",
      value = nrow(parks_data),
      theme = "success"
    ),
    
    value_box(
      title = "Abandoned Property Parcels",
      value = nrow(abandoned_property_parcels_data),
      theme = "primary"
    )
  ),
  
  leafletOutput("leafMapOne", height = "600px"),
  
  layout_columns(
    col_widths = c(6, 6),
    
    card(
      card_header(h2("Crime Proximity to Street Lights")),
      plotOutput("crime_light_distance")
    ),
    
    card(
      card_header(h2("Crime Proximity to Abandoned Properties")),
      plotOutput("crime_parcel_distance")
    )
  ),
  
  tags$footer(
    tags$hr(),
    p("Designed by Adam Streich"),
    style = "text-align: center; color: grey;"
  )
)

tab_two_content <- card(
  h2('Crime Data Exploration'),
  h3('Crime Heatmap by Month'),
  
  # slider and incident count
  card(
    card_header('Time Period Controls'),
    month_slider('crime_month_slider'),
    textOutput('month_count_label')
  ),
  
  # map
  leafletOutput('leafMapCrimePeriods', height = '600px'),
  
  # line chart
  card(
    card_header('Monthly Crime Trend'),
    plotOutput('crime_month_line')
  ),
  
  # district table and second slider so user doesnt have to scroll
  # to the top to change month
  card(
    card_header('District Crime Summary Table'),
    radioButtons('district_table_mode', 'Table View:',
                 choices = c('District Summary Stats' = 'summary',
                             'Districts Crime Monthly' = 'monthly'),
                 inline = TRUE),
    tableOutput('district_crime_table'),
    month_slider('crime_month_slider_bottom')
  ),
  tags$footer(
    tags$hr(),
    p("Designed by Daniel Soffera"),
    style = "text-align: center; color: grey;"
  )
)


tab_three_content <- card(
  h2("Parks & Economic Demographics"),
  
  card(
    card_header(h2("Park Type Distribution")),
    
    plotOutput("parks_bar")
  ),
  
  card(
    card_header(h2("Population Share by Park Type")),
    
    plotOutput("parks_pop_scatter")
  ),
  
  card(
    card_header(h2("Park Types by Poverty Level")),
    
    checkboxGroupInput(
      inputId = "poverty_level",
      label = "Select poverty level:",
      choices = names(group_colors),
      selected = names(group_colors),
      inline = TRUE
    ),
    
    plotOutput("park_pop_plot")
  ),
  
  card(
    card_header(h2("Share of Parks by Income Group")),
    
    plotOutput("share_parks")
  ),
  
  card(
    card_header(h2("Park Features by Income Group")),
    
    selectizeInput(
      inputId = "features",
      label = "Features",
      choices = feature_sets,
      selected = recreation_col,
      multiple = TRUE,
      options = list(
        plugins = list("remove_button"),
        placeholder = "Select park features"
      )
    ),
    
    plotOutput("breakdown_plot")
  ),
  
  tags$footer(
    tags$hr(),
    p("Designed by Russ Place"),
    style = "text-align: center; color: grey;"
  )
)

# Define tabbed UI 
ui <- fluidPage(
  titlePanel(
    "South Bend Through Data",
    windowTitle = "South Bend Data Dashboard"
  ),
  
  navset_tab(
    id = "tab",
    
    nav_panel(
      "City Overview",
      tab_one_content
    ),
    
    nav_panel(
      "Crime Data Deep Dive",
      tab_two_content
    ),
    
    nav_panel(
      "Park Features and Economic Demographic Plots",
      tab_three_content
    )
  )
)


# Define server logic required to draw a histogram
server <- function(input, output, session) {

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
        scale_color_manual(values = group_colors) +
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
        scale_fill_manual(values = group_colors) +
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
        addRectangles(
          data = parks_data,
          lng1 = ~Lon - 0.0004,
          lat1 = ~Lat - 0.0003,
          lng2 = ~Lon + 0.0004,
          lat2 = ~Lat + 0.0003,
          fillColor = "#14532D",
          fillOpacity = 0.9,
          color = "#052E16",
          weight = 1.5,
          opacity = 1,
          popup = ~Park_Name,
          group = "Parks Data",
          highlightOptions = highlightOptions(
            weight = 3,
            color = "white",
            fillOpacity = 1,
            bringToFront = TRUE
          )
        ) %>%
        addPolygons(
          data = abandoned_property_parcels_data,
          fillColor = "black",
          fillOpacity = 0.85,
          color = "black",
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
        ) %>%
        addLegend(
          position = "bottomright",
          colors = c("orange", "#14532D", "black"),
          labels = c(
            "Street lights",
            "Public parks",
            "Abandoned properties"
          ),
          opacity = 1,
          title = "Map Legend"
        ) %>%
        addScaleBar(
          position = "bottomleft",
          options = scaleBarOptions(
            metric = TRUE,
            imperial = TRUE
          )
        )
    })
    
    output$crime_light_distance <- renderPlot({
      grouped_crime_distances |>
        filter(feature == "Street Lights") |>
        ggplot(aes(x = distance_group, y = n)) +
        geom_col(fill = "orange", color = "black", width = 0.75) +
        scale_y_continuous(labels = scales::label_comma()) +
        labs(
          x = "Distance to nearest street light",
          y = "Number of recorded crimes"
        ) +
        theme_minimal() +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1)
        )
    })
    
    output$crime_parcel_distance <- renderPlot({
      grouped_crime_distances |>
        filter(feature == "Abandoned Parcels") |>
        ggplot(aes(x = distance_group, y = n)) +
        geom_col(fill = "black", width = 0.75) +
        scale_y_continuous(labels = scales::label_comma()) +
        labs(
          x = "Distance to nearest abandoned parcel",
          y = "Number of recorded crimes"
        ) +
        theme_minimal() +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1)
        )
    })

    # keep the two sliders in sync
    observeEvent(input$crime_month_slider, {
      req(input$crime_month_slider_bottom)
      if (input$crime_month_slider != input$crime_month_slider_bottom) {
        updateSliderInput(session, 'crime_month_slider_bottom', value = input$crime_month_slider)
      }
    })

    observeEvent(input$crime_month_slider_bottom, {
      req(input$crime_month_slider)
      if (input$crime_month_slider != input$crime_month_slider_bottom) {
        updateSliderInput(session, 'crime_month_slider', value = input$crime_month_slider_bottom)
      }
    })

    # get selected month. + 1 because slider starts at 0
    selected_month <- reactive({
      req(input$crime_month_slider)
      months_list[input$crime_month_slider + 1]
    })

    # get crimes in selected month
    selected_crimes <- reactive({
      crime.spatial |>
        filter(crime_month == selected_month())
    })

    # display month and incident count above map
    output$month_count_label <- renderText({
      paste('Month: ', format(selected_month(), '%Y-%m'),
            ' | Incidents: ', nrow(selected_crimes()), sep = '')
    })

    # generate Leaflet map
    # isolate() prevents full reload when month changes
    output$leafMapCrimePeriods <- renderLeaflet({
      month_data <- isolate(selected_crimes())
      leaflet() |>
        addTiles() |>
        addPolygons(data = districts_map,
                    popup = ~popup, label = ~paste('District', Num, '-', Council_Me),
                    color = 'black', weight = 2.5, opacity = 0.95,
                    fillColor = 'navy', fillOpacity = 0.05, group = 'Districts') |>
        add_crime_layers(month_data) |>
        addLayersControl(
          overlayGroups = c('Districts', 'Crime Heatmap', 'Crime Points'),
          options = layersControlOptions(collapsed = FALSE))
    })

    # update crimes when month changes, keep map zoom
    observeEvent(selected_crimes(), {
      leafletProxy('leafMapCrimePeriods') |>
        clearGroup('Crime Heatmap') |>
        clearGroup('Crime Points') |>
        add_crime_layers(selected_crimes())
    })

    # create line chart, selected month in gold
    output$crime_month_line <- renderPlot({
      # get selected month
      selected_row <-
        monthly_crime_counts |>
        filter(crime_month == selected_month())

      # create plot
      monthly_crime_counts |>
        ggplot(aes(x = crime_month, y = incidents)) +
          geom_line(color = 'navy', linewidth = 0.9) +
          geom_point(color = 'navy', size = 1.8, alpha = 0.7) +
          geom_vline(xintercept = selected_month(), color = 'gold', linetype = 'dashed', linewidth = 0.9) +
          geom_point(data = selected_row, color = 'gold', size = 4) +
          scale_x_date(date_breaks = '3 months', date_labels = '%Y-%m') +
          labs(x = 'Month', y = 'Crime Incidents',
               title = paste('Monthly Crime Incidents (Selected: ', format(selected_month(), '%Y-%m'), ')', sep = '')) +
          theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })

    # display selected district table
    output$district_crime_table <- renderTable({
      req(input$district_table_mode)
      if (input$district_table_mode == 'summary') {
        district_summary_tbl
      } else {
        district_monthly_tbl |>
          filter(crime_month == selected_month()) |>
          mutate(Month = format(crime_month, '%Y-%m')) |>
          select(Month, District, Incidents, `% of Month`)
      }
    }, striped = TRUE)
}

# Run the application 
shinyApp(ui = ui, server = server)
