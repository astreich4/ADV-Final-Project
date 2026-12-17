library(tidyverse)

filter_crime_data_to_sb <- function(x) {
  x %>%
    filter(
      between(lat, 41.59, 41.78),
      between(lon, -86.37, -86.18)
    )
}


library(dplyr)
library(tidyr)
library(ggplot2)

calculate_crime_distances <- function(
    crime_data,
    street_lights_data,
    abandoned_property_parcels_data
) {
  
  # Convert crime locations into spatial points
  crime_sf <- crime_data |>
    filter(is.finite(lon), is.finite(lat)) |>
    st_as_sf(
      coords = c("lon", "lat"),
      crs = 4326,
      remove = FALSE
    ) |>
    st_transform(26916)
  
  # Convert street lights into spatial points
  lights_sf <- street_lights_data |>
    filter(is.finite(Lon), is.finite(Lat)) |>
    st_as_sf(
      coords = c("Lon", "Lat"),
      crs = 4326
    ) |>
    st_transform(26916)
  
  # Transform abandoned property polygons
  parcels_sf <- abandoned_property_parcels_data |>
    st_transform(26916) |>
    st_make_valid()
  
  parcels_sf <- parcels_sf[!st_is_empty(parcels_sf), ]
  
  # Find the nearest street light for each crime
  nearest_light <- st_nearest_feature(
    crime_sf,
    lights_sf
  )
  
  # Find the nearest abandoned parcel for each crime
  nearest_parcel <- st_nearest_feature(
    crime_sf,
    parcels_sf
  )
  
  # Calculate distances in meters
  crime_sf |>
    mutate(
      distance_to_light = as.numeric(
        st_distance(
          geometry,
          st_geometry(lights_sf)[nearest_light],
          by_element = TRUE
        )
      ),
      
      distance_to_parcel = as.numeric(
        st_distance(
          geometry,
          st_geometry(parcels_sf)[nearest_parcel],
          by_element = TRUE
        )
      )
    ) |>
    st_drop_geometry()
}

group_crime_distances <- function(crime_distances) {
  crime_distances |>
    pivot_longer(
      cols = c(distance_to_light, distance_to_parcel),
      names_to = "feature",
      values_to = "distance"
    ) |>
    mutate(
      feature = recode(
        feature,
        distance_to_light = "Street Lights",
        distance_to_parcel = "Abandoned Parcels"
      ),
      distance_group = cut(
        distance,
        breaks = c(0, 25, 50, 100, 200, 500, Inf),
        labels = c(
          "0–25 m",
          "25–50 m",
          "50–100 m",
          "100–200 m",
          "200–500 m",
          "500+ m"
        ),
        include.lowest = TRUE,
        right = FALSE
      )
    ) |>
    filter(!is.na(distance_group)) |>
    count(feature, distance_group, .drop = FALSE)
}

