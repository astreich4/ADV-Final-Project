library(tidyverse)

filter_crime_data_to_sb <- function(x) {
  x %>%
    filter(
      between(lat, 41.59, 41.78),
      between(lon, -86.37, -86.18)
    )
}


