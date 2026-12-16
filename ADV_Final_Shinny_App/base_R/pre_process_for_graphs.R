library(tidyverse)
library(sf)

make_grouped_percentage <- function(parks_data_raw, census_data_raw) {
  parks_sf <- st_as_sf(parks_data_raw, coords = c("Lon", "Lat"), crs = 4326)
  
  parks_sf <- st_transform(parks_sf, st_crs(census_data_raw))
  
  combined <- st_join(parks_sf, census_data_raw, join = st_within)
  
  combined_df <- st_drop_geometry(combined)
  
  
  combined_df <- combined_df |>
    filter(B13004_1 > 0) |>
    mutate(
      pct_poor       = B13004_2 / B13004_1,  # under 1.00
      pct_struggling = B13004_3 / B13004_1,  # 1.00 to 1.99
      pct_doing_ok   = B13004_5 / B13004_1   # 2.00 and over
    )
  
  
   combined_df |>
    pivot_longer(c(pct_poor, pct_struggling, pct_doing_ok),
                 names_to = "group", values_to = "share") |>
    mutate(group = factor(group,
                          levels = c("pct_poor", "pct_struggling", "pct_doing_ok"),
                          labels = c("Doing poorly", "Struggling", "Doing ok"))) |>
    group_by(Park_Type, group) |>
    summarise(median_share = median(share, na.rm = TRUE), .groups = "drop")
}


plot_park_pop <- function(combined_df, selected_groups) {
  select_park_pop(combined_df) |>
    filter(group %in% selected_groups) |>
    ggplot(aes(x = Park_Type, y = median_share, color = group)) +
    geom_point(size = 4) +
    scale_color_manual(values = group_colors) +
    scale_y_continuous(labels = scales::percent) +
    labs(
      x = "Park type",
      y = "Median share of population",
      color = NULL
    ) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

