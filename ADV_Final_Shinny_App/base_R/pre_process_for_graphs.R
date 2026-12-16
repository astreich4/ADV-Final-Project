library(tidyverse)
library(sf)

combine_parks_and_census <- function(parks_data_raw, census_data_raw) {
  parks_sf <- st_as_sf(parks_data_raw, coords = c("Lon", "Lat"), crs = 4326)
  parks_sf <- st_transform(parks_sf, st_crs(census_data_raw))
  combined <- st_join(parks_sf, census_data_raw, join = st_within)

  st_drop_geometry(combined) |>
    filter(B13004_1 > 0) |>
    mutate(
      pct_poor       = B13004_2 / B13004_1,  # under 1.00
      pct_struggling = B13004_3 / B13004_1,  # 1.00 to 1.99
      pct_doing_ok   = B13004_5 / B13004_1   # 2.00 and over
    )
}

make_grouped_percentage <- function(combined_df) {
  combined_df |>
    pivot_longer(c(pct_poor, pct_struggling, pct_doing_ok),
                 names_to = "group", values_to = "share") |>
    mutate(group = factor(group,
                          levels = c("pct_poor", "pct_struggling", "pct_doing_ok"),
                          labels = c("Doing poorly", "Struggling", "Doing ok"))) |>
    group_by(Park_Type, group) |>
    summarise(median_share = median(share, na.rm = TRUE), .groups = "drop")
}


plot_park_pop <- function(grouped_percentage, selected_groups, group_colors) {
  grouped_percentage |>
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

make_share_parks <- function(combined_df) {
  combined_df |>
    mutate(group = c("Doing poorly", "Struggling", "Doing ok")[
      max.col(cbind(B13004_2, B13004_3, B13004_5), ties.method = "first")
    ])
}

athletic_col <- c("Aqua_Feat__Pool","Ballfield","Basketball","Complex__Tennis","Disk_Golf","Driving_Range","Hockey__Ice","Multiuse_Court","Tennis","Volleyball")
recreation_col<-c("Playground__Local","Picnic_Grounds","Playground__Destination","Aqua_Feat__Spray","Public_Art","Garden__Community", "Garden__Display","Loop_Walk","MP_Field__Large","MP_Field__Small","Natural_Area","Open_Turf","Open_Water","Water_Access__General","Water_Feature")

feature_sets <- list(
  "Recreation" = recreation_col,
  "Athletic"   = athletic_col
)

make_breakdown <- function(combined_df, feature_cols) {
  missing_cols <- setdiff(feature_cols, names(combined_df))
  if (length(missing_cols) > 0) {
    stop("Columns not found in data: ", paste(missing_cols, collapse = ", "))
  }

  make_share_parks(combined_df) |>
    mutate(group = factor(group, levels = c("Doing poorly", "Struggling", "Doing ok"))) |>
    pivot_longer(all_of(feature_cols), names_to = "feature", values_to = "count") |>
    group_by(group, feature) |>
    summarise(pct_with_feature = mean(replace_na(count, 0) > 0), .groups = "drop")
}
