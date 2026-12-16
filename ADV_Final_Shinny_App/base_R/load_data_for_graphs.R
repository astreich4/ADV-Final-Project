library(tidyverse)
library(sf)

load_parks_data <- function(path = "./data/plf_SB.csv") {
  if (!file.exists(path)) {
    stop("Make sure your wd is set correctlt, required data file was not found: ", path)
  }
  
  read.csv(path)
}

load_census_data <- function(path = "./data/2020_CensusData/2020_CensusData.shp") {
  if (!file.exists(path)) {
    stop("Make sure your wd is set correctlt, required data file was not found: ", path)}
  ########### DANIEL EDIT
    st_read(path)
}

##### DANIEL ADDED
load_district_data <- function(path = "./data/City_Council_Districts/City_Council_Districts.shp") {
    if (!file.exists(path)) {
    stop("Make sure your wd is set correctlt, required data file was not found: ", path)
  }
  st_read(path)
}
  
