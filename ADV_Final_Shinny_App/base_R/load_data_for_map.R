library(tidyverse)
library(sf)

#set your wd to be ADV_Final_Shinny_App
#functions to read in csv
load_crime_data <- function(path = "./data/crime_SB.csv") {
  if (!file.exists(path)) {
    stop("Make sure your wd is set correctlt, required data file was not found: ", path)
  }
  
  read.csv(path)
}

load_parks_data <- function(path = "./data/plf_SB.csv") {
  if (!file.exists(path)) {
    stop("Make sure your wd is set correctlt, required data file was not found: ", path)
  }
  
  read.csv(path)
}

load_street_lights_data <- function(path = "./data/sl_SB.csv") {
  if (!file.exists(path)) {
    stop("Make sure your wd is set correctlt, required data file was not found: ", path)
  }
  
  read.csv(path)
}

#function to read in shape file
load_abandoned_property_parcels_data <- function(path = "./data/Abandoned_Property_Parcels/Abandoned_Property_Parcels.shp") {
  if (!file.exists(path)) {
    stop("Make sure your wd is set correctlt, required data file was not found: ", path)
  }
  
  st_read(path)
}
