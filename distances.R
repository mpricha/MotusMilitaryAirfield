library(sf)
library(sp)
library(mapview)
library(tidyverse)
library(ggmap)
library(ggplot2)
library(ggtext)


poly.df <- st_read("gfafb_landscape2.kml") 

source("distance_functions.R")

# See map
mapview(poly.df)

a <- poly.df %>%
  filter(Name %in% c("Node Zone","GFAFB Airfield","GFAFB Main","GFAFB Lagoons", "Oakville",
                     "Pender Waterfowl Production Area","Mekinock Waterfowl Production Area",
                     "Prairie Chicken Wildlife Management Area", "Turtle River State Park",
                     "Hart Waterfowl Production Area", "Clemetson Waterfowl Production Area",
                     "Kellys Slough","Turtle River Waterfowl Production Area")) %>% 
  st_centroid()
mapview(a)

#pick the airfield which has the nodes
nodezone <- get_feature(poly.df,"GFAFB Airfield")

nodezone_poly <- as.data.frame(nodezone[[1]][[1]]) %>%
  rename(Lon = V1, Lat = V2)

st_crs(nodezone)

#pull up capture data with locations of territories
captureData <- read.csv("RWBL_WEME_BandingData.csv") %>%
  select(Date,Latitude,Longitude,Species,Age,Sex,Weight,mfgID = CTT.Tag....tag.label.,tagID = TagID.Motus)

capturePoints <- captureData %>%
  select(tagID,Latitude,Longitude)

capturePoints_sf <- st_as_sf(capturePoints, crs = st_crs(nodezone), coords = c("Longitude", "Latitude"))
st_crs(capturePoints_sf)

# check if crs are equal
all.equal(st_crs(capturePoints_sf),st_crs(nodezone))

#find distance between capture point and the edge of the airfield (i.e., nodezone)
dist_to_runway <- st_distance(capturePoints_sf, nodezone)%>%
  tibble::as_tibble() %>% 
  dplyr::mutate(tagID = capturePoints_sf$tagID) %>% 
  dplyr::select(tagID, dplyr::everything()) %>%
  left_join(captureData)

dist_to_runway$value <- as.numeric(dist_to_runway$value)

write.csv(dist_to_runway, "dist_to_runway.csv")


