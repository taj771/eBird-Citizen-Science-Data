################################################################################
# Script:      09_AB_park.R
# Title:       Spatial Join — Hotspots to Alberta Parks and Protected Areas
# Authors:     Tharaka Jayalath, E. Wettewa
# Created:     2021-09-29
# Last updated: 2025-04-09
# Description: Reads the Alberta Parks and Protected Areas shapefile, projects
#              it to WGS84, and performs a point-in-polygon join to assign each
#              eBird hotspot to its park type (national, provincial, or outside).
#              Park types are aggregated into three categories: nat, prov, out.
# Note:        Uses legacy spatial packages (rgdal, maptools, rgeos, GISTools,
#              spatialEco). These are deprecated — consider migrating to sf.
# Inputs:      Parks_Protected_Areas_Alberta.shp (working directory)
#              ab-ebd-hotspot-locations.csv (working directory)
# Outputs:     ./type_of_hotspt.csv
################################################################################

library(rgdal)
library(ggplot2)
library(raster)
library(sf)
library(data.table)
library(maptools)
library(maps)
library(rgeos)
library(tidyverse)
library(GISTools)
library(sp)
library(polyclip)
library(spatialEco)

#------------------------------------------------------------------------------#
# Load and reproject parks shapefile
#------------------------------------------------------------------------------#
shp <- readOGR(dsn = ".", "Parks_Protected_Areas_Alberta")
shp <- spTransform(shp, CRS("+proj=longlat +datum=WGS84 +no_defs"))

#------------------------------------------------------------------------------#
# Load hotspot locations and convert to SpatialPointsDataFrame
#------------------------------------------------------------------------------#
hot_spot <- fread("ab-ebd-hotspot-locations.csv") %>%
  as.data.table()

Points_Shape <- SpatialPoints(
  hot_spot[, c("longitude", "latitude")],
  proj4string = CRS("+proj=longlat +datum=WGS84 +no_defs")
)
Points_Shape <- SpatialPointsDataFrame(Points_Shape, hot_spot)

#------------------------------------------------------------------------------#
# Point-in-polygon join: assign park TYPE to each hotspot
#------------------------------------------------------------------------------#
pts.poly <- point.in.poly(Points_Shape, shp)
write.csv(pts.poly, "./pts_poly.csv")

parks <- read.csv("./pts_poly.csv")

#------------------------------------------------------------------------------#
# Recode park types: nat = NP; prov = all other designated areas; out = outside
#------------------------------------------------------------------------------#
df <- parks %>%
  select(locality_id, TYPE) %>%
  mutate(TYPE = case_when(
    TYPE == "NP"  ~ "nat",   # National Park
    TYPE == "WA"  ~ "prov",  # Wilderness Area
    TYPE == "ER"  ~ "prov",  # Ecological Reserve
    TYPE == "WP"  ~ "prov",  # Willmore Wilderness Park
    TYPE == "WPP" ~ "prov",  # Wildland Provincial Park
    TYPE == "PP"  ~ "prov",  # Provincial Park
    TYPE == "HR"  ~ "prov",  # Heritage Rangeland
    TYPE == "NA"  ~ "prov",  # Natural Area
    TYPE == "PRA" ~ "prov",  # Provincial Recreation Area
    TRUE          ~ NA_character_
  )) %>%
  replace_na(list(TYPE = "out"))

write.csv(df, "./type_of_hotspt.csv", row.names = FALSE)
