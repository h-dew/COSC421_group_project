library(tidyverse)
library(osmdata)
library(osmextract)
library(igraph)
library(sf)
library(ggplot2)
library(plotly)
library(foreach)


# GLOBAL STATICS
crs = 32611 # Our coordinate system


# HELPERS


get_road_network <- function(bound) {
  oe_get_network(
    bound,
    mode = "driving",
    boundary = bound,
    boundary_type = "clipsrc",
    extra_tags = c("oneway", "junction"),
    force_vectortranslate = TRUE   # needed if reloading from different config
  )
}

get_city_bound <- function(city_name) {
    st_make_valid(getbb(city_name, format_out = "sf_polygon"))
}

flip <- function(x) { #flips direction of directed edge
  st_geometry(x) <- st_reverse(st_geometry(x))
  x
}



build_directed_graph <- function(roads) {
	# roads - data from OSM


	# Add 1 row per direction and flip as needed.
	edges <- bind_rows(
    		filter(roads, dir == "forward"),
    		flip(filter(roads, dir == "reverse")),
    		filter(roads, dir == "both"),
    		flip(filter(roads, dir == "both"))
  	)



}

# SCRIPT
cities <- c("Kelowna") # Must be in BC! Input map would be ginormous otherwise.

num_cities

city_bounds <- foreach(city = cities) %do% {
	get_city_bound(city)
}

mapdata <- foreach(bound = city_bounds) %do% {
	get_road_network(bound)
}

summary(mapdata)

p <- ggplot(mapdata)

ggplotly(p, tooltip="map")
