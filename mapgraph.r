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



build_graph <- function(roads, crs) {
  for (col in c("name", "ref"))
    if (!col %in% names(roads)) roads[[col]] <- NA_character_

  roads <- roads %>%
    select(osm_id, name, ref, highway) %>%
    st_transform(crs) %>%
    st_cast("LINESTRING", warn = FALSE)

  as_sfnetwork(roads, directed = FALSE) %>%
    convert(to_spatial_subdivision, .clean = TRUE) %>%   # split at intersections
    activate(nodes) %>%
    filter(group_components() == 1) %>%                  # largest connected component
    activate(edges) %>%
    mutate(weight = as.numeric(edge_length()))           # metres
}

dirs <- "n|s|e|w|ne|nw|se|sw|north|south|east|west"
clean_name <- function(x) {
  x %>%
    str_to_lower() %>%
    str_remove("^near ") %>%
    str_replace_all("[[:punct:]]", " ") %>%
    str_replace_all("\\bstreet\\b", "st") %>%
    str_replace_all("\\bavenue\\b", "ave") %>%
    str_replace_all("\\bdrive\\b", "dr") %>%
    str_replace_all("\\broad\\b", "rd") %>%
    str_replace_all("\\b(court|crt)\\b", "ct") %>%
    str_replace_all("\\b(crescent|cres)\\b", "cres") %>%
    str_replace_all("\\bboulevard\\b", "blvd") %>%
    str_replace_all("\\bplace\\b", "pl") %>%
    str_replace_all("\\blane\\b", "ln") %>%
    str_replace_all("\\bhighway\\b", "hwy") %>%
    str_squish() %>%
    str_remove(paste0("^(", dirs, ") ")) %>%
    str_remove(paste0(" (", dirs, ")$"))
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
