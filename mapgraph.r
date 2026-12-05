library(tidyverse)
library(osmdata)
library(osmextract)
library(igraph)
library(sf)
library(ggplot2)
library(plotly)
library(foreach)


# GLOBAL STATICS
crs = 3005 # BC gov coordinate system. took some finding to figure this one out


# HELPERS

get_city_road_network <- function(city_name) {
  bounds <- getbb(city_name, format_out = "sf_polygon")
  oe_get_network(
    city_name,
    mode = "driving",
    boundary = bounds,
    boundary_type = "clipsrc",
    extra_tags = "ref",
    force_vectortranslate = TRUE
  )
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


## THIS FUNCTION RECEIVED GENEROUS HELP FROM DEEPSEEK (flash V4.1)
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

# GENERATE GRAPH

mapdata <- get_city_road_network(place)

net      <- build_graph(mapdata, crs)
edges_sf <- st_as_sf(net, "edges")
nodes_sf <- st_as_sf(net, "nodes")
edges_sf$key <- seq_len(nrow(edges_sf))   # one edge per street segment now

# NAME LOOKUP: OSM street names and highway numbers (should be in ref tag)
edges_df <- edges_sf %>% st_drop_geometry() %>% mutate(row = row_number())

# this has no right working
lookup <- bind_rows(
  edges_df %>% transmute(row, nm = clean_name(name)),
  edges_df %>% filter(!is.na(ref)) %>% separate_rows(ref, sep = ";") %>%
    transmute(row, nm = clean_name(paste("hwy", ref)))
) %>%
  filter(!is.na(nm), nm != "") %>%
  distinct()

street_nodes <- bind_rows(
  tibble(nm = lookup$nm, node = edges_sf$from[lookup$row]),
  tibble(nm = lookup$nm, node = edges_sf$to[lookup$row])
) %>% distinct()

nodes_by_name <- split(street_nodes$node, street_nodes$nm)









summary(mapdata)

p <- ggplot(mapdata)

ggplotly(p, tooltip="map")
