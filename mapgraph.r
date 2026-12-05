library(tidyverse)
library(tidygraph)
library(osmdata)
library(osmextract)
library(igraph)
library(sf)
library(sfnetworks)
library(ggplot2)
library(plotly)
library(foreach)


# GLOBAL STATICS
crs = 3005 # BC gov coordinate system. took some finding to figure this one out
crash_network_path = "dataset/clean/crashes_kel_cam.csv"

# city-specific data
osm_city_name <- "Kelowna, BC" # for searching OSM
network_city_name <- "KELOWNA" # to match name in generated crash network file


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

edge_graph <- function(from, to, n) {
  make_empty_graph(n, directed = FALSE) %>% add_edges(c(rbind(from, to)))
}

# build an undirected network!
# Returns list(g, edges, nodes); row i of edges/nodes = E(g)[i] / V(g)[i].
build_graph <- function(roads, crs) {
  for (col in c("name", "ref"))
    if (!col %in% names(roads)) roads[[col]] <- NA_character_

  roads <- roads %>%
    select(osm_id, name, ref, highway) %>%
    st_transform(crs) %>%
    st_cast("LINESTRING", warn = FALSE)

  # every vertex of every road
  xy  <- st_coordinates(roads)
  X   <- xy[, "X"]; Y <- xy[, "Y"]; way <- xy[, "L1"]
  key <- paste(round(X, 2), round(Y, 2)) # this is what we use to match roads using their coordinates. rounded to 2 decimal points

  # a vertex is a node if it ends a road or is shared with another vertex
  occ      <- ave(seq_along(key), key, FUN = length)
  is_first <- c(TRUE, way[-1] != way[-length(way)])
  is_last  <- c(way[-length(way)] != way[-1], TRUE)
  is_node  <- is_first | is_last | occ > 1

  node_keys <- unique(key[is_node])
  node_id   <- match(key, node_keys)                 # only used where is_node
  node_xy   <- cbind(X, Y)[match(node_keys, key), , drop = FALSE]

}

# THIS FUNCTION RECEIVED GENEROUS HELP FROM DEEPSEEK (flash V4.1)
# we need it for matching names of roads (and intersections between them by extension)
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
mapdata <- get_city_road_network(osm_city_name)

names(mapdata)   # should include ref (highway names)

gr       <- build_graph(mapdata, crs)
g        <- gr$g
edges_sf <- gr$edges
nodes_sf <- gr$nodes
edges_sf$key <- seq_len(nrow(edges_sf))   # one edge per street segment

# NAME LOOKUP: OSM street names, plus highway numbers from the ref tag ---
edges_df <- edges_sf %>% st_drop_geometry() %>% mutate(row = row_number())

lookup <- bind_rows(
  edges_df %>% transmute(row, nm = clean_name(name)),
  edges_df %>% filter(!is.na(ref)) %>% separate_rows(ref, sep = ";") %>%
    transmute(row, nm = clean_name(paste("hwy", ref)))
) %>%
  filter(!is.na(nm), nm != "") %>%
  distinct()

nodes_by_name <- split(street_nodes$node, street_nodes$nm)









summary(mapdata)

p <- ggplot(mapdata)

ggplotly(p, tooltip="map")
